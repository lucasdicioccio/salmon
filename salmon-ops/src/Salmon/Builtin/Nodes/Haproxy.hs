{- | HAProxy as a TCP router in front of a Patroni cluster: one port that
reaches whichever member is the leader right now, one that spreads over the
replicas (@specs\/pg-patroni.md@, "Routing to the leader", option 3).

The shape is "Salmon.Builtin.Nodes.Nginx"'s -- a config value, a pure
renderer, a systemd unit -- and the rule is "Salmon.Builtin.Nodes.Patroni"'s:
__nothing here names a primary__. The configuration lists the /members/, all
of them, under every listener, and what tells them apart is an HTTP health
check against each member's Patroni REST API: @GET \/primary@ answers 200 on
the leader and 503 everywhere else, @GET \/replica@ the other way round. So a
failover is HAProxy's checks moving the traffic, with no reload, no rewrite
and no pass of salmon involved; rerunning @run up@ after one changes nothing
(the spec's T3), because nothing this module writes depended on who led.

__After a partition the 'Primary' listener has no server for a while, and
never two.__ Measured at Layer 2 with HAProxy 3.0 in front
(@Test.PatroniHaproxyPartitionSpec@, Patroni 4.0.7, PostgreSQL 17, this
module's rendering of 'patroniRouter', the router reaching both members
throughout). @GET \/primary@ answers 200 only while the member's /own/ lease
is unexpired (Patroni's @Ha.is_leader()@), so a cut leader fails the check
18-23s after the cut and HAProxy marks it DOWN 26-32s after it, though its
@\/patroni@ still says @primary@ until its Postgres shutdown ends (42s cut from
etcd only, 65s cut from the other member too: that shutdown waits on the walsender to the unreachable replica,
@wal_sender_timeout@). The new leader can take the key only once it has expired
in etcd, and HAProxy put it UP 37-42s after the cut. In between, 10-16s with no
server: a client connection through the listener fails. That gap is left to
client retries and bouncers (owner's answer on PR 444): no check is tuned for it. Before that, from the
old leader's last write (12-19s) to its DOWN, the listener still sends clients
to it, where they are refused (shutting down, or read-only once it has demoted).
No write landed on two members. An earlier version of this comment inferred an
overlap from @\/patroni@'s timings: @\/primary@ does not follow @\/patroni@.

Deliberately decoupled from the Patroni module, like
"Salmon.Builtin.Nodes.PgBouncer" is from Postgres: a 'Member' is a name, an
address and two ports, since the router usually runs on a machine that is not
a member at all.

What a change to the configuration does is a __restart__ (the file is one of
'Systemd.systemdServiceWatchingFresh'\'s watched files), which drops the
connections in flight. That is the price of adding or removing a member, and
only of that: the leader moving is never a configuration change.
-}
module Salmon.Builtin.Nodes.Haproxy where

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, justInstall)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track
import Salmon.Reporter

import Control.Exception (Exception, throwIO)
import qualified Data.Char as Char
import Data.List (group, sort)
import Data.Text (Text)
import qualified Data.Text as Text

import System.FilePath (isAbsolute, (</>))

-------------------------------------------------------------------------------

{- | A machine that may be the leader or a replica at any given moment. Which
it is appears nowhere in this value.
-}
data Member
    = Member
    { member_name :: Text
    -- ^ HAProxy's server name: letters, digits, @_ - . :@
    , member_host :: Text
    , member_pg_port :: Int
    -- ^ where traffic is sent: Postgres, or a PgBouncer in front of it
    , member_rest_port :: Int
    -- ^ where the member is asked what it is: Patroni's REST API, 8008 by default
    }
    deriving (Show, Eq)

{- | What a listener asks each member. The constructors are Patroni's own
endpoints; each answers 200 when the member is what the name says and 503
otherwise.
-}
data Role
    = -- | @GET \/primary@: the member holding the leader lock
      Primary
    | -- | @GET \/replica@: a running replica not tagged @noloadbalance@
      Replica
    | -- | @GET \/replica?lag=BYTES@: a replica at most that far behind
      ReplicaWithin Int
    | -- | @GET \/read-only@: any member that can serve reads, the leader included
      ReadOnly
    | -- | @GET \/read-only?lag=BYTES@: the leader, and any replica at most
      -- that far behind (Patroni applies the bound to replicas only)
      ReadOnlyWithin Int
    deriving (Show, Eq)

checkPath :: Role -> Text
checkPath Primary = "/primary"
checkPath Replica = "/replica"
checkPath (ReplicaWithin bytes) = "/replica?lag=" <> tshow bytes
checkPath ReadOnly = "/read-only"
checkPath (ReadOnlyWithin bytes) = "/read-only?lag=" <> tshow bytes

-- | One client-facing port, and the question that decides who is behind it.
data Listener
    = Listener
    { listener_name :: Text
    , listener_bind_addr :: Text
    -- ^ @*@ for every address
    , listener_port :: Int
    , listener_role :: Role
    }
    deriving (Show, Eq)

-- | How often a member is asked, and how many answers change HAProxy's mind.
data Checks
    = Checks
    { checks_interval_seconds :: Int
    , checks_fall :: Int
    -- ^ consecutive failures before a member is taken out
    , checks_rise :: Int
    -- ^ consecutive successes before it is put back
    , checks_timeout_seconds :: Int
    }
    deriving (Show, Eq)

{- | Three seconds, three failures, two successes: what Patroni's own
documentation ships. The time from a leader losing its lock to HAProxy
closing its sessions is @interval * fall@, and it should stay under Patroni's
@ttl@ (30s by default) so that the router is never the slower of the two.
-}
defaultChecks :: Checks
defaultChecks = Checks 3 3 2 5

data HaproxyConfig
    = HaproxyConfig
    { haproxy_config_dir :: FilePath
    -- ^ e.g. \/etc\/haproxy
    , haproxy_listeners :: [Listener]
    , haproxy_members :: [Member]
    -- ^ every member, behind every listener; the checks do the sorting
    , haproxy_checks :: Checks
    , haproxy_maxconn :: Int
    -- ^ process-wide and per member; keep it under what the members accept
    , haproxy_connect_timeout_seconds :: Int
    , haproxy_idle_timeout_seconds :: Int
    -- ^ how long a silent client or server is kept; a pooled connection is
    -- silent for long stretches, so this is minutes, not seconds
    , haproxy_stats :: Maybe (Text, Int)
    -- ^ bind address and port of the read-only status page, if wanted
    , haproxy_prometheus :: Maybe (Text, Int)
    -- ^ bind address and port of HAProxy's own Prometheus exporter
    -- (@GET \/metrics@; plain HTTP and no authentication unless the two
    -- fields below say otherwise), if wanted. Needs a
    -- HAProxy built with it (@USE_PROMEX@; Debian's is). Absent renders
    -- nothing, so a configuration without it is the file it was.
    , haproxy_prometheus_crt :: Maybe FilePath
    -- ^ the exporter over TLS (@bind ... ssl crt FILE@): a pre-provisioned
    -- PEM holding the certificate, its chain and its key, readable by
    -- 'haproxy_user'. Salmon writes its path, never reads it. 'Nothing'
    -- renders nothing.
    , haproxy_prometheus_userlist :: Maybe FilePath
    -- ^ the exporter behind basic authentication: a pre-provisioned HAProxy
    -- configuration fragment declaring @userlist salmon_metrics@ (its
    -- @user NAME password CRYPT-HASH@ lines), loaded by the unit as a second
    -- @-f@ before @haproxy.cfg@. Salmon writes its path, never reads it, and
    -- does not watch it: a changed fragment reaches HAProxy at its next
    -- restart or reload, which is the operator's. 'Nothing' renders nothing.
    , haproxy_user :: Text
    -- ^ who the process runs as. The Debian package creates @haproxy@; a
    -- listener on a port below 1024 needs somebody who may bind it.
    , haproxy_group :: Text
    }
    deriving (Show, Eq)

configPath :: HaproxyConfig -> FilePath
configPath cfg = cfg.haproxy_config_dir </> "haproxy.cfg"

{- | The usual pair: a leader port and a replica port over the same members,
in Debian's layout. 5000 and 5001 are the ports Patroni's documentation uses.
-}
patroniRouter :: [Member] -> HaproxyConfig
patroniRouter members =
    HaproxyConfig
        { haproxy_config_dir = "/etc/haproxy"
        , haproxy_listeners =
            [ Listener "primary" "*" 5000 Primary
            , Listener "replicas" "*" 5001 Replica
            ]
        , haproxy_members = members
        , haproxy_checks = defaultChecks
        , haproxy_maxconn = 100
        , haproxy_connect_timeout_seconds = 4
        , haproxy_idle_timeout_seconds = 1800
        , haproxy_stats = Nothing
        , haproxy_prometheus = Nothing
        , haproxy_prometheus_crt = Nothing
        , haproxy_prometheus_userlist = Nothing
        , haproxy_user = "haproxy"
        , haproxy_group = "haproxy"
        }

-------------------------------------------------------------------------------

{- | Everything HAProxy would refuse to start on, or would start on and route
wrongly, collected rather than first-found. Empty means renderable.
-}
validate :: HaproxyConfig -> [Text]
validate cfg =
    mconcat
        [ ["no listeners" | null cfg.haproxy_listeners]
        , ["no members" | null cfg.haproxy_members]
        , ["listener name " <> quoted n <> " is not a valid proxy name" | n <- listenerNames, not (validName n)]
        , ["member name " <> quoted n <> " is not a valid server name" | n <- memberNames, not (validName n)]
        , ["listener name " <> quoted n <> " is declared more than once" | n <- duplicates listenerNames]
        , ["listener name \"stats\" is taken by the status page" | Just _ <- [cfg.haproxy_stats], "stats" `elem` listenerNames]
        , ["listener name \"prometheus\" is taken by the metrics exporter" | Just _ <- [cfg.haproxy_prometheus], "prometheus" `elem` listenerNames]
        , ["member name " <> quoted n <> " is declared more than once" | n <- duplicates memberNames]
        , [what <> " is set without the metrics exporter" | (what, Just _) <- exporterFiles, Nothing <- [cfg.haproxy_prometheus]]
        , [what <> " " <> quoted (Text.pack f) <> " is not an absolute path" | (what, Just f) <- exporterFiles, not (isAbsolute f)]
        , [what <> " " <> quoted (Text.pack f) <> " is not one word" | (what, Just f) <- exporterFiles, not (oneWord (Text.pack f))]
        , ["port " <> tshow p <> " is bound more than once" | p <- duplicates boundPorts]
        , ["port " <> tshow p <> " is not a port" | p <- boundPorts <> memberPorts, p < 1 || p > 65535]
        , ["bind address " <> quoted a <> " is not one word" | a <- bindAddrs, not (oneWord a)]
        , ["member " <> quoted m.member_name <> " has host " <> quoted m.member_host <> ", which is not one word" | m <- cfg.haproxy_members, not (oneWord m.member_host)]
        , ["a lag bound cannot be negative" | l <- cfg.haproxy_listeners, Just b <- [lagBound l.listener_role], b < 0]
        , ["checks need a positive interval, fall, rise and timeout" | any (< 1) [k.checks_interval_seconds, k.checks_fall, k.checks_rise, k.checks_timeout_seconds]]
        , ["maxconn and the timeouts must be positive" | any (< 1) [cfg.haproxy_maxconn, cfg.haproxy_connect_timeout_seconds, cfg.haproxy_idle_timeout_seconds]]
        ]
  where
    k = cfg.haproxy_checks
    lagBound (ReplicaWithin b) = Just b
    lagBound (ReadOnlyWithin b) = Just b
    lagBound _ = Nothing
    exporterFiles = [("the exporter's certificate", cfg.haproxy_prometheus_crt), ("the exporter's userlist", cfg.haproxy_prometheus_userlist)]
    listenerNames = fmap (.listener_name) cfg.haproxy_listeners
    memberNames = fmap (.member_name) cfg.haproxy_members
    boundPorts = fmap (.listener_port) cfg.haproxy_listeners <> maybe [] (\(_, p) -> [p]) cfg.haproxy_stats <> maybe [] (\(_, p) -> [p]) cfg.haproxy_prometheus
    memberPorts = concat [[m.member_pg_port, m.member_rest_port] | m <- cfg.haproxy_members]
    bindAddrs = fmap (.listener_bind_addr) cfg.haproxy_listeners <> maybe [] (\(a, _) -> [a]) cfg.haproxy_stats <> maybe [] (\(a, _) -> [a]) cfg.haproxy_prometheus
    quoted t = "\"" <> t <> "\""
    duplicates :: (Ord a) => [a] -> [a]
    duplicates xs = [x | (x : _ : _) <- group (sort xs)]
    validName n = not (Text.null n) && Text.all (\c -> Char.isAscii c && (Char.isAlphaNum c || c `elem` ("_-.:" :: String))) n
    oneWord t = not (Text.null t) && not (Text.any (\c -> Char.isSpace c || c == '#') t)

newtype InvalidConfig = InvalidConfig [Text]
    deriving (Show)

instance Exception InvalidConfig

{- | @haproxy.cfg@. Pure, and a function of the member /set/ only: the same
text before and after any number of failovers.
-}
renderConfig :: HaproxyConfig -> Text
renderConfig cfg =
    Text.unlines $
        mconcat
            [
                [ "# written by salmon (Salmon.Builtin.Nodes.Haproxy); edits are overwritten"
                , "global"
                , "    maxconn " <> tshow cfg.haproxy_maxconn
                , "    log stdout format short daemon"
                , ""
                , "defaults"
                , "    log global"
                , "    mode tcp"
                , "    retries 2"
                , "    timeout connect " <> tshow cfg.haproxy_connect_timeout_seconds <> "s"
                , "    timeout client " <> tshow cfg.haproxy_idle_timeout_seconds <> "s"
                , "    timeout server " <> tshow cfg.haproxy_idle_timeout_seconds <> "s"
                , "    timeout check " <> tshow k.checks_timeout_seconds <> "s"
                ]
            , maybe [] renderStats cfg.haproxy_stats
            , maybe [] renderPrometheus cfg.haproxy_prometheus
            , concatMap renderListener cfg.haproxy_listeners
            ]
  where
    k = cfg.haproxy_checks

    renderStats :: (Text, Int) -> [Text]
    renderStats (addr, port) =
        [ ""
        , "listen stats"
        , "    mode http"
        , "    bind " <> addr <> ":" <> tshow port
        , "    stats enable"
        , "    stats uri /"
        ]

    -- HAProxy's own exporter (a "service", answering the request itself):
    -- per-frontend, per-backend and per-server counters, among them each
    -- member's check state behind each listener
    renderPrometheus :: (Text, Int) -> [Text]
    renderPrometheus (addr, port) =
        [ ""
        , "frontend prometheus"
        , "    mode http"
        , "    bind " <> addr <> ":" <> tshow port <> maybe "" (\crt -> " ssl crt " <> Text.pack crt) cfg.haproxy_prometheus_crt
        ]
            <> ["    http-request auth realm metrics unless { http_auth(" <> metricsUserlist <> ") }" | Just _ <- [cfg.haproxy_prometheus_userlist]]
            <> [ "    http-request use-service prometheus-exporter if { path /metrics }"
               , "    no log"
               ]

    renderListener :: Listener -> [Text]
    renderListener l =
        [ ""
        , "listen " <> l.listener_name
        , "    bind " <> l.listener_bind_addr <> ":" <> tshow l.listener_port
        , "    option httpchk GET " <> checkPath l.listener_role
        , "    http-check expect status 200"
        , -- shutdown-sessions is what makes a demoted leader's clients
          -- reconnect (and land on the new one) rather than keep writing
          -- into a server that now refuses them.
          "    default-server inter "
            <> tshow k.checks_interval_seconds
            <> "s fall "
            <> tshow k.checks_fall
            <> " rise "
            <> tshow k.checks_rise
            <> " on-marked-down shutdown-sessions"
        ]
            <> balance l.listener_role
            <> fmap renderMember cfg.haproxy_members

    -- one leader at most, so there is nothing to balance behind 'Primary'
    balance :: Role -> [Text]
    balance Primary = []
    balance _ = ["    balance leastconn"]

    renderMember :: Member -> Text
    renderMember m =
        mconcat
            [ "    server "
            , m.member_name
            , " "
            , m.member_host
            , ":"
            , tshow m.member_pg_port
            , " maxconn "
            , tshow cfg.haproxy_maxconn
            , " check port "
            , tshow m.member_rest_port
            ]

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

{- | The userlist 'haproxy_prometheus_userlist''s fragment must declare
(@userlist salmon_metrics@), which the exporter's frontend asks.
-}
metricsUserlist :: Text
metricsUserlist = "salmon_metrics"

-------------------------------------------------------------------------------

{- | Renders @haproxy.cfg@. A configuration 'validate' objects to is not
written: the node throws every objection instead, since a file HAProxy
refuses is a router that stays down at its next restart.
-}
configFiles :: HaproxyConfig -> Op
configFiles = configFilesAfter []

{- | 'configFiles', the file written only after the given nodes. 'setupUnit'
passes HAProxy's install: Debian's package ships @\/etc\/haproxy\/haproxy.cfg@ as
a conffile, so an install over one that salmon already wrote stops at dpkg's
prompt, which reads the detached stdin and fails (PgBouncer's did the same, see
'Salmon.Builtin.Nodes.PgBouncer.configFilesAfter'). The shared directory is not
ordered: making it before the package does is harmless.
-}
configFilesAfter :: [Op] -> HaproxyConfig -> Op
configFilesAfter before cfg = case validate cfg of
    [] -> op "haproxy-config" (deps [cfgFile]) id
    problems ->
        op "haproxy-config" nodeps $ \actions ->
            actions
                { help = "refuses an invalid haproxy configuration"
                , notes = problems
                , ref = mkRef "haproxy-invalid-config" (configPath cfg)
                , up = throwIO (InvalidConfig problems)
                }
  where
    cfgFile = foldl inject (FS.filecontentsInSharedDir $ FS.FileContents (configPath cfg) (renderConfig cfg)) before

{- | Installs haproxy, renders its config, and runs it as a systemd service.

The unit is salmon's own, written to @\/etc\/systemd\/system@ where it takes
precedence over the one the Debian package ships, for the same reason
'Salmon.Builtin.Nodes.PgBouncer.setup' writes one: the config file is a
watched file of 'Systemd.systemdServiceWatchingFresh', so a changed member list
reaches the running process (by a restart) instead of sitting on disk. The
process runs in the foreground in master-worker mode (@-W -db@) as
'haproxy_user', with no chroot and no privilege drop of its own.
-}
setup :: Reporter Systemd.Report -> Track' (Binary "systemctl") -> Track' (Binary "haproxy") -> HaproxyConfig -> Op
setup r systemctl haproxyBin cfg = setupUnit (systemdConfig cfg) r systemctl haproxyBin cfg

{- | 'setup' for a given unit.

The unit is 'Systemd.systemdServiceWatchingFresh' (feature d4c22539): its file
stands on @haproxy.cfg@, so the digest in it is of the configuration this pass
wrote. 'Systemd.systemdServiceWatching' leaves the two unordered, and the unit
was written first: on a new box it had the digest of the package's own
@haproxy.cfg@, so the /second/ identical @run up@ wrote it again and restarted
HAProxy, and a changed member list was served one @run up@ late. Same nodes,
refs, @help@, @notes@ and bytes; one edge more. Needs systemd 248 or later.
-}
setupUnit :: Systemd.Config -> Reporter Systemd.Report -> Track' (Binary "systemctl") -> Track' (Binary "haproxy") -> HaproxyConfig -> Op
setupUnit unitCfg r systemctl haproxyBin cfg =
    Systemd.systemdServiceWatchingFresh Systemd.PlainDigest [configPath cfg] r systemctl trackConfig unitCfg
  where
    trackConfig :: Track' Systemd.Config
    trackConfig = Track $ \_ -> op "haproxy-setup" (deps [configFilesAfter [justInstall haproxyBin] cfg, justInstall haproxyBin]) id

-- | The unit 'setup' writes (@haproxy.service@), unhardened ('Systemd.noHardening').
systemdConfig :: HaproxyConfig -> Systemd.Config
systemdConfig cfg = Systemd.Config Systemd.System "/etc/systemd/system" "haproxy.service" unit svc install
  where
    unit :: Systemd.Unit
    unit = Systemd.Unit "HAProxy (from Salmon)" "network-online.target"

    svc :: Systemd.Service
    svc = Systemd.Service Systemd.Simple cfg.haproxy_user cfg.haproxy_group "0022" start Systemd.OnFailure Systemd.Process cfg.haproxy_config_dir Systemd.noHardening

    start :: Systemd.Start
    start = Systemd.Start "/usr/sbin/haproxy" (haproxyArgs cfg)

    install :: Systemd.Install
    install = Systemd.Install "multi-user.target"

{- | HAProxy's command line after the executable: master-worker in the
foreground, the exporter's userlist fragment (if any) then @haproxy.cfg@.
-}
haproxyArgs :: HaproxyConfig -> [Text]
haproxyArgs cfg =
    ["-W", "-db"]
        <> concat [["-f", Text.pack f] | Just f <- [cfg.haproxy_prometheus_userlist]]
        <> ["-f", Text.pack (configPath cfg)]
