{-# LANGUAGE OverloadedStrings #-}

{- | Patroni, as one member of a cluster: its config, its systemd unit, Debian's
own per-cluster Postgres units masked out of its way, and a check that asks
Patroni's REST API rather than the disk (@specs\/pg-patroni.md@).

__Patroni owns Postgres here.__ Nothing in this module starts, stops, promotes
or configures a Postgres cluster, and nothing in it names a primary: no node's
@ref@, @help@ or @notes@ says which member leads, because that is Patroni's
decision and a declaration that disagreed with it would be fighting its owner.
Which member is the leader is reported by the check (in a failure's text,
never as a verdict) and nothing more.
The one, opt-in, exception is a /preference/ an operator declares on purpose:
"Salmon.Builtin.Nodes.Patroni.PreferredLeader", a separate node that nothing
here pulls in.

__Layout.__ Postgresql-common's, as decided for this builtin: the data
directory is @\/var\/lib\/postgresql\/V\/CLUSTER@, the configuration lives in
@\/etc\/postgresql\/V\/CLUSTER@ (Patroni writes @postgresql.conf@ and
@pg_hba.conf@ there and starts the server with that file), binaries are
@\/usr\/lib\/postgresql\/V\/bin@. What this module does /not/ do is
@pg_createcluster@: the data directory must be absent so that Patroni can
@initdb@ (or clone) it. The @postgresql\@V-CLUSTER@ unit that Debian ships for
that name is __masked__ ('maskedUnit'), since it would otherwise start the same
data directory behind Patroni's back at boot.

__Configuration is a directory.__ Patroni is started on 'pat_config_dir' and
loads every @*.yml@ in it. @patroni.yml@ is rendered here, as a 'Text' (so its
content fingerprint reaches @notes@ and a re-declaration is @Stale@ under
@run serve@). The credentials are __not__ in it: they live in a
pre-provisioned file in the same directory ('pat_secrets_file', a YAML
fragment carrying @restapi.authentication@ and @postgresql.authentication@),
which this builtin only /owns/ (@chown@ to the service user, mode @0600@) and
/watches/ (a change restarts the service), never writes -- a recipe must not
bake a secret transport into a builtin. Etcd is the v3 API only, with its TLS
files as pre-provisioned paths.

__@pat_pg_hba@ must admit Patroni itself__, from @127.0.0.1@, for a replication
connection, or a leader that was cut off does not rejoin
('localReplicationAdmitted' says why). A declaration that lacks the line renders
what it always did, and is told in the report of the pass that sets the member up or
reloads its configuration.

__The check__ is @GET \/patroni@ and @GET \/health@ on the member's own REST
address ('interpretMember'): @running@ with a healthy @\/health@ is satisfied,
a transitional state (@starting@, @restarting@, ...) or an uninitialised member
is @Unknown@ (not yet gone, so nothing should be bounced), anything else, or
an API that does not answer, is a failure. The role is reported and never
judged: a replica is as healthy as a leader. @pending_restart@ is likewise
parsed and /not/ judged -- whether a pending restart is the member's problem is
the cluster-wide config node's question, not this one's. The REST API is
spoken over plain HTTP; the unauthenticated @GET@s are all this needs.

__@up@ waits for the check__ ('waitReady', 'readyStep'). A base backup lasts
as long as the data takes to copy (and @pg_basebackup@ first waits for the
leader's checkpoint, spread by default), so the wait gives up only after
'pat_ready_timeout_seconds' with no progress: a phase not seen before
restarts that clock once, and so does every observation in a
'bootstrapping' state. 'mo_bootstrap_wait_seconds' bounds the whole wait.

__@failsafe_mode@ is on for a new cluster, and only for a new one__
(@specs\/pg-patroni.md@, T5; the owner's decision after PR 401). With it on,
a leader that loses the DCS keeps writing while it can reach every member;
with it off (Patroni's own default) it demotes itself and the cluster stays
read-only until etcd is back. 'renderPatroni' still writes no
@failsafe_mode@, so a declared member's @patroni.yml@ is what it was before.
The setting is a separate fragment in the configuration directory
('newClusterDefaults', @bootstrap-failsafe.yml@), carrying only
@bootstrap.dcs.failsafe_mode: true@: Patroni reads @bootstrap.dcs@ only when
it initialises a cluster, so the key reaches the DCS of a cluster that does
not exist yet and of no other. The fragment is written only on a member
whose data directory is absent or empty ('dataDirInUse'), so a member that
already has data never gets the file, the unit does not watch it, and
nothing on an existing member changes or restarts. A new member joining an
existing cluster does get it and never reads it (it clones, it does not
initialise). A cluster wiped entirely (every data directory and the DCS)
counts as new, and gets it again. A declaration that wants a new cluster to
start with it off sets 'pat_failsafe_at_bootstrap' to 'False': the node is
then left out of the graph. A cluster changes the setting afterwards through the cluster
config node ("Salmon.Builtin.Nodes.Patroni.ClusterConfig"'s @failsafeMode@),
a DCS key that Patroni applies without restarting anything. Both behaviours
are observed on a real Patroni in @Test\/PatroniQuorumSpec.hs@.
-}
module Salmon.Builtin.Nodes.Patroni where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception, IOException, SomeException, throwIO, try)
import Control.Monad (forM_, unless, when)
import Data.Bits (shiftR, (.&.))
import Data.Char (isAlphaNum, isDigit)
import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict, encode, withObject, (.!=), (.:?))
import qualified Data.Aeson.Types as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.List (sort)
import qualified Data.ByteString as ByteString
import Data.Maybe (fromMaybe)
import qualified Data.ByteString.Lazy as LByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Network.HTTP.Client (
    HttpException,
    defaultManagerSettings,
    httpLbs,
    managerResponseTimeout,
    newManager,
    parseRequest,
    responseBody,
    responseStatus,
    responseTimeoutMicro,
 )
import Network.HTTP.Types.Status (statusCode)
import Network.HTTP.Types.URI (renderSimpleQuery)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (takeDirectory, (</>))
import qualified System.Posix.Files as Posix
import qualified System.Posix.Types as Posix
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.Process (CreateProcess (env), proc)
import System.Process.ByteString (readCreateProcessWithExitCode)
import Data.Time (defaultTimeLocale, parseTimeM)
import Data.Time.Clock.POSIX (POSIXTime, utcTimeToPOSIXSeconds)
import GHC.Clock (getMonotonicTime)
import qualified Data.Text.Encoding.Error as TextError

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.NodeLog as NodeLog
import Salmon.Builtin.Nodes.Binary (Binary, justInstall, withBinary)
import Salmon.Builtin.Nodes.Etcd (TlsFiles (..))
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Patroni.PreferredLeader as PL
import qualified Salmon.Builtin.Nodes.Patroni.RollingMaintenance as RM
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------

data PatroniConfig
    = PatroniConfig
    { pat_scope :: Text
    -- ^ the cluster's name, shared by every member
    , pat_namespace :: Text
    -- ^ the DCS key prefix, e.g. @\/service\/@
    , pat_name :: Text
    -- ^ this member's name, unique in the scope
    , pat_etcd_hosts :: [Text]
    -- ^ @host:port@ of the etcd members (v3 API only)
    , pat_etcd_tls :: Maybe TlsFiles
    -- ^ client CA, certificate and key, as pre-provisioned paths; 'Nothing' speaks plain HTTP
    , pat_rest_listen :: Text
    -- ^ @host:port@ the REST API binds, e.g. @0.0.0.0:8008@
    , pat_rest_connect_address :: Text
    -- ^ @host:port@ other members and this node's own check reach it by
    , pat_pg_version :: Text
    -- ^ the Debian major version, e.g. @16@
    , pat_pg_cluster :: Text
    -- ^ the postgresql-common cluster name, e.g. @main@
    , pat_pg_listen :: Text
    -- ^ @host:port@ Postgres binds
    , pat_pg_connect_address :: Text
    -- ^ @host:port@ clients and other members reach this Postgres by
    , pat_pg_hba :: [Text]
    -- ^ @pg_hba.conf@ lines, the whole file, written by Patroni on every member. One of them has to let
    -- Patroni's own replication connection to its own Postgres in, or a member that got ahead of the
    -- cluster never rejoins it: 'localReplicationAdmitted'
    , pat_bootstrap_parameters :: [(Text, Text)]
    -- ^ @postgresql.parameters@ at /bootstrap/ only; afterwards the DCS is
    -- owned by whoever patches @\/config@
    , pat_config_dir :: FilePath
    -- ^ the directory Patroni is started on, e.g. @\/etc\/patroni@
    , pat_secrets_file :: FilePath
    -- ^ the pre-provisioned credentials fragment; must be inside 'pat_config_dir'
    , pat_user :: Text
    -- ^ the system user the unit runs as, normally @postgres@
    , pat_binary :: FilePath
    , pat_ready_timeout_seconds :: Int
    -- ^ how long @up@ waits for the check to pass
    , pat_archive :: Maybe Archive
    -- ^ a continuous archive to build replicas from and to archive WAL into; 'Nothing' is base backups from the leader only
    , pat_tags :: MemberTags
    -- ^ this member's Patroni @tags@; 'noTags' renders no @tags@ section at all
    , pat_failsafe_at_bootstrap :: Bool
    -- ^ 'True' (the default): a member with no cluster yet gets
    -- 'newClusterDefaults', so a new cluster starts with @failsafe_mode@ on.
    -- 'False': the node is not in the graph at all, and a new cluster starts
    -- on Patroni's own default (off). Changes nothing on a member that
    -- already holds data, either way.
    }
    deriving (Show)

{- | Where Patroni connects to ask its /own/ Postgres for its timeline, as a
replication connection ('localReplicationAdmitted'):
@localhost@ when Postgres listens on every address or on the loopback one, else the
first address of 'pat_pg_listen' (Patroni 4.0.7, @postgresql\/config.py@,
@_get_tcp_local_address@; 'renderPatroni' writes no @use_unix_socket_repl@).
-}
localReplicationHost :: PatroniConfig -> Text
localReplicationHost c
    | any (`elem` ["*", "localhost", "0.0.0.0", "127.0.0.1"]) hosts = "localhost"
    | otherwise = Text.concat (take 1 hosts)
  where
    hosts = Text.toLower . Text.strip <$> Text.splitOn "," (Text.dropWhileEnd (== ':') (fst (Text.breakOnEnd ":" c.pat_pg_listen)))

{- | Whether 'pat_pg_hba' lets Patroni's replication connection to its own
Postgres in ('localReplicationHost'); 'Nothing' when the lines alone do not say.

__What the line is for.__ A leader that is cut off may have committed writes that no
other member received. When it comes back, its history has diverged from the new
leader's, and it can follow only after @pg_rewind@. Patroni finds that out by comparing
timelines, and asks the member's own running Postgres for its timeline over a
replication connection (@postgresql\/rewind.py@, @_get_local_timeline_lsn@). When
@pg_hba.conf@ refuses that connection the comparison is given up without a verdict, at
every cycle: no rewind, no clone, and a member that says it is a running replica and
never receives anything again (seen on qemu guests, @Test\/PatroniPartitionSpec.hs@). The
other members' lines do not cover it: it comes from @127.0.0.1@, not from the member's
address on the network. The rewind drops the writes that only this member had, which
is what @use_pg_rewind@ asks for ('renderPatroni' sets it when a cluster is made).

@pg_hba.conf@ is read as Postgres does, the first matching line decides. What cannot be
told is 'Nothing' at the line where it matters: a named role on a matching line (which
role replicates is in the secrets fragment, which salmon does not read), @hostssl@, a
host name, a file reference, an address of ours that is not IPv4, and an empty
'pat_pg_hba' (Patroni then leaves @pg_hba.conf@ alone).

This only judges. Nothing is added to a declaration: who may connect is the operator's
to say. 'patroniMember' says it in its report ('localReplicationWarning').
-}
localReplicationAdmitted :: PatroniConfig -> Maybe Bool
localReplicationAdmitted c = do
    ours <- ipv4 (if host == "localhost" then "127.0.0.1" else host)
    if null c.pat_pg_hba then Nothing else go ours (filter (not . null) (hbaFields <$> c.pat_pg_hba))
  where
    host = localReplicationHost c
    go _ [] = Just False
    go ours (l : ls) = case hbaMatches ours l of
        Just False -> go ours ls
        Just True -> Just (hbaMethod l /= Just "reject")
        Nothing -> Nothing

-- | The fields of a @pg_hba.conf@ line, its comment dropped.
hbaFields :: Text -> [Text]
hbaFields = Text.words . Text.takeWhile (/= '#')

-- | The authentication method of a TCP line: the field after the address, or after the mask written apart.
hbaMethod :: [Text] -> Maybe Text
hbaMethod fields = case drop 3 fields of
    (addr : mask : m : _) | Just _ <- ipv4 addr, Just _ <- ipv4 mask -> Just m
    (_ : m : _) -> Just m
    _ -> Nothing

-- | Does this line apply to a replication connection over TCP from this IPv4 address? 'Nothing': the line alone does not say.
hbaMatches :: Integer -> [Text] -> Maybe Bool
hbaMatches ours fields = case fields of
    ("local" : _) -> Just False
    (kind : dbs : users : addr : rest)
        | kind `elem` ["host", "hostssl", "hostnossl", "hostgssenc", "hostnogssenc"] ->
            allOf
                [ database (Text.splitOn "," dbs)
                , address addr rest
                , if "all" `elem` Text.splitOn "," users then Just True else Nothing
                , if kind `elem` ["hostssl", "hostgssenc"] then Nothing else Just True
                ]
    _ -> Nothing
  where
    -- one part that does not match settles it, whatever the others are
    allOf ps
        | Just False `elem` ps = Just False
        | all (== Just True) ps = Just True
        | otherwise = Nothing
    -- "all" does not include replication connections
    database ds
        | "replication" `elem` ds = Just True
        | any ("@" `Text.isPrefixOf`) ds = Nothing
        | otherwise = Just False
    address a rest
        | a `elem` ["all", "samehost", "samenet"] = Just True
        | Just net <- ipv4 a = case rest of
            (m : _) | Just mask <- ipv4 m -> Just (ours .&. mask == net .&. mask)
            _ -> Nothing
        | (n, slash) <- Text.breakOn "/" a
        , Just net <- ipv4 n
        , Just bits <- readBits (Text.drop 1 slash) =
            Just (ours `shiftR` (32 - bits) == net `shiftR` (32 - bits))
        | ":" `Text.isInfixOf` a = Just False -- IPv6
        | otherwise = Nothing
    readBits t = case reads (Text.unpack t) of
        [(n, "")] | n >= 0 && n <= (32 :: Int) -> Just n
        _ -> Nothing

-- | A dotted IPv4 address as a number.
ipv4 :: Text -> Maybe Integer
ipv4 t = case Text.splitOn "." t of
    ps@[_, _, _, _] -> foldl (\acc n -> acc * 256 + n) 0 <$> traverse octet ps
    _ -> Nothing
  where
    octet p
        | not (Text.null p), Text.length p <= 3, Text.all isDigit p, n <= 255 = Just n
        | otherwise = Nothing
      where
        n = read (Text.unpack p)

-- | What 'patroniMember' says when 'pat_pg_hba' surely refuses the connection of 'localReplicationAdmitted', and the line to declare.
localReplicationWarning :: PatroniConfig -> Maybe Text
localReplicationWarning c
    | localReplicationAdmitted c == Just False =
        Just $
            "WARNING: pat_pg_hba refuses Patroni's replication connection to its own Postgres ("
                <> addr
                <> "). A member that was cut off while it led, with writes nobody else received, will not rejoin by itself: Patroni cannot see that it must run pg_rewind (which drops those writes). To let it, declare \"host replication all "
                <> addr
                <> "/32 scram-sha-256\" (or the replication role's name for all); salmon adds nothing to pg_hba by itself."
    | otherwise = Nothing
  where
    addr = let h = localReplicationHost c in if h == "localhost" then "127.0.0.1" else h

{- | A continuous WAL archive, as far as Patroni is concerned: commands, as one
shell string each. Which tool they belong to is not this module's business
("Salmon.Builtin.Nodes.PgBackRest" makes one with @patroniArchive@), and no
credential is in them.
-}
data Archive
    = Archive
    { arc_methods :: [ReplicaMethod]
    -- ^ @create_replica_methods@, tried in order
    , arc_basebackup_fallback :: Bool
    -- ^ end the list with Patroni's own @basebackup@, for an archive that holds no backup yet
    , arc_archive_command :: Text
    , arc_restore_command :: Text
    , arc_bootstrap :: Maybe BootstrapMethod
    -- ^ make a /new/ cluster's first member from the archive instead of @initdb@
    }
    deriving (Eq, Show)

data ReplicaMethod
    = ReplicaMethod
    { rm_name :: Text
    , rm_command :: Text
    , rm_keep_data :: Bool
    -- ^ Patroni leaves the data directory in place for the command (a delta restore reuses it)
    , rm_no_params :: Bool
    -- ^ Patroni appends no @--scope@, @--datadir@, ... of its own
    }
    deriving (Eq, Show)

-- | A custom bootstrap: the command leaves a data directory with its own recovery settings, which Patroni keeps.
data BootstrapMethod
    = BootstrapMethod
    { bm_name :: Text
    , bm_command :: Text
    }
    deriving (Eq, Show)

{- | A member's Patroni @tags@ (@specs\/pg-patroni.md@, "Nodes that must run on
exactly one member"): what an operator declares about /this/ member, never
about which member leads.

The use this module has for them is the member dedicated to a job
('dedicatedMember'): @nofailover@, so that Patroni neither elects it nor lets it
bootstrap a new cluster (a @nofailover@ member never runs @initdb@), plus a
custom tag naming the job, which a scheduled command asks Patroni about
('memberGateUrl'). Such a member is therefore a replica or nothing, and stays
the one replica carrying the tag across a failover of the others.

Custom tag values are rendered as YAML /strings/: Patroni compares a
@tag_KEY=VALUE@ query parameter with the string as written (and with the
lowercased @str()@ of anything else, which is why the predefined booleans read
as @true@). A custom key that is one of Patroni's own tags
('reservedTagNames') is not rendered, nor is a later duplicate of a key.
-}
data MemberTags
    = MemberTags
    { tag_nofailover :: Bool
    -- ^ never elected leader, never bootstraps
    , tag_noloadbalance :: Bool
    -- ^ @GET \/replica@ answers 503 (so a 'ReplicaTagged' gate never opens on this member)
    , tag_nosync :: Bool
    -- ^ never chosen as a synchronous standby
    , tag_custom :: [(Text, Text)]
    -- ^ operator-defined tags, as strings
    }
    deriving (Eq, Show)

-- | No tags: what every declaration rendered before tags existed.
noTags :: MemberTags
noTags = MemberTags False False False []

{- | The member a job is dedicated to: @nofailover@ and the custom tag
@job: "true"@. 'dedicatedGate' with the same name is the gate that opens on it
alone.
-}
dedicatedMember :: Text -> MemberTags
dedicatedMember job = noTags{tag_nofailover = True, tag_custom = [(job, "true")]}

-- | Patroni's own tag names, never rendered from 'tag_custom'.
reservedTagNames :: [Text]
reservedTagNames = ["clonefrom", "nofailover", "noloadbalance", "nosync", "nostream", "failover_priority"]

-- | The custom tags that are rendered: reserved names and later duplicates dropped, order kept.
customTags :: MemberTags -> [(Text, Text)]
customTags t = go [] t.tag_custom
  where
    go _ [] = []
    go seen ((k, v) : rest)
        | k `elem` reservedTagNames || k `elem` seen = go seen rest
        | otherwise = (k, v) : go (k : seen) rest

-- | The @tags@ entries, in a stable order; empty for 'noTags'.
renderedTags :: MemberTags -> [(Text, Y)]
renderedTags t =
    [("nofailover", YB True) | t.tag_nofailover]
        <> [("noloadbalance", YB True) | t.tag_noloadbalance]
        <> [("nosync", YB True) | t.tag_nosync]
        <> [(k, YS v) | (k, v) <- customTags t]

{- | Which member a scheduled command runs on, asked of the member's own REST
API when the command fires, so that nothing in the declaration names a member
for a role and the same schedule is declared on every member.

* 'OnLeader' is @GET \/primary@: whichever member leads at that moment (tags
  are ignored by Patroni on that endpoint). Exactly one member across a
  failover, the new leader taking over the next firing.
* 'ReplicaTagged' is @GET \/replica?tag_KEY=VALUE...@: a running replica that
  is not @noloadbalance@ and carries every listed tag with that value. With
  no tag it opens on every replica, which is one member only in a pair.
-}
data MemberGate
    = OnLeader
    | ReplicaTagged [(Text, Text)]
    deriving (Eq, Show)

-- | The gate that opens on the member declared with @'dedicatedMember' job@.
dedicatedGate :: Text -> MemberGate
dedicatedGate job = ReplicaTagged [(job, "true")]

-- | The URL a scheduled command asks; 2xx means "run here". The member's own 'pat_rest_connect_address', plain HTTP.
memberGateUrl :: PatroniConfig -> MemberGate -> Text
memberGateUrl c g = "http://" <> c.pat_rest_connect_address <> path
  where
    path = case g of
        OnLeader -> "/primary"
        ReplicaTagged ts ->
            "/replica"
                <> Text.decodeUtf8
                    (renderSimpleQuery True [(Text.encodeUtf8 ("tag_" <> k), Text.encodeUtf8 v) | (k, v) <- ts])

-- | @wal_log_hints@ is restart-only and what @pg_rewind@ needs, so it has to be set before there is data to lose.
defaultBootstrapParameters :: [(Text, Text)]
defaultBootstrapParameters = [("wal_log_hints", "on")]

pgDataDir, pgConfigDir, pgBinDir :: PatroniConfig -> FilePath
pgDataDir c = "/var/lib/postgresql" </> Text.unpack c.pat_pg_version </> Text.unpack c.pat_pg_cluster
pgConfigDir c = "/etc/postgresql" </> Text.unpack c.pat_pg_version </> Text.unpack c.pat_pg_cluster
pgBinDir c = "/usr/lib/postgresql" </> Text.unpack c.pat_pg_version </> "bin"

patroniFile :: PatroniConfig -> FilePath
patroniFile c = c.pat_config_dir </> "patroni.yml"

-- | Debian's per-cluster unit for the cluster Patroni manages; the one to keep out of the way.
debianClusterUnit :: PatroniConfig -> Text
debianClusterUnit c = "postgresql@" <> c.pat_pg_version <> "-" <> c.pat_pg_cluster <> ".service"

-------------------------------------------------------------------------------

-- | A tiny YAML tree: ordered maps, so a render is stable and readable (JSON-quoted scalars are valid YAML).
data Y = YS Text | YI Int | YB Bool | YM [(Text, Y)] | YL [Y]

renderYaml :: Y -> Text
renderYaml y = Text.unlines (case y of YM kvs -> block 0 kvs; _ -> [scalar y])

block :: Int -> [(Text, Y)] -> [Text]
block n = concatMap entry
  where
    pad = Text.replicate n " "
    entry (k, v) = case v of
        YM [] -> [pad <> key k <> ": {}"]
        YL [] -> [pad <> key k <> ": []"]
        YM kvs -> (pad <> key k <> ":") : block (n + 2) kvs
        YL xs -> (pad <> key k <> ":") : [pad <> "  - " <> scalar x | x <- xs]
        _ -> [pad <> key k <> ": " <> scalar v]
    key k
        | Text.all (\ch -> ch `elem` ("_-" :: String) || isAlphaNum ch) k = k
        | otherwise = scalar (YS k)

scalar :: Y -> Text
scalar (YS t) = Text.decodeUtf8 (LByteString.toStrict (encode t))
scalar (YI i) = Text.pack (show i)
scalar (YB b) = if b then "true" else "false"
scalar (YM _) = "{}"
scalar (YL _) = "[]"

-- | @patroni.yml@, without any credential. Nothing in it names a primary.
renderPatroni :: PatroniConfig -> Text
renderPatroni c =
    renderYaml . YM $
        [ ("scope", YS c.pat_scope)
        , ("namespace", YS c.pat_namespace)
        , ("name", YS c.pat_name)
        ,
            ( "restapi"
            , YM [("listen", YS c.pat_rest_listen), ("connect_address", YS c.pat_rest_connect_address)]
            )
        , ("etcd3", YM etcd)
        ,
            ( "bootstrap"
            , YM $
                [
                    ( "dcs"
                    , YM
                        [ ("ttl", YI 30)
                        , ("loop_wait", YI 10)
                        , ("retry_timeout", YI 10)
                        , ("maximum_lag_on_failover", YI 1048576)
                        ,
                            ( "postgresql"
                            , YM
                                [ ("use_pg_rewind", YB True)
                                , ("use_slots", YB True)
                                , ("parameters", YM [(k, YS v) | (k, v) <- c.pat_bootstrap_parameters])
                                ]
                            )
                        ]
                    )
                , ("initdb", YL [YS "data-checksums"])
                ]
                    <> bootstrapMethod
            )
        ,
            ( "postgresql"
            , YM $
                [ ("listen", YS c.pat_pg_listen)
                , ("connect_address", YS c.pat_pg_connect_address)
                , ("data_dir", YS (Text.pack (pgDataDir c)))
                , ("config_dir", YS (Text.pack (pgConfigDir c)))
                , ("bin_dir", YS (Text.pack (pgBinDir c)))
                , ("use_unix_socket", YB True)
                , -- local, not bootstrap: a replica never runs the bootstrap section, and with the
                  -- configuration outside the data directory nothing else would give it a pg_hba.conf
                  ("pg_hba", YL (fmap YS c.pat_pg_hba))
                ]
                    <> maybe [] archive c.pat_archive
            )
        ]
            <> [("tags", YM tags) | let tags = renderedTags c.pat_tags, not (null tags)]
  where
    -- local parameters, not the DCS's: they hold on a cluster bootstrapped
    -- before the archive was declared, and archive_mode (restart-only) then
    -- shows as pending_restart, which is the cluster config node's to act on
    archive :: Archive -> [(Text, Y)]
    archive a =
        [ ("create_replica_methods", YL (fmap (YS . rm_name) a.arc_methods <> [YS "basebackup" | a.arc_basebackup_fallback]))
        ]
            <> [ (m.rm_name, YM [("command", YS m.rm_command), ("keep_data", YB m.rm_keep_data), ("no_params", YB m.rm_no_params)])
               | m <- a.arc_methods
               ]
            <> [ ("recovery_conf", YM [("restore_command", YS a.arc_restore_command)])
               , ("parameters", YM [("archive_mode", YS "on"), ("archive_command", YS a.arc_archive_command)])
               ]
    bootstrapMethod = case c.pat_archive >>= arc_bootstrap of
        Nothing -> []
        Just b ->
            [ ("method", YS b.bm_name)
            ,
                ( b.bm_name
                , YM
                    [ ("command", YS b.bm_command)
                    , ("keep_existing_recovery_conf", YB True)
                    , ("no_params", YB True)
                    ]
                )
            ]
    etcd =
        [("hosts", YS (Text.intercalate "," c.pat_etcd_hosts))]
            <> maybe
                []
                ( \t ->
                    [ ("protocol", YS "https")
                    , ("cacert", YS (Text.pack t.tls_ca))
                    , ("cert", YS (Text.pack t.tls_cert))
                    , ("key", YS (Text.pack t.tls_key))
                    ]
                )
                c.pat_etcd_tls

unitConfig :: PatroniConfig -> Systemd.Config
unitConfig c =
    Systemd.Config Systemd.System "/etc/systemd/system" "patroni.service" unit svc install
  where
    unit = Systemd.Unit "Patroni (from Salmon)" "network-online.target"
    svc =
        Systemd.Service
            Systemd.Simple
            c.pat_user
            c.pat_user
            "0022"
            (Systemd.Start c.pat_binary [Text.pack c.pat_config_dir])
            Systemd.OnFailure
            -- Process: restarting Patroni must not take Postgres down with it
            Systemd.Process
            "/var/lib/postgresql"
            Systemd.noHardening
    install = Systemd.Install "multi-user.target"

-------------------------------------------------------------------------------

-- | What @GET \/patroni@ says, as far as this module reads it.
data PatroniStatus
    = PatroniStatus
    { ps_state :: Maybe Text
    , ps_role :: Maybe Text
    , ps_scope :: Maybe Text
    , ps_pending_restart :: Bool
    }
    deriving (Eq, Show)

instance FromJSON PatroniStatus where
    parseJSON = withObject "patroni status" $ \o -> do
        pat <- o .:? "patroni"
        scope <- maybe (pure Nothing) (withObject "patroni" (.:? "scope")) pat
        PatroniStatus <$> o .:? "state" <*> o .:? "role" <*> pure scope <*> o .:? "pending_restart" .!= False

parseStatus :: ByteString.ByteString -> Either Text PatroniStatus
parseStatus = either (Left . Text.pack) Right . eitherDecodeStrict

transitional :: [Text]
transitional =
    [ "starting"
    , "restarting"
    , "stopping"
    , "creating replica"
    , "initializing new cluster"
    , "running custom bootstrap script"
    , "starting after custom bootstrap"
    ]

{- | The verdict, pure: the scope this member is declared in, the HTTP status
of @GET \/health@ and the @GET \/patroni@ body.

Role is never an input to the verdict (@uninitialised@ aside, which says
Patroni has not made this member part of a cluster yet).
-}
interpretMember :: Text -> Int -> ByteString.ByteString -> CheckResult
interpretMember scope health body = case parseStatus body of
    Left e -> Failure ("GET /patroni not understood: " <> Text.take 120 e)
    Right st
        | Just s <- st.ps_scope, s /= scope -> Failure ("member reports scope " <> s <> ", declared " <> scope)
        | st.ps_role == Just "uninitialized" -> Unknown
        | otherwise -> case st.ps_state of
            Nothing -> Failure "GET /patroni carries no state"
            Just "running"
                | health == 200 -> Success
                | otherwise -> Failure ("state is running but GET /health answers " <> Text.pack (show health))
            Just s
                | s `elem` transitional -> Unknown
                | otherwise -> Failure ("state is " <> s)

-- | Asks the member's own REST API; an API that does not answer is a failure, and says so.
checkMember :: PatroniConfig -> IO CheckResult
checkMember c = fst <$> observeMember c

{- | 'checkMember''s verdict, with the member's phase ('memberPhase'):
'Nothing' when the API does not answer or says nothing readable.
-}
observeMember :: PatroniConfig -> IO (CheckResult, Maybe Text)
observeMember c = do
    r <- try $ do
        mgr <- newManager defaultManagerSettings{managerResponseTimeout = responseTimeoutMicro 5000000}
        let get path = parseRequest (Text.unpack ("http://" <> c.pat_rest_connect_address <> path))
        -- /health is 503 when Postgres is down, which httpLbs reports as a status, not an exception
        hReq <- get "/health"
        h <- httpLbs hReq mgr
        pReq <- get "/patroni"
        p <- httpLbs pReq mgr
        pure (statusCode (responseStatus h), LByteString.toStrict (responseBody p))
    pure $ case r of
        Left (e :: HttpException) -> (Failure ("REST API not answering: " <> Text.take 150 (Text.pack (show e))), Nothing)
        Right (health, body) -> (interpretMember c.pat_scope health body, memberPhase body)

{- | The phase a member is in, as 'waitReady' tells phases apart: the @state@
of @GET \/patroni@, with @(uninitialized)@ after it while Patroni has not
made the member part of a cluster yet. 'Nothing' for a body without a state.
-}
memberPhase :: ByteString.ByteString -> Maybe Text
memberPhase body = case parseStatus body of
    Left _ -> Nothing
    Right st -> case st.ps_state of
        Nothing -> Nothing
        Just s
            | st.ps_role == Just "uninitialized" -> Just (s <> " (uninitialized)")
            | otherwise -> Just s

{- | The states in which Patroni is building this member's data: a replica's
base backup or restore, a new cluster's @initdb@, a custom bootstrap. They
last as long as the data takes to copy, which no fixed readiness wait can
know, so 'readyStep' counts them as progress.
-}
bootstrapping :: [Text]
bootstrapping =
    [ "creating replica"
    , "initializing new cluster"
    , "running custom bootstrap script"
    , "starting after custom bootstrap"
    ]

-- | Whether a phase is one of the 'bootstrapping' states, whatever the role.
isBootstrapping :: Maybe Text -> Bool
isBootstrapping = maybe False (\p -> any (\s -> p == s || p == s <> " (uninitialized)") bootstrapping)

-- | Thrown when the member does not become healthy in time.
newtype NotRunning = NotRunning Text

instance Show NotRunning where
    show (NotRunning why) = "patroni: member did not become healthy: " <> Text.unpack why

instance Exception NotRunning

-- | Where 'waitReady' is: when it started, since when it has seen no progress, and the phases seen so far.
data ReadyWait
    = ReadyWait
    { rw_started :: Double
    , rw_quiet_since :: Double
    , rw_seen :: [Maybe Text]
    }
    deriving (Eq, Show)

-- | A wait that starts at the given time.
readyWaitFrom :: Double -> ReadyWait
readyWaitFrom t = ReadyWait{rw_started = t, rw_quiet_since = t, rw_seen = []}

-- | What 'readyStep' decides.
data ReadyStep
    = Ready
    | KeepWaiting ReadyWait
    | GiveUp Text
    deriving (Eq, Show)

{- | One observation of 'waitReady', pure: the quiet limit
('pat_ready_timeout_seconds'), the overall limit ('mo_bootstrap_wait_seconds'),
the wait so far, the time (seconds, monotonic) and what the member said.

A member that passes its check is 'Ready'. Otherwise the wait gives up when it
has seen no progress for the quiet limit, or when the overall limit has passed
since it started. Progress is a phase not seen before in this wait (the API
answering at last, @creating replica@, then @starting@: each restarts the quiet
clock once, so a member that flaps between two phases does not keep the wait
alive), and every observation in a 'bootstrapping' state (a base backup lasts
as long as the data takes to copy). The reason given names the last verdict,
or the phase when the member gave no verdict.
-}
readyStep :: Int -> Int -> ReadyWait -> Double -> CheckResult -> Maybe Text -> ReadyStep
readyStep quietLimit overallLimit w now v phase = case v of
    Success -> Ready
    _
        | now - w.rw_started >= fromIntegral overall -> GiveUp (why <> " after " <> secs (now - w.rw_started) <> ", the longest a member may take (bootstrap included)")
        | isBootstrapping phase -> KeepWaiting w'{rw_quiet_since = now}
        | phase `notElem` w.rw_seen -> KeepWaiting w'{rw_quiet_since = now}
        | now - w.rw_quiet_since >= fromIntegral quiet -> GiveUp (why <> ", with no progress for " <> secs (now - w.rw_quiet_since))
        | otherwise -> KeepWaiting w'
  where
    quiet = max 1 quietLimit
    overall = max quiet overallLimit
    w' = if phase `elem` w.rw_seen then w else w{rw_seen = phase : w.rw_seen}
    why = case v of
        Failure t -> t
        _ -> "no verdict, the member is " <> maybe "in no readable state" (\p -> "still " <> p) phase
    secs :: Double -> Text
    secs d = Text.pack (show (round d :: Int)) <> " s"

{- | Polls until the check passes; throws 'NotRunning' with the last reason
when 'readyStep' gives up. 'pat_ready_timeout_seconds' bounds the time
without progress, 'mo_bootstrap_wait_seconds' the whole wait.
-}
waitReady :: MemberOptions -> PatroniConfig -> IO ()
waitReady opts c = getMonotonicTime >>= go . readyWaitFrom
  where
    go :: ReadyWait -> IO ()
    go w = do
        (v, phase) <- observeMember c
        now <- getMonotonicTime
        case readyStep c.pat_ready_timeout_seconds opts.mo_bootstrap_wait_seconds w now v phase of
            Ready -> pure ()
            GiveUp why -> throwIO (NotRunning why)
            KeepWaiting w' -> threadDelay 1000000 >> go w'

-------------------------------------------------------------------------------

{- | One Patroni member: the binary, the configuration directory, @patroni.yml@,
the credentials file's ownership, Debian's cluster unit masked, the unit, a
reload of the running Patroni when @patroni.yml@ changed under it
('configReload'), a rolling restart of Patroni when the settings a reload
does not apply changed under it ('startSettingsRestart'), and on top a node
whose @check@ is 'checkMember'.

@down@ stops the service (through the unit node) and leaves Postgres' data
directory alone: it is the member's memory, and whether to destroy it is not a
teardown's decision.
-}
patroniMember ::
    Reporter Systemd.Report ->
    Track' (Binary "systemctl") ->
    Track' (Binary "patroni") ->
    PatroniConfig ->
    Op
patroniMember = patroniMemberWith defaultMemberOptions

-- | What 'patroniMemberWith' takes beside the member's configuration; none of it is rendered anywhere.
data MemberOptions
    = MemberOptions
    { mo_rest_credentials_file :: Maybe FilePath
    -- ^ a pre-provisioned @user:password@ file on the member for @restapi.authentication@, read at @up@ time
    -- by 'startSettingsRestart''s switchover only; 'Nothing' sends no credential
    , mo_restart_hold_seconds :: Int
    -- ^ how long 'startSettingsRestart' waits for its turn before it gives up with nothing restarted
    , mo_bootstrap_wait_seconds :: Int
    -- ^ the longest 'waitReady' waits in all, a replica's base backup included
    -- ('readyStep'); 'pat_ready_timeout_seconds' bounds only the time without progress
    }
    deriving (Eq, Show)

-- | No credential (a REST API without @restapi.authentication@), five minutes for a restart's turn, an hour for a member to come up.
defaultMemberOptions :: MemberOptions
defaultMemberOptions = MemberOptions{mo_rest_credentials_file = Nothing, mo_restart_hold_seconds = 300, mo_bootstrap_wait_seconds = 3600}

-- | 'patroniMember' with its options.
patroniMemberWith ::
    MemberOptions ->
    Reporter Systemd.Report ->
    Track' (Binary "systemctl") ->
    Track' (Binary "patroni") ->
    PatroniConfig ->
    Op
patroniMemberWith opts r systemctl patroniBin c =
    op "patroni-member" (deps [startSettingsRestart opts r systemctl c (configReload r systemctl c service)]) $ \actions ->
        actions
            { help = "a Patroni cluster member, answering on its REST API"
            , notes = ["role is reported, never judged", "etcd v3 only", "Postgres layout: postgresql-common"]
            , ref = memberRef
            , check = checkMember c
            , up = sayLocalReplication memberRef c >> waitReady opts c
            , down = pure ()
            }
  where
    memberRef = mkRef "patroni-member" (c.pat_scope, c.pat_name)

    service :: Op
    service = Systemd.systemdServiceWatching [c.pat_secrets_file] r systemctl (Track $ \_ -> prereqs) (unitConfig c)

    prereqs :: Op
    prereqs =
        op
            "patroni-setup"
            (deps ([justInstall patroniBin, configFile, secrets, mask, pgConfSeedAfter [justInstall patroniBin] c] <> [newClusterDefaults c | c.pat_failsafe_at_bootstrap]))
            id

    -- before patroni.yml is rewritten, what the running Patroni started with is
    -- written down ('recordStartSettings'); only up is amended, the file node's
    -- ref, help and notes are the file's own
    configFile =
        amendNode
            (\e -> e{up = recordStartSettings c >> e.up})
            (FS.filecontentsInSharedDir (FS.FileContents (patroniFile c) (renderPatroni c)))

    -- the credentials file is somebody else's to write; failing when it is missing is this node's job.
    -- After the packages, which create 'pat_user' (as for the seed's directory).
    secrets = FS.ownedFile (FS.FileOwnership c.pat_secrets_file (Just c.pat_user) Nothing (0o600 :: Posix.FileMode)) `inject` justInstall patroniBin

    mask = Systemd.maskedUnit r systemctl Systemd.System (debianClusterUnit c)

-- | Says 'localReplicationWarning' as a line of the given node; nothing when there is none.
sayLocalReplication :: Ref -> PatroniConfig -> IO ()
sayLocalReplication r c = forM_ (localReplicationWarning c) (NodeLog.say r)

{- | Has the running Patroni read the @patroni.yml@ on disk? If not, a reload:
@SIGHUP@ to Patroni's main process (@systemctl kill --kill-whom=main@), what
@patronictl reload@ and @POST \/reload@ ask for too, without needing the
REST API's credentials. Never a restart, of Patroni or of Postgres, and
never a switchover (projectz feature @bb2a56c9@, the owner's decision on the
merge of PR 449).

Patroni does not re-read its configuration by itself. On a reload it
rewrites @pg_hba.conf@ from @postgresql.pg_hba@ and @postgresql.conf@ from
the local @postgresql.parameters@ and reloads Postgres (a @SIGHUP@ to the
postmaster, which keeps running). A changed parameter that Postgres takes
only at start is left __pending__: Patroni reports @pending_restart@ in
@GET \/patroni@, 'checkMember' does not judge it, and nothing here restarts
anything; restarting a pending member is the cluster config node's
("Salmon.Builtin.Nodes.Patroni.ClusterConfig"), or the operator's.

__The check__ ('reloadVerdict') reads, without touching anything: the
unit's @ActiveState@ and @ExecMainStartTimestamp@ (microseconds, under
@TZ=UTC@: when Patroni's current process started, which is when it read
its configuration; an automatic restart by systemd moves it too),
@patroni.yml@'s ctime and
content fingerprint, and the fingerprint the last reload recorded
('reloadMarkerFile'). The file is current for Patroni when it did not change
after Patroni started (a start reads it), or when its fingerprint is the one
recorded at the last reload. A unit that is not running is satisfied too:
there is nothing to reload, and its next start reads the file.
'Salmon.Builtin.Nodes.Filesystem.filecontents' rewrites @patroni.yml@ only
when its bytes change, so an unchanged declaration never reloads.

__@up@__ reads the file's fingerprint, signals, __waits for Patroni to
apply the reload__, then records the fingerprint (projectz feature
@3ab5b375@, the owner's answer on PR 450). Patroni applies a reload at its
next cycle (within @loop_wait@); the wait ('confirmReloadAt', at most
'reloadConfirmSeconds') ends when Patroni has rewritten @postgresql.conf@,
which it does on every reload. The node then says, in one line of its
report ("Salmon.Builtin.NodeLog"), how long that took and whether any
parameter is @pending_restart@ (names only), and that @etcd3@ hosts and TLS
paths take effect only at Patroni's next start ('startSettingsRestart'
restarts it, rolling, when they changed). A reload not applied in
time throws 'ReloadNotConfirmed' and records nothing, so the next pass
signals again. A file rewritten between the read and the signal is reloaded
in its newer form and recorded in its older one, so the next pass reloads
once more (the safe direction).

__What a reload does not apply__ (read in Patroni 4.0.7's source, the
version in the Debian 13 guests): the DCS client is built once, at start,
from @etcd3.hosts@, @protocol@, @cacert@, @cert@ and @key@
(@dcs\/etcd.py@, @AbstractEtcdClientWithFailover.__init__@); a reload calls
@dcs.reload_config@ (@__main__.py@, @Patroni.reload_config@), which sets
@loop_wait@, @ttl@ and @retry_timeout@ (@dcs\/__init__.py@,
@AbstractDCS.reload_config@) and passes the @etcd3@ section to the client,
whose @reload_config@ takes only @username@ and @password@ (@dcs\/etcd.py@).
So a new etcd host list or new TLS paths reach a running Patroni only at
its next start. While it runs, Patroni follows etcd's own member list (it
refreshes its list of etcd members from @\/v3\/cluster\/member\/list@
every @cache_ttl@, 300 s, @dcs\/etcd.py@ @api_execute@ and
@dcs\/etcd3.py@ @_get_members@), so a member added to etcd is found
without any of this; the configured hosts matter when it starts, and when
every member it knew has failed. A change to them is 'startSettingsRestart''s:
a rolling restart of Patroni (projectz feature @3ab5b375@, the owner's
answer on PR 453).

The fingerprint is 'FS.hashBytes' of the file, the same @content-hash@
the file node shows in its @notes@: @patroni.yml@ carries no credential. It
is in this node's @notes@ as well, so a re-declaration with another
@patroni.yml@ makes the node @Stale@ under @run serve@, and its check runs.
The marker is a dot file beside @patroni.yml@, which Patroni does not load
(it loads @*.yml@ and @*.yaml@). @down@ does nothing.
-}
configReload :: Reporter Systemd.Report -> Track' (Binary "systemctl") -> PatroniConfig -> Op -> Op
configReload r systemctl c service =
    withBinary systemctl Systemd.callSystemctl hup $ \signal ->
        op "patroni-config-reload" (deps [service]) $ \actions ->
            actions
                { help = "reloads Patroni (never restarts it) when " <> Text.pack (patroniFile c) <> " changed after Patroni read it"
                , notes =
                    [ "SIGHUP to Patroni's main process; Postgres is reloaded by Patroni, not restarted"
                    , "a parameter that needs a restart is left pending (pending_restart); nothing here restarts"
                    , "patroni.yml content-hash: " <> FS.hashBytes (Text.encodeUtf8 (renderPatroni c))
                    ]
                , ref = reloadRef
                , check = checkReload c
                , up =
                    sayLocalReplication reloadRef c >> reloadAtConfirming
                        (patroniFile c)
                        (reloadMarkerFile c)
                        (confirmReloadAt reloadConfirmSeconds reloadSettleMicros (pgConfigDir c </> "postgresql.conf") (askPending c) (NodeLog.say reloadRef))
                        (signal (contramap (Systemd.CallSystemCtl hup) r))
                , down = pure ()
                }
  where
    reloadRef = mkRef "patroni-config-reload" (patroniFile c)
    hup = Systemd.SignalMain Systemd.System unitName "SIGHUP"
    unitName = (unitConfig c).config_target

-- | Where 'configReload' records the fingerprint of the @patroni.yml@ it last had Patroni reload.
reloadMarkerFile :: PatroniConfig -> FilePath
reloadMarkerFile c = c.pat_config_dir </> ".patroni.yml.reloaded"

-- | What 'configReload''s check reads, before judging it ('reloadVerdict').
data ReloadObservation
    = ReloadObservation
    { ro_active_state :: Maybe Text
    -- ^ the unit's @ActiveState@
    , ro_started :: Maybe POSIXTime
    -- ^ its @ExecMainStartTimestamp@: when Patroni's current process started
    , ro_config :: Maybe (POSIXTime, Text)
    -- ^ @patroni.yml@'s ctime and fingerprint; 'Nothing' when it is absent
    , ro_recorded :: Maybe Text
    -- ^ the fingerprint the last reload recorded
    }
    deriving (Eq, Show)

{- | The verdict, pure. A missing @patroni.yml@ is a 'Failure' (the file node
writes it first, so something is wrong); a unit that is not running is
'Success' (nothing loaded, a start reads the file); a transitional state, or
a running unit whose start cannot be read, is 'Unknown'; a running unit is
'Success' when the file did not change after its start, or carries the
fingerprint recorded at the last reload.
-}
reloadVerdict :: ReloadObservation -> CheckResult
reloadVerdict o = case o.ro_config of
    Nothing -> Failure "patroni.yml is missing"
    Just (ctime, digest) -> case o.ro_active_state of
        Just "active" -> case o.ro_started of
            Nothing -> Unknown
            Just started
                | ctime <= started -> Success
                | o.ro_recorded == Just digest -> Success
                | otherwise -> Failure ("patroni.yml (content-hash " <> digest <> ") changed after Patroni started and was not reloaded since")
        Just s | s `elem` ["activating", "deactivating", "reloading"] -> Unknown
        _ -> Success

-- | One @systemctl show@, then 'observeReloadAt'; judged by 'reloadVerdict'. A @systemctl@ that fails is 'Unknown'.
checkReload :: PatroniConfig -> IO CheckResult
checkReload c = do
    shown <- showUnit c
    case shown of
        Nothing -> pure Unknown
        Just ls -> reloadVerdict <$> observeReloadAt (patroniFile c) (reloadMarkerFile c) ls

{- | @systemctl show patroni.service@'s @ActiveState@ and
@ExecMainStartTimestamp@ (microseconds, under @TZ=UTC@), as lines; 'Nothing'
when @systemctl@ fails.
-}
showUnit :: PatroniConfig -> IO (Maybe [Text])
showUnit c = do
    environment <- getEnvironment
    let utc = ("TZ", "UTC") : ("LC_ALL", "C") : [kv | kv@(k, _) <- environment, k /= "TZ", k /= "LC_ALL"]
    (code, out, _err) <-
        readCreateProcessWithExitCode
            ( (proc "systemctl" ["show", Text.unpack (unitConfig c).config_target, "--timestamp=us+utc", "--property=ActiveState", "--property=ExecMainStartTimestamp"])
                { env = Just utc
                }
            )
            ""
    pure $ case code of
        ExitFailure _ -> Nothing
        ExitSuccess -> Just (Text.lines (Text.decodeUtf8With TextError.lenientDecode out))

-- | A property of 'showUnit''s lines; an empty value is none.
showProperty :: Text -> [Text] -> Maybe Text
showProperty name ls = case [Text.strip (Text.drop 1 v) | l <- ls, let (k, v) = Text.breakOn "=" l, k == name] of
    (x : _) | not (Text.null x) -> Just x
    _ -> Nothing

{- | What 'configReload''s check reads, given what @systemctl show@ printed
(@ActiveState@ and @ExecMainStartTimestamp@), the configuration file and the
marker. Reads only.
-}
observeReloadAt :: FilePath -> FilePath -> [Text] -> IO ReloadObservation
observeReloadAt config marker ls = do
    current <- either (\(_ :: IOException) -> Nothing) Just <$> try readConfig
    recorded <- either (\(_ :: IOException) -> Nothing) (Just . Text.strip . Text.decodeUtf8With TextError.lenientDecode) <$> try (ByteString.readFile marker)
    pure
        ReloadObservation
            { ro_active_state = showProperty "ActiveState" ls
            , ro_started = Systemd.parseShowTimestamp =<< showProperty "ExecMainStartTimestamp" ls
            , ro_config = current
            , ro_recorded = recorded
            }
  where
    readConfig = do
        st <- Posix.getFileStatus config
        bytes <- ByteString.readFile config
        pure (Posix.statusChangeTimeHiRes st, FS.hashBytes bytes)

{- | The reload without its confirmation: the configuration's fingerprint
read, the signal sent (it throws to fail, and then nothing is recorded), the
fingerprint recorded in the marker. 'reloadAtConfirming' with nothing to
wait for.
-}
reloadAt :: FilePath -> FilePath -> IO () -> IO ()
reloadAt config marker = reloadAtConfirming config marker (pure (pure ()))

{- | 'configReload''s @up@, with its paths, its confirmation and its signal
given: the configuration's fingerprint read; the confirmation prepared (it
observes what the signal must change, and returns the wait); the signal
sent; the wait (it throws when Patroni did not apply the reload in time);
and only then the fingerprint recorded in the marker. A signal or a wait
that fails records nothing, so the next pass signals again (a @SIGHUP@ more
is harmless).
-}
reloadAtConfirming :: FilePath -> FilePath -> IO (IO ()) -> IO () -> IO ()
reloadAtConfirming config marker prepare signal = do
    current <- FS.hashBytes <$> ByteString.readFile config
    confirm <- prepare
    signal
    confirm
    ByteString.writeFile marker (Text.encodeUtf8 (current <> "\n"))

{- | How long 'configReload' waits for Patroni to apply its reload: a minute.
Patroni applies a @SIGHUP@ at the top of its next cycle (its main loop
checks the flag between cycles, Patroni 4.0.7 @daemon.py@ @run@), so within
@loop_wait@ (10 s as 'renderPatroni' bootstraps it) plus one cycle, which
@retry_timeout@ (10 s) bounds when the DCS is slow. A cluster whose
@loop_wait@ was raised past ~50 s through the DCS times out here.
-}
reloadConfirmSeconds :: Int
reloadConfirmSeconds = 60

{- | How long 'configReload' waits, once Patroni has rewritten
@postgresql.conf@, before it reads @pending_restart@: Patroni reloads
Postgres, sleeps one second, then asks @pg_settings@ which parameters are
pending (Patroni 4.0.7 @postgresql\/config.py@, @reload_config@), and only
then does @GET \/patroni@ show them.
-}
reloadSettleMicros :: Int
reloadSettleMicros = 3000000

-- | Thrown when Patroni did not apply a reload in time.
data ReloadNotConfirmed = ReloadNotConfirmed FilePath Int

instance Show ReloadNotConfirmed where
    show (ReloadNotConfirmed conf secs) =
        "patroni: SIGHUP sent, but Patroni did not rewrite "
            <> conf
            <> " within "
            <> show secs
            <> " s (it applies a reload at its next cycle, within loop_wait; see its log for 'Failed to reload config_file'). Nothing recorded: the next pass signals again."

instance Exception ReloadNotConfirmed

{- | The confirmation of 'configReload', with its deadline (seconds), its
settling time (microseconds), the @postgresql.conf@ Patroni writes, how to
read @pending_restart@ and where to say what happened given.

Prepared before the signal: @postgresql.conf@'s modification time.
Afterwards, polled every second until the deadline: a modification time
that differs. On a reload Patroni __always__ rewrites @postgresql.conf@
(and @pg_hba.conf@) and reloads Postgres, changed or not (Patroni 4.0.7,
@postgresql\/config.py@ @reload_config@: @if conf_changed or sighup:
self.write_postgresql_conf()@), after it has re-read its own configuration
files; so a rewritten @postgresql.conf@ says the reload ran, and is read
without credentials (Postgres's @pg_conf_load_time()@ would need a
connection, and a declaration's @pg_hba@ need not allow one). Then, after
the settling time, @pending_restart@, said in one line with the parameter
/names/ (never their values, which may hold anything) and the time it took.
A deadline passed throws 'ReloadNotConfirmed'. An unreadable
@pending_restart@ is said, not thrown: the reload itself was confirmed.
-}
confirmReloadAt :: Int -> Int -> FilePath -> IO (Either Text [Text]) -> (Text -> IO ()) -> IO (IO ())
confirmReloadAt deadline settle conf pending say = do
    before <- mtimeOf
    pure $ do
        t0 <- getMonotonicTime
        let go :: Int -> IO Bool
            go left = do
                now <- mtimeOf
                if isJustDifferent before now
                    then pure True
                    else
                        if left <= 0
                            then pure False
                            else threadDelay 1000000 >> go (left - 1)
        applied <- go (max 1 deadline)
        unless applied $ throwIO (ReloadNotConfirmed conf deadline)
        t1 <- getMonotonicTime
        threadDelay settle
        p <- pending
        say (reloadReport (round (t1 - t0)) p)
  where
    mtimeOf :: IO (Maybe POSIXTime)
    mtimeOf = either (\(_ :: IOException) -> Nothing) (Just . Posix.modificationTimeHiRes) <$> try (Posix.getFileStatus conf)
    isJustDifferent b n = case n of
        Nothing -> False
        Just t -> Just t /= b

{- | What 'configReload' says once Patroni applied its reload (public:
parameter names, no value). @pending@ is 'Right' the parameters Postgres
takes only at a restart (empty: none), or 'Left' why it could not be read.
-}
reloadReport :: Int -> Either Text [Text] -> Text
reloadReport secs pending =
    "Patroni applied the reload after "
        <> Text.pack (show secs)
        <> " s (postgresql.conf rewritten, Postgres reloaded); "
        <> pendingText
        <> ". Nothing restarts here. etcd3 hosts and TLS paths in patroni.yml are read only at Patroni's start (Patroni 4.0.7 reloads only the etcd user name and password); a change to them is patroni-start-settings-restart's, a rolling restart."
  where
    pendingText = case pending of
        Right [] -> "pending_restart: no"
        Right ps -> "pending_restart: yes (" <> Text.intercalate ", " ps <> "), applied only when Postgres restarts: the cluster config node's rolling restart or the operator's"
        Left e -> "pending_restart: unknown (" <> e <> ")"

{- | @pending_restart@ from a @GET \/patroni@ body: 'Right' the names under
@pending_restart_reason@, sorted (a @pending_restart@ with no reason, from
an older Patroni, is @["?"]@), or no name; 'Left' when the body is not
understood.
-}
parsePending :: ByteString.ByteString -> Either Text [Text]
parsePending bs = case eitherDecodeStrict bs of
    Left e -> Left ("GET /patroni not understood: " <> Text.take 120 (Text.pack e))
    Right (Object o) -> Right $ case KeyMap.lookup "pending_restart_reason" o of
        Just (Object reasons) | not (KeyMap.null reasons) -> sort (map Key.toText (KeyMap.keys reasons))
        _ -> case KeyMap.lookup "pending_restart" o of
            Just (Bool True) -> ["?"]
            _ -> []
    Right _ -> Left "GET /patroni is not an object"

-- | @GET \/patroni@ on the member's own REST address, then 'parsePending'.
askPending :: PatroniConfig -> IO (Either Text [Text])
askPending c = do
    r <- try $ do
        mgr <- newManager defaultManagerSettings{managerResponseTimeout = responseTimeoutMicro 5000000}
        req <- parseRequest (Text.unpack ("http://" <> c.pat_rest_connect_address <> "/patroni"))
        LByteString.toStrict . responseBody <$> httpLbs req mgr
    pure $ case r of
        Left (e :: HttpException) -> Left ("REST API not answering: " <> Text.take 150 (Text.pack (show e)))
        Right body -> parsePending body

-------------------------------------------------------------------------------
-- The settings a reload does not apply: a rolling Patroni restart

{- | Has the running Patroni started with the @etcd3@ section on disk? If
not, a __rolling restart of Patroni__: replicas first, one at a time, then
the leader once Patroni has switched it over (projectz feature @3ab5b375@,
the owner's answer on PR 453).

A reload does not apply @etcd3@'s @hosts@, @protocol@, @cacert@, @cert@ or
@key@ ('configReload' says why, from Patroni 4.0.7's source): they reach a
running Patroni only at its next start. This node restarts Patroni for
those, __only those__ ('startSettingsSection'), and only when they
__actually changed__ under the running process. Everything else in
@patroni.yml@ stays the reload's.

__What the running Patroni started with__ is written down by the
@patroni.yml@ file node, just before it rewrites the file
('recordStartSettings', 'startSettingsMarkerFile'): if Patroni is running,
nothing is recorded for its current process yet, and the file on disk is
older than that process (so the process read it), the @etcd3@ section's
fingerprint is recorded with the process's start time. __The check__
('startSettingsVerdict') then compares: a file not changed since Patroni
started is satisfied (a start read it); a record for the current process
compares fingerprints, and a difference is the 'Failure' that asks for the
restart; with no record for the current process (the file changed under a
Patroni started before this node existed, or rewritten by something else),
nothing proves a change, and the node is satisfied: __no restart on a
guess__. A unit not running is satisfied (its start reads the file).

__@up@__ ('rollingPatroniRestart') asks the check again (it does nothing
unless it is a 'Failure'), then takes one step per observation of the
cluster, chosen by "Salmon.Builtin.Nodes.Patroni.RollingMaintenance"'s
'RM.stepWith', the rolling maintenance's own order and doubts, with "stale"
meaning:

* this member: stale (its check said so);
* another member, when this one is a replica: not stale (a replica restarts
  itself, and waits for nobody but the cluster's health);
* another member, when this one leads: stale while its Postgres
  (@postmaster_start_time@) started before 'replicasRestartedAfter': this
  member's @patroni.yml@ change, or, after one hold for that file, this
  member's Patroni start. This is what makes the replicas go first: their
  own nodes restart them.

So: any doubt (a member not running or streaming, unreadable, no leader, a
standby cluster) holds, which keeps restarts one at a time; this member, a
replica, is restarted (@systemctl restart patroni.service@: Patroni stops
its Postgres, starts again with the file on disk, and rejoins as a replica),
and @up@ waits for 'checkMember'; this member, the leader, waits for the
replicas, then asks Patroni for a switchover to the best up-to-date
candidate ("Salmon.Builtin.Nodes.Patroni.PreferredLeader"'s policy and its
@POST \/switchover@, 'PL.switchToPreferred'), and once Patroni has moved
the leader, restarts as a replica. With no safe candidate the leader is
left alone. __Nothing here names a primary or decides a member is dead__:
Patroni chooses, a member that does not answer holds everything. A hold
lasting 'mo_restart_hold_seconds' throws 'PatroniRestartHeld' (nothing
restarted; a switchover already done stays done), the member's dependants
are blocked, and the next pass asks again. The leader waiting for a replica
that is healthy (so its own node has not run: a sequential @run up@ calls
the leader's member first) gives up sooner, after
'replicasFirstPatienceSeconds', the same way.

__Known limits__: two replicas whose nodes run at the same instant (the
concurrent driver) may restart together, the leader serving meanwhile; a
replica whose @etcd3@ section did not change never restarts, and the
leader's node then holds every pass naming it; Patroni in pause mode keeps
its Postgres on a restart, so the leader waits the same way.

The fingerprint is 'FS.hashBytes' of the @etcd3@ section (hosts and paths,
no credential: Patroni's etcd user and password are in the secrets
fragment), shown in this node's @notes@, so a re-declaration that changes it
is @Stale@ under @run serve@. A certificate rotated in place (same path) is
not a change here. @down@ does nothing.
-}
startSettingsRestart :: MemberOptions -> Reporter Systemd.Report -> Track' (Binary "systemctl") -> PatroniConfig -> Op -> Op
startSettingsRestart opts r systemctl c reload =
    withBinary systemctl Systemd.callSystemctl restartCall $ \restart ->
        op "patroni-start-settings-restart" (deps [reload]) $ \actions ->
            actions
                { help = "restarts Patroni, rolling (replicas first, the leader after a switchover by Patroni), when the etcd3 section of " <> Text.pack (patroniFile c) <> " changed after Patroni started"
                , notes =
                    [ "only etcd3 hosts, protocol and TLS paths, which a reload does not apply; everything else is reloaded"
                    , "one member at a time; never names a leader, never decides a member is dead"
                    , "etcd3 content-hash: " <> startSettingsFingerprint (renderPatroni c)
                    ]
                , ref = restartRef
                , check = checkStartSettings c
                , up = rollingPatroniRestart (NodeLog.say restartRef) opts c (restart (contramap (Systemd.CallSystemCtl restartCall) r))
                , down = pure ()
                }
  where
    restartRef = mkRef "patroni-start-settings-restart" (patroniFile c)
    restartCall = Systemd.Up Systemd.System (unitConfig c).config_target

-- | Where the file node records what the running Patroni started with: a dot file, which Patroni does not load.
startSettingsMarkerFile :: PatroniConfig -> FilePath
startSettingsMarkerFile c = c.pat_config_dir </> ".patroni.yml.started"

{- | Where the leader's node notes that it gave up waiting for its replicas
for the current @patroni.yml@ (its ctime, as text): on a later call,
'replicasRestartedAfter' then counts a replica whose Postgres started after
this member's Patroni as restarted (see 'startSettingsStep').
-}
startSettingsHeldFile :: PatroniConfig -> FilePath
startSettingsHeldFile c = c.pat_config_dir </> ".patroni.yml.restart-held"

{- | The time a replica's Postgres must have started after to count as
restarted on the new settings, for the leader: the change of this member's
@patroni.yml@ (strict), or, once this member held for that same file
('startSettingsHeldFile'), this member's Patroni start (relaxed).

Why two: a replica's @postmaster_start_time@ is all the leader can see of
it, and it moves on any restart. Strict, a replica whose Postgres restarted
for another reason before this change (a switchover, a rejoin) is not
counted, which keeps the replicas first when the leader's call comes first;
but a replica whose own call came first, and restarted it, before this
member's file changed, is not counted either. That one's own node will not
restart it again, so after one hold the relaxed time counts it: by then the
replicas' calls have run (a sequential @run up@ runs every member's call in a
pass, the leader's failure blocks none of them).
-}
replicasRestartedAfter :: Maybe (POSIXTime, Text) -> Maybe Text -> Maybe POSIXTime -> Maybe POSIXTime
replicasRestartedAfter config held selfStarted = case config of
    Just (ctime, _)
        | held == Just (ctimeKey ctime) -> selfStarted
        | otherwise -> Just ctime
    Nothing -> Nothing

-- | A @patroni.yml@ ctime as 'startSettingsHeldFile' holds it.
ctimeKey :: POSIXTime -> Text
ctimeKey t = Text.pack (show t)

{- | The part of a rendered @patroni.yml@ that a reload does not apply: the
@etcd3@ block, its header and its indented lines ('renderPatroni' writes it
at the top level). Empty when there is none.
-}
startSettingsSection :: Text -> Text
startSettingsSection yml = case break (== "etcd3:") (Text.lines yml) of
    (_, h : rest) -> Text.unlines (h : takeWhile (Text.isPrefixOf " ") rest)
    _ -> ""

-- | The fingerprint of 'startSettingsSection'.
startSettingsFingerprint :: Text -> Text
startSettingsFingerprint = FS.hashBytes . Text.encodeUtf8 . startSettingsSection

-- | What 'startSettingsRestart''s check reads, before judging it ('startSettingsVerdict').
data StartSettingsObservation
    = StartSettingsObservation
    { sso_active_state :: Maybe Text
    , sso_started_raw :: Maybe Text
    -- ^ @ExecMainStartTimestamp@ as @systemctl show@ printed it: the process's identity in the record
    , sso_started :: Maybe POSIXTime
    , sso_config :: Maybe (POSIXTime, Text)
    -- ^ @patroni.yml@'s ctime and 'startSettingsFingerprint'; 'Nothing' when it is absent
    , sso_recorded :: Maybe (Text, Text)
    -- ^ the record: the start it was made for, and the fingerprint that process started with
    }
    deriving (Eq, Show)

{- | The verdict, pure ('startSettingsRestart' says why): a missing file is a
'Failure'; a unit not running is 'Success'; a transitional state, or a
start that cannot be read, is 'Unknown' (@up@ asks again and does nothing);
a file not changed since the start is 'Success'; a record for this start is
'Success' when its fingerprint is the file's and a 'Failure' otherwise; no
record for this start is 'Success' (no change proven).
-}
startSettingsVerdict :: StartSettingsObservation -> CheckResult
startSettingsVerdict o = case o.sso_config of
    Nothing -> Failure "patroni.yml is missing"
    Just (ctime, digest) -> case o.sso_active_state of
        Just "active" -> case (o.sso_started, o.sso_started_raw) of
            (Just started, Just raw)
                | ctime <= started -> Success
                | Just (recordedStart, recorded) <- o.sso_recorded
                , recordedStart == raw
                , recorded /= digest ->
                    Failure ("the etcd3 section of patroni.yml (content-hash " <> digest <> ") changed after Patroni started with " <> recorded <> "; a reload does not apply it, a rolling restart does")
                | otherwise -> Success
            _ -> Unknown
        Just s | s `elem` ["activating", "deactivating", "reloading"] -> Unknown
        _ -> Success

-- | 'showUnit', then 'observeStartSettingsAt'; judged by 'startSettingsVerdict'. A @systemctl@ that fails is 'Unknown'.
checkStartSettings :: PatroniConfig -> IO CheckResult
checkStartSettings c = do
    shown <- showUnit c
    case shown of
        Nothing -> pure Unknown
        Just ls -> startSettingsVerdict <$> observeStartSettingsAt (patroniFile c) (startSettingsMarkerFile c) ls

-- | What the check reads, given 'showUnit''s lines, the configuration file and the marker. Reads only.
observeStartSettingsAt :: FilePath -> FilePath -> [Text] -> IO StartSettingsObservation
observeStartSettingsAt config marker ls = do
    current <- either (\(_ :: IOException) -> Nothing) Just <$> try readConfig
    recorded <- either (\(_ :: IOException) -> Nothing) parseRecord <$> try (ByteString.readFile marker)
    pure
        StartSettingsObservation
            { sso_active_state = showProperty "ActiveState" ls
            , sso_started_raw = raw
            , sso_started = Systemd.parseShowTimestamp =<< raw
            , sso_config = current
            , sso_recorded = recorded
            }
  where
    raw = showProperty "ExecMainStartTimestamp" ls
    readConfig = do
        st <- Posix.getFileStatus config
        bytes <- ByteString.readFile config
        pure (Posix.statusChangeTimeHiRes st, startSettingsFingerprint (Text.decodeUtf8With TextError.lenientDecode bytes))
    parseRecord bs = case Text.lines (Text.decodeUtf8With TextError.lenientDecode bs) of
        (start : digest : _) | not (Text.null start), not (Text.null digest) -> Just (Text.strip start, Text.strip digest)
        _ -> Nothing

{- | Before @patroni.yml@ is rewritten: 'recordStartSettingsAt' with
'showUnit''s lines. Never fails the write: what cannot be read is not
recorded, and then the check proves no change.
-}
recordStartSettings :: PatroniConfig -> IO ()
recordStartSettings c = do
    r <- try $ do
        shown <- showUnit c
        mapM_ (recordStartSettingsAt (patroniFile c) (startSettingsMarkerFile c)) shown
    either (\(_ :: SomeException) -> pure ()) pure r

{- | The record, given 'showUnit''s lines: written only when Patroni is
running, nothing is recorded for its current process yet, and the file on
disk is older than that process (so that process read it). A record for an
earlier process is replaced; one for the current process is kept, whatever
the file has become since.
-}
recordStartSettingsAt :: FilePath -> FilePath -> [Text] -> IO ()
recordStartSettingsAt config marker ls = do
    o <- observeStartSettingsAt config marker ls
    case (o.sso_active_state, o.sso_started_raw, o.sso_started, o.sso_config) of
        (Just "active", Just raw, Just started, Just (ctime, digest))
            | maybe True ((/= raw) . fst) o.sso_recorded
            , ctime <= started ->
                ByteString.writeFile marker (Text.encodeUtf8 (raw <> "\n" <> digest <> "\n"))
        _ -> pure ()

-- | Thrown by 'startSettingsRestart''s @up@ when its turn did not come in time.
newtype PatroniRestartHeld = PatroniRestartHeld Text

instance Show PatroniRestartHeld where
    show (PatroniRestartHeld why) = "patroni: restart for the etcd3 settings held, this member not restarted: " <> Text.unpack why

instance Exception PatroniRestartHeld

{- | How long the leader waits for a replica that has not restarted while
every member is healthy (so its own node is not running yet: under a
sequential @run up@, its call comes later): a minute, then
'PatroniRestartHeld', and the next pass, after the replicas' calls, finds
them restarted. A replica restarting (not healthy) is waited for up to
'mo_restart_hold_seconds'.
-}
replicasFirstPatienceSeconds :: Int
replicasFirstPatienceSeconds = 60

-- | One turn's view of the cluster: what 'RM.stepWith' takes, and each member's @postmaster_start_time@.
data StartSettingsView
    = StartSettingsView
    { ssv_observation :: RM.Observation
    , ssv_postmaster_started :: [(Text, Maybe POSIXTime)]
    , ssv_addresses :: [(Text, Text)]
    -- ^ each member's REST @host:port@, from its @api_url@
    }
    deriving (Eq, Show)

{- | The step, pure: 'RM.stepWith' over the view, with "stale" as
'startSettingsRestart' says, given the declared scope, this member's name
and the time another member's Postgres must have started after to count as
restarted ('replicasRestartedAfter').
-}
startSettingsStep :: Text -> Text -> Maybe POSIXTime -> StartSettingsView -> RM.Step
startSettingsStep scope self restartedAfter v = RM.stepWith RM.AllMembers scope staleOf v.ssv_observation
  where
    selfLeads = maybe False ((== self) . PL.m_name) (PL.leaderOf v.ssv_observation.ob_cluster)
    staleOf :: Text -> RM.MemberStatus -> Either Text Bool
    staleOf n _
        | n == self = Right True
        | not selfLeads = Right False
        | otherwise = case (lookup n v.ssv_postmaster_started, restartedAfter) of
            (Just (Just pm), Just s) -> Right (pm < s)
            (_, Nothing) -> Left "this member's patroni.yml change or Patroni start is not readable"
            _ -> Left "postmaster_start_time not reported"

{- | @api_url@ of each @GET \/cluster@ member as @host:port@ (Patroni gives
@http:\/\/host:port\/patroni@); a member without one, or over @https@, is
left out (then it has no address, which holds).
-}
parseApiAddresses :: ByteString.ByteString -> [(Text, Text)]
parseApiAddresses bs = case eitherDecodeStrict bs >>= Aeson.parseEither p of
    Left _ -> []
    Right xs -> [(n, a) | (n, Just u) <- xs, Just a <- [address u]]
  where
    p = withObject "cluster" $ \o -> do
        ms <- o .:? "members" .!= []
        traverse (withObject "member" (\m -> (,) <$> m Aeson..: "name" <*> m .:? "api_url")) ms
    address :: Text -> Maybe Text
    address u = do
        rest <- Text.stripPrefix "http://" u
        let a = Text.takeWhile (/= '/') rest
        if Text.null a then Nothing else Just a

-- | Patroni's @postmaster_start_time@ (@2026-12-21 06:41:56.123456+00:00@) from a member's @GET \/patroni@.
parsePostmasterStart :: ByteString.ByteString -> Maybe POSIXTime
parsePostmasterStart bs = do
    v <- either (const Nothing) Just (eitherDecodeStrict bs)
    t <- Aeson.parseMaybe (withObject "patroni" (\o -> o Aeson..: "postmaster_start_time")) v
    utcTimeToPOSIXSeconds <$> parseTimeM True defaultTimeLocale "%Y-%m-%d %H:%M:%S%Q%Ez" (Text.unpack t)

-- | @\/cluster@ and @\/config@ on this member's REST API, then each member's @\/patroni@ at its @api_url@.
observeStartSettings :: PatroniConfig -> IO (Either Text StartSettingsView)
observeStartSettings c = do
    mgr <- newManager defaultManagerSettings{managerResponseTimeout = responseTimeoutMicro 10000000}
    let get addr path = do
            req <- parseRequest (Text.unpack ("http://" <> addr <> path))
            rsp <- httpLbs req mgr
            pure (statusCode (responseStatus rsp), LByteString.toStrict (responseBody rsp))
        httpErr (e :: HttpException) = "REST API not answering: " <> Text.take 150 (Text.pack (show e))
    r <- try ((,) <$> get c.pat_rest_connect_address "/cluster" <*> get c.pat_rest_connect_address "/config")
    case r of
        Left e -> pure (Left (httpErr e))
        Right ((cs, cb), (fs, fb))
            | cs /= 200 -> pure (Left ("GET /cluster answers " <> Text.pack (show cs)))
            | fs /= 200 -> pure (Left ("GET /config answers " <> Text.pack (show fs)))
            | otherwise -> case (PL.parseCluster cb, PL.parseSynchronousMode fb) of
                (Left e, _) -> pure (Left ("GET /cluster not understood: " <> Text.take 120 e))
                (_, Left e) -> pure (Left ("GET /config not understood: " <> Text.take 120 e))
                (Right cv0, Right sync) -> do
                    let cv = cv0{PL.cv_synchronous = sync}
                        addrs = parseApiAddresses cb
                    statuses <- traverse (memberAt get httpErr addrs) [m.m_name | m <- cv.cv_members]
                    pure . Right $
                        StartSettingsView
                            { ssv_observation = RM.Observation cv [(n, fst <$> st) | (n, st) <- statuses]
                            , ssv_postmaster_started = [(n, either (const Nothing) snd st) | (n, st) <- statuses]
                            , ssv_addresses = addrs
                            }
  where
    memberAt get httpErr addrs n = case lookup n addrs of
        Nothing -> pure (n, Left "no http api_url in GET /cluster")
        Just a -> do
            r <- try (get a "/patroni")
            pure . (,) n $ case r of
                Left e -> Left (httpErr e)
                Right (s, b)
                    | s /= 200 -> Left ("GET /patroni answers " <> Text.pack (show s))
                    | otherwise -> case RM.parseMemberStatus b of
                        Left e -> Left ("GET /patroni not understood: " <> Text.take 120 e)
                        Right st -> Right (st, parsePostmasterStart b)

{- | 'startSettingsRestart''s @up@, with where to say what happens and the
restart (@systemctl restart@) given. Asks the check first; then one
'startSettingsStep' per observation until this member is restarted.
-}
rollingPatroniRestart :: (Text -> IO ()) -> MemberOptions -> PatroniConfig -> IO () -> IO ()
rollingPatroniRestart say opts c restart = do
    v <- checkStartSettings c
    case v of
        Failure why -> do
            say why
            now <- getMonotonicTime
            loop (now + holdFor) Nothing Nothing
        _ -> pure ()
  where
    holdFor = fromIntegral (max 1 opts.mo_restart_hold_seconds)

    -- @waitingSince@: when this member, leading, started waiting for a replica that every
    -- member's health says is not restarting; such a wait ends after 'replicasFirstPatienceSeconds'
    loop :: Double -> Maybe Text -> Maybe Double -> IO ()
    loop deadline saidHold waitingSince = do
        shown <- showUnit c
        own <- observeStartSettingsAt (patroniFile c) (startSettingsMarkerFile c) (fromMaybe [] shown)
        held <- either (\(_ :: IOException) -> Nothing) (Just . Text.strip . Text.decodeUtf8With TextError.lenientDecode) <$> try (ByteString.readFile (startSettingsHeldFile c))
        let after = replicasRestartedAfter own.sso_config held own.sso_started
        view <- observeStartSettings c
        case either RM.Hold (startSettingsStep c.pat_scope c.pat_name after) view of
            RM.Restart n
                | n == c.pat_name -> do
                    say "restarting Patroni on this member (a replica): it stops its Postgres and starts again with patroni.yml's etcd3 section"
                    restart
                    waitReady opts c
                    say "Patroni restarted and the member is running again"
            RM.SwitchOverTo from to
                | from == c.pat_name
                , Right vw <- view
                , Just addr <- lookup to vw.ssv_addresses -> do
                    say ("this member leads and every other member has restarted since this change: asking Patroni to switch over to " <> to <> " first")
                    PL.switchToPreferred
                        PL.PreferredLeader
                            { PL.pl_scope = c.pat_scope
                            , PL.pl_member = to
                            , PL.pl_rest_address = addr
                            , PL.pl_credentials_file = opts.mo_rest_credentials_file
                            , PL.pl_settle_seconds = PL.defaultSettleSeconds
                            }
                    say (to <> " leads; restarting this member as a replica next")
                    now <- getMonotonicTime
                    loop (now + holdFor) Nothing Nothing
            RM.Finished -> pure ()
            s -> do
                let why = holdReason s
                now <- getMonotonicTime
                let since = case s of
                        RM.Restart _ -> Just (maybe now id waitingSince)
                        _ -> Nothing
                    patienceOver = maybe False (\t -> now - t >= fromIntegral replicasFirstPatienceSeconds) since
                when (patienceOver && now + 2 < deadline) $ do
                    -- the next call counts a replica restarted since this member's Patroni started
                    _ <- try (mapM_ (\(ctime, _) -> writeFile (startSettingsHeldFile c) (Text.unpack (ctimeKey ctime))) own.sso_config) :: IO (Either IOException ())
                    pure ()
                when (now + 2 >= deadline || patienceOver) $ throwIO (PatroniRestartHeld why)
                when (saidHold /= Just why) $ say ("waiting: " <> why)
                threadDelay 2000000
                loop deadline (Just why) since

    holdReason :: RM.Step -> Text
    holdReason s = case s of
        RM.Hold why -> why
        RM.Restart n -> "replicas first: " <> n <> "'s Postgres has not started since this change; its own node restarts it"
        RM.SwitchOverTo from to -> "a switchover from " <> from <> " to " <> to <> " is due, which is not this member's (or " <> to <> " has no REST address)"
        RM.Finished -> "finished"

{- | @failsafe_mode: true@ in @bootstrap.dcs@, for a cluster that does not
exist yet (the module's header says why). A YAML fragment beside
@patroni.yml@ ('newClusterDefaultsFile'), which Patroni merges into it when it
loads the directory; 'renderPatroni' is untouched.

The check is satisfied when the fragment is there, or when the member's data
directory already holds a cluster: then bootstrap is behind it and the
fragment is not written, which is what keeps an existing member's
configuration directory as it was. Otherwise @up@ writes it (and still writes
nothing if a cluster appeared in between). Written once: afterwards it is
never rewritten, and @down@ leaves it, like @patroni.yml@'s directory.
-}
newClusterDefaults :: PatroniConfig -> Op
newClusterDefaults c = newClusterDefaultsAt (newClusterDefaultsFile c) (pgDataDir c)

-- | Where 'newClusterDefaults' writes the fragment.
newClusterDefaultsFile :: PatroniConfig -> FilePath
newClusterDefaultsFile c = c.pat_config_dir </> "bootstrap-failsafe.yml"

-- | The fragment, the same for every member and every cluster.
renderNewClusterDefaults :: Text
renderNewClusterDefaults = renderYaml (YM [("bootstrap", YM [("dcs", YM [("failsafe_mode", YB True)])])])

-- | Whether 'newClusterDefaults' has anything to write: the fragment present, then the data directory in use ('dataDirInUse').
newClusterDefaultsVerdict :: Bool -> Bool -> CheckResult
newClusterDefaultsVerdict fragmentPresent clusterPresent
    | fragmentPresent = Success
    | clusterPresent = Success
    | otherwise = Failure "no cluster here yet, and no failsafe_mode for its bootstrap"

-- | 'newClusterDefaults' with its two paths given: the fragment, and the data directory it is guarded by.
newClusterDefaultsAt :: FilePath -> FilePath -> Op
newClusterDefaultsAt fragment dataDir =
    op "patroni-new-cluster-defaults" (deps [FS.sharedDir (FS.Directory (takeDirectory fragment))]) $ \actions ->
        actions
            { help = "failsafe_mode on at bootstrap, for a cluster that does not exist yet: " <> Text.pack fragment
            , notes =
                [ "bootstrap.dcs only: Patroni reads it when it initialises a cluster, never afterwards"
                , "not written where the data directory already holds a cluster; never rewritten"
                ]
            , ref = mkRef "patroni-new-cluster-defaults" fragment
            , check = newClusterDefaultsVerdict <$> doesFileExist fragment <*> clusterPresent
            , up = do
                present <- clusterPresent
                when (not present) $ do
                    ByteString.writeFile fragment (Text.encodeUtf8 renderNewClusterDefaults)
                    FS.applyOwnership (FS.FileOwnership fragment Nothing Nothing (0o644 :: Posix.FileMode))
            }
  where
    clusterPresent = dataDirInUse dataDir

{- | Whether a data directory holds (or may hold) a cluster: present and not
empty, or present and not readable. Patroni initialises only an absent or
empty one, and an unreadable one is not taken for empty.
-}
dataDirInUse :: FilePath -> IO Bool
dataDirInUse dataDir = do
    present <- doesDirectoryExist dataDir
    if not present
        then pure False
        else either (\(_ :: IOException) -> True) (not . null) <$> try (listDirectory dataDir)

{- | Postgres' configuration directory, the service user's, holding a
@postgresql.conf@ for Patroni to build on.

With the configuration outside the data directory, Patroni does not create
the file it then renames to @postgresql.base.conf@: a bootstrap dies on the
rename, having already run @initdb@, and a new replica likewise. Debian's own
integration gets the file from @pg_createcluster@, which this builtin does not
run. So an empty one is laid down, once: afterwards the file is Patroni's
(either name counts as present) and is never rewritten here.
-}
pgConfSeed :: PatroniConfig -> Op
pgConfSeed = pgConfSeedAfter []

{- | 'pgConfSeed' with the directory given to 'pat_user' only after these
nodes: 'patroniMemberWith' passes Patroni's install, whose packages create
that account.
-}
pgConfSeedAfter :: [Op] -> PatroniConfig -> Op
pgConfSeedAfter before c =
    op "patroni-pg-conf-seed" (deps [ownedDir]) $ \actions ->
        actions
            { help = "a postgresql.conf for Patroni to build on, in " <> Text.pack (pgConfigDir c)
            , notes = ["written once, empty; Patroni owns it afterwards"]
            , ref = mkRef "patroni-pg-conf-seed" (pgConfigDir c)
            , check = do
                present <- or <$> traverse (doesFileExist . (pgConfigDir c </>)) ["postgresql.conf", "postgresql.base.conf"]
                pure (if present then Success else Failure "no postgresql.conf for Patroni to build on")
            , up = do
                ByteString.writeFile seed ""
                FS.applyOwnership (FS.FileOwnership seed (Just c.pat_user) Nothing (0o644 :: Posix.FileMode))
            }
  where
    seed = pgConfigDir c </> "postgresql.conf"
    ownedDir =
        foldl
            inject
            ( FS.ownedFile (FS.FileOwnership (pgConfigDir c) (Just c.pat_user) Nothing (0o755 :: Posix.FileMode))
                `inject` FS.dir (FS.Directory (pgConfigDir c))
            )
            before
