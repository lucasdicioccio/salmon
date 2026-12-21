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

__The check__ is @GET \/patroni@ and @GET \/health@ on the member's own REST
address ('interpretMember'): @running@ with a healthy @\/health@ is satisfied,
a transitional state (@starting@, @restarting@, ...) or an uninitialised member
is @Unknown@ (not yet gone, so nothing should be bounced), anything else, or
an API that does not answer, is a failure. The role is reported and never
judged: a replica is as healthy as a leader. @pending_restart@ is likewise
parsed and /not/ judged -- whether a pending restart is the member's problem is
the cluster-wide config node's question, not this one's. The REST API is
spoken over plain HTTP; the unauthenticated @GET@s are all this needs.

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
import Control.Monad (when)
import Data.Char (isAlphaNum)
import Data.Aeson (FromJSON (..), eitherDecodeStrict, encode, withObject, (.!=), (.:?))
import qualified Data.ByteString as ByteString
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
import Data.Time.Clock.POSIX (POSIXTime)
import qualified Data.Text.Encoding.Error as TextError

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, justInstall, withBinary)
import Salmon.Builtin.Nodes.Etcd (TlsFiles (..))
import qualified Salmon.Builtin.Nodes.Filesystem as FS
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
    -- ^ @pg_hba.conf@ lines, the whole file, written by Patroni on every member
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
checkMember c = do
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
        Left (e :: HttpException) -> Failure ("REST API not answering: " <> Text.take 150 (Text.pack (show e)))
        Right (health, body) -> interpretMember c.pat_scope health body

-- | Thrown when the member does not become healthy in time.
newtype NotRunning = NotRunning Text

instance Show NotRunning where
    show (NotRunning why) = "patroni: member did not become healthy: " <> Text.unpack why

instance Exception NotRunning

-- | Polls until the check passes; throws 'NotRunning' with the last reason at the deadline.
waitReady :: PatroniConfig -> IO ()
waitReady c = go (max 1 c.pat_ready_timeout_seconds)
  where
    go :: Int -> IO ()
    go left = do
        v <- checkMember c
        case v of
            Success -> pure ()
            Failure why | left <= 1 -> throwIO (NotRunning why)
            _ -> do
                when (left <= 1) $ throwIO (NotRunning "no verdict")
                threadDelay 1000000
                go (left - 1)

-------------------------------------------------------------------------------

{- | One Patroni member: the binary, the configuration directory, @patroni.yml@,
the credentials file's ownership, Debian's cluster unit masked, the unit, a
reload of the running Patroni when @patroni.yml@ changed under it
('configReload'), and on top a node whose @check@ is 'checkMember'.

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
patroniMember r systemctl patroniBin c =
    op "patroni-member" (deps [configReload r systemctl c service]) $ \actions ->
        actions
            { help = "a Patroni cluster member, answering on its REST API"
            , notes = ["role is reported, never judged", "etcd v3 only", "Postgres layout: postgresql-common"]
            , ref = mkRef "patroni-member" (c.pat_scope, c.pat_name)
            , check = checkMember c
            , up = waitReady c
            , down = pure ()
            }
  where
    service :: Op
    service = Systemd.systemdServiceWatching [c.pat_secrets_file] r systemctl (Track $ \_ -> prereqs) (unitConfig c)

    prereqs :: Op
    prereqs =
        op
            "patroni-setup"
            (deps ([justInstall patroniBin, configFile, secrets, mask, pgConfSeed c] <> [newClusterDefaults c | c.pat_failsafe_at_bootstrap]))
            id

    configFile = FS.filecontentsInSharedDir (FS.FileContents (patroniFile c) (renderPatroni c))

    -- the credentials file is somebody else's to write; failing when it is missing is this node's job
    secrets = FS.ownedFile (FS.FileOwnership c.pat_secrets_file (Just c.pat_user) Nothing (0o600 :: Posix.FileMode))

    mask = Systemd.maskedUnit r systemctl Systemd.System (debianClusterUnit c)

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

__@up@__ reads the file's fingerprint, signals, then records the fingerprint.
A file rewritten between the read and the signal is reloaded in its newer
form and recorded in its older one, so the next pass reloads once more (the
safe direction). Patroni applies the reload at its next cycle (within
@loop_wait@); @up@ does not wait for it.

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
                , ref = mkRef "patroni-config-reload" (patroniFile c)
                , check = checkReload c
                , up = reloadAt (patroniFile c) (reloadMarkerFile c) (signal (contramap (Systemd.CallSystemCtl hup) r))
                , down = pure ()
                }
  where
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
    environment <- getEnvironment
    let utc = ("TZ", "UTC") : ("LC_ALL", "C") : [kv | kv@(k, _) <- environment, k /= "TZ", k /= "LC_ALL"]
    (code, out, _err) <-
        readCreateProcessWithExitCode
            ( (proc "systemctl" ["show", Text.unpack (unitConfig c).config_target, "--timestamp=us+utc", "--property=ActiveState", "--property=ExecMainStartTimestamp"])
                { env = Just utc
                }
            )
            ""
    case code of
        ExitFailure _ -> pure Unknown
        ExitSuccess -> reloadVerdict <$> observeReloadAt (patroniFile c) (reloadMarkerFile c) (Text.lines (Text.decodeUtf8With TextError.lenientDecode out))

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
            { ro_active_state = property "ActiveState"
            , ro_started = Systemd.parseShowTimestamp =<< property "ExecMainStartTimestamp"
            , ro_config = current
            , ro_recorded = recorded
            }
  where
    property name = case [Text.strip (Text.drop 1 v) | l <- ls, let (k, v) = Text.breakOn "=" l, k == name] of
        (x : _) | not (Text.null x) -> Just x
        _ -> Nothing
    readConfig = do
        st <- Posix.getFileStatus config
        bytes <- ByteString.readFile config
        pure (Posix.statusChangeTimeHiRes st, FS.hashBytes bytes)

{- | 'configReload''s @up@, with its paths and its signal given: the
configuration's fingerprint read, the signal sent (it throws to fail, and
then nothing is recorded), the fingerprint recorded in the marker.
-}
reloadAt :: FilePath -> FilePath -> IO () -> IO ()
reloadAt config marker signal = do
    current <- FS.hashBytes <$> ByteString.readFile config
    signal
    ByteString.writeFile marker (Text.encodeUtf8 (current <> "\n"))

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
pgConfSeed c =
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
        FS.ownedFile (FS.FileOwnership (pgConfigDir c) (Just c.pat_user) Nothing (0o755 :: Posix.FileMode))
            `inject` FS.dir (FS.Directory (pgConfigDir c))
