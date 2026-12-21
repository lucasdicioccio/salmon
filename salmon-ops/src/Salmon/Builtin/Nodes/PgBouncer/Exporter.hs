{- | PgBouncer's own metrics: Prometheus' @pgbouncer_exporter@ (Debian's
@prometheus-pgbouncer-exporter@), logged in to PgBouncer's admin console as
a @stats_users@ user, serving @GET \/metrics@ over plain HTTP, or, with
'exporter_web_config', over what an exporter-toolkit web configuration says
(TLS, basic auth), as node_exporter does ('Monitoring.agent_web_config').

In "Salmon.Builtin.Nodes.Monitoring"'s shape: a config value
('ExporterConfig'), a pure command line ('exporterArgs'), a refusal of what
would render wrongly ('validateExporter'), and a node ('setup') that installs
the exporter and runs it under a unit salmon writes, named as the package's
so that it takes its place.

__The credential.__ The exporter needs the stats user's password, and the
only ways its Go driver (@lib\/pq@) takes one are the connection string
(argv or the environment, both readable by others) and a password file
named by @PGPASSFILE@. So:

* the operator pre-provisions one file holding the password alone
  ('exporter_password_file', read verbatim, as PgBouncer's
  'PgBouncer.AuthUserPasswordFile' reads it for the auth file: pass the same
  path to both, see 'statsAuthUser');
* 'passfileOp' derives a @.pgpass@ line from it at @up@\/@check@ time only
  ('renderPassfile'), written @0600@ to the exporter's user
  ('exporter_passfile');
* the exporter runs as its own system account ('defaultExporterUser',
  created by 'setup' with "Salmon.Builtin.Nodes.User".'User.serviceUser'),
  not as @postgres@ as Debian's unit does: PgBouncer's auth file is @0600
  postgres@ ('PgBouncer.userlistOwnership'), so this account cannot read the
  other users' passwords, and the password file is the operator's to keep
  from it. All it can read is its own passfile. 'validateExporter' refuses
  @root@ and the auth file's owner, as user or as group;
* the unit's command line is @\/usr\/bin\/env PGPASSFILE=PATH exporter ...@:
  a path, a user name, an address and a port, no password and no digest of
  one. @lib\/pq@ ignores a @passfile=@ in the connection string (it sends it
  to PgBouncer as a startup parameter, which PgBouncer refuses: observed,
  exporter 0.10.2), hence the environment variable, set by @env@ because the
  unit builder has no @Environment=@.

__What the bouncer must say.__ The stats user in its @stats_users@
('PgBouncer.bouncer_stats_users') and auth file ('statsAuthUser' in
'PgBouncer.bouncer_users'), and @extra_float_digits@ in its
@ignore_startup_parameters@ ('PgBouncer.exporterStartupParameters'): without
it the exporter's first ping is refused. The caller adds these; this module
does not render PgBouncer's files.

__Order.__ The exporter exits when PgBouncer does not answer at start
(observed: @error pinging pgbouncer@, then exit), so the unit is ordered
after @pgbouncer.service@ and 'setup' takes the bouncer's own node as a
predecessor. Once started, a PgBouncer that goes away is
@pgbouncer_up 0@, and the exporter reconnects when it is back (observed).
A rotated password reaches it without a restart: @lib\/pq@ reads the
password file on each new connection, and the bouncer's own restart on its
changed auth file drops the old one.
-}
module Salmon.Builtin.Nodes.PgBouncer.Exporter (
    ExporterConfig (..),
    pgbouncerExporter,
    defaultExporterPort,
    defaultExporterUser,
    defaultPassfile,
    connectionString,
    exporterArgs,
    exporterStart,
    validateExporter,
    InvalidExporter (..),
    statsAuthUser,
    renderPassfile,
    passfileLine,
    passfileOp,
    systemdConfig,
    setup,
) where

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, justInstall)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Monitoring as Monitoring
import qualified Salmon.Builtin.Nodes.PgBouncer as PgBouncer
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.User as User
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track
import Salmon.Reporter

import Control.Exception (Exception, throwIO)
import qualified Data.Char as Char
import Data.Text (Text)
import qualified Data.Text as Text

import System.FilePath (isAbsolute, takeDirectory)

-- | One @pgbouncer_exporter@, for the PgBouncer on the same machine.
data ExporterConfig
    = ExporterConfig
    { exporter_executable :: FilePath
    -- ^ Debian's package installs @\/usr\/bin\/prometheus-pgbouncer-exporter@
    , exporter_unit_name :: Text
    , exporter_listen_addr :: Text
    -- ^ where @\/metrics@ is served; an IPv6 address is bracketed when rendered
    , exporter_listen_port :: Int
    , exporter_bouncer_port :: Int
    -- ^ PgBouncer's @listen_port@; the exporter connects to @127.0.0.1@ on
    -- it, so PgBouncer must listen there (@*@ or @127.0.0.1@)
    , exporter_stats_user :: Text
    -- ^ a user in PgBouncer's @stats_users@ (or @admin_users@)
    , exporter_password_file :: FilePath
    -- ^ pre-provisioned, the password alone, read verbatim at @up@\/@check@
    , exporter_passfile :: FilePath
    -- ^ the @.pgpass@ file 'passfileOp' writes from it
    , exporter_user :: Text
    -- ^ the exporter runs as this user, which owns 'exporter_passfile' and
    -- which 'setup' creates as a system account (Debian's unit runs it as
    -- @postgres@, and its package creates no user)
    , exporter_group :: Text
    -- ^ that account's group: 'User.serviceUser' gives it a group of its own
    -- name, so 'setup' creates no other
    , exporter_hardening :: Systemd.Hardening
    , exporter_web_config :: Maybe FilePath
    -- ^ a pre-provisioned exporter-toolkit web configuration
    -- (@--web.config.file@), readable by 'exporter_user', as are the
    -- certificate and key it names. 'Nothing' renders nothing (plain HTTP).
    -- When it is node_exporter's file too (the control plane's
    -- @mon_security@ on a bouncer), the file and the key must be readable by
    -- both accounts: for example a shared group holding both, mode @0640@
    -- @root:GROUP@, with the exporters restarted after the group change
    -- (@ControlPlane.Patroni.Seed.MonitoringSecurity@).
    -- salmon never reads it: 'setup' only waits for it to exist
    -- ('Monitoring.webConfigInPlace').
    }
    deriving (Show, Eq)

{- | The exporter's own account: not @postgres@, which owns PgBouncer's
auth file, and not @prometheus@, which Debian's other exporters share.
-}
defaultExporterUser :: Text
defaultExporterUser = "pgbouncer-exporter"

-- | The exporter's registered port.
defaultExporterPort :: Int
defaultExporterPort = 9127

{- | Beside PgBouncer's own files, in the directory they share (a shared
directory, never removed): the pair's console passfile lives there too.
-}
defaultPassfile :: FilePath
defaultPassfile = "/etc/pgbouncer/exporter.pgpass"

{- | Debian's exporter at the given address on 9127, for the PgBouncer
listening on the given port, logged in as the given stats user with the
password in the given file, as 'defaultExporterUser', unhardened.
-}
pgbouncerExporter :: Text -> Int -> Text -> FilePath -> ExporterConfig
pgbouncerExporter addr bouncerPort user passwordFile =
    ExporterConfig
        { exporter_executable = "/usr/bin/prometheus-pgbouncer-exporter"
        , exporter_unit_name = "prometheus-pgbouncer-exporter.service"
        , exporter_listen_addr = addr
        , exporter_listen_port = defaultExporterPort
        , exporter_bouncer_port = bouncerPort
        , exporter_stats_user = user
        , exporter_password_file = passwordFile
        , exporter_passfile = defaultPassfile
        , exporter_user = defaultExporterUser
        , exporter_group = defaultExporterUser
        , exporter_hardening = Systemd.noHardening
        , exporter_web_config = Nothing
        }

{- | The connection string, with no password: the password comes from
'exporter_passfile'. Plain TCP to the local PgBouncer (its admin console
has no TLS here).
-}
connectionString :: ExporterConfig -> Text
connectionString cfg =
    "postgres://" <> cfg.exporter_stats_user <> "@127.0.0.1:" <> tshow cfg.exporter_bouncer_port <> "/pgbouncer?sslmode=disable"

{- | The exporter's own flags. @--pgBouncer.pid-file=@ empty: the unit salmon
writes for PgBouncer runs it in the foreground with no pid file, and the
default path (@\/run\/postgresql\/pgbouncer.pid@) could name some other
process.
-}
exporterArgs :: ExporterConfig -> [Text]
exporterArgs cfg =
    ["--web.listen-address=" <> Monitoring.hostPort cfg.exporter_listen_addr cfg.exporter_listen_port]
        <> ["--web.config.file=" <> Text.pack path | Just path <- [cfg.exporter_web_config]]
        <> [ "--pgBouncer.connectionString=" <> connectionString cfg
           , "--pgBouncer.pid-file="
           ]

-- | The unit's command line: 'exporterArgs' under @env PGPASSFILE=...@.
exporterStart :: ExporterConfig -> Systemd.Start
exporterStart cfg =
    Systemd.Start "/usr/bin/env" (["PGPASSFILE=" <> Text.pack cfg.exporter_passfile, Text.pack cfg.exporter_executable] <> exporterArgs cfg)

{- | Everything that would give the exporter a command line it refuses or a
unit that does not say what was meant, collected. No secret is involved
(the password file is a path), so the texts name what they refuse.
-}
validateExporter :: ExporterConfig -> [Text]
validateExporter cfg =
    mconcat
        [ ["executable " <> quoted (Text.pack cfg.exporter_executable) <> " is not an absolute path" | not (plainPath cfg.exporter_executable)]
        , ["unit name " <> quoted cfg.exporter_unit_name <> " does not end in .service" | not (".service" `Text.isSuffixOf` cfg.exporter_unit_name) || not (oneWord cfg.exporter_unit_name)]
        , ["listen address " <> quoted cfg.exporter_listen_addr <> " is not a host" | not (Monitoring.validHost cfg.exporter_listen_addr)]
        , ["port " <> tshow p <> " is not a port" | p <- [cfg.exporter_listen_port, cfg.exporter_bouncer_port], not (Monitoring.validPort p)]
        , ["the exporter and PgBouncer are both on port " <> tshow cfg.exporter_listen_port | cfg.exporter_listen_port == cfg.exporter_bouncer_port]
        , ["stats user " <> quoted cfg.exporter_stats_user <> " is not a plain lower-case identifier" | not (PgBouncer.plainIdentifier cfg.exporter_stats_user)]
        , ["stats user " <> quoted cfg.exporter_stats_user <> " is PgBouncer's own console user" | cfg.exporter_stats_user == "pgbouncer"]
        , ["password file " <> quoted (Text.pack cfg.exporter_password_file) <> " is not an absolute path" | not (plainPath cfg.exporter_password_file)]
        , ["passfile " <> quoted (Text.pack cfg.exporter_passfile) <> " is not an absolute path" | not (plainPath cfg.exporter_passfile)]
        , ["web config " <> quoted (Text.pack path) <> " is not an absolute path" | Just path <- [cfg.exporter_web_config], not (plainPath path)]
        , ["the passfile and the password file are both " <> quoted (Text.pack cfg.exporter_passfile) | cfg.exporter_passfile == cfg.exporter_password_file]
        , ["user " <> quoted cfg.exporter_user <> " is not one word" | not (oneWord cfg.exporter_user)]
        , ["group " <> quoted cfg.exporter_group <> " is not one word" | not (oneWord cfg.exporter_group)]
        , ["user " <> quoted cfg.exporter_user <> " could read PgBouncer's auth file: the exporter runs as its own account" | cfg.exporter_user `elem` authFileReaders]
        , ["group " <> quoted cfg.exporter_group <> " is PgBouncer's auth file's: the exporter runs as its own account" | cfg.exporter_group `elem` authFileReaders]
        , ["the group of user " <> quoted cfg.exporter_user <> " is " <> quoted cfg.exporter_group <> ", but its account is created with a group of its own name" | cfg.exporter_group /= cfg.exporter_user]
        ]
  where
    -- root, and the auth file's owner (user and group)
    authFileReaders = "root" : [n | Just n <- [PgBouncer.userlistOwnership.ownershipUser, PgBouncer.userlistOwnership.ownershipGroup]]
    -- absolute, and one word systemd and a URL pass through untouched
    plainPath p = isAbsolute p && all (\c -> Char.isPrint c && not (Char.isSpace c) && c `notElem` ("\"'\\%$;:&?#=" :: String)) p

newtype InvalidExporter = InvalidExporter [Text]
    deriving (Show)

instance Exception InvalidExporter

{- | The stats user as PgBouncer's auth file needs it: the same password
file, so the bouncer and the exporter cannot disagree.
-}
statsAuthUser :: ExporterConfig -> PgBouncer.AuthUser
statsAuthUser cfg = PgBouncer.AuthUserPasswordFile cfg.exporter_stats_user cfg.exporter_password_file

{- | The @.pgpass@ line for a password: @127.0.0.1:PORT:pgbouncer:USER:PASSWORD@,
with @\\@ and @:@ escaped by a backslash (the format's escape). 'Left'
(naming no byte of it) for a password holding a newline or a NUL, which the
format cannot hold, nor the auth file.
-}
passfileLine :: ExporterConfig -> Text -> Either Text Text
passfileLine cfg password
    | Text.any (`elem` ['\n', '\r', '\0']) password =
        Left ("pgbouncer exporter: the password file of user " <> cfg.exporter_stats_user <> " (" <> Text.pack cfg.exporter_password_file <> ") holds a newline or a NUL, which a passfile cannot hold (the file is read verbatim: a trailing newline counts)")
    | otherwise =
        Right (Text.intercalate ":" ["127.0.0.1", tshow cfg.exporter_bouncer_port, "pgbouncer", escape cfg.exporter_stats_user, escape password] <> "\n")
  where
    escape = Text.concatMap (\c -> if c == '\\' || c == ':' then Text.pack ['\\', c] else Text.singleton c)

{- | 'passfileLine' of the password file, read now: call it at @up@\/@check@
time only (it is 'passfileOp''s 'IO' contents).
-}
renderPassfile :: ExporterConfig -> IO Text
renderPassfile cfg = do
    password <- PgBouncer.userPassword (statsAuthUser cfg)
    either (throwIO . userError . Text.unpack) pure (passfileLine cfg password)

{- | The exporter's @.pgpass@, @0600@ to its user, created so (never readable
by anyone else in between). Its contents are 'IO', so no note carries a
digest of them. Waits for the given nodes (the user must exist), and for
the shared directory it sits in. @down@ removes it.
-}
passfileOp :: [Op] -> ExporterConfig -> Op
passfileOp after cfg =
    (FS.filecontentsWith ownership (FS.FileContents cfg.exporter_passfile (renderPassfile cfg)))
        { predecessors = deps (FS.sharedDir (FS.Directory (takeDirectory cfg.exporter_passfile)) : after)
        }
  where
    ownership = FS.Ownership (Just cfg.exporter_user) (Just cfg.exporter_group) (Just 0o600)

-- | The unit 'setup' writes, after @pgbouncer.service@.
systemdConfig :: ExporterConfig -> Systemd.Config
systemdConfig cfg = Systemd.Config Systemd.System "/etc/systemd/system" cfg.exporter_unit_name unit svc install
  where
    unit = Systemd.Unit "Prometheus pgbouncer_exporter (from Salmon)" "network-online.target pgbouncer.service"
    svc = Systemd.Service Systemd.Simple cfg.exporter_user cfg.exporter_group "0022" (exporterStart cfg) Systemd.OnFailure Systemd.Process "/" cfg.exporter_hardening
    install = Systemd.Install "multi-user.target"

{- | Installs the exporter, creates its account ('User.serviceUser' of
'exporter_user'), writes its passfile and runs it as a systemd service,
after the given nodes (PgBouncer's own: the exporter exits if the bouncer
does not answer when it starts).

With 'exporter_web_config', a node before the unit refuses while that file
is missing ('Monitoring.webConfigInPlace': it asks only whether the path
exists).

A configuration 'validateExporter' objects to installs nothing and writes
nothing: a node before everything else throws every objection.
-}
setup :: [Op] -> Reporter Systemd.Report -> Reporter User.Report -> Track' (Binary "systemctl") -> Track' (Binary "useradd") -> Track' (Binary "prometheus-pgbouncer-exporter") -> ExporterConfig -> Op
setup after r ru systemctl useradd exporterBin cfg =
    Systemd.systemdService r systemctl trackConfig (systemdConfig cfg)
  where
    trackConfig :: Track' Systemd.Config
    trackConfig = Track $ \_ -> case validateExporter cfg of
        [] -> op "pgbouncer-exporter-setup" (deps ([justInstall exporterBin, account, passfileOp (account : after) cfg] <> webConfig <> after)) id
        problems ->
            op "pgbouncer-exporter-setup" (deps [refusal problems]) id
    account = User.serviceUser ru useradd (User.User cfg.exporter_user)
    -- the same node as node_exporter's when the path is the same
    webConfig = [Monitoring.webConfigInPlace path | Just path <- [cfg.exporter_web_config]]
    refusal problems =
        op "pgbouncer-exporter-invalid" nodeps $ \actions ->
            actions
                { help = "refuses an invalid pgbouncer_exporter configuration"
                , notes = problems
                , ref = mkRef "pgbouncer-exporter-invalid" cfg.exporter_unit_name
                , up = throwIO (InvalidExporter problems)
                }

quoted :: Text -> Text
quoted t = "\"" <> t <> "\""

oneWord :: Text -> Bool
oneWord t = not (Text.null t) && Text.all (\c -> Char.isPrint c && not (Char.isSpace c)) t

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
