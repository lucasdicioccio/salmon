{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | One application instance (the "internaltool" of
@specs\/pg-ha-control-plane.md@, or any other service that holds a database
connection) on a machine of its own, connected to one bouncer of a
"SreBox.PostgresPair".

Built in the shape of "SreBox.Postgrest", not as a generalization of it:

* 'AppInstanceConfig' is what the /commanding/ machine knows. It pushes the
  binary with rsync and calls this program again on the target
  ('setupAppInstance', 'Self.uploadAndCallSelfAsSudo'), exactly as
  'SreBox.Postgrest.setupPostgrest' does.
* 'AppInstanceSetup' is the directive the target evaluates
  ('systemdAppInstance'): copy the binary into place, write the connection
  string, and install and start a systemd unit.

= What is different from PostgREST, on purpose

* __No secret travels.__ 'SreBox.Postgrest' makes a password on the
  commanding machine and uploads a connection string holding it. Here the
  role's password is a file somebody else already put /on the app
  machine/ ('app_passfile', @.pgpass@ format, the same file format as
  'SreBox.PostgresPairPrereqs.app_passfile' on the members), and the
  connection string is assembled /on the target, when @up@ runs/
  ('connstringFile'). Nothing on the commanding machine, in the directive,
  in argv, in a report or in @notes@ holds the password or a digest of it;
  the unit watches the connection string through a keyed digest
  ('Systemd.KeyedDigest').
* __The role and its database are not made here.__ A pair's roles live on
  whichever member is the primary, and "SreBox.PostgresPairPrereqs" already
  declares them ('Prereqs.Application'); this module names the role it
  logs in as and nothing more.
* __One connection string, to one bouncer.__ Every bouncer of a
  "SreBox.PostgresPair" sends its clients to the declared primary, so a
  second, read-only connection string would point at the same server. The
  instance names the bouncer it uses ('app_bouncer'); spreading instances
  over the pair's bouncers is the fan-out's job (a later step of the plan).
  A deployment whose bouncers can route reads elsewhere (the Patroni
  control plane's replica listener) may hand an instance a second,
  read-only one ('ReplicaConnection', 'app_setup_replica'): written next to
  the first, from the same kind of passfile, given with its own flag. Absent,
  nothing renders differently.
* __Nothing is PostgREST's.__ The program, its arguments and how it is told
  where the connection string is ('app_connstring_flag') are declared.
-}
module SreBox.AppInstance (
    -- * Declaring an instance
    AppInstance (..),
    AppInstanceConfig (..),
    AppInstanceSetup (..),
    ReplicaConnection (..),
    instanceProblems,
    configOnPair,
    setupProblems,

    -- * What is rendered
    FilePaths (..),
    defaultFilePaths,
    unitTarget,
    unitConfig,
    startArgs,
    connstringFlagArgs,
    replicaConnstringPath,
    defaultReplicaConnstringFile,
    replicaConnstringFileProblems,
    publicConnstring,
    renderConnstring,
    percentEncode,
    pgpassPassword,

    -- * The nodes
    Report (..),
    BinaryUpload,
    uploadBinary,
    setupAppInstance,
    setupAppInstanceAfter,
    appInstanceOnPair,
    systemdAppInstance,
    connstringFile,
    replicaConnstringFile,
) where

import Control.Exception (throwIO)
import Control.Monad (unless)
import qualified Data.ByteString as ByteString
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, ord)
import Data.Aeson (FromJSON (..), Options (..), ToJSON (..), defaultOptions, genericParseJSON, genericToEncoding, genericToJSON)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as TextError
import GHC.Generics (Generic)
import Numeric (showHex)
import System.Directory (doesFileExist, renameFile)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.Posix.Files (fileMode, getFileStatus, intersectFileModes, accessModes, setFileMode)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Debian.Package (packagesKept, packagesKeptTracked)
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified Salmon.Builtin.Nodes.Rsync as Rsync
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..), Tracked (..), trackedGraph, using)
import Salmon.Reporter

import SreBox.PostgresPair (Bouncer (..), Pair (..), RoutedDatabase (..), routedDatabases)

-------------------------------------------------------------------------------
-- Declaring an instance

{- | One instance as an operator declares it, against a pair: which machine,
which bouncer of the pair, which role, which program.

Turned into an 'AppInstanceConfig' by 'configOnPair', which is where the
bouncer's name becomes a host, a port and a database.
-}
data AppInstance
    = AppInstance
    { app_name :: Text
    -- ^ e.g. @internaltool.a.0@: names the unit, the run directory and every
    -- node. Letters, digits, @.@, @_@ and @-@.
    , app_ssh_user :: Text
    -- ^ the login on the app machine; the self-call runs under @sudo@.
    , app_ssh_host :: Text
    , app_bouncer :: Text
    -- ^ the 'bouncer_name' of one of the pair's bouncers.
    , app_bouncer_host :: Maybe Text
    -- ^ how the /app machine/ reaches that bouncer. Absent: its
    -- 'bouncer_ssh_host', which is how the controller reaches it and need not
    -- be how a client does.
    , app_database :: Maybe Text
    -- ^ one of the aliases the bouncer routes ('routedDatabases'). Absent:
    -- its 'bouncer_alias'.
    , app_role :: Text
    -- ^ the role the instance logs in as (a 'Prereqs.app_role' of the pair).
    , app_passfile :: FilePath
    -- ^ that role's password, in @.pgpass@ format (the fifth field of the
    -- first line), /pre-provisioned on the app machine/. A path, never the
    -- password.
    , app_args :: [Text]
    -- ^ the program's arguments, before 'app_connstring_flag'.
    , app_connstring_flag :: Text
    -- ^ how the program is told where its connection string is: the flag is
    -- followed by the path as a separate word (@--db-uri-file \/path@), or
    -- glued to it when it ends with @=@ (@--db-uri-file=\/path@). Empty: the
    -- path is the last argument on its own.
    }
    deriving (Eq, Show, Generic)

instance FromJSON AppInstance
instance ToJSON AppInstance

{- | What the commanding machine needs to push one instance: the target, the
connection (whose password is a path on the target) and the program's
arguments. The mirror of 'SreBox.Postgrest.PostgrestConfig'.
-}
data AppInstanceConfig
    = AppInstanceConfig
    { app_cfg_name :: Text
    , app_cfg_remote :: Self.Remote
    , app_cfg_connection :: Postgres.ConnString FilePath
    , app_cfg_args :: [Text]
    , app_cfg_connstringFlag :: Text
    , app_cfg_replica :: Maybe ReplicaConnection
    -- ^ a second, read-only connection string ('ReplicaConnection'), if the
    -- instance asked for one. 'Nothing' renders what an instance rendered
    -- before the field existed.
    }

{- | The directive the target evaluates. The mirror of
'SreBox.Postgrest.PostgrestSetup'; it carries paths and public names only.
-}
data AppInstanceSetup
    = AppInstanceSetup
    { app_setup_name :: Text
    , app_setup_localBinPath :: FilePath
    -- ^ where the push left the binary on the target.
    , app_setup_connection :: Postgres.ConnString FilePath
    -- ^ the password is the passfile's path, on the target.
    , app_setup_args :: [Text]
    , app_setup_connstringFlag :: Text
    , app_setup_replica :: Maybe ReplicaConnection
    -- ^ absent from the JSON when 'Nothing', so a directive without it is
    -- the same bytes as before the field existed.
    }
    deriving (Generic)

instance FromJSON AppInstanceSetup where
    parseJSON = genericParseJSON omitNothing
instance ToJSON AppInstanceSetup where
    toJSON = genericToJSON omitNothing
    toEncoding = genericToEncoding omitNothing

omitNothing :: Options
omitNothing = defaultOptions{omitNothingFields = True, allowOmittedFields = True}

{- | A second connection string, for reads that may be served by a replica:
written next to the first ('replicaConnstringPath') from the same passfile,
and handed to the program with its own flag, after the first. Which server
answers is whatever the connection's host routes to (for the Patroni
control plane, a bouncer alias through HAProxy's replica listener); nothing
here names one.
-}
data ReplicaConnection
    = ReplicaConnection
    { replica_connection :: Postgres.ConnString FilePath
    -- ^ the password is a passfile's path, on the target, as for the first.
    , replica_connstring_flag :: Text
    -- ^ as 'app_connstring_flag', but never empty and never the first's.
    , replica_connstring_file :: Maybe FilePath
    -- ^ the file's name in the instance's run directory
    -- ('replicaConnstringPath'). Absent: 'defaultReplicaConnstringFile', and
    -- absent from the JSON, so a connection that does not name one is the
    -- same bytes as before the field existed.
    }
    deriving (Generic)

instance FromJSON ReplicaConnection where
    parseJSON = genericParseJSON omitNothing
instance ToJSON ReplicaConnection where
    toJSON = genericToJSON omitNothing
    toEncoding = genericToEncoding omitNothing

{- | Everything wrong with an instance declared against a pair, not the first
thing. Empty exactly when 'configOnPair' succeeds.
-}
instanceProblems :: Pair -> AppInstance -> [Text]
instanceProblems pair app =
    concat
        [ [who <> "the name " <> quoted app.app_name <> " is not made of letters, digits, '.', '_' and '-'" | not (instanceName app.app_name)]
        , [who <> "the ssh user " <> quoted app.app_ssh_user <> " is not a user name" | not (accountName app.app_ssh_user)]
        , [who <> "the ssh host " <> quoted app.app_ssh_host <> " is not a host" | not (hostName app.app_ssh_host)]
        , case bouncers of
            [] ->
                [ who
                    <> "the pair "
                    <> pair.pair_name
                    <> " has no bouncer named "
                    <> quoted app.app_bouncer
                    <> " (it has: "
                    <> (if null pair.pair_bouncers then "none" else Text.intercalate ", " (map bouncer_name pair.pair_bouncers))
                    <> ")"
                ]
            (_ : _ : _) -> [who <> "the pair " <> pair.pair_name <> " has more than one bouncer named " <> quoted app.app_bouncer]
            [b] ->
                [ who <> "the bouncer " <> b.bouncer_name <> " does not route " <> quoted alias <> " (it routes: " <> Text.intercalate ", " (map routed_alias (routedDatabases b)) <> ")"
                | Just alias <- [app.app_database]
                , alias `notElem` map routed_alias (routedDatabases b)
                ]
                    <> [ who <> "the bouncer host " <> quoted h <> " is not a host"
                       | let h = fromMaybe b.bouncer_ssh_host app.app_bouncer_host
                       , not (hostName h)
                       ]
                    <> [ who <> "the database " <> quoted d <> " is not a plain database name"
                       | let d = fromMaybe b.bouncer_alias app.app_database
                       , not (plainWord d)
                       ]
        , [who <> "the role " <> quoted app.app_role <> " is not a plain identifier" | not (identifier app.app_role)]
        , [ who <> "the role " <> quoted app.app_role <> " is the pair's own, which no application logs in as"
          | app.app_role `elem` [pair.pair_repl_role, pair.pair_rewind_role]
          ]
        , [who <> "the passfile " <> quoted (Text.pack app.app_passfile) <> " is not an absolute path" | not (plainPath app.app_passfile)]
        , argProblems who (app.app_connstring_flag : app.app_args)
        ]
  where
    who = "app instance " <> quoted app.app_name <> ": "
    bouncers = [b | b <- pair.pair_bouncers, b.bouncer_name == app.app_bouncer]

{- | The instance, with its bouncer resolved: the host it is reached at, the
bouncer's client port, and the database alias.
-}
configOnPair :: Pair -> AppInstance -> Either [Text] AppInstanceConfig
configOnPair pair app =
    case (instanceProblems pair app, [b | b <- pair.pair_bouncers, b.bouncer_name == app.app_bouncer]) of
        ([], [b]) ->
            Right
                AppInstanceConfig
                    { app_cfg_name = app.app_name
                    , app_cfg_remote = Self.Remote app.app_ssh_user app.app_ssh_host
                    , app_cfg_connection =
                        Postgres.ConnString
                            { Postgres.connstring_server =
                                Postgres.Server (fromMaybe b.bouncer_ssh_host app.app_bouncer_host) b.bouncer_listen_port
                            , Postgres.connstring_user = Postgres.User app.app_role
                            , Postgres.connstring_user_pass = app.app_passfile
                            , Postgres.connstring_db = Postgres.Database (fromMaybe b.bouncer_alias app.app_database)
                            }
                    , app_cfg_args = app.app_args
                    , app_cfg_connstringFlag = app.app_connstring_flag
                    , app_cfg_replica = Nothing
                    }
        ([], _) -> Left ["app instance " <> quoted app.app_name <> ": no single bouncer named " <> quoted app.app_bouncer]
        (problems, _) -> Left problems

{- | Everything wrong with a directive, as the target reads it. The target
refuses to act on one with problems: these words go into a unit file, a
path and a connection string.
-}
setupProblems :: AppInstanceSetup -> [Text]
setupProblems s =
    concat
        [ [who <> "the name is not made of letters, digits, '.', '_' and '-'" | not (instanceName s.app_setup_name)]
        , [who <> "the binary path " <> quoted (Text.pack s.app_setup_localBinPath) <> " has a line break" | any (`elem` ("\n\r" :: String)) s.app_setup_localBinPath]
        , [who <> "the bouncer host " <> quoted c.connstring_server.serverHost <> " is not a host" | not (hostName c.connstring_server.serverHost)]
        , [who <> "the port " <> Text.pack (show c.connstring_server.serverPort) <> " is not a port" | c.connstring_server.serverPort < 1 || c.connstring_server.serverPort > 65535]
        , [who <> "the role " <> quoted c.connstring_user.userRole <> " is not a plain identifier" | not (identifier c.connstring_user.userRole)]
        , [who <> "the database " <> quoted c.connstring_db.getDatabase <> " is not a plain database name" | not (plainWord c.connstring_db.getDatabase)]
        , [who <> "the passfile " <> quoted (Text.pack c.connstring_user_pass) <> " is not an absolute path" | not (plainPath c.connstring_user_pass)]
        , argProblems who (s.app_setup_connstringFlag : s.app_setup_args)
        , foldMap replicaProblems s.app_setup_replica
        ]
  where
    c = s.app_setup_connection
    who = "app instance " <> quoted s.app_setup_name <> ": "

    replicaProblems :: ReplicaConnection -> [Text]
    replicaProblems rc =
        concat
            [ [rwho <> "the bouncer host " <> quoted r.connstring_server.serverHost <> " is not a host" | not (hostName r.connstring_server.serverHost)]
            , [rwho <> "the port " <> Text.pack (show r.connstring_server.serverPort) <> " is not a port" | r.connstring_server.serverPort < 1 || r.connstring_server.serverPort > 65535]
            , [rwho <> "the role " <> quoted r.connstring_user.userRole <> " is not a plain identifier" | not (identifier r.connstring_user.userRole)]
            , [rwho <> "the database " <> quoted r.connstring_db.getDatabase <> " is not a plain database name" | not (plainWord r.connstring_db.getDatabase)]
            , [rwho <> "the passfile " <> quoted (Text.pack r.connstring_user_pass) <> " is not an absolute path" | not (plainPath r.connstring_user_pass)]
            , [rwho <> "the flag is empty (only the first connection string may be the last argument on its own)" | Text.null rc.replica_connstring_flag]
            , [rwho <> "the flag " <> quoted rc.replica_connstring_flag <> " is the first connection string's" | rc.replica_connstring_flag == s.app_setup_connstringFlag]
            , [rwho <> "the flag has a line break" | Text.any (`elem` ("\n\r" :: String)) rc.replica_connstring_flag]
            , map (rwho <>) (foldMap replicaConnstringFileProblems rc.replica_connstring_file)
            ]
      where
        r = rc.replica_connection
        rwho = who <> "read-only connection: "

argProblems :: Text -> [Text] -> [Text]
argProblems who args =
    [who <> "an argument has a line break" | any (Text.any (`elem` ("\n\r" :: String))) args]
        -- the unit's command line would drop an empty word; the flag may be empty
        <> [who <> "an argument is empty" | any Text.null (drop 1 args)]

quoted :: Text -> Text
quoted t = "\"" <> t <> "\""

instanceName :: Text -> Bool
instanceName t =
    not (Text.null t)
        && Text.length t <= 64
        && Text.all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("._-" :: String)) t
        && Text.head t `notElem` (".-" :: String)

identifier :: Text -> Bool
identifier t =
    not (Text.null t)
        && Text.length t <= 63
        && Text.all (\c -> isAsciiLower c || isDigit c || c == '_') t
        && not (isDigit (Text.head t))

accountName :: Text -> Bool
accountName t =
    not (Text.null t)
        && Text.all (\c -> isAsciiLower c || isDigit c || c `elem` ("_-" :: String)) t
        && Text.head t /= '-'

-- | A DNS name, an IPv4 address or an IPv6 address: nothing a URL or a shell would read otherwise.
hostName :: Text -> Bool
hostName t =
    not (Text.null t)
        && Text.all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` (".-:" :: String)) t
        && Text.head t /= '-'

plainWord :: Text -> Bool
plainWord t =
    not (Text.null t)
        && Text.all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("_-." :: String)) t

plainPath :: FilePath -> Bool
plainPath p = take 1 p == "/" && all (`notElem` ("\n\r" :: String)) p

-------------------------------------------------------------------------------
-- What is rendered

-- | Where an instance lives on its machine. The mirror of 'SreBox.Postgrest.FilePaths'.
data FilePaths
    = FilePaths
    { runDir :: Text -> FilePath
    , binPath :: Text -> FilePath
    , connstringPath :: Text -> FilePath
    }

-- | Everything under @\/opt\/rundir\/app-instance\/NAME@.
defaultFilePaths :: FilePaths
defaultFilePaths =
    FilePaths
        { runDir = dirOf
        , binPath = \name -> dirOf name </> "bin" </> "app"
        , connstringPath = \name -> dirOf name </> "connstring"
        }
  where
    dirOf name = "/opt/rundir/app-instance" </> Text.unpack name

-- | @salmon-app-NAME.service@.
unitTarget :: Text -> Systemd.UnitTarget
unitTarget name = "salmon-app-" <> name <> ".service"

{- | How the program learns where the connection string is: see
'app_connstring_flag'.
-}
connstringFlagArgs :: Text -> FilePath -> [Text]
connstringFlagArgs flag path
    | Text.null flag = [Text.pack path]
    | "=" `Text.isSuffixOf` flag = [flag <> Text.pack path]
    | otherwise = [flag, Text.pack path]

-- | The program's arguments as the unit writes them, before systemd's quoting.
startArgs :: FilePaths -> AppInstanceSetup -> [Text]
startArgs paths s =
    s.app_setup_args
        <> connstringFlagArgs s.app_setup_connstringFlag (paths.connstringPath s.app_setup_name)
        <> foldMap (\rc -> connstringFlagArgs rc.replica_connstring_flag (replicaConnstringPath paths s.app_setup_name rc)) s.app_setup_replica

{- | Where a 'ReplicaConnection' is written: next to the first, under its
'replica_connstring_file', else 'defaultReplicaConnstringFile'.
-}
replicaConnstringPath :: FilePaths -> Text -> ReplicaConnection -> FilePath
replicaConnstringPath paths name rc =
    takeDirectory (paths.connstringPath name) </> fromMaybe defaultReplicaConnstringFile rc.replica_connstring_file

-- | @replica-connstring@.
defaultReplicaConnstringFile :: FilePath
defaultReplicaConnstringFile = "replica-connstring"

{- | Why a name cannot be a 'replica_connstring_file' (empty when it can): it
must be a plain file name (ASCII letters, digits, @.@, @_@, @-@; not @.@ or
@..@, not starting with @-@) and none of the names 'defaultFilePaths' keeps
in an instance's run directory (the first connection string's file, the
binary's directory).
-}
replicaConnstringFileProblems :: FilePath -> [Text]
replicaConnstringFileProblems f =
    concat
        [ ["the file name " <> quoted (Text.pack f) <> " is not a plain file name" | not plain]
        , ["the file name " <> quoted (Text.pack f) <> " is the first connection string's file" | f == takeFileName (defaultFilePaths.connstringPath probe)]
        , ["the file name " <> quoted (Text.pack f) <> " is the directory of the instance's binary" | f == takeFileName (takeDirectory (defaultFilePaths.binPath probe))]
        ]
  where
    probe = "instance"
    plain =
        not (null f)
            && length f <= 255
            && all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("._-" :: String)) f
            && f `notElem` [".", ".."]
            && take 1 f /= "-"

{- | The unit: the program as root, like "SreBox.Postgrest"'s, in its run
directory, restarted by systemd when it fails. Arguments go through
'unitArg' (then systemd's quoting), so a @$@ or a @%@ in one reaches the
program as written.
-}
unitConfig :: FilePaths -> AppInstanceSetup -> Systemd.Config
unitConfig paths s =
    Systemd.Config Systemd.System "/etc/systemd/system" (unitTarget s.app_setup_name) unit service install
  where
    unit = Systemd.Unit (mconcat ["App instance from Salmon (", s.app_setup_name, ")"]) "network-online.target"
    service =
        Systemd.Service
            Systemd.Simple
            "root"
            "root"
            "077"
            (Systemd.Start (paths.binPath s.app_setup_name) (map unitArg (startArgs paths s)))
            Systemd.OnFailure
            Systemd.Process
            (paths.runDir s.app_setup_name)
            Systemd.noHardening
    install = Systemd.Install "multi-user.target"

{- | One argument as 'Systemd.render_start' should be handed it: the two
characters systemd substitutes even inside quotes, @$@ and @%@, doubled.
Not 'Systemd.literalArg', which also quotes, because 'Systemd.render_start'
quotes again.
-}
unitArg :: Text -> Text
unitArg = Text.replace "%" "%%" . Text.replace "$" "$$"

-- | The connection string without its password: what @notes@ may say.
publicConnstring :: Postgres.ConnString a -> Text
publicConnstring c =
    mconcat
        [ "postgresql://"
        , c.connstring_user.userRole
        , "@"
        , urlHost c.connstring_server.serverHost
        , ":"
        , Text.pack (show c.connstring_server.serverPort)
        , "/"
        , c.connstring_db.getDatabase
        ]

{- | The connection string written to the file, with the password
percent-encoded (libpq decodes it), so that a password holding @\@@, @:@ or
@\/@ does not end the field it is in. Unlike 'Postgres.connstring', which
writes the password as it is.
-}
renderConnstring :: Postgres.ConnString a -> Text -> Text
renderConnstring c password =
    mconcat
        [ "postgresql://"
        , c.connstring_user.userRole
        , ":"
        , percentEncode password
        , "@"
        , urlHost c.connstring_server.serverHost
        , ":"
        , Text.pack (show c.connstring_server.serverPort)
        , "/"
        , c.connstring_db.getDatabase
        ]

urlHost :: Text -> Text
urlHost h
    | Text.any (== ':') h = "[" <> h <> "]"
    | otherwise = h

-- | RFC 3986 percent-encoding of everything but the unreserved characters, byte by byte of the UTF-8.
percentEncode :: Text -> Text
percentEncode = Text.concatMap one
  where
    one c
        | isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("-._~" :: String) = Text.singleton c
        | otherwise = Text.concat (map byte (ByteString.unpack (Text.encodeUtf8 (Text.singleton c))))
    byte w = Text.pack ('%' : pad (map toUpperHex (showHex w "")))
    pad s = replicate (2 - length s) '0' <> s
    toUpperHex x = if x >= 'a' && x <= 'f' then toEnum (ord x - 32) else x

{- | The password in a @.pgpass@ file: the fifth field of the first line,
with libpq's escapes (@\\:@ and @\\\\@) undone. 'Nothing' for a first line
with fewer than five fields or an empty password. The rest of the line
after the fifth field's end belongs to it: libpq reads the password to the
end of the line.
-}
pgpassPassword :: Text -> Maybe Text
pgpassPassword contents =
    case Text.lines contents of
        (line : _) -> case fields (Text.unpack (Text.dropWhileEnd (== '\r') line)) of
            [_, _, _, _, pw] | not (null pw) -> Just (Text.pack pw)
            _ -> Nothing
        [] -> Nothing
  where
    -- four separators, then everything is the password (still unescaped)
    fields :: String -> [String]
    fields = go (4 :: Int) ""
      where
        go n acc s = case s of
            [] -> [reverse acc]
            '\\' : c : rest -> go n (c : acc) rest
            ':' : rest | n > 0 -> reverse acc : go (n - 1) "" rest
            c : rest -> go n (c : acc) rest

-------------------------------------------------------------------------------
-- The nodes

data Report
    = UploadBinary !Rsync.Report
    | CallSelf !Self.Report
    | UploadSelf !Self.Report
    | SetupSystemd !Systemd.Report
    deriving (Show)

{- | How the program reaches the app machine: given the machine, the path it
will be at there (relative to the login's home, like everything the
self-call reads) and the node that puts it there.
'SreBox.CabalBuilding.cabalBinUpload' has this shape once given its build;
'uploadBinary' is the one for a binary already built.
-}
type BinaryUpload = Rsync.Remote -> Tracked' FilePath

{- | A binary already on the commanding machine, sent to @tmp\/@ under the
login's home, where 'SreBox.CabalBuilding.cabalBinUpload' sends its own.
-}
uploadBinary :: Reporter Report -> FilePath -> BinaryUpload
uploadBinary r local remote = packagesKeptTracked $
    Tracked (Track (const upload)) ("tmp" </> takeFileName local)
  where
    upload = Rsync.sendFile (contramap UploadBinary r) Debian.rsync (FS.PreExisting local) remote "tmp/"

{- | Pushes one instance: the binary, then this program called on the
target with the 'AppInstanceSetup' it should evaluate
('systemdAppInstance'). The mirror of 'SreBox.Postgrest.setupPostgrest', with
nothing secret to upload.
-}
setupAppInstance ::
    (FromJSON directive, ToJSON directive) =>
    Reporter Report ->
    Track' Ssh.Remote ->
    Track' directive ->
    Self.SelfPath ->
    (AppInstanceSetup -> directive) ->
    BinaryUpload ->
    AppInstanceConfig ->
    Op
setupAppInstance r mkRemote simulate selfpath toSpec mkBinary =
    setupAppInstanceAfter [] r mkRemote simulate selfpath toSpec mkBinary

{- | 'setupAppInstance', with nodes the remote call waits for. They are
injected onto the /call/, not onto the grouping node above it: what is
injected onto a node that only groups is a sibling of the work, not a
predecessor of it.
-}
setupAppInstanceAfter ::
    (FromJSON directive, ToJSON directive) =>
    [Op] ->
    Reporter Report ->
    Track' Ssh.Remote ->
    Track' directive ->
    Self.SelfPath ->
    (AppInstanceSetup -> directive) ->
    BinaryUpload ->
    AppInstanceConfig ->
    Op
setupAppInstanceAfter after r mkRemote simulate selfpath toSpec mkBinary cfg = packagesKept $
    op "app-instance" (deps [pushed]) $ \actions ->
        actions
            { ref = mkRef "app-instance" cfg.app_cfg_name
            , help = Text.unwords ["app instance", cfg.app_cfg_name, "on", cfg.app_cfg_remote.remoteUser <> "@" <> cfg.app_cfg_remote.remoteHost]
            , notes =
                [ "connects to " <> publicConnstring cfg.app_cfg_connection
                , "password from " <> Text.pack cfg.app_cfg_connection.connstring_user_pass <> ", pre-provisioned on the app machine"
                , "unit " <> unitTarget cfg.app_cfg_name
                ]
                    <> ["reads (" <> rc.replica_connstring_flag <> ") from " <> publicConnstring rc.replica_connection | Just rc <- [cfg.app_cfg_replica]]
            }
  where
    pushed =
        using (mkBinary rsyncRemote) $ \remotepath ->
            foldl inject (trackedGraph (continueRemotely (setupFor remotepath))) after

    setupFor remotepath =
        AppInstanceSetup
            { app_setup_name = cfg.app_cfg_name
            , app_setup_localBinPath = remotepath
            , app_setup_connection = cfg.app_cfg_connection
            , app_setup_args = cfg.app_cfg_args
            , app_setup_connstringFlag = cfg.app_cfg_connstringFlag
            , app_setup_replica = cfg.app_cfg_replica
            }

    rsyncRemote :: Rsync.Remote
    rsyncRemote = (\(Self.Remote a b) -> Rsync.Remote a b) cfg.app_cfg_remote

    continueRemotely setup =
        Self.uploadAndCallSelfAsSudo
            (contramap UploadSelf r)
            (contramap CallSelf r)
            "tmp"
            cfg.app_cfg_remote
            selfpath
            mkRemote
            simulate
            CLI.Up
            (toSpec setup)

{- | One instance wired to one pair: resolved against the pair
('configOnPair') and pushed after the given nodes -- the pair's own, with
its applications ('SreBox.PostgresPairPrereqs.pairWithPrereqs'), so that the
role exists before anything logs in as it.

A declaration with problems is still a node, with the same 'ref': it says
every problem in its @notes@ and refuses in @up@, so a graph is built
whatever the declaration, and a bad instance blocks only what stands on it.
-}
appInstanceOnPair ::
    (FromJSON directive, ToJSON directive) =>
    Reporter Report ->
    Track' Ssh.Remote ->
    Track' directive ->
    Self.SelfPath ->
    (AppInstanceSetup -> directive) ->
    BinaryUpload ->
    [Op] ->
    Pair ->
    AppInstance ->
    Op
appInstanceOnPair r mkRemote simulate selfpath toSpec mkBinary after pair app = packagesKept $
    case configOnPair pair app of
        Right cfg -> setupAppInstanceAfter after r mkRemote simulate selfpath toSpec mkBinary cfg
        Left problems ->
            op "app-instance" nodeps $ \actions ->
                actions
                    { ref = mkRef "app-instance" app.app_name
                    , help = Text.unwords ["app instance", app.app_name, "(refused)"]
                    , notes = problems
                    , up = throwIO (userError (Text.unpack (Text.intercalate "; " problems)))
                    }

{- | What the target does with an 'AppInstanceSetup': the binary copied into
place, the connection string written ('connstringFile'), and a unit that
runs the one with the other. The mirror of 'SreBox.Postgrest.systemdPostgrest'.

The unit watches both files through a keyed digest
('Systemd.systemdServiceWatchingFresh' with 'Systemd.KeyedDigest'): a new
binary or a rotated password restarts the instance, and the world-readable
unit file says nothing a guess at the password could be checked against.
The binary is read whole at every check to compute that digest.

Its packages (@systemd@, through 'Debian.systemctl') are kept on @run down@
('packagesKept').
-}
systemdAppInstance :: Reporter Report -> FilePaths -> AppInstanceSetup -> Op
systemdAppInstance r paths setup = packagesKept (systemdAppInstanceUnit r paths setup)

systemdAppInstanceUnit :: Reporter Report -> FilePaths -> AppInstanceSetup -> Op
systemdAppInstanceUnit r paths setup
    | problems@(_ : _) <- setupProblems setup =
        op "systemd-service" nodeps $ \actions ->
            actions
                { ref = mkRef "systemd-unit" (unitTarget setup.app_setup_name)
                , help = Text.unwords ["app instance", setup.app_setup_name, "(refused)"]
                , notes = problems
                , up = throwIO (userError (Text.unpack (Text.intercalate "; " problems)))
                }
    | otherwise =
        Systemd.systemdServiceWatchingFresh Systemd.KeyedDigest watched (contramap SetupSystemd r) Debian.systemctl trackConfig (unitConfig paths setup)
  where
    name = setup.app_setup_name
    watched = [paths.binPath name, paths.connstringPath name] <> [replicaConnstringPath paths name rc | Just rc <- [setup.app_setup_replica]]

    trackConfig :: Track' Systemd.Config
    trackConfig = Track $ \_ ->
        op "setup-systemd-for-app-instance" (deps ([copybin, connstringFile paths setup] <> [replicaConnstringFile paths setup rc | Just rc <- [setup.app_setup_replica]])) $ \actions ->
            actions
                { ref = mkRef "app-instance-systemd" name
                , help = "the files of app instance " <> name
                }

    copybin = copyBinary setup.app_setup_localBinPath (paths.binPath name)

{- | The instance's binary copied into place, skipped when the target already
holds the source's bytes. 'FS.fileCopy' (same node, ref, @help@ and @notes@)
with a @check@: without it every @run up@ rewrote the running binary with the
same bytes (feature 27f85646, a second @run up@ on qemu guests must write
nothing). A changed binary is still copied, and the unit's watch line then
restarts the instance. 'Unknown' when the source cannot be read.
-}
copyBinary :: FilePath -> FilePath -> Op
copyBinary src tgt = amendNode (\a -> a{check = sameBytes}) (FS.fileCopy src tgt)
  where
    sameBytes = do
        present <- doesFileExist src
        if present
            then FS.checkFileContents (FS.FileContents tgt (ByteString.readFile src))
            else pure Unknown

{- | The connection string of one instance, at 'connstringPath', @0600@:
read from the pre-provisioned passfile and written on the target, when
@up@ runs. Its @check@ compares the file with what the passfile and the
declaration make now, so a rotated password is a 'Failure' (and then a
restart, through the unit's watch); neither says what differs.
-}
connstringFile :: FilePaths -> AppInstanceSetup -> Op
connstringFile paths setup =
    connstringFileAt "the connection string of app instance" (paths.connstringPath setup.app_setup_name) setup.app_setup_connection setup

{- | The read-only connection string of one instance, at
'replicaConnstringPath': 'connstringFile''s node for the
'ReplicaConnection', from its own passfile path.
-}
replicaConnstringFile :: FilePaths -> AppInstanceSetup -> ReplicaConnection -> Op
replicaConnstringFile paths setup rc =
    connstringFileAt "the read-only connection string of app instance" (replicaConnstringPath paths setup.app_setup_name rc) rc.replica_connection setup

connstringFileAt :: Text -> FilePath -> Postgres.ConnString FilePath -> AppInstanceSetup -> Op
connstringFileAt what target conn setup =
    op "app-instance-connstring" (deps [FS.dir (FS.Directory (takeDirectory target))]) $ \actions ->
        actions
            { ref = mkRef "app-instance-connstring" target
            , help = Text.unwords [what, setup.app_setup_name, "at", Text.pack target]
            , notes =
                [ "connects to " <> publicConnstring conn
                , "password read from " <> Text.pack passfile <> " on this machine when up runs"
                , "written 0600"
                ]
            , check = checking
            , up = writing
            , down = FS.removeFileIfPresent target
            }
  where
    passfile = conn.connstring_user_pass

    wanted :: IO (Either Text Text)
    wanted = do
        present <- doesFileExist passfile
        if not present
            then pure (Left ("pre-provisioned passfile missing: " <> Text.pack passfile))
            else do
                contents <- Text.decodeUtf8With TextError.lenientDecode <$> ByteString.readFile passfile
                pure $ case pgpassPassword contents of
                    Nothing -> Left ("no password in the fifth field of the first line of " <> Text.pack passfile)
                    Just pw -> Right (renderConnstring conn pw)

    checking :: IO CheckResult
    checking = do
        want <- wanted
        case want of
            Left why -> pure (Failure why)
            Right text -> do
                present <- doesFileExist target
                if not present
                    then pure (Failure ("no connection string at " <> Text.pack target))
                    else do
                        have <- ByteString.readFile target
                        mode <- intersectFileModes accessModes . fileMode <$> getFileStatus target
                        pure $
                            if have == Text.encodeUtf8 text && mode == 0o600
                                then Success
                                else Failure ("the connection string at " <> Text.pack target <> " is not what the declaration and the passfile make")

    writing :: IO ()
    writing = do
        let problems = setupProblems setup
        unless (null problems) $
            throwIO (userError (Text.unpack (Text.intercalate "; " problems)))
        want <- wanted
        case want of
            Left why -> throwIO (userError (Text.unpack why))
            Right text -> do
                let tmp = target <> ".salmon-tmp"
                -- made empty and closed to others before anything is in it
                ByteString.writeFile tmp ""
                setFileMode tmp 0o600
                ByteString.writeFile tmp (Text.encodeUtf8 text)
                renameFile tmp target
