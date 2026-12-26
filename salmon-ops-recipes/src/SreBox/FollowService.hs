{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE DeriveGeneric #-}

{- | @run serve --follow REGISTRY@ as a systemd service of the machine this
runs on: from then on the machine applies what its registry says, on its
own, and whoever runs the fleet only writes documents
(@specs\/pull-mode.md@, "Bootstrap").

What it installs, in the system manager (as root) or in a user's own
('Scope'):

* a state directory of its own, @salmon-follow\/NAME@ ('Place'), holding the
  copy of the salmon binary the service runs, the public keys documents are
  verified against, the cache of the last documents applied, the loop's
  socket and its status document;
* the unit @salmon-follow-NAME.service@, enabled, restarted on failure.

and then it looks whether the service runs and has fetched a document for
each of its labels ('waiting').

= What holds it together

* __A second run restarts nothing__ unless the unit file, the binary or a
  key changed, and then restarts once ('Systemd.systemdServiceReading').
* __Replacing the binary while it runs__: the new one is written beside it,
  asked for its @run serve --help@, and renamed over it. A binary that does
  not run here leaves the old one in place and the service alone; the
  running process keeps the file it started from until the restart. A
  restart in the middle of a pass ends that pass; the next process starts
  from the registry, or from its cache, and does what is left.
* __A document may name the binary that applies it__, with 'follow_switch'
  (off by default; "Salmon.Actions.Follow.Switch"). The unit keeps starting
  the binary installed here, which then becomes the one last chosen: the
  service's main process is the same one before and after, so nothing is
  restarted. Installing another binary here later restarts the service, but
  the one a document chose still wins.
* __A registry that does not answer__ does not stop the service: it applies
  the last documents it had (its cache), or nothing on a new machine, and
  asks again at growing intervals. That is why the unit does not wait for
  the network.
* __It shares no node with what it follows.__ The installer's graph is the
  service and its files; the nodes of the documents are the loop's. So
  running the installer again never undoes or repeats what a document
  declared. Somebody applying by hand what a document also declares is
  another matter: the document wins at the loop's next check. Stop the
  service, or say @pause@ on its socket, before working by hand.
* __@run down@__ stops and disables the service and removes its unit file and
  its state directory, which is only removed if this made it
  ('stateDir'). What the documents made on the machine stays: publish
  an empty document first to have the loop take it back.

= Keys and credentials

The verification keys are public, are given whole in the directive, and are
in no unit file, argument, note or report, nor is a digest of them. A
registry credential is a path on this machine ('follow_credential'), to a
file somebody else put there: it is not read here, only that it is there and
closed to others is looked at.
-}
module SreBox.FollowService (
    -- * What to follow
    Follower (..),
    FollowKey (..),
    Program (..),
    Scope (..),
    problems,
    publicKeyOf,

    -- * Where
    Place (..),
    placeOf,

    -- * The nodes
    followService,
    stateDir,
    Report (..),

    -- * Pieces, for tests
    Paths (..),
    pathsOf,
    unitName,
    unitConfig,
    serveArgs,
    credentialEnv,
    Verdict (..),
    judge,
    followLines,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, finally, throwIO, try)
import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecode, object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Bits ((.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isAlphaNum, isAscii, isAsciiLower, isDigit, isSpace)
import Data.Either (isLeft)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as TextError
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import GHC.Clock (getMonotonicTime)
import GHC.Generics (Generic)
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist, listDirectory, removeDirectoryRecursive, removeFile, renameFile)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, takeDirectory, (<.>), (</>))
import System.IO (IOMode (..), withBinaryFile)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (fileID, fileMode, getFileStatus, getSymbolicLinkStatus, isDirectory, readSymbolicLink, setFileMode)
import System.Posix.Types (FileID, FileMode)
import System.Process (proc)
import System.Process.ByteString (readCreateProcessWithExitCode)

import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Follow.Registry as Registry
import qualified Salmon.Actions.Follow.Signature as Signature
import Salmon.Actions.Serve (AppliedDocument (..))
import qualified Salmon.Actions.Serve.StatusSink as StatusSink
import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.NodeLog as NodeLog
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

-------------------------------------------------------------------------------

data Scope
    = -- | a system service, run as root
      SystemScope
    | {- | a service of the user running this, with that user's rights. It
      outlives the session, and starts at boot, only when lingering is on for
      the user (@loginctl enable-linger@), which is not changed here.
      -}
      UserScope
    deriving (Eq, Show, Enum, Bounded, Generic)

instance ToJSON Scope where
    toJSON SystemScope = "system"
    toJSON UserScope = "user"

instance FromJSON Scope where
    parseJSON v =
        parseJSON v >>= \t -> case t :: Text of
            "system" -> pure SystemScope
            "user" -> pure UserScope
            _ -> fail "scope is system or user"

-- | The salmon binary the service runs, on the machine it runs on.
data Program
    = -- | the one that is running now
      ThisBinary
    | -- | the file of this name in the directory of the one running now
      Beside Text
    | AtPath FilePath
    deriving (Eq, Show, Generic)

instance ToJSON Program
instance FromJSON Program

data FollowKey = FollowKey
    { key_label :: Maybe Text
    -- ^ the one label it speaks for; any without
    , key_public :: Text
    -- ^ a public JWK ('publicKeyOf')
    }
    deriving (Eq, Show, Generic)

instance ToJSON FollowKey
instance FromJSON FollowKey

data Follower = Follower
    { follow_name :: Text
    -- ^ names the service and its directory
    , follow_scope :: Scope
    , follow_program :: Program
    , follow_registry :: Text
    -- ^ as @--follow@ takes it
    , follow_labels :: [Text]
    , follow_keys :: [FollowKey]
    , follow_unsigned :: Bool
    -- ^ said on purpose when there is no key: whoever can write to the
    -- registry, or stand between it and here, then decides what runs here
    , follow_credential :: Maybe FilePath
    -- ^ for a git registry, a file on this machine: an ssh private key
    -- (@git+ssh:\/\/@), or a line as @git credential-store@ has them
    -- (@git+https:\/\/@)
    , follow_every :: Maybe Int
    -- ^ seconds between two looks at the registry; the loop's own default without
    , follow_wait :: Int
    -- ^ seconds to wait for a first document of each label; with 0, only
    -- for the service to run
    , follow_switch :: Bool
    -- ^ let a signed document name the binary that applies it: whoever holds
    -- a key's private half then chooses what program runs here, not only what
    -- the installed one does. Needs 'follow_keys'
    }
    deriving (Eq, Show)

instance ToJSON Follower where
    toJSON f =
        object $
            [ "name" .= f.follow_name
            , "scope" .= f.follow_scope
            , "program" .= f.follow_program
            , "registry" .= f.follow_registry
            , "labels" .= f.follow_labels
            , "keys" .= f.follow_keys
            , "wait" .= f.follow_wait
            ]
                <> ["unsigned" .= True | f.follow_unsigned]
                <> ["credential" .= c | c <- maybeToList f.follow_credential]
                <> ["every" .= n | n <- maybeToList f.follow_every]
                <> ["switch" .= True | f.follow_switch]

instance FromJSON Follower where
    parseJSON = withObject "Follower" $ \o ->
        Follower
            <$> o .: "name"
            <*> o .: "scope"
            <*> o .: "program"
            <*> o .: "registry"
            <*> o .: "labels"
            <*> o .: "keys"
            <*> o .:? "unsigned" .!= False
            <*> o .:? "credential"
            <*> o .:? "every"
            <*> o .: "wait"
            <*> o .:? "switch" .!= False

{- | The one line kept of a verification key's file. A private key is refused:
the signing key has no business on the machine that verifies.
-}
publicKeyOf :: Text -> Either Text Text
publicKeyOf = fmap Signature.publicKeyText . Signature.parsePublicOnly

{- | Everything wrong with a declaration; empty when it can be installed. The
registry's address is never quoted: it is refused for what may be a secret
in it.
-}
problems :: Follower -> [Text]
problems f =
    concat
        [ [ "the name " <> quoted f.follow_name <> " is not 1 to 40 of a-z, 0-9, - and _, starting with a letter or a digit"
          | not (plainName f.follow_name)
          ]
        , ["no label to follow" | null f.follow_labels]
        , [why | l <- f.follow_labels, Left why <- [Follow.mkLabel l]]
        , registryProblems f.follow_registry
        , ["the key for the label " <> quoted l <> ", which is not followed" | FollowKey (Just l) _ <- f.follow_keys, l `notElem` f.follow_labels]
        , [why | k <- f.follow_keys, Left why <- [publicKeyOf k.key_public]]
        , [ "no public key to verify the documents with: whoever writes to the registry then decides what this machine runs. Give a key, or say that unsigned documents are meant"
          | null f.follow_keys
          , not f.follow_unsigned
          ]
        , ["unsigned documents and keys to verify them with were both asked for" | f.follow_unsigned, not (null f.follow_keys)]
        , ["a document may name the binary that applies it only if it is signed: give a key" | f.follow_switch, null f.follow_keys]
        , case f.follow_credential of
            Nothing -> []
            Just path ->
                ["the credential is a file's absolute path, of letters, digits and /._@+-" | not (plainPath path)]
                    <> [ "a credential is of use to a git registry only (git+https:// or git+ssh://): the others are asked without one"
                       | Nothing <- [credentialKind f.follow_registry]
                       ]
        , ["the seconds between two looks are 1 to 3600" | Just n <- [f.follow_every], n < 1 || n > 3600]
        , ["the seconds to wait are 0 to 3600" | f.follow_wait < 0 || f.follow_wait > 3600]
        , ["the binary's path is not absolute" | AtPath p <- [f.follow_program], not (isAbsolute p)]
        , ["the binary's name is not one: " <> quoted n | Beside n <- [f.follow_program], Text.null n || Text.any (== '/') n]
        ]
  where
    quoted t = "\"" <> t <> "\""
    plainName n =
        not (Text.null n)
            && Text.length n <= 40
            && Text.all (\c -> isAsciiLower c || isDigit c || c `elem` ("-_" :: String)) n
            && Text.take 1 n `notElem` ["-", "_"]
    plainPath p = isAbsolute p && all (\c -> isAscii c && (isAlphaNum c || c `elem` ("/._@+-" :: String))) p

registryProblems :: Text -> [Text]
registryProblems reg =
    concat
        [ ["the registry's address is not one --follow knows" | isLeft parsed]
        , ["the registry's address has a space or a control character in it" | Text.any (\c -> isSpace c || c < ' ') reg]
        , ["the registry is a directory, and its path is not absolute" | Right (Registry.Directory d) <- [parsed], not (isAbsolute d)]
        , [ "the registry's address has a user or a password in it, which the unit, the process list and the logs would show"
          | not (Text.null userinfo)
          , not overSsh || ":" `Text.isInfixOf` userinfo
          ]
        , [ "the registry's address has a query (?), where a token usually is, and which the unit, the process list and the logs would show"
          | not (Text.null afterScheme)
          , "?" `Text.isInfixOf` reg
          ]
        ]
  where
    parsed = Registry.parseAddress reg
    (scheme, rest) = Text.breakOn "://" reg
    afterScheme = Text.drop 3 rest
    userinfo = fst (Text.breakOnEnd "@" (Text.takeWhile (`notElem` ("/?#" :: String)) afterScheme))
    overSsh = scheme `elem` ["git+ssh", "ssh"]

data CredentialKind = SshKey | StoredLogin
    deriving (Eq, Show)

credentialKind :: Text -> Maybe CredentialKind
credentialKind reg
    | any (`Text.isPrefixOf` reg) ["git+https://", "git+http://"] = Just StoredLogin
    | "git+ssh://" `Text.isPrefixOf` reg = Just SshKey
    -- git@host:path
    | Just url <- Text.stripPrefix "git+" reg
    , not ("://" `Text.isInfixOf` url)
    , (host, path) <- Text.breakOn ":" url
    , not (Text.null path)
    , not (Text.any (== '/') host) =
        Just SshKey
    | otherwise = Nothing

-------------------------------------------------------------------------------

-- | Where services of a scope go on this machine.
data Place = Place
    { place_unit_dir :: FilePath
    , place_state_root :: FilePath
    -- ^ each follower has a directory in it
    }
    deriving (Eq, Show)

-- | The usual ones, given the home of the user running this.
placeOf :: FilePath -> Scope -> Place
placeOf home scope = case scope of
    SystemScope -> Place "/etc/systemd/system" "/var/lib/salmon-follow"
    UserScope -> Place (home </> ".config/systemd/user") (home </> ".local/state/salmon-follow")

data Paths = Paths
    { path_state :: FilePath
    , path_binary :: FilePath
    , path_keys :: [(FollowKey, FilePath)]
    , path_cache :: FilePath
    , path_socket :: FilePath
    , path_status :: FilePath
    , path_binaries :: FilePath
    -- ^ the ones documents named ('follow_switch')
    }
    deriving (Eq, Show)

pathsOf :: Place -> Follower -> Paths
pathsOf place f =
    Paths
        { path_state = d
        , path_binary = d </> "salmon"
        , path_keys = [(k, d </> ("key-" <> show n <> ".pub")) | (k, n) <- zip f.follow_keys [1 :: Int ..]]
        , path_cache = d </> "cache"
        , path_socket = d </> "serve.sock"
        , path_status = d </> "status.json"
        , path_binaries = d </> "binaries"
        }
  where
    d = place.place_state_root </> Text.unpack f.follow_name

unitName :: Follower -> Systemd.UnitTarget
unitName f = "salmon-follow-" <> f.follow_name <> ".service"

{- | The loop's arguments. The socket is for a person at the machine, and
keeps the loop going with no standard input.
-}
serveArgs :: Paths -> Follower -> [Text]
serveArgs p f =
    ["run", "serve", "--follow", f.follow_registry]
        <> concat [["--label", l] | l <- f.follow_labels]
        <> concat [["--follow-key", maybe "" (<> "=") k.key_label <> Text.pack path] | (k, path) <- p.path_keys]
        <> concat [["--follow-base", Text.pack (show n)] | n <- maybeToList f.follow_every]
        <> ["--follow-cache", Text.pack p.path_cache]
        <> ["--listen", Text.pack p.path_socket]
        <> ["--status-sink", Text.pack p.path_status]
        <> concat [["--follow-switch", Text.pack p.path_binaries] | f.follow_switch]

{- | What tells the loop's git where the credential is. The stored login is
only ever read: git's own @store@ helper also erases a login from the file
when the server refuses it once.
-}
credentialEnv :: Follower -> [(Text, Text)]
credentialEnv f = case (f.follow_credential, credentialKind f.follow_registry) of
    (Just path, Just SshKey) ->
        [("GIT_SSH_COMMAND", "ssh -i " <> Text.pack path <> " -o IdentitiesOnly=yes -o BatchMode=yes")]
    (Just path, Just StoredLogin) ->
        [ ("GIT_CONFIG_COUNT", "1")
        , ("GIT_CONFIG_KEY_0", "credential.helper")
        , ("GIT_CONFIG_VALUE_0", "!f() { if [ \"$1\" = get ]; then git credential-store --file=" <> Text.pack path <> " get; fi; }; f")
        ]
    _ -> []

unitConfig :: Place -> Follower -> Systemd.Config
unitConfig place f =
    Systemd.Config (systemdScope f.follow_scope) place.place_unit_dir (unitName f) unit service install
  where
    p = pathsOf place f
    unit =
        Systemd.Unit
            ("salmon following " <> Text.unwords f.follow_labels <> " (from Salmon)")
            (case f.follow_scope of SystemScope -> "network-online.target"; UserScope -> "basic.target")
    service = Systemd.Service Systemd.Simple "root" "root" "0022" start Systemd.OnFailure Systemd.Process (escaped p.path_state) Systemd.noHardening
    -- systemd's own Environment= would do, but every unit is rendered
    -- without one
    start = case credentialEnv f of
        [] -> Systemd.Start (escaped p.path_binary) (map literal (serveArgs p f))
        env -> Systemd.Start "/usr/bin/env" (map literal ([k <> "=" <> v | (k, v) <- env] <> (Text.pack p.path_binary : serveArgs p f)))
    install = Systemd.Install (case f.follow_scope of SystemScope -> "multi-user.target"; UserScope -> "default.target")
    -- what systemd substitutes inside quotes too; it is quoted when rendered
    literal = Text.replace "%" "%%" . Text.replace "$" "$$"
    escaped = Text.unpack . Text.replace "%" "%%" . Text.pack

systemdScope :: Scope -> Systemd.Scope
systemdScope SystemScope = Systemd.System
systemdScope UserScope = Systemd.User

-------------------------------------------------------------------------------

newtype Report = RunSystemd Systemd.Report
    deriving (Show)

{- | The service and its files; the node returned is the look at what it
fetched. A declaration with 'problems' is one node that says so and fails.

The given nodes are done before any of it. The loop applies documents from
the moment it starts, so what must not run beside it goes there rather than
onto the node returned.
-}
followService :: Reporter Report -> [Op] -> Place -> Follower -> Op
followService r before place f
    | why@(_ : _) <- problems f <> placeProblems =
        op "follow-service-refused" nodeps $ \actions ->
            actions
                { help = "refuses to follow a registry as " <> f.follow_name
                , notes = why
                , ref = mkRef "follow-service-refused" key
                , up = throwIO (userError (Text.unpack (Text.intercalate "; " why)))
                }
    | otherwise = waiting place f `inject` service
  where
    key = (place.place_unit_dir, f.follow_name)
    p = pathsOf place f
    cfg = unitConfig place f

    placeProblems =
        ["the directory " <> Text.pack p.path_state <> " has a space in it, which a unit file cannot hold there" | any isSpace p.path_state]
            <> ["the socket " <> Text.pack p.path_socket <> " has a longer path than a unix socket may have" | length p.path_socket > 100]

    -- a systemd that runs units is installed, whatever the distribution
    service :: Op
    service =
        amendNode (\ext -> ext{notes = ext.notes <> ["restarted when " <> Text.pack path <> " changes" | path <- p.path_binary : map snd p.path_keys]}) $
            Systemd.systemdServiceReading
                (p.path_binary : map snd p.path_keys)
                (contramap RunSystemd r)
                ignoreTrack
                (Track $ const $ op "follow-service-files" (deps files) $ \actions -> actions{ref = mkRef "follow-service-files" key})
                cfg

    files :: [Op]
    files =
        binary
            : [keyFile path k `inject` state | (k, path) <- p.path_keys]
                <> [after (credential path) | path <- maybeToList f.follow_credential]

    state :: Op
    state = after (stateDir p.path_state)

    after :: Op -> Op
    after o = foldl inject o before

    binary :: Op
    binary = programCopy f.follow_switch f.follow_program p.path_binary `inject` state

{- | The directory for its owner alone, which 'down' removes with what is in
it: the documents in it say what the machine runs. Made only where there is
nothing (or an empty directory), and claimed by a file in it with its path and
inode; one without that claim is neither used nor removed.

Not 'FS.scratchDir', which never takes a directory that is there, empty or not.
-}
stateDir :: FilePath -> Op
stateDir path =
    op "follow-state" nodeps $ \actions ->
        actions
            { help = "the directory " <> Text.pack path <> ", where the follower keeps its files"
            , notes = ["mode 0700", "run down removes it with what is in it, if salmon made it"]
            , ref = mkRef "follow-state" path
            , check =
                stateOf path >>= \case
                    Ours mode
                        | mode == 0o700 -> pure Success
                        | otherwise -> pure (Failure (Text.pack path <> " is open to others"))
                    Absent -> pure (Failure ("missing: " <> Text.pack path))
                    Empty -> pure (Failure ("not claimed yet: " <> Text.pack path))
                    NotOurs why -> pure (Failure (Text.pack path <> " " <> why))
            , up = do
                stateOf path >>= \case
                    Ours _ -> pure ()
                    NotOurs why -> refuse ("use " <> path <> ": it " <> Text.unpack why)
                    Absent -> createDirectoryIfMissing True path >> claim
                    Empty -> claim
                setFileMode path 0o700
            , down =
                stateOf path >>= \case
                    Ours _ -> removeDirectoryRecursive path
                    NotOurs why -> refuse ("remove " <> path <> ": it " <> Text.unpack why)
                    Absent -> pure ()
                    Empty -> pure ()
            }
  where
    refuse what = throwIO (userError ("refusing to " <> what))
    claim = do
        st <- getSymbolicLinkStatus path
        StatusSink.writeAtomically (path </> claimFile) (LByteString.fromStrict (Text.encodeUtf8 (claimOf path (fileID st))))

data StateDir = Absent | Empty | Ours FileMode | NotOurs Text

claimFile :: FilePath
claimFile = ".salmon-follow"

claimOf :: FilePath -> FileID -> Text
claimOf path inode = Text.unlines ["salmon made this directory, and removes it", Text.pack path, Text.pack (show inode)]

stateOf :: FilePath -> IO StateDir
stateOf path =
    try (getSymbolicLinkStatus path) >>= \case
        Left e
            | isDoesNotExistError e -> pure Absent
            | otherwise -> throwIO e
        Right st
            | not (isDirectory st) -> pure (NotOurs "is not a directory")
            | otherwise -> do
                claimed <- try (ByteString.readFile (path </> claimFile))
                case claimed of
                    Right b
                        | b == Text.encodeUtf8 (claimOf path (fileID st)) -> pure (Ours (fileMode st .&. 0o777))
                        | otherwise -> pure (NotOurs "has the claim of another directory")
                    Left (_ :: IOException) -> do
                        inside <- listDirectory path
                        pure (if null inside then Empty else NotOurs "was not made by salmon")

{- | A public key, written from the directive. No digest of it in the notes,
unlike other files: a key replaced in the declaration of a running @serve@
shows at this node's next check.
-}
keyFile :: FilePath -> FollowKey -> Op
keyFile path k =
    op "follow-key" nodeps $ \actions ->
        actions
            { help = "the public key at " <> Text.pack path <> ", which signed documents are verified against"
            , notes = [maybe "speaks for any label" ("speaks only for the label " <>) k.key_label]
            , ref = mkRef "follow-key" path
            , check = FS.checkFileContents contents
            , up = StatusSink.writeAtomically path (LByteString.fromStrict (Text.encodeUtf8 text))
            , down = removeIfThere path
            }
  where
    text = k.key_public <> "\n"
    contents = FS.FileContents path text

-- | Looks, each time, and changes nothing.
credential :: FilePath -> Op
credential path =
    op "follow-credential" nodeps $ \actions ->
        actions
            { help = "the registry's credential is at " <> Text.pack path <> ", closed to others"
            , notes = ["its contents are git's business: they are not read here"]
            , ref = mkRef "follow-credential" path
            , check = maybe Success Failure <$> wrong
            , up = wrong >>= maybe (pure ()) (throwIO . userError . Text.unpack)
            }
  where
    wrong :: IO (Maybe Text)
    wrong = do
        there <- doesFileExist path
        if not there
            then pure (Just ("the registry's credential is not there: put it at " <> Text.pack path <> " on this machine, readable by its owner only, and run this again"))
            else do
                mode <- fileMode <$> getFileStatus path
                pure $
                    if mode .&. 0o077 /= 0
                        then Just ("the registry's credential at " <> Text.pack path <> " can be read by others: chmod 600 it")
                        else Nothing

{- | The binary the service runs. The new one has to answer @run serve
--help@ under another name before it replaces the old one, and to know
@--follow-switch@ if the service is started with it.
-}
programCopy :: Bool -> Program -> FilePath -> Op
programCopy switches program path =
    op "follow-binary" nodeps $ \actions ->
        actions
            { help = "the salmon binary the service runs, at " <> Text.pack path
            , notes = ["a copy of " <> source, "replaced only by one that answers run serve --help here"]
            , ref = mkRef "follow-binary" path
            , check = do
                from <- programPath program
                there <- (,) <$> doesFileExist from <*> doesFileExist path
                case there of
                    (False, _) -> pure (Failure ("there is no " <> Text.pack from))
                    (_, False) -> pure (Failure "not there yet")
                    _ -> (\same -> if same then Success else Failure "another binary is declared") <$> sameBytes from path
            , up = do
                from <- programPath program
                let new = path <.> "new"
                flip finally (removeIfThere new) $ do
                    copyFile from new
                    setFileMode new 0o755
                    serves <- try (Binary.execDetached (proc new ["run", "serve", "--help"]))
                    case serves of
                        Right said
                            | switches && not ("--follow-switch" `ByteString.isInfixOf` said) ->
                                throwIO (userError "the binary to follow with is too old to let a document name another one (it has no --follow-switch); nothing was replaced")
                            | otherwise -> pure ()
                        Left (e :: Binary.CommandFailed) ->
                            throwIO (userError ("the binary to follow with does not run here, or has no `run serve`; nothing was replaced. " <> take 600 (show e)))
                    renameFile new path
            , down = removeIfThere path
            }
  where
    source = case program of
        ThisBinary -> "the binary that installs it"
        Beside name -> name <> ", beside the binary that installs it"
        AtPath p -> Text.pack p

programPath :: Program -> IO FilePath
programPath program = case program of
    ThisBinary -> self
    Beside name -> (\s -> takeDirectory s </> Text.unpack name) <$> self
    AtPath p -> pure p
  where
    self = readSymbolicLink "/proc/self/exe"

-- | Whether two files hold the same bytes, a piece at a time.
sameBytes :: FilePath -> FilePath -> IO Bool
sameBytes a b = withBinaryFile a ReadMode $ \ha -> withBinaryFile b ReadMode $ \hb ->
    let go = do
            x <- ByteString.hGet ha 65536
            y <- ByteString.hGet hb 65536
            case () of
                _
                    | x /= y -> pure False
                    | ByteString.null x -> pure True
                    | otherwise -> go
     in go

removeIfThere :: FilePath -> IO ()
removeIfThere path = do
    there <- doesFileExist path
    when there (removeFile path)

-------------------------------------------------------------------------------

{- | Whether the service does its job, asked each time and changing nothing:
'judge' of what systemd says of the unit and of the loop's own status
document. Says what it found in the node's log, which a remote run shows.

It fails when the service stops, or when a label still has no document at the
end of the wait. The service is then left installed, still trying.
-}
waiting :: Place -> Follower -> Op
waiting place f =
    op "follow-service" nodeps $ \actions ->
        actions
            { help = "this machine follows " <> f.follow_registry <> " as " <> unit <> ", for " <> Text.unwords f.follow_labels
            , notes =
                [ "the loop: salmon " <> Text.unwords (serveArgs p f)
                , if follow_wait f == 0
                    then "waits for the service to run, not for a document"
                    else "waits up to " <> Text.pack (show f.follow_wait) <> "s for the service to run and a document per label"
                , "run down removes the service and its directory; what the documents made stays"
                ]
            , ref = nodeRef
            , up = do
                began <- getMonotonicTime
                go began
            }
  where
    p = pathsOf place f
    unit = unitName f
    nodeRef = mkRef "follow-service" (place.place_unit_dir, f.follow_name)
    -- the loop writes its first status within ten seconds
    patience = fromIntegral (max 20 f.follow_wait) :: Double

    go began = do
        shown <- showUnit
        status <- readStatus
        now <- getMonotonicTime
        case judge (f.follow_wait > 0) f.follow_labels shown status of
            Running docs ->
                do
                    NodeLog.say nodeRef $
                        unit <> " runs" <> case docs of
                            [] -> ""
                            _ -> " and follows " <> Text.intercalate ", " [l <> " (document " <> d <> ")" | (l, d) <- docs]
                    lingers <- if f.follow_scope == UserScope then userLingers else pure True
                    unless lingers $
                        NodeLog.say nodeRef "it stops when this user's last session ends, and does not start at boot: loginctl enable-linger changes that"
            Stopped why -> do
                said <- journal id
                throwIO (userError (Text.unpack (unit <> " does not run: " <> why <> said)))
            NotYet why
                | now - began < patience -> threadDelay 500000 >> go began
                | otherwise -> do
                    -- what went wrong, not how long until the next round
                    said <- journal followLines
                    throwIO (userError (Text.unpack (unit <> " is installed and keeps trying, but after " <> Text.pack (show (round patience :: Int)) <> "s " <> why <> said)))

    showUnit = do
        (_, out, _) <-
            readCreateProcessWithExitCode
                (proc "env" (["TZ=UTC", "LC_ALL=C", "systemctl"] <> scopeArgs <> ["show", Text.unpack unit, "--timestamp=us+utc", "--property=ActiveState", "--property=Result", "--property=InactiveExitTimestamp"]))
                ""
        pure (Text.lines (decoded out))

    -- no answer is no complaint
    userLingers :: IO Bool
    userLingers = do
        r <- try (readCreateProcessWithExitCode (proc "sh" ["-c", "loginctl show-user \"$(id -un)\" --property=Linger --value"]) "")
        pure $ case r of
            Right (ExitSuccess, out, _) -> Text.strip (decoded out) /= "no"
            Right _ -> True
            Left (_ :: IOException) -> True

    readStatus :: IO (Maybe StatusSink.Document)
    readStatus = do
        bytes <- try (ByteString.readFile p.path_status)
        pure $ case bytes of
            Left (_ :: IOException) -> Nothing
            Right b -> either (const Nothing) Just (eitherDecode (LByteString.fromStrict b))

    -- the last of what it printed since it started, for a person
    journal :: ([Text] -> [Text]) -> IO Text
    journal wanted = do
        r <- try (readCreateProcessWithExitCode (proc "journalctl" (scopeArgs <> ["-u", Text.unpack unit, "-n", "200", "-o", "cat", "--no-pager"])) "")
        pure $ case r of
            Right (ExitSuccess, out, _)
                | ls@(_ : _) <- lastOf 4 (wanted (Text.lines (decoded out))) -> ". Its last words: " <> Text.takeEnd 1200 (Text.intercalate " | " ls)
            Right _ -> look
            Left (_ :: IOException) -> look
    look = ". See journalctl " <> Text.pack (unwords scopeArgs) <> " -u " <> unit
    lastOf n xs = drop (length xs - n) xs
    scopeArgs = Systemd.scopeArgs (systemdScope f.follow_scope)
    decoded = Text.decodeUtf8With TextError.lenientDecode

{- | What the fetcher said, out of all the loop did: its own lines, and the
reasons under one that ends with a colon (a document refused).
-}
followLines :: [Text] -> [Text]
followLines = go False
  where
    go _ [] = []
    go reasons (l : ls)
        | "follow: " `Text.isPrefixOf` l =
            if "failed round(s) in a row" `Text.isInfixOf` l then go False ls else l : go (":" `Text.isSuffixOf` l) ls
        | reasons = l : go False ls
        | otherwise = go False ls

data Verdict
    = -- | the labels asked for and their documents
      Running [(Text, Text)]
    | NotYet Text
    | Stopped Text
    deriving (Eq, Show)

{- | From @systemctl show@ and the loop's status document, if there is one.
A document written before the unit started is an earlier process's. Labels
are looked at only when documents are waited for.
-}
judge :: Bool -> [Text] -> [Text] -> Maybe StatusSink.Document -> Verdict
judge documents labels shown status = case property "ActiveState" of
    Just "active" -> case (Systemd.unitStarted shown, status) of
        (Nothing, _) -> NotYet "systemd did not say when it started"
        (Just started, Just doc)
            | utcTimeToPOSIXSeconds doc.docWritten > started -> loop doc
        _ -> NotYet "it had not said how it is"
    Just state
        | state `elem` ["activating", "deactivating", "reloading"] -> NotYet ("it was " <> state)
        | otherwise -> Stopped (state <> maybe "" (\w -> " (" <> w <> ")") (property "Result"))
    Nothing -> NotYet "systemd did not say how it is"
  where
    loop :: StatusSink.Document -> Verdict
    loop doc
        | not documents = Running []
        | doc.docMode == "replay" = NotYet "its registry had not answered: it applied the documents it had kept"
        | not (null missing) = NotYet ("it had no document for " <> Text.unwords missing)
        | otherwise = Running [(l, d) | l <- labels, Just d <- [lookup l fetched]]
      where
        fetched = [(a.appliedDocLabel, a.appliedDocId) | a <- doc.docLabels]
        missing = [l | l <- labels, l `notElem` map fst fetched]
    property name =
        case [Text.strip (Text.drop 1 v) | l <- shown, let (k, v) = Text.breakOn "=" l, k == name] of
            (x : _) | not (Text.null x) -> Just x
            _ -> Nothing
