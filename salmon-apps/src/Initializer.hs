{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

{- | @salmon-init-locally@: the salmon setup of a machine
("SreBox.Initialize"), this one or, with @--remote USER\@HOST@, another
reached over ssh ("SreBox.RemoteBootstrap").

Either way the directive is computed here, so the files it needs are read
here; a remote machine is handed the directive a local run would have.

With @--follow REGISTRY@ the machine then follows a registry by itself: a
systemd service running @run serve --follow@, with this binary or another
salmon one ("SreBox.FollowService").

@bootstrap@ is @config@ and @run up@ in one command, with reports for a person.

= What a document can declare

A machine that follows with this very binary reads 'Directive's: the setup, or
@{"recipes": ...}@, which is files, services, containers and web names as data
("SreBox.Recipes"). A document is looked at whole before any of it is declared
('documentProblems'), and @check FILE@ asks the same of a file before it is
published.
-}
module Initializer (
    main,
    Command (..),
    Seed (..),
    RemoteSeed (..),
    FollowSeed (..),
    Spec (..),
    Directive (..),
    configure,
    program,
    directiveProgram,
    documentProblems,
    checkDocument,
    binaryName,
) where

import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), eitherDecode, object, withObject, (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (JSONPathElement (..), Parser, parseEither, (<?>))
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isAsciiLower, isDigit)
import Data.Functor.Identity (runIdentity)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import GHC.Generics (Generic)
import Options.Applicative (ReadM, argument, auto, command, eitherReader, flag', fullDesc, header, helper, info, long, many, metavar, option, optional, progDesc, str, strOption, subparser, switch, (<**>), (<|>))
import qualified Options.Applicative
import Options.Generic (ParseRecord (..))
import System.Directory (getHomeDirectory, makeAbsolute)
import System.Exit (exitFailure)
import System.FilePath (takeFileName)
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, stderr, stdout)

import qualified Salmon.Actions.Follow.Registry as Registry
import qualified Salmon.Actions.Follow.Signature as Signature
import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Serve as Serve
import qualified Salmon.Actions.UpDown as UpDown
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension (Extension (..), Op, Track')
import qualified Salmon.Builtin.NodeLog as NodeLog
import qualified Salmon.Builtin.Nodes.Bootstrap as Bootstrap
import Salmon.Builtin.Nodes.Debian.Package (packagesKeptTrack)
import qualified Salmon.Builtin.Nodes.Self as Self
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..), run)
import Salmon.Reporter (Reporter, ReporterM (..), reportPrint, silent)
import Salmon.Reporter.Tagged (reportNodeLogText)
import Salmon.Reporter.UpDownText (renderReport)

import qualified SreBox.FollowService as FollowService
import qualified SreBox.Initialize as Initialize
import qualified SreBox.Recipes as Recipes
import qualified SreBox.RemoteBootstrap as Remote

main :: IO ()
main = do
    let desc = fullDesc <> progDesc "Runs the salmon setup (sudoers, salmon user/group, an authorized key) on this machine or, over ssh, on another" <> header "for Salmon"
    let opts = info parseRecord desc
    cmd <- CLI.parseCommandLine opts
    home <- getHomeDirectory
    case cmd of
        Usual usual ->
            CLI.execCommandOrSeedHooked
                CLI.defaultServeHooks{CLI.hookDocument = Just documentProblems}
                Serve.reportText
                reportPrint
                []
                (Configure (fmap SetUp . gen configure))
                (if asksJson usual then directiveProgramWith silent silent home else directiveProgram home)
                usual
        BootstrapNow seed -> bootstrapNow home seed
        CheckDocument path -> do
            bytes <- LByteString.readFile path
            case checkDocument bytes of
                Right said -> Text.putStrLn said
                Left why -> do
                    hPutStrLn stderr (path <> ": a machine would refuse this document, and keep the one before")
                    mapM_ (Text.hPutStrLn stderr) why
                    exitFailure

data Command
    = -- | what every salmon binary has
      Usual (CLI.Command Seed)
    | BootstrapNow Seed
    | CheckDocument FilePath

instance ParseRecord Command where
    parseRecord = (usual <|> now <|> looks) <**> helper
      where
        usual = Usual <$> parseRecord
        now =
            subparser $
                command "bootstrap" (info (BootstrapNow <$> parseRecord) (progDesc "Does it: config and run up in one command. Exits 0 when all of it worked."))
        looks =
            subparser $
                command "check" (info (CheckDocument <$> argument str (metavar "FILE") <**> helper) (progDesc "Reads a document before it is published (and signed), as a machine that follows with this binary would. Changes nothing."))

{- | Under @--json@ standard output is the reports and nothing else: a
command that fails is quoted in its node's report anyway. It is also what a
remote run is read through.
-}
asksJson :: CLI.Command Seed -> Bool
asksJson cmd = case cmd of
    CLI.Run (CLI.RunUp _ _ CLI.ReportJson _ _ _ _) -> True
    CLI.Run (CLI.RunDown _ _ CLI.ReportJson) -> True
    _ -> False

bootstrapNow :: FilePath -> Seed -> IO ()
bootstrapNow home seed = do
    hSetBuffering stdout LineBuffering
    spec <- gen configure seed
    ok <-
        NodeLog.withSink (reportNodeLogText stdout) $
            UpDown.upTree lines' (pure . runIdentity) (run (programWith silent progress home) spec)
    Text.putStrLn (if ok then "bootstrap: done" else "bootstrap: FAILED, see the lines marked failed above")
    if ok then pure () else exitFailure
  where
    -- a failed remote call quotes all the target said, which was told already
    lines' = ReporterM $ Text.putStrLn . shortened . renderReport
    shortened t = if Text.length t > 600 then Text.take 600 t <> " ..." else t
    progress = ReporterM $ maybe (pure ()) Text.putStrLn . Remote.describeReport

-------------------------------------------------------------------------------

data Seed = Seed
    { authorizedKeyFile :: Maybe FilePath
    , remoteSeed :: Maybe RemoteSeed
    , followSeed :: Maybe FollowSeed
    }
    deriving (Eq, Show, Generic)

data RemoteSeed = RemoteSeed
    { remoteLogin :: (Text, Text)
    , remoteIdentity :: Maybe FilePath
    , remoteKnownHosts :: Maybe FilePath
    , remoteSshOptions :: [(Text, Text)]
    , remoteBinaries :: Maybe FilePath
    }
    deriving (Eq, Show, Generic)

-- | What @--follow@ and its options say.
data FollowSeed = FollowSeed
    { followRegistry :: Text
    , followLabels :: [Text]
    , followKeyFiles :: [Text]
    -- ^ as @run serve --follow-key@ takes them
    , followUnsigned :: Bool
    , followBinary :: Maybe FollowBinary
    , followName :: Maybe Text
    , followCredential :: Maybe FilePath
    , followEvery :: Maybe Int
    , followWait :: Int
    , followSwitches :: Bool
    -- ^ let a signed document name the binary that applies it
    , followMode :: FollowMode
    }
    deriving (Eq, Show, Generic)

data FollowBinary = FollowFile FilePath | FollowManifest FilePath
    deriving (Eq, Show, Generic)

data FollowMode
    = -- | the machine's setup, then a system service
      SetupThenFollow
    | -- | a system service, and nothing of the setup
      OnlyFollow
    | -- | a service of the user, and nothing of the setup, which needs root
      OnlyFollowAsUser
    deriving (Eq, Show, Generic)

instance FromJSON FollowSeed
instance ToJSON FollowSeed
instance FromJSON FollowBinary
instance ToJSON FollowBinary
instance FromJSON FollowMode
instance ToJSON FollowMode
instance FromJSON Seed
instance ToJSON Seed
instance FromJSON RemoteSeed
instance ToJSON RemoteSeed

instance ParseRecord Seed where
    parseRecord =
        build <**> helper
      where
        build =
            Seed
                <$> optional
                    ( strOption
                        ( long "authorized-key-file"
                            <> Options.Applicative.help "path to an SSH public key to authorize for the salmon user"
                        )
                    )
                <*> optional remoteP
                <*> optional followP

followP :: Options.Applicative.Parser FollowSeed
followP =
    FollowSeed
        <$> strOption (long "follow" <> metavar "REGISTRY" <> Options.Applicative.help "then have the machine follow this registry by itself, as a systemd service: a directory there, git+URL, https://URL, dns:ZONE, s3:// or gs:// (as run serve --follow)")
        <*> many (strOption (long "label" <> metavar "LABEL" <> Options.Applicative.help "with --follow: a label whose document the machine applies (repeatable, at least one)"))
        <*> many (strOption (long "follow-key" <> metavar "[LABEL=]FILE" <> Options.Applicative.help "with --follow: the public key (FILE.pub of salmon-fleet keygen) the documents must be signed by. Read here and sent; a private key is refused (repeatable)"))
        <*> switch (long "follow-unsigned" <> Options.Applicative.help "with --follow and no key: apply documents nobody signed")
        <*> optional
            ( FollowFile <$> strOption (long "follow-binary" <> metavar "FILE" <> Options.Applicative.help "with --follow: the salmon binary that follows, built for that machine (default: this one)")
                <|> FollowManifest <$> strOption (long "follow-binaries" <> metavar "MANIFEST" <> Options.Applicative.help "with --follow: the same, from a JSON file naming its builds per architecture; needs --follow-name")
            )
        <*> optional (strOption (long "follow-name" <> metavar "NAME" <> Options.Applicative.help "with --follow: the service is salmon-follow-NAME (default: the name of the binary that follows, without salmon-)"))
        <*> optional (strOption (long "follow-credential" <> metavar "PATH" <> Options.Applicative.help "with --follow git+...: a file already on that machine, which git logs in with: an ssh key, or a line https://USER:TOKEN@HOST"))
        <*> optional (option auto (long "follow-every" <> metavar "SECONDS" <> Options.Applicative.help "with --follow: between two looks at the registry (default 30)"))
        <*> option auto (long "follow-wait" <> metavar "SECONDS" <> Options.Applicative.value 60 <> Options.Applicative.showDefault <> Options.Applicative.help "with --follow: how long to wait for a first document per label before saying that it failed; 0 waits for none")
        <*> switch (long "follow-switch" <> Options.Applicative.help "with --follow and a --follow-key: let a signed document name the binary that applies it, fetched and checked by the machine (salmon-fleet sign --binary)")
        <*> ( flag' OnlyFollow (long "follow-only" <> Options.Applicative.help "with --follow: leave out the salmon setup")
                <|> flag' OnlyFollowAsUser (long "follow-as-user" <> Options.Applicative.help "with --follow: a service of the login, without root or sudo; leaves out the salmon setup")
                <|> pure SetupThenFollow
            )

remoteP :: Options.Applicative.Parser RemoteSeed
remoteP =
    RemoteSeed
        <$> option (reading Remote.parseLogin) (long "remote" <> metavar "USER@HOST" <> Options.Applicative.help "set up this machine instead, over ssh, as a login with passwordless sudo")
        <*> optional (strOption (long "identity" <> metavar "FILE" <> Options.Applicative.help "with --remote: the private key to log in with (default: what ssh would use)"))
        <*> optional (strOption (long "known-hosts" <> metavar "FILE" <> Options.Applicative.help "with --remote: a known-hosts file of its own; a host not in it yet is accepted and added"))
        <*> many (option (reading Remote.parseSshOption) (long "ssh-option" <> metavar "KEY=VALUE" <> Options.Applicative.help "with --remote: an ssh_config option, e.g. Port=2222 (repeatable)"))
        <*> optional (strOption (long "binaries" <> metavar "MANIFEST" <> Options.Applicative.help "with --remote: a JSON file naming this binary's builds per architecture (default: send this very binary, to a machine of this one's architecture)"))

reading :: (Text -> Either Text a) -> ReadM a
reading parse = eitherReader (either (Left . Text.unpack) Right . parse . Text.pack)

-------------------------------------------------------------------------------

data Spec = Spec
    { authorizedKey :: Maybe Text
    , remote :: Maybe Remote.Destination
    -- ^ 'Nothing' is this machine
    , setup :: Bool
    , follow :: Maybe FollowService.Follower
    , followedWith :: Maybe (Text, Bootstrap.Binaries)
    -- ^ with a 'remote': the binary to deliver for 'follow', when it is another one
    }
    deriving (Eq, Show, Generic)

instance FromJSON Spec where
    parseJSON = withObject "Spec" $ \o ->
        Spec
            <$> o .:? "authorizedKey"
            <*> o .:? "remote"
            <*> o .:? "setup" .!= True
            <*> o .:? "follow"
            <*> o .:? "followedWith"

-- | A directive that says nothing of what came later is what it was before.
instance ToJSON Spec where
    toJSON spec =
        object $
            ["authorizedKey" .= spec.authorizedKey]
                <> ["remote" .= d | Just d <- [spec.remote]]
                <> ["setup" .= False | not spec.setup]
                <> ["follow" .= f | Just f <- [spec.follow]]
                <> ["followedWith" .= b | Just b <- [spec.followedWith]]

-------------------------------------------------------------------------------

-- | What this binary is told to do: by its command line the first only.
data Directive
    = SetUp Spec
    | Run Recipes.Recipes
    deriving (Eq, Show)

-- | The first is the bare 'Spec', byte for byte what it was.
instance ToJSON Directive where
    toJSON (SetUp spec) = toJSON spec
    toJSON (Run r) = object ["recipes" .= r]

{- | With @recipes@ there is nothing else, and an unknown name beside them is
refused. A setup is read as it always was, but for a misspelt @recipes@: any
object is a setup, and an unknown one would be the salmon user, made by a typo.
-}
instance FromJSON Directive where
    parseJSON v = case v of
        Object o
            | KeyMap.member "recipes" o -> only_ ["recipes"] o >> (Run <$> o .: "recipes")
            | otherwise -> only_ ["authorizedKey", "remote", "setup", "follow", "followedWith"] o >> (SetUp <$> parseJSON v)
        _ -> SetUp <$> parseJSON v
      where
        only_ :: [Key.Key] -> KeyMap.KeyMap Value -> Parser ()
        only_ known o = case filter (`notElem` known) (KeyMap.keys o) of
            [] -> pure ()
            (k : _) -> fail ("a directive has either recipes, or the machine's setup (authorizedKey, setup, follow), and not this") <?> Key k

directiveProgram :: FilePath -> Track' Directive
directiveProgram = directiveProgramWith reportPrint reportPrint

directiveProgramWith :: (forall a. (Show a) => Reporter a) -> Reporter Remote.Report -> FilePath -> Track' Directive
directiveProgramWith r rRemote home = Track $ \directive -> case directive of
    SetUp spec -> run (programWith r rRemote home) spec
    Run recipes -> Recipes.recipes r recipes

{- | Everything wrong with a document, as this binary reads it, with the path
of the field. What two entries cannot both have is wrong too: applied one
after the other, each would undo the other's.
-}
documentProblems :: Follow.Document -> [Text]
documentProblems doc = [why | Left why <- entries] <> ["in " <> doc.docId <> ", taken together: " <> why | why <- Recipes.clashes [r | Right (Just r) <- entries], length [() | Right (Just _) <- entries] > 1]
  where
    entries = zipWith entry [0 :: Int ..] doc.docSeeds
    entry :: Int -> Follow.Entry -> Either Text (Maybe Recipes.Recipes)
    entry n e = case e of
        Follow.SeedDirective v ->
            case parseEither (\x -> parseJSON x <?> Key "directive" <?> Index n <?> Key "seeds") v of
                Left why -> Left (Text.pack why)
                Right (Run r) -> Right (Just r)
                Right (SetUp _) -> Right Nothing
        Follow.SeedWords ws -> case Options.Applicative.execParserPure Options.Applicative.defaultPrefs (info (parseRecord :: Options.Applicative.Parser Seed) mempty) ws of
            Options.Applicative.Success _ -> Right Nothing
            Options.Applicative.Failure _ -> Left ("Error in $.seeds[" <> Text.pack (show n) <> "].seed: not the options of " <> binaryName <> " config")
            Options.Applicative.CompletionInvoked _ -> Right Nothing

-- | The answer of @check@.
checkDocument :: LByteString.ByteString -> Either [Text] Text
checkDocument bytes = case eitherDecode bytes of
    Left why -> Left [Text.pack why]
    Right doc -> case documentProblems doc of
        [] -> Right (doc.docId <> ": fine, " <> Text.pack (show (length doc.docSeeds)) <> " entr" <> (if length doc.docSeeds == 1 then "y" else "ies"))
        why -> Left why

-------------------------------------------------------------------------------

-- | What the binary is called on a remote machine.
binaryName :: Text
binaryName = "salmon-init-locally"

-- | Given the home directory of whoever runs this, which a user's service goes under.
program :: FilePath -> Track' Spec
program = programWith reportPrint reportPrint

-- | With what the local setup's commands, and the remote steps, report to.
programWith :: (forall a. (Show a) => Reporter a) -> Reporter Remote.Report -> FilePath -> Track' Spec
programWith r rRemote home = packagesKeptTrack (Track go)
  where
    go spec = case spec.remote of
        Nothing -> local home spec
        Just d -> Remote.runThereWith (options spec) rRemote binaryName d (Track (local "~")) (there spec)

    -- nothing of this machine's
    there spec = spec{remote = Nothing, followedWith = Nothing}

    options spec =
        Remote.Options
            { Remote.there_as_root = maybe True ((== FollowService.SystemScope) . FollowService.follow_scope) spec.follow
            , Remote.there_binaries = maybe [] pure spec.followedWith
            , -- the setup stays, as it always has
              Remote.there_down = (there spec){setup = False, authorizedKey = Nothing} <$ spec.follow
            , Remote.there_before = []
            }

    local :: FilePath -> Spec -> Op
    local at spec = case spec.follow of
        Nothing -> machine
        Just f -> FollowService.followService r [machine | spec.setup] (FollowService.placeOf at f.follow_scope) f
      where
        machine = Initialize.initialize r spec.authorizedKey

configure :: Configure IO Seed Spec
configure = Configure $ \seed -> do
    mbKey <- traverse readKeyFile seed.authorizedKeyFile
    let isSetup = maybe True ((== SetupThenFollow) . followMode) seed.followSeed
    when (isJust mbKey && not isSetup) $
        fail "--authorized-key-file is for the salmon setup, which --follow-only and --follow-as-user leave out"
    destination <- traverse place seed.remoteSeed
    following <- traverse (follower (isJust destination)) seed.followSeed
    pure (Spec mbKey destination isSetup (fst <$> following) (snd =<< following))
  where
    follower :: Bool -> FollowSeed -> IO (FollowService.Follower, Maybe (Text, Bootstrap.Binaries))
    follower elsewhere f = do
        keys <- traverse readFollowKey f.followKeyFiles
        registry <- case Registry.parseAddress f.followRegistry of
            Right (Registry.Directory dir) | not elsewhere -> Text.pack <$> makeAbsolute dir
            _ -> pure f.followRegistry
        (binary, delivered, called) <- case f.followBinary of
            Nothing -> pure (FollowService.ThisBinary, Nothing, Just binaryName)
            Just (FollowFile path) -> do
                abspath <- makeAbsolute path
                let name = Text.pack (takeFileName path)
                pure $
                    if elsewhere
                        then (FollowService.Beside (Remote.deliveredBeside name), Just (name, Bootstrap.ThisPlatformOnly (Self.SelfPath abspath)), Just name)
                        else (FollowService.AtPath abspath, Nothing, Just name)
            Just (FollowManifest path) -> do
                manifest <- (`Bootstrap.FromManifest` Nothing) <$> makeAbsolute path
                name <- maybe (fail "--follow-binaries needs --follow-name") pure f.followName
                if elsewhere
                    then pure (FollowService.Beside (Remote.deliveredBeside name), Just (name, manifest), Nothing)
                    else do
                        chosen <- either (fail . Text.unpack) pure =<< Bootstrap.choose manifest Bootstrap.localPlatform
                        pure (FollowService.AtPath chosen.chosenPath, Nothing, Nothing)
        credential <- if elsewhere then pure f.followCredential else traverse makeAbsolute f.followCredential
        let declared =
                FollowService.Follower
                    { FollowService.follow_name = fromMaybe (maybe "" serviceName called) f.followName
                    , FollowService.follow_scope = if f.followMode == OnlyFollowAsUser then FollowService.UserScope else FollowService.SystemScope
                    , FollowService.follow_program = binary
                    , FollowService.follow_registry = registry
                    , FollowService.follow_labels = f.followLabels
                    , FollowService.follow_keys = keys
                    , FollowService.follow_unsigned = f.followUnsigned
                    , FollowService.follow_credential = credential
                    , FollowService.follow_every = f.followEvery
                    , FollowService.follow_wait = f.followWait
                    , FollowService.follow_switch = f.followSwitches
                    }
            wrong = FollowService.problems declared
        unless (null wrong) $ fail ("--follow: " <> Text.unpack (Text.intercalate "; " wrong))
        pure (declared, delivered)

    serviceName :: Text -> Text
    serviceName name =
        Text.dropWhile (`elem` ("-_" :: String)) . Text.map (\c -> if isAsciiLower c || isDigit c || c == '_' then c else '-') . Text.toLower $
            fromMaybe name (Text.stripPrefix "salmon-" name)

    readFollowKey :: Text -> IO FollowService.FollowKey
    readFollowKey spec = do
        (label, path) <- either (fail . Text.unpack) pure (Signature.parseKeySpec spec)
        text <- Text.readFile path
        either (\why -> fail (path <> ": " <> Text.unpack why)) (pure . FollowService.FollowKey (Follow.labelText <$> label)) (FollowService.publicKeyOf text)

    readKeyFile :: FilePath -> IO Text
    readKeyFile path =
        either (\why -> fail (path <> ": " <> Text.unpack why)) pure . Initialize.publicKeyLine =<< Text.readFile path

    place :: RemoteSeed -> IO Remote.Destination
    place seed = do
        identity <- traverse makeAbsolute seed.remoteIdentity
        knownHosts <- traverse makeAbsolute seed.remoteKnownHosts
        binaries <- case seed.remoteBinaries of
            Just manifest -> (`Bootstrap.FromManifest` Nothing) <$> makeAbsolute manifest
            Nothing -> Bootstrap.ThisPlatformOnly <$> Self.readSelfPath_linux
        pure
            (Remote.destination seed.remoteLogin binaries)
                { Remote.dest_identity = identity
                , Remote.dest_known_hosts = knownHosts
                , Remote.dest_ssh_options = seed.remoteSshOptions
                }
