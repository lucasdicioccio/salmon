{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

{- | "SreBox.Experiments" as a binary, for a laptop: many experiments on the
internet through one tunnel, behind one sign-in. No root.

> salmon-publish key                                    # once: for the server's declaration
> salmon-publish laptop up                              # once: with the file the server gives
> salmon-publish add demo --image docker.io/traefik/whoami --port 80
> salmon-publish add notes --local-port 3000
> salmon-publish list
> salmon-publish remove demo

The commands above apply at once. @config@ and @run@ are every salmon
binary's, for looking before applying:

> salmon-publish config add demo --image docker.io/traefik/whoami --port 80 | salmon-publish run tree
-}
module Publish (
    main,
    Command (..),
    Seed (..),
    Spec (..),
    parser,
    program,
    replaces,
) where

import Control.Applicative ((<|>))
import Control.Exception (bracket)
import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.ByteString.Lazy.Char8 as LC8
import Data.Functor.Identity (Identity, runIdentity)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hLock)
import Options.Applicative (Parser, argument, auto, command, fullDesc, header, helper, info, long, many, metavar, option, optional, progDesc, showDefault, str, strOption, subparser, switch, value, (<**>))
import qualified Options.Applicative as Options
import Options.Generic (ParseRecord (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, getHomeDirectory, makeAbsolute, removeFile)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.IO (hClose, hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadWrite), defaultFileFlags, fdToHandle, openFd)
import System.Process (proc)
import System.Process.ByteString (readCreateProcessWithExitCode)

import qualified Salmon.Actions.UpDown as UpDown
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter, ReporterM (..), reportPrint, silent)

import SreBox.Experiments
import SreBox.Experiments.Names (Access (..))
import SreBox.TunnelJoin (JoinDoc (..), renderJoin)

-------------------------------------------------------------------------------

data Command
    = -- | what one declares; applied at once
      Now Bool FilePath' Seed
    | Remove Bool FilePath' Text
    | LaptopDown Bool FilePath'
    | List FilePath' Bool
    | Key FilePath' (Maybe Text)
    | Standard (CLI.Command Seed')
    deriving (Show)

-- | The laptop's file, when not the usual one.
type FilePath' = Maybe FilePath

data Seed
    = SeedLaptop
    | SeedAdd Text Access AddSource
    deriving (Eq, Show)

-- | A 'Seed' and the laptop's file, for @config@.
data Seed' = Seed' FilePath' Seed
    deriving (Eq, Show)

data AddSource
    = AddImage Image
    | AddLocalPort Int
    deriving (Eq, Show)

-- | What @run@ reads.
data Spec
    = SpecLaptop Laptop
    | SpecExperiment Laptop Experiment
    deriving (Eq, Show)

instance ToJSON Spec where
    toJSON (SpecLaptop l) = Aeson.object ["laptop" .= l]
    toJSON (SpecExperiment l e) = Aeson.object ["laptop" .= l, "experiment" .= e]

instance FromJSON Spec where
    parseJSON = Aeson.withObject "directive" $ \o -> do
        l <- o .: "laptop"
        maybe (SpecLaptop l) (SpecExperiment l) <$> o .:? "experiment"

instance ParseRecord Seed' where
    parseRecord =
        subparser
            ( command "laptop" (info (Seed' <$> configFile <*> pure SeedLaptop) (progDesc "the gateway and the tunnel"))
                <> command "add" (info (Seed' <$> configFile <*> addParser) (progDesc "one experiment"))
            )
            <**> helper

parser :: Parser Command
parser = direct <|> (Standard <$> parseRecord)
  where
    direct =
        subparser $
            mconcat
                [ command "add" (info (Now <$> verbose <*> configFile <*> addParser <**> helper) (progDesc "publish an experiment, or change it"))
                , command "remove" (info (Remove <$> verbose <*> configFile <*> nameArgument <**> helper) (progDesc "take an experiment away"))
                , command "list" (info (List <$> configFile <*> switch (long "json" <> Options.help "one JSON list") <**> helper) (progDesc "what this laptop publishes"))
                , command "laptop" (info (laptop <**> helper) (progDesc "the gateway and the tunnel, once per laptop"))
                , command "key" (info (Key <$> configFile <*> optional (strOption (long "kit-image" <> metavar "IMAGE" <> Options.help "the tunnel's kit, when there is no laptop file yet")) <**> helper) (progDesc "print the tunnel's public key, made if there is none"))
                ]
    laptop =
        subparser $
            command "up" (info (Now <$> verbose <*> configFile <*> pure SeedLaptop <**> helper) (progDesc "start them, now and at each boot"))
                <> command "down" (info (LaptopDown <$> verbose <*> configFile <**> helper) (progDesc "stop them; the experiments and the key stay"))
    verbose = switch (long "verbose" <> Options.help "say every step")

configFile :: Parser FilePath'
configFile = optional (strOption (long "config" <> metavar "PATH" <> Options.help "the laptop's file (~/.config/salmon-publish/laptop.json)"))

nameArgument :: Parser Text
nameArgument = argument str (metavar "NAME" <> Options.help "lowercase letters, digits and inner dashes")

addParser :: Parser Seed
addParser =
    SeedAdd
        <$> nameArgument
        <*> (access <$> switch (long "public" <> Options.help "WITHOUT the sign-in: anybody can open it (the server has to allow it for this laptop)"))
        <*> (fromPort <|> fromImage)
  where
    access yes = if yes then Public else SignedIn
    fromPort = AddLocalPort <$> option auto (long "local-port" <> metavar "PORT" <> Options.help "a program already listening on 127.0.0.1:PORT, which nothing here confines")
    fromImage =
        AddImage
            <$> ( Image
                    <$> strOption (long "image" <> metavar "IMAGE" <> Options.help "a container to run; best by digest")
                    <*> option auto (long "port" <> metavar "PORT" <> Options.help "the port it listens on, HTTP")
                    <*> many (argument str (metavar "ARGS..." <> Options.help "after --, for the image's program"))
                    <*> (not <$> switch (long "relaxed" <> Options.help "podman's usual capabilities and a writable image, for one that does not start without"))
                    <*> switch (long "internet" <> Options.help "let it reach the internet; not the laptop, the home network or other experiments")
                    <*> strOption (long "memory" <> metavar "SIZE" <> value "1g" <> showDefault <> Options.help "its memory limit")
                    <*> optional (strOption (long "env-file" <> metavar "PATH" <> Options.help "its environment, secrets included"))
                )

-------------------------------------------------------------------------------

main :: IO ()
main = do
    cmd <- CLI.parseCommandLine (info parser (fullDesc <> progDesc "Publishes experiments from this laptop, behind one sign-in" <> header "salmon-publish"))
    case cmd of
        Standard c -> CLI.execCommandOrSeed reportPrint configure (Track (program reportPrint)) c
        Now loud path seed -> do
            l <- readLaptop path
            locked l $ do
                spec <- specOf l seed
                case spec of
                    SpecLaptop _ -> apply UpDown.upTree loud spec
                    SpecExperiment _ e -> do
                        before <- find ((== e.exp_name) . (.exp_name)) <$> published l
                        mapM_ (\old -> when (old `replaces` e) (apply UpDown.downTree loud (SpecExperiment l old))) before
                        apply UpDown.upTree loud spec
                        Text.putStrLn (url l e <> note e)
        Remove loud path name -> do
            l <- readLaptop path
            locked l $ do
                known <- published l
                case find ((== name) . (.exp_name)) known of
                    Nothing -> failWith ("no experiment is called " <> Text.unpack name)
                    Just e -> apply UpDown.downTree loud (SpecExperiment l e)
        LaptopDown loud path -> do
            l <- readLaptop path
            locked l (apply UpDown.downTree loud (SpecLaptop l))
        List path asJson -> readLaptop path >>= list asJson
        Key path kit -> publicKey path kit
  where
    note :: Experiment -> Text
    note e = case e.exp_access of
        Public -> "  (no sign-in: anybody can open it)"
        SignedIn -> ""

{- | Must the old one be taken away first? A change of what an experiment is
leaves things the new declaration does not know of.
-}
replaces :: Experiment -> Experiment -> Bool
replaces old new = shape old /= shape new
  where
    shape :: Experiment -> (Access, Int, Maybe Bool)
    shape e = (e.exp_access, e.exp_slot, case e.exp_source of LocalPort _ -> Nothing; FromImage i -> Just i.image_internet)

program :: Reporter Report -> Spec -> Op
program r spec = case spec of
    SpecLaptop l -> laptopOp r l
    SpecExperiment l e -> experimentOp r l e

configure :: Configure IO Seed' Spec
configure = Configure $ \(Seed' path seed) -> readLaptop path >>= \l -> specOf l seed

specOf :: Laptop -> Seed -> IO Spec
specOf l seed = case seed of
    SeedLaptop -> pure (SpecLaptop l)
    SeedAdd name access source -> do
        known <- published l
        from <- case source of
            AddLocalPort p -> pure (LocalPort p)
            AddImage i -> (\file -> FromImage i{image_env_file = file}) <$> traverse makeAbsolute i.image_env_file
        let e = Experiment name access from (freeSlot name known)
        case experimentProblems l e of
            [] -> pure (SpecExperiment l e)
            ps -> failWith (Text.unpack (Text.intercalate "; " ps))

readLaptop :: FilePath' -> IO Laptop
readLaptop given = do
    home <- getHomeDirectory
    let path = fromMaybe (home </> ".config/salmon-publish/laptop.json") given
    there <- doesFileExist path
    unless there $ failWith (path <> " is not there: it is what `salmon-sites laptop-file` prints on the server")
    l <- either (failWith . ((path <> ": ") <>)) pure . laptopFromFile home =<< LByteString.readFile path
    case laptopProblems l of
        [] -> pure l
        ps -> failWith (path <> ": " <> Text.unpack (Text.intercalate "; " ps))

{- | One command at a time: two would give one part of the networks twice. The
lock is closed on exec: podman leaves helpers running, which would inherit it
and hold it for as long as they live.
-}
locked :: Laptop -> IO a -> IO a
locked l act = do
    createDirectoryIfMissing True l.laptop_state_dir
    setFileMode l.laptop_state_dir 0o700
    bracket (fdToHandle =<< openFd (l.laptop_state_dir </> "lock") ReadWrite defaultFileFlags{creat = Just 0o600, cloexec = True}) hClose $ \h -> hLock h ExclusiveLock >> act

type Drive = Reporter (UpDown.Report Extension) -> (forall a. Identity a -> IO a) -> Op -> IO Bool

-- | A pass that says what failed, and all of it when asked.
apply :: Drive -> Bool -> Spec -> IO ()
apply drive loud spec
    | loud = drive reportPrint nat (program reportPrint spec) >>= \ok -> unless ok exitFailure
    | otherwise = do
        failures <- newIORef []
        ok <- drive (ReporterM (collect failures)) nat (program silent spec)
        unless ok $ do
            readIORef failures >>= mapM_ (hPutStrLn stderr) . reverse
            failWith "not done; run the command again once this is fixed (--verbose says every step)"
  where
    nat :: Identity a -> IO a
    nat = pure . runIdentity
    collect :: IORef [String] -> UpDown.Report Extension -> IO ()
    collect into report = case report of
        UpDown.Failed act e -> modifyIORef' into ((Text.unpack act.extension.help <> ": " <> show e) :)
        _ -> pure ()

list :: Bool -> Laptop -> IO ()
list asJson l = do
    es <- published l
    states <- mapM state es
    if asJson
        then LC8.putStrLn (Aeson.encode [Aeson.object ["name" .= e.exp_name, "url" .= url l e, "public" .= (e.exp_access == Public), "laptop" .= l.laptop_name, "from" .= from e, "state" .= s] | (e, s) <- zip es states])
        else do
            when (null es) $ putStrLn ("nothing is published from " <> Text.unpack l.laptop_name)
            mapM_ (\(e, s) -> Text.putStrLn (Text.intercalate "  " [Text.justifyLeft 9 ' ' s, url l e, if e.exp_access == Public then "PUBLIC" else "signed-in", from e])) (zip es states)
  where
    from :: Experiment -> Text
    from e = case e.exp_source of
        LocalPort p -> "127.0.0.1:" <> Text.pack (show p)
        FromImage i -> i.image_ref
    -- a port's socket is always there: its program is somebody else's
    state :: Experiment -> IO Text
    state e = do
        let unit = unitName l e.exp_name <> (case e.exp_source of LocalPort _ -> ".socket"; FromImage _ -> ".service")
        (_, out, _) <- readCreateProcessWithExitCode (proc "systemctl" ["--user", "is-active", Text.unpack unit]) ""
        pure $ case (Text.strip (Text.decodeUtf8Lenient out), e.exp_source) of
            ("active", LocalPort _) -> "port"
            ("active", _) -> "running"
            (other, _) -> other

{- | The kit works out the public half: nothing here does the arithmetic. It
wants a @join.json@, which there may not be yet, so it is given a made up one.
-}
publicKey :: FilePath' -> Maybe Text -> IO ()
publicKey path kit = do
    home <- getHomeDirectory
    known <- doesFileExist (fromMaybe (home </> ".config/salmon-publish/laptop.json") path)
    l <-
        if known
            then readLaptop path
            else either failWith pure (laptopFromFile home (Aeson.encode (Aeson.object ["name" .= ("new" :: Text), "domain" .= ("example.org" :: Text), "join" .= madeUp])))
    locked l $ do
        ok <- UpDown.upTree silent (pure . runIdentity) (tunnelKey l)
        unless ok $ failWith "the key could not be made"
        let join = l.laptop_state_dir </> "made-up.json"
        Text.writeFile join (renderJoin madeUp)
        (code, out, err) <-
            readCreateProcessWithExitCode
                (proc "podman" ["run", "--rm", "--network=none", "--cap-drop=ALL", "--read-only", "--volume=" <> join <> ":/join.json:ro", "--volume=" <> keyPath l <> ":/key:ro", Text.unpack (fromMaybe l.laptop_kit_image kit), "--config", "/join.json", "--key-file", "/key", "--check"])
                ""
        removeFile join
        case (code, Text.breakOnEnd "public key " (Text.decodeUtf8Lenient out)) of
            (ExitSuccess, (before, key)) | not (Text.null before) -> Text.putStrLn (Text.strip key)
            _ -> failWith ("the kit did not say the key: " <> Text.unpack (Text.strip (Text.decodeUtf8Lenient err)))
  where
    madeUp = JoinDoc "192.0.2.1:51820" (Text.replicate 43 "A" <> "=") "192.0.2.2" "192.0.2.0/24" 25 [(8080, 8080)]

failWith :: String -> IO a
failWith why = hPutStrLn stderr ("salmon-publish: " <> why) >> exitFailure
