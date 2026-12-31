{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE DeriveGeneric #-}

{- | A small machine whose supervisor is salmon (@specs\/minimal-image.md@, "A
machine that salmon runs"): the role behind the binary @salmon-machine@, which
"SreBox.MinimalImage" puts into an image ('MinimalImage.RunBySalmon').

Two seeds, for two things that are kept apart:

* @network@ is what the machine is: its interface, addresses, default route
  and name servers ("Salmon.Builtin.Nodes.NetInterface"). Without an
  @--address@ they are read off the machine disk, so one image serves many
  machines.
* @program --file FILE@ is what it runs: a program in its limits, as
  'MinimalImage.ImageSpec' declares it. The directive carries all of it, so it
  need not come from a file of the image. The service stands on the network.

A general machine is one whose image has no program and no boot document
('MinimalImage.generalImage'): 'main'' finds on the machine disk whom to follow, and
runs what the signed declaration there names ("SreBox.SmallMachine.Keeper").

@network@ works on an ordinary Linux machine too, with the ordinary command
line: @salmon-machine config network --interface eth1 --address 10.0.0.2\/24 |
sudo salmon-machine run up@.
-}
module SreBox.SmallMachine (
    main',
    role,
    Seed (..),
    NetworkSeed (..),
    Spec (..),
    configure,
    program,
    programProblems,
    programService,
    networkOf,
    Declared (..),
    readMachineDocument,

    -- * The general machine
    serveArguments,
    guardArguments,
    slotRunner,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, throwIO, try)
import Control.Monad (forM_, unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeFileStrict, genericParseJSON, genericToJSON)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import GHC.Generics (Generic)
import Options.Applicative (Parser, auto, command, flag, helper, info, long, many, metavar, option, optional, progDesc, strOption, subparser, value, (<**>), (<|>))
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import Network.HTTP.Client (defaultManagerSettings, managerResponseTimeout, newManager, responseTimeoutMicro)
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory)
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode), stderr, withBinaryFile)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)

import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Follow.Signature as Signature
import qualified Salmon.Actions.Serve as Serve
import Salmon.Actions.UpDown (CheckResult (..), upTree)
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (detachedStdin)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.NetInterface (Care (..), Interface (..), Network (..), Resolver (..), Selector (..))
import qualified Salmon.Builtin.Nodes.NetInterface as Net
import Salmon.Builtin.Nodes.SalmonInit (Client, defaultService, service)
import qualified Salmon.Builtin.Nodes.SalmonInit as SalmonInit
import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as P
import Salmon.Builtin.RoleSupervisor (Role (..), defaultRole, roleMain, roleMainHooked)
import Data.Functor.Identity (runIdentity)
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Supervision (Restart (Always), Supervision (..), defaultSupervision, supervised)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter, ReporterM (..), silent)
import qualified Salmon.Reporter.UpDownText as UpDownText
import SreBox.MinimalImage (Declaration (..), Following (..), ImageSpec (..), MachineDocument (..), machineDocumentLength, parseMachineDocument, plainHttp, runnerPath, specProblems)
import SreBox.SmallMachine.Keeper (Env, Places (..), Runner (..))
import qualified SreBox.SmallMachine.Keeper as Keeper
import SreBox.SmallMachine.Programs (Limits (..), Program (..), isProgram, programId, programName)
import qualified SreBox.SmallMachine.Sealed as Sealed
import qualified SreBox.SmallMachine.Store as Store

role :: Role
role = defaultRole "salmon-machine"

data Seed
    = SeedNetwork NetworkSeed
    | SeedProgram FilePath NetworkSeed
    deriving (Eq, Show)

-- | No address: all of it but the interface is on the machine disk.
data NetworkSeed = NetworkSeed
    { seed_select :: Selector
    , seed_addresses :: [Text]
    , seed_gateway :: Maybe Text
    , seed_nameservers :: [Text]
    , seed_resolver_path :: Maybe FilePath
    , seed_mtu :: Maybe Int
    , seed_care :: Care
    , seed_wait_ms :: Int
    }
    deriving (Eq, Show)

instance ParseRecord Seed where
    parseRecord = seed <**> helper
      where
        seed =
            subparser $
                command "network" (info ((SeedNetwork <$> networkSeed) <**> helper) (progDesc "an interface that is up, with its addresses, the default route and the name servers"))
                    <> command "program" (info ((SeedProgram <$> file <*> networkSeed) <**> helper) (progDesc "a program in its limits, on that network; for a machine under salmon-init"))
        file = strOption (long "file" <> metavar "FILE" <> Opt.help "the program's declaration, as JSON: an image's, or its decl_spec alone")

networkSeed :: Parser NetworkSeed
networkSeed =
    NetworkSeed
        <$> ( (ByName <$> strOption (long "interface" <> metavar "NAME" <> Opt.help "the interface, by name (default: eth0)"))
                <|> (ByHardwareAddress <$> strOption (long "hardware-address" <> metavar "aa:bb:cc:dd:ee:ff" <> Opt.help "the interface, by its hardware address"))
                <|> pure (ByName "eth0")
            )
        <*> many (strOption (long "address" <> metavar "A.B.C.D/N" <> Opt.help "an address of the machine (repeatable); without one, they are read off the machine disk"))
        <*> optional (strOption (long "gateway" <> metavar "A.B.C.D" <> Opt.help "where the default route goes"))
        <*> many (strOption (long "nameserver" <> metavar "A.B.C.D" <> Opt.help "whom to ask for names (up to three)"))
        <*> optional (strOption (long "resolver-path" <> metavar "FILE" <> Opt.help "where to write the name servers (default: /etc/resolv.conf; /run/resolv.conf with a machine disk)"))
        <*> optional (option auto (long "mtu" <> metavar "N"))
        <*> flag Careful TakeOver (long "take-over" <> Opt.help "change what somebody else set up, and what one may be logged in through")
        <*> option auto (long "wait-ms" <> metavar "N" <> value 10000 <> Opt.help "how long to wait for the interface (default: 10000)")

data Spec
    = NetworkSpec Network
    | ProgramSpec Network ImageSpec
    | -- | a program of a signed declaration: its JSON is the program's own
      DeclaredSpec Program
    deriving (Eq, Show, Generic)

instance FromJSON Spec where
    parseJSON v
        | isProgram v = DeclaredSpec <$> parseJSON v
        | otherwise = genericParseJSON Aeson.defaultOptions v

instance ToJSON Spec where
    toJSON s = case s of
        DeclaredSpec p -> toJSON p
        _ -> genericToJSON Aeson.defaultOptions s

{- | What @--file@ may hold: the program as an image has it, or the whole
declaration the image is built from, whose @decl_spec@ is the same.
-}
newtype Declared = Declared {declared :: ImageSpec}
    deriving (Eq, Show)

instance FromJSON Declared where
    parseJSON v = case v of
        Aeson.Object o | KeyMap.member "decl_spec" o -> (\d -> Declared (decl_spec d)) <$> parseJSON v
        _ -> Declared <$> parseJSON v

configure :: Configure IO Seed Spec
configure = Configure $ \s -> case s of
    SeedNetwork n -> NetworkSpec <$> net n
    SeedProgram file n -> do
        p <- either (fail . ((file <> ": ") <>)) (pure . declared) =<< eitherDecodeFileStrict file
        refuse (programProblems p)
        ProgramSpec <$> net n <*> pure p
  where
    net n = do
        document <- if null n.seed_addresses then Just <$> readMachineDocument else pure Nothing
        either (refuse . pure) pure (conflict n document)
        let made = networkOf n document
        refuse (Net.networkProblems made)
        pure made
    conflict n (Just _) | n.seed_gateway /= Nothing || not (null n.seed_nameservers) = Left "--gateway and --nameserver go with --address"
    conflict _ _ = Right ()
    refuse ps = unless (null ps) $ fail (Text.unpack (Text.intercalate "; " ps))

-- | The seed's own addresses, or those of the machine disk.
networkOf :: NetworkSeed -> Maybe MachineDocument -> Network
networkOf n document =
    Network
        { network_interface = Interface n.seed_select n.seed_mtu n.seed_care n.seed_wait_ms
        , network_addresses = maybe n.seed_addresses (pure . document_address) document
        , network_gateway = maybe n.seed_gateway document_gateway document
        , network_resolver = case maybe n.seed_nameservers document_nameservers document of
            [] -> Nothing
            servers -> Just (Resolver path servers [])
        }
  where
    -- the root of the image cannot be written; the runner shows the program
    -- this file where it looks for it
    path = maybe (maybe "/etc/resolv.conf" (const "/run/resolv.conf") document) id n.seed_resolver_path

-- | Why it cannot be run here; empty when it can.
programProblems :: ImageSpec -> [Text]
programProblems p =
    specProblems p
        <> ["the name " <> p.image_name <> " cannot be a slot of PID 1's" | not (P.validSlotName p.image_name) || p.image_name `elem` P.reservedSlots]

{- | Off the one disk that begins as a machine disk does, waiting up to ten
seconds for there to be one.
-}
readMachineDocument :: IO MachineDocument
readMachineDocument = go (50 :: Int)
  where
    go tries = do
        disks <- either (\(_ :: IOException) -> []) sort <$> try (listDirectory "/sys/block")
        found <- mapM (look . ("/dev" </>)) disks
        case [d | Just d <- found] of
            d : _ -> either (throwIO . userError . Text.unpack) pure (parseMachineDocument =<< d)
            [] | tries > 1 -> threadDelay 200000 >> go (tries - 1)
            [] -> fail "no machine disk: attach one, or give --address"
    look disk = fmap (either (\(_ :: IOException) -> Nothing) id) . try . withBinaryFile disk ReadMode $ \h -> do
        start <- ByteString.hGet h 20
        case machineDocumentLength start of
            Nothing -> pure Nothing
            Just (Left why) -> pure (Just (Left why))
            Just (Right n) -> Just . Right <$> ByteString.hGet h n

-- | The 'Env' is a general machine's: a declared program is refused without one.
program :: Maybe Env -> Reporter Net.Report -> Reporter SalmonInit.Report -> Client -> Track' Spec
program env netR initR client = Track $ \s -> case s of
    NetworkSpec n -> Net.network netR n
    ProgramSpec n p -> programService netR initR client n p
    DeclaredSpec p -> maybe (refusedHere p) (`Keeper.programOp` p) env
  where
    refusedHere p =
        op "machine-program" nodeps $ \actions ->
            actions
                { help = "cannot run " <> programName p <> ": this machine follows no declaration"
                , ref = mkRef "machine-program" (programName p)
                , check = pure (Failure "this machine follows no declaration")
                , up = throwIO (userError "this machine follows no declaration")
                }

{- | The program as a service of PID 1's: the runner, which is root, holds it as
its own user in its limits, and ends when it does. 'Always', as a server that
ends well has ended all the same.
-}
programService :: Reporter Net.Report -> Reporter SalmonInit.Report -> Client -> Network -> ImageSpec -> Op
programService netR initR client n p =
    amendNode (\e -> e{dynamics = supervised defaultSupervision{supRestart = Always} : e.dynamics}) $
        (service initR client s){predecessors = deps [Net.network netR n, FS.filecontentsInSharedDir (FS.FileContents path text)]}
  where
    path = "/run/salmon-machine/programs" </> Text.unpack p.image_name <> ".json"
    text = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode p))
    s =
        (defaultService (P.spawn p.image_name [Text.pack runnerPath, "run", Text.pack path]))
            { SalmonInit.service_shorthand = Just "program"
            , SalmonInit.service_notes = ["declaration: " <> text]
            }

{- | A command line, or the supervisor. The image of one program has a boot
document; without one it is a general machine.
-}
main' :: IO ()
main' = do
    args <- getArgs
    underInit <- lookupEnv P.channelEnv
    boots <- doesFileExist role.roleBootDocument
    if null args && underInit /= Nothing && not boots
        then generalMachine
        else roleMain role UpDownText.reportText configure (program Nothing netR silent)

netR :: Reporter Net.Report
netR = ReporterM (\r -> said ("network: " <> Text.map (\c -> if c == '\n' then ' ' else c) (tshow r)))

said :: Text -> IO ()
said = Text.hPutStrLn stderr . ("salmon-machine: " <>)

{- | In an order that matters: the packet rules, then the network, then what was
kept, looked at again, then the loop. The network is also what the loop
declares first, so that it is tended.
-}
generalMachine :: IO ()
generalMachine = do
    document <- readMachineDocument
    f <- maybe (fail "the machine disk names nobody to follow, and the image has no program") pure document.document_follow
    label <- either (fail . Text.unpack) pure (Follow.mkLabel f.follow_label)
    runnerDo "guard" (guardArguments f)
    let own = Keeper.defaultPlaces.place_own
        cache = own </> "cache"
    how <- Sealed.realMounts.mountHow own
    -- what a supervisor before this one left is there still
    when (how == Sealed.NotMounted) $ do
        createDirectoryIfMissing True own
        Sealed.memoryAt own (32 * 1024 * 1024) 4096 0o700
    let keyFiles = [own </> ("key-" <> show n <> ".pub") | n <- [1 .. length f.follow_keys]]
    forM_ (zip keyFiles f.follow_keys) (uncurry Aeson.encodeFile)
    keys <- mapM (\p -> either (fail . Text.unpack) (pure . Signature.trustsAnyLabel) =<< Signature.readPublicKeyFile p) keyFiles
    _ <- upTree UpDownText.reportText (pure . runIdentity) (Net.network netR (networkOf bootNetwork (Just document)))

    store <- Store.findStore
    kept <- traverse Store.readIndex store
    here <- either (\(_ :: IOException) -> Nothing) Aeson.decodeStrict <$> try (ByteString.readFile (own </> "memory.json"))
    memory <- Text.readFile "/proc/meminfo"
    manager <- newManager defaultManagerSettings{managerResponseTimeout = responseTimeoutMicro 10000000}
    -- not the channel of fd 3, which is the role's
    client <- SalmonInit.newClient (SalmonInit.connectControl SalmonInit.controlPath)
    let remembered = maybe (maybe Store.noMemory (.index_memory) (kept >>= id)) id here
        look :: Text -> IO (Either Text Follow.Document)
        look t = pure $ do
            inside <- Signature.verifyEnvelopeFor Signature.RefuseUnlabelled keys label (LByteString.fromStrict (Text.encodeUtf8 t))
            either (Left . Text.pack) Right (Aeson.eitherDecode inside)
    said (maybe "no store: a restart forgets the programs" (const "a store, for the programs over a restart") store)
    env <- Keeper.newEnv f.follow_registry (Limits f.follow_space_bytes (Keeper.withinMachine memory)) Keeper.defaultPlaces Sealed.realMounts (slotRunner client) manager store remembered look
    -- what the loop starts from while the registry does not answer
    forM_ remembered.memory_current $ \t -> do
        doc <- look t
        let bytes = LByteString.fromStrict (Text.encodeUtf8 t)
        forM_ doc $ \d -> Follow.writeCache cache label (Follow.Cached d.docId (Follow.digestOf bytes) bytes)
    roleMainHooked
        ( \h ->
            h
                { CLI.hookFirstLines = [Serve.Batch [(Serve.Origin "machine", Serve.Declare Serve.Add ["network"])]] <> h.hookFirstLines
                , CLI.hookVerifier = Keeper.verifier env
                , CLI.hookMachine = Just (Keeper.machineStatus env)
                }
        )
        role{roleServeArgs = serveArguments f keyFiles cache}
        Serve.reportText
        UpDownText.reportText
        []
        configure
        (const (program (Just env) netR silent client))
  where
    bootNetwork = NetworkSeed (ByName "eth0") [] Nothing [] Nothing Nothing Careful 10000

-- | The pull mode's options, from what the machine disk says.
serveArguments :: Following -> [FilePath] -> FilePath -> [String]
serveArguments f keyFiles cache =
    ["--follow", Text.unpack f.follow_registry, "--label", Text.unpack f.follow_label]
        <> concat [["--follow-key", k] | k <- keyFiles]
        <> ["--follow-cache", cache, "--follow-refuse-older", "--follow-timeout", "10"]
        <> ["--follow-base", show f.follow_every_s, "--follow-cap", show (max 60 f.follow_every_s), "--follow-debounce", "0"]
        <> concat [["--status-sink", Text.unpack s, "--status-sink-interval", show f.follow_every_s, "--status-sink-host", Text.unpack f.follow_name] | Just s <- [f.follow_sink]]

-- | The two addresses that salmon itself may talk to.
guardArguments :: Following -> [Text]
guardArguments f = [a <> ":" <> tshow p | Just (a, p, _) <- map plainHttp (f.follow_registry : maybe [] pure f.follow_sink)]

-- | One thing the runner does and is done with.
runnerDo :: String -> [Text] -> IO ()
runnerDo what args = do
    (code, out, err) <- detachedStdin (proc runnerPath (what : map Text.unpack args)){close_fds = True} (`readCreateProcessWithExitCode` "")
    Text.hPutStr stderr (Text.pack (out <> err))
    unless (code == ExitSuccess) $ fail (runnerPath <> " " <> what <> ": " <> show code)

{- | Each program in a slot of PID 1's, which holds the runner, which holds the
program.
-}
slotRunner :: Client -> Runner
slotRunner client =
    Runner
        { runner_run = \p spec files ->
            SalmonInit.runService silent client (serviceOf (programName p) (["program", Text.pack spec, Text.pack files, programId p] <> p.program_secrets)) (const (pure ()))
        , runner_stop = \n -> SalmonInit.downService silent client (serviceOf n [])
        , runner_running = \n -> do
            r <- SalmonInit.request client (P.OpQuery (Just n))
            pure (case r of P.AnswerReport (P.Running _) -> True; _ -> False)
        , runner_forget = \n -> runnerDo "forget" [n]
        }
  where
    serviceOf n args = defaultService (P.spawn n (Text.pack runnerPath : args))

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
