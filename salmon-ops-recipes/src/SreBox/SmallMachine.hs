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
    readMachineDocument,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, throwIO, try)
import Control.Monad (unless)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeFileStrict)
import qualified Data.Aeson as Aeson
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
import System.Directory (listDirectory)
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode), stderr, withBinaryFile)

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.NetInterface (Care (..), Interface (..), Network (..), Resolver (..), Selector (..))
import qualified Salmon.Builtin.Nodes.NetInterface as Net
import Salmon.Builtin.Nodes.SalmonInit (Client, defaultService, service)
import qualified Salmon.Builtin.Nodes.SalmonInit as SalmonInit
import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as P
import Salmon.Builtin.RoleSupervisor (Role, defaultRole, roleMain)
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Supervision (Restart (Always), Supervision (..), defaultSupervision, supervised)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter, ReporterM (..), silent)
import qualified Salmon.Reporter.UpDownText as UpDownText
import SreBox.MinimalImage (ImageSpec (..), MachineDocument (..), machineDocumentLength, parseMachineDocument, runnerPath, specProblems)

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
        file = strOption (long "file" <> metavar "FILE" <> Opt.help "the program's declaration, as JSON")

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
    deriving (Eq, Show, Generic)

instance FromJSON Spec
instance ToJSON Spec

configure :: Configure IO Seed Spec
configure = Configure $ \s -> case s of
    SeedNetwork n -> NetworkSpec <$> net n
    SeedProgram file n -> do
        p <- either (fail . ((file <> ": ") <>)) pure =<< eitherDecodeFileStrict file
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

program :: Reporter Net.Report -> Reporter SalmonInit.Report -> Client -> Track' Spec
program netR initR client = Track $ \s -> case s of
    NetworkSpec n -> Net.network netR n
    ProgramSpec n p -> programService netR initR client n p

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

main' :: IO ()
main' = roleMain role UpDownText.reportText configure (program (sayWith "network") silent)
  where
    sayWith :: (Show a) => Text -> Reporter a
    sayWith what = ReporterM (\r -> Text.hPutStrLn stderr ("salmon-machine: " <> what <> ": " <> Text.map (\c -> if c == '\n' then ' ' else c) (Text.pack (show r))))
