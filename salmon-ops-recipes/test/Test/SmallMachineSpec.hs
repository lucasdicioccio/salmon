{-# LANGUAGE FlexibleContexts #-}
{- | "SreBox.SmallMachine" and its image ("SreBox.MinimalImage", 'RunBySalmon')
without a machine: the seeds, the machine disk as salmon reads it, the graph,
the files. The boots are "Test.SmallMachineVmSpec".
-}
module Test.SmallMachineSpec (tests) where

import Control.Exception (try)
import Data.Aeson (Value (..), eitherDecodeFileStrict)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Dynamic (fromDynamic)
import Data.Either (isLeft)
import Data.Foldable (forM_, toList)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info)
import Options.Generic (parseRecord)
import System.FilePath ((</>))
import Test.QuickCheck (Gen, Property, chooseInt, conjoin, counterexample, elements, forAll, property, vectorOf, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.Follow as Follow
import Salmon.Builtin.Extension (Extension (..), Op, deps, evalDeps, op)
import qualified Salmon.Builtin.Nodes.InitImage as InitImage
import Salmon.Builtin.Nodes.NetInterface (Care (..), Network (..), Resolver (..), Selector (..), networkProblems)
import Salmon.Builtin.Nodes.SalmonInit (Client, newClient)
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Configure (gen)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Supervision (Restart (Always), Supervision (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import SreBox.MinimalImage
import SreBox.SmallMachine
import Test.Harness (withTempDir)

tests :: TestTree
tests =
    testGroup
        "small machine: seeds, disk, graph and files (Layer 0)"
        [ testCase "the image's two seeds are this program's, and have no address" bootSeeds
        , testProperty "salmon reads off a machine disk what was written, and no secret" propDocument
        , testProperty "a disk cut short or changed is refused or read, and never quoted" propBrokenDocument
        , testCase "the shared fixture: what the runner refuses is refused, but for its own" fixtureRefusals
        , testCase "a disk's addresses make the network; the name servers go where the root can be written" networks
        , testCase "a program's directive carries all of it, and survives JSON" programDirective
        , testCase "a program that cannot be run is refused before there is a directive" badPrograms
        , testCase "the service stands on the network and its declaration; both seeds are one graph" graph
        , testCase "another declaration is another node to restart" changedDeclaration
        , testCase "the image has these files, and the small one is as it was" files
        ]

parse :: [String] -> Either String Seed
parse ws = case execParserPure defaultPrefs (info parseRecord mempty) ws of
    Success s -> Right s
    _ -> Left ("not parsed: " <> unwords ws)

bare :: NetworkSeed
bare = NetworkSeed (ByName "eth0") [] Nothing [] Nothing Nothing Careful 10000

bootSeeds :: Assertion
bootSeeds = do
    let d = salmonBootDocument "standin"
    assertEqual "JSON" (Just d) (Aeson.decode (Aeson.encode d))
    assertEqual
        "the seeds"
        [Right (SeedNetwork bare), Right (SeedProgram "/etc/salmon-programs/standin.json" bare)]
        [case e of Follow.SeedWords ws -> parse ws; _ -> Left "a directive" | e <- d.docSeeds]

genMachine :: Gen Machine
genMachine = do
    a <- octet
    b <- octet
    c <- octet
    let at n = Text.intercalate "." (map (Text.pack . show) [10, a, b, n])
    servers <- chooseInt (0, 3) >>= \n -> vectorOf n (at <$> octet)
    gateway <- elements [Nothing, Just (at 1)]
    pure (Machine (at c <> "/24") gateway [("token", "/t")] servers Nothing)
  where
    octet = chooseInt (1, 254)

secret :: ByteString.ByteString
secret = "zebra-quartz-41975"

-- | As the disk is read: the first twenty bytes say how many follow.
fromDisk :: ByteString.ByteString -> Maybe (Either Text MachineDocument)
fromDisk disk = fmap (>>= \n -> parseMachineDocument (ByteString.take n (ByteString.drop 20 disk))) (machineDocumentLength (ByteString.take 20 disk))

propDocument :: Property
propDocument = forAll genMachine $ \m ->
    conjoin
        [ machineProblems m === []
        , fmap fromDisk (renderMachineDisk (renderMachineDocument m [("token", secret)]))
            === Right (Just (Right (MachineDocument m.machine_address m.machine_gateway m.machine_nameservers Nothing)))
        ]

propBrokenDocument :: Property
propBrokenDocument = forAll genMachine $ \m -> forAll ((,,) <$> chooseInt (0, 200) <*> chooseInt (0, 200) <*> chooseInt (0, 255)) $ \(cut, at, byte) ->
    let json = LByteString.toStrict (Aeson.encode (renderMachineDocument m [("token", secret)]))
        changed = ByteString.take at json <> ByteString.singleton (fromIntegral byte) <> ByteString.drop (at + 1) json
        quiet r = case r of
            Left why -> counterexample (Text.unpack why) (not (any (`Text.isInfixOf` why) ["emVicmEt", "10.", "token"]))
            Right _ -> property True
     in conjoin [quiet (parseMachineDocument (ByteString.take cut json)), quiet (parseMachineDocument changed), property (isLeft (parseMachineDocument (ByteString.dropEnd 1 json)))]

fixtureRefusals :: Assertion
fixtureRefusals = do
    r <- eitherDecodeFileStrict "../rs/fixtures/minimal-image.json"
    o <- case r of
        Right (Object x) -> pure x
        _ -> assertFailure "the fixture"
    let list k = case KeyMap.lookup k o of Just (Array a) -> toList a; _ -> []
        parsed = parseMachineDocument . LByteString.toStrict . Aeson.encode
    forM_ (list "machines") $ \v -> assertBool (show v) (not (isLeft (parsed v)))
    let refused = [(why, parsed document) | Object x <- list "refused_machines", Just (String why) <- [KeyMap.lookup "why" x], Just document <- [KeyMap.lookup "document" x]]
        -- what is in the secrets is looked at by the runner alone, and so is a weakening
        runners why = why == "a weakening" || "secret" `Text.isInfixOf` why || "base64" `Text.isInfixOf` why
    assertBool "some" (length [() | (why, _) <- refused, not (runners why)] >= 5)
    forM_ refused $ \(why, d) -> assertEqual (Text.unpack why) (not (runners why)) (isLeft d)

networks :: Assertion
networks = do
    let document = MachineDocument "10.0.2.15/24" (Just "10.0.2.2") ["10.0.2.3"] Nothing
        n = networkOf bare (Just document)
    assertEqual "no problem" [] (networkProblems n)
    assertEqual "address and gateway" (["10.0.2.15/24"], Just "10.0.2.2") (n.network_addresses, n.network_gateway)
    assertEqual "the servers" (Just (Resolver "/run/resolv.conf" ["10.0.2.3"] [])) n.network_resolver
    assertEqual "none" Nothing (networkOf bare (Just document{document_nameservers = []})).network_resolver
    let own = bare{seed_addresses = ["10.0.0.2/24"], seed_nameservers = ["10.0.0.1"]}
    assertEqual "without a disk" (Just (Resolver "/etc/resolv.conf" ["10.0.0.1"] [])) (networkOf own Nothing).network_resolver
    assertEqual
        "the options"
        (Right (SeedNetwork (NetworkSeed (ByHardwareAddress "52:54:00:12:34:56") ["10.0.0.2/24", "10.0.0.3/24"] (Just "10.0.0.1") ["10.0.0.1"] (Just "/x") (Just 1400) TakeOver 5)))
        (parse (words "network --hardware-address 52:54:00:12:34:56 --address 10.0.0.2/24 --address 10.0.0.3/24 --gateway 10.0.0.1 --nameserver 10.0.0.1 --resolver-path /x --mtu 1400 --take-over --wait-ms 5"))

spec0 :: ImageSpec
spec0 = (standIn (Build "/src" "/out")).decl_spec

here :: NetworkSeed
here = bare{seed_addresses = ["10.0.2.15/24"], seed_gateway = Just "10.0.2.2"}

configured :: ImageSpec -> IO (Either String Spec)
configured p = withTempDir $ \dir -> do
    let file = dir </> "p.json"
    Aeson.encodeFile file p
    r <- tryIO (gen configure (SeedProgram file here))
    pure r
  where
    tryIO a = either (\e -> Left (show (e :: IOError))) Right <$> try a

programDirective :: Assertion
programDirective = do
    r <- configured spec0
    case r of
        Right s@(ProgramSpec n p) -> do
            assertEqual "JSON" (Just s) (Aeson.decode (Aeson.encode s))
            assertEqual "all of it" spec0 p
            assertEqual "its network" (networkOf here Nothing) n
        other -> assertFailure (show other)

badPrograms :: Assertion
badPrograms = do
    forM_ [spec0{image_name = "supervisor"}, spec0{image_name = Text.replicate 33 "a"}, spec0{image_job = spec0.image_job{job_uid = 0}}] $ \p ->
        configured p >>= assertBool (show p.image_name) . isLeft
    r <- try (gen configure (SeedNetwork here{seed_gateway = Just "10.9.9.9"}))
    assertBool "a gateway elsewhere" (either (\e -> const True (e :: IOError)) (const False) r)

noClient :: IO Client
noClient = newClient (fail "no PID 1 here")

both :: Client -> ImageSpec -> Op
both client p = op "both" (deps [run' (NetworkSpec n), run' (ProgramSpec n p)]) id
  where
    n = networkOf here Nothing
    run' = run (program Nothing silent silent client)

graph :: Assertion
graph = do
    client <- noClient
    let dag = Dag.foldDag Dag.sameRepresentative (evalDeps (both client spec0))
        names = Map.map (.shorthand) (Dag.dagNodes dag)
        on = sort [Map.lookup d names | (r, ds) <- Map.toList (Dag.dagDependencies dag), Map.lookup r names == Just "program", d <- ds]
    assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
    assertEqual "one network" 1 (length (filter (== "network") (Map.elems names)))
    assertEqual "what it stands on" [Just "file-contents", Just "network"] on
    let policies = [s | n <- Map.elems (Dag.dagNodes dag), n.shorthand == "program", s <- mapMaybe fromDynamic (n.extension).dynamics]
    assertEqual "started again whatever its end" [Always] (map supRestart policies)

changedDeclaration :: Assertion
changedDeclaration = do
    client <- noClient
    let notesOf p = concat [(n.extension).notes | n <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps (both client p)))), n.shorthand == "program"]
    assertBool "a limit" (notesOf spec0 /= notesOf spec0{image_job = spec0.image_job{job_processes = 5}})

files :: Assertion
files = do
    let b = Build "/src" "/out"
        d = standIn b
        with = guestFilesWith (RunBySalmon "/here/salmon-machine") Serving b d
        target g = g.g_placement.placementTarget
    assertEqual
        "its files"
        (sort ["/sbin/salmon-init", "/sbin/salmon-machine", "/sbin/salmon-minimal-run", "/etc/salmon-init.conf", "/etc/salmon-init.json", "/etc/salmon-programs/standin.json", "/etc/resolv.conf", "/job/standin"])
        (sort (map target with))
    let own = d{decl_files = ImageFile "/etc/resolv.conf" "/r" "ours" False : d.decl_files}
    assertEqual "a resolv.conf of its own is there once" 1 (length (filter ((== "/etc/resolv.conf") . target) (guestFilesWith (RunBySalmon "/s") Serving b own)))
    assertEqual "the small one" (map show' (guestFiles Serving b d)) (map show' (guestFilesWith Small Serving b d))
    assertBool "PID 1 starts salmon, and has no console" ("command = none" `Text.isInfixOf` salmonConf && "command = /sbin/salmon-machine\n" `Text.isInfixOf` salmonConf)
    let json = [t | g <- with, target g == "/etc/salmon-programs/standin.json", InitImage.Literal t <- [g.g_placement.placementSource]]
    assertEqual "the declaration" [Just d.decl_spec] (map (Aeson.decodeStrict . Text.encodeUtf8) json)
    assertBool "beside the other" (imageDirWith (RunBySalmon "/s") b "x" /= imageDir b "x")
  where
    show' g = show g.g_placement <> show g.g_origin
