{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | "SreBox.MinimalImage" without a container or a machine: what is refused,
what is rendered (the guest's half of the contract is
@rs\/salmon-minimal\/tests\/pure.rs@, over the same fixture), the comparison of
a disk with its declaration, the machine disk. The builds and boots are
"Test.MinimalImageVmSpec".
-}
module Test.MinimalImageSpec (tests) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), eitherDecodeFileStrict, fromJSON, toJSON)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bits ((.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.FilePath ((</>))
import qualified System.Posix.Files as Posix
import Test.QuickCheck (Gen, Property, arbitrary, chooseInt, counterexample, elements, forAll, listOf, listOf1, oneof, property, vectorOf, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.Follow as Follow
import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..), Op, evalDeps)
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Reporter (silent)
import SreBox.MinimalImage
import Test.Harness (podmanTrack, runDown, runUp, withTempDir)

tests :: TestTree
tests =
    testGroup
        "minimal image: declarations, disks and lists (Layer 0)"
        [ testCase "the shared fixture: every declaration is read, accepted and written the same" fixtureSpecs
        , testCase "the shared fixture: what the guest refuses is refused before it is built" fixtureRefusals
        , testCase "the shared fixture: a machine is written as the guest reads it" fixtureMachines
        , testCase "a machine's own problems" machineRefusals
        , testCase "the stand-in is an image, and its program must be there" standInFits
        , testCase "files go below /job, or where programs look for three things" filePlaces
        , testProperty "a declaration without a problem survives JSON" propRoundTrip
        , testProperty "an address is a network only without bits after its prefix" propNetworks
        , testProperty "a disk is its list: no difference with itself, in any order" propSame
        , testProperty "a disk that differs in one thing is refused, and the thing is named" propOneChange
        , testCase "what unsquashfs and sha256sum print is read, a device is refused" listings
        , testProperty "a machine disk begins with its name and length, and ends on a sector" propDisk
        , testCase "a machine disk is its owner's, is checked, and shows no secret" machineDiskNode
        , testCase "the pins are digests, and the tools' tag follows their text" pins
        , testCase "the kernel: no option twice, and what must be off is off" kernelOff
        , testCase "PID 1 is told of a supervisor and of no console" confPinned
        , testCase "qemu gets both disks read-only" bothReadOnly
        , testCase "the guide starts it with these arguments, and its declaration is one" guide
        , testCase "the images of one program render what they did" pinnedRendering
        , testCase "the disk is made without a network; the graph has no conflict" graph
        ]

fixture :: Text -> IO [Value]
fixture key = do
    r <- eitherDecodeFileStrict "../rs/fixtures/minimal-image.json"
    case r of
        Right (Object o) | Just (Array a) <- KeyMap.lookup (Key.fromText key) o -> pure (toList a)
        Right _ -> assertFailure ("no list " <> show key)
        Left e -> assertFailure e

field :: Text -> Value -> Value
field k (Object o) = maybe Null id (KeyMap.lookup (Key.fromText k) o)
field _ _ = Null

fixtureSpecs :: Assertion
fixtureSpecs = do
    all' <- fixture "specs"
    assertEqual "three examples" 3 (length all')
    forM_ all' $ \v -> case fromJSON v of
        Aeson.Error e -> assertFailure e
        Aeson.Success s -> do
            assertEqual "written as it was read" v (toJSON s)
            assertEqual "no problem" [] (problems (around s))

-- | A declaration around a spec, with the program it names.
around :: ImageSpec -> Declaration
around s = Declaration s [ImageFile (Text.unpack p) "/here/program" "a test" True | p <- take 1 s.image_job.job_argv]

fixtureRefusals :: Assertion
fixtureRefusals = do
    all' <- fixture "refused_specs"
    assertBool "some" (length all' > 10)
    forM_ all' $ \v -> case fromJSON (field "document" v) of
        Aeson.Error _ -> pure ()
        Aeson.Success s -> assertBool ("accepted: " <> show (field "why" v)) (problems (around s) /= [])

fixtureMachines :: Assertion
fixtureMachines = do
    all' <- fixture "machines"
    forM_ all' $ \v -> do
        let secrets = case field "secrets" v of
                Object o -> [(Key.toText k, either error id (Base64.decode (Text.encodeUtf8 t))) | (k, String t) <- KeyMap.toList o]
                _ -> []
            text (String t) = Just t
            text _ = Nothing
            m = Machine (maybe "" id (text (field "address" v))) (text (field "gateway" v)) [(n, "/x") | (n, _) <- secrets] (case field "nameservers" v of Array a -> [t | String t <- toList a]; _ -> []) (case fromJSON (field "follow" v) of Aeson.Success f -> Just f; _ -> Nothing)
        assertEqual "no problem" [] (machineProblems m)
        assertEqual "the same document" v (renderMachineDocument m secrets)

machineRefusals :: Assertion
machineRefusals = do
    let good = Machine "10.0.2.15/24" (Just "10.0.2.2") [("token", "/t")] [] Nothing
        bad why m = assertEqual why 1 (length (machineProblems m))
    assertEqual "good" [] (machineProblems good)
    bad "no prefix" good{machine_address = "10.0.2.15", machine_gateway = Nothing}
    bad "a name server that is a name" good{machine_nameservers = ["ns.example"]}
    bad "four name servers" good{machine_nameservers = ["10.0.0.1", "10.0.0.2", "10.0.0.3", "10.0.0.4"]}
    bad "a gateway elsewhere" good{machine_gateway = Just "10.0.3.1"}
    bad "a secret with a path" good{machine_secrets = [("../x", "/t")]}
    bad "a hidden secret" good{machine_secrets = [(".x", "/t")]}
    bad "one name twice" good{machine_secrets = [("x", "/t"), ("x", "/u")]}

build :: Build
build = Build{build_source = "/src", build_out = "/out"}

standInFits :: Assertion
standInFits = do
    let d = standIn build
    assertEqual "no problem" [] (problems d)
    assertEqual "its program" ["the job's program /job/standin is not among the files"] (problems d{decl_files = []})
    assertEqual "it is exactly this" expected (map g_target (guestFiles Serving build d))
  where
    g_target g = show (g_placement g)
    expected =
        [ "Placement {placementSource = FromHostFile \"/out/programs/salmon-init\", placementTarget = \"/sbin/salmon-init\", placementMode = 493}"
        , "Placement {placementSource = FromHostFile \"/out/programs/salmon-minimal-supervisor\", placementTarget = \"/sbin/salmon-minimal-supervisor\", placementMode = 493}"
        , "Placement {placementSource = Literal " <> show supervisorConf <> ", placementTarget = \"/etc/salmon-init.conf\", placementMode = 420}"
        , "Placement {placementSource = Literal " <> show (Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (standIn build).decl_spec))) <> ", placementTarget = \"/etc/salmon-minimal.json\", placementMode = 420}"
        , "Placement {placementSource = FromHostFile \"/out/programs/salmon-standin-job\", placementTarget = \"/job/standin\", placementMode = 493}"
        ]

filePlaces :: Assertion
filePlaces = do
    let d = standIn build
        with p = problems d{decl_files = d.decl_files <> [ImageFile p "/here" "a test" False]}
    forM_ ["/job/data/table", "/etc/ssl/certs/ca-certificates.crt", "/etc/localtime", "/etc/resolv.conf"] $ \p -> assertEqual p [] (with p)
    forM_ ["/bin/sh", "/etc/passwd", "/sbin/salmon-init", "/etc/salmon-init.conf", "/job/../sbin/x", "job/x", "/job/a b", "/job//x", "/job/standin", "/job/standin/x", "/tmp/x", ""] $ \p ->
        assertBool (show p <> " was accepted") (with p /= [])

-------------------------------------------------------------------------------

genSpec :: Gen ImageSpec
genSpec = do
    name <- word
    argv <- (("/job/" <>) <$> word) >>= \p -> (p :) <$> listOf (Text.pack <$> listOf (elements "ab \"\\$é"))
    env <- Map.toList . Map.fromList <$> listOf ((,) <$> word <*> word)
    port <- oneof [pure Nothing, Just <$> chooseInt (1024, 65535)]
    memory <- chooseInt (4194304, 1000000000)
    scratch <- chooseInt (4096, memory `div` 2)
    cpu <- oneof [pure Nothing, Just <$> chooseInt (1, 1000)]
    health <- oneof [pure Nothing, (\p e f -> Health p e f <$ port) <$> path <*> chooseInt (100, 5000) <*> chooseInt (1, 9)]
    uid <- chooseInt (1000, 65533)
    gid <- chooseInt (1000, 65533)
    n <- chooseInt (1, 1000)
    out <- listOf (Outgoing <$> network <*> elements [Tcp, Udp] <*> chooseInt (1, 65535))
    sink <- oneof [pure Nothing, Just <$> (Sink <$> address <*> chooseInt (1, 65535) <*> path)]
    every <- chooseInt (1000, 90000)
    pure (ImageSpec name (Job argv env uid gid port memory scratch n cpu health) out (Status every sink))
  where
    word = Text.pack <$> (chooseInt (1, 12) >>= \n -> vectorOf n (elements (['a' .. 'z'] <> ['0' .. '9'] <> "-")))
    path = ("/" <>) <$> word
    address = Text.intercalate "." <$> vectorOf 4 (Text.pack . show <$> chooseInt (0, 255))
    network = (<> "/32") <$> address

propRoundTrip :: Property
propRoundTrip = forAll genSpec $ \s ->
    let d = around s
     in problems d === [] .&&. Aeson.decode (Aeson.encode d) === Just d

propNetworks :: Property
propNetworks = forAll ((,) <$> vectorOf 4 (chooseInt (0, 255)) <*> chooseInt (0, 32)) $ \(octets, prefix) ->
    let bits = foldl (\a o -> a * 256 + o) 0 octets
        clean = bits `mod` (2 ^ (32 - prefix)) == 0
        d = around ((standIn build).decl_spec){image_outgoing = [Outgoing (Text.intercalate "." (map (Text.pack . show) octets) <> "/" <> Text.pack (show prefix)) Tcp 443]}
     in (problems d == []) === clean

genEntries :: Gen [Entry]
genEntries = do
    paths <- nub <$> listOf1 (("/" <>) . Text.pack <$> vectorOf 3 (elements "abc"))
    mapM entry paths
  where
    entry p = do
        dir <- arbitrary
        if dir
            then pure (Entry p Directory "drwxr-xr-x" "0/0" Nothing Nothing "x")
            else (\d n -> Entry p Regular "-rwxr-xr-x" "0/0" (Just d) (Just n) "x") <$> (Text.pack <$> vectorOf 4 (elements "0123")) <*> (fromIntegral <$> chooseInt (0, 9))

propSame :: Property
propSame = forAll genEntries $ \es -> compareEntries es [e{entry_origin = "elsewhere"} | e <- reverse es] === []

propOneChange :: Property
propOneChange = forAll ((,) <$> genEntries <*> chooseInt (0, 1000)) $ \(es, k) ->
    let i = k `mod` length es
        e = es !! i
        others = take i es <> drop (i + 1) es
        named p x = case x of
            Missing q -> q == p
            Unexpected q -> q == p
            Differs q _ -> q == p
        one label found = let ds = compareEntries es found in counterexample (label <> show ds) (ds /= [] && all (named e.entry_path) ds)
        new = e{entry_path = "/new"}
     in one "gone" others
            .&&. one "mode" (e{entry_mode = "-rwsr-xr-x"} : others)
            .&&. one "owner" (e{entry_owner = "10000/0"} : others)
            .&&. one "content" (e{entry_sha256 = Just "f"} : others)
            .&&. one "kind" (e{entry_kind = if e.entry_kind == Regular then Directory else Regular} : others)
            .&&. one "twice" (e : es)
            .&&. compareEntries es (new : es) === [Unexpected "/new"]

listings :: Assertion
listings = do
    assertEqual
        "a directory, the root and a file"
        (Right [("/", Directory, "drwxr-xr-x", "0/0", 3), ("/sbin/x", Regular, "-rwxr-xr-x", "0/0", 700)])
        (parseListing "drwxr-xr-x 0/0                 3 1970-01-01 00:00 root\n-rwxr-xr-x 0/0               700 1970-01-01 00:00 root/sbin/x\n")
    forM_
        [ "crw-rw-rw- 0/0            1,  3 1970-01-01 00:00 root/dev/null"
        , "lrwxrwxrwx 0/0                 7 1970-01-01 00:00 root/bin -> usr/bin"
        , "prw-r--r-- 0/0                 0 1970-01-01 00:00 root/pipe"
        , "-rwxr-xr-x 0/0               700 1970-01-01 00:00 elsewhere/x"
        ]
        $ \l -> assertBool (Text.unpack l) (either (const True) (const False) (parseListing l))
    assertEqual "digests" (Map.fromList [("/a", "00ff"), ("/b/c", "11")]) (parseDigests "00ff  ./a\n11  ./b/c\nnonsense\n")

-------------------------------------------------------------------------------

propDisk :: Property
propDisk = forAll (ByteString.pack <$> listOf arbitrary) $ \secret ->
    let document = renderMachineDocument (Machine "10.0.0.2/24" Nothing [("s", "/s")] [] Nothing) [("s", secret)]
     in case renderMachineDisk document of
            Left e -> counterexample (show e) (property False)
            Right d ->
                let n = foldl (\a b -> a * 256 + fromIntegral b) 0 (ByteString.unpack (ByteString.take 4 (ByteString.drop 16 d)))
                 in (ByteString.take 16 d, ByteString.length d `mod` 512) === ("SALMON-MACHINE1\n", 0)
                        .&&. Aeson.decodeStrict (ByteString.take n (ByteString.drop 20 d)) === Just document
                        .&&. ByteString.all (== 0) (ByteString.drop (20 + n) d) === True

machineDiskNode :: Assertion
machineDiskNode = withTempDir $ \dir -> do
    let secret = "correct horse battery" :: Text
        path = dir </> "machines" </> "one.img"
        m = Machine "10.0.2.15/24" (Just "10.0.2.2") [("token", dir </> "token")] [] Nothing
        node = machineDisk path m
        checked = mapM (.check) [e | e <- nodes node, "one.img" `Text.isInfixOf` e.help]
    ByteString.writeFile (dir </> "token") (Text.encodeUtf8 secret)
    ok <- runUp node
    assertBool "written" ok
    mode <- Posix.fileMode <$> Posix.getFileStatus path
    assertEqual "for its owner alone" 0o600 (mode .&. 0o777)
    bytes <- ByteString.readFile path
    assertBool "the secret is in it" (Base64.encode (Text.encodeUtf8 secret) `ByteString.isInfixOf` bytes)
    let said = Text.unlines (concat [e.help : e.notes | e <- nodes node])
    assertBool "and in no text of the node" (not (secret `Text.isInfixOf` said) && not (Text.decodeUtf8 (Base64.encode (Text.encodeUtf8 secret)) `Text.isInfixOf` said))
    checked >>= \r -> assertBool ("satisfied: " <> show r) (r == [Success])
    ByteString.writeFile (dir </> "token") "another"
    checked >>= \r -> assertBool "a new secret is seen" (r /= [Success])
    _ <- runUp node
    Posix.setFileMode path 0o644
    checked >>= \r -> assertBool "so is another mode" (r /= [Success])
    down' <- runDown node
    assertBool "taken away" down'
    refused <- runUp (machineDisk path m{machine_address = "nowhere"})
    assertBool "a bad machine is refused" (not refused)

nodes :: Op -> [Extension]
nodes o = [n.extension | n <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o)))]

pins :: Assertion
pins = do
    let digest t = Text.length (Text.filter (`elem` ("0123456789abcdef" :: String)) t) == 64 && Text.length t == 64
    assertBool "Rust" (digest (Text.drop 1 (snd (Text.breakOnEnd "@sha256" rustImage))))
    assertBool "the kernel" (digest kernelSha256)
    assertBool "Debian" ("@sha256:" `Text.isInfixOf` head (Text.lines toolsContainerfile))
    assertBool "the tag" (Text.length (snd (Text.breakOnEnd ":" toolsTag)) == 12)

kernelOff :: Assertion
kernelOff = do
    let names = map fst kernelOptions
    assertEqual "no option twice" (length names) (length (nub names))
    forM_ (Text.words "MODULES BPF_SYSCALL IO_URING USER_NS PACKET IPV6 DEVMEM KEXEC MAGIC_SYSRQ SWAP BLK_DEV_INITRD") $ \o ->
        assertEqual (Text.unpack o) (Just "n") (lookup o kernelOptions)
    forM_ (Text.words "SECCOMP_FILTER PID_NS MEMCG NF_TABLES CMDLINE_OVERRIDE CPU_MITIGATIONS STACKPROTECTOR_STRONG") $ \o ->
        assertEqual (Text.unpack o) (Just "y") (lookup o kernelOptions)
    let ws = Text.words kernelCommandLine
    assertBool "read-only root" ("ro" `elem` ws && "rw" `notElem` ws)

confPinned :: Assertion
confPinned = assertEqual "conf" "[slot.console]\ncommand = none\n[slot.supervisor]\ncommand = /sbin/salmon-minimal-supervisor\n" supervisorConf

bothReadOnly :: Assertion
bothReadOnly = do
    let args = startArgs (Start "n" "/i.raw" "/fw" (Just "/m.img") Nothing 256 [(8081, 8080)] True "stdio")
        drives = [a | ("-drive", a) <- zip args (drop 1 args)]
    assertEqual "two" 2 (length drives)
    assertBool "read-only" (all ("readonly=on" `Text.isInfixOf`) drives)
    assertBool "forwarded from here only" ("user,id=net,hostfwd=tcp:127.0.0.1:8081-:8080" `elem` args)

guide :: Assertion
guide = do
    text <- Text.decodeUtf8 <$> ByteString.readFile "../resources/minimal-image.md"
    let blocks lang = [fst (Text.breakOn "```" b) | b <- drop 1 (Text.splitOn ("```" <> lang <> "\n") text)]
        shown = [drop 1 (Text.words (Text.replace "\\\n" " " b)) | b <- blocks "sh", "qemu-system-x86_64" `Text.isPrefixOf` b]
    assertEqual "qemu" [startArgs (Start "standin" "images/standin/image.raw" "kernel/OVMF.fd" (Just "one.img") Nothing 256 [(8080, 8080)] True "stdio")] shown
    -- the second is a program's, for "Test.GeneralMachineSpec"
    case map (Aeson.eitherDecodeStrict . Text.encodeUtf8) (take 1 (blocks "json")) of
        [Right d] -> assertEqual "no problem" [] (problems d)
        other -> assertFailure (show other)

graph :: Assertion
graph = do
    let args = podmanArgs False [("/a", "/b")] "img" ["sh"]
    assertEqual "no network" ["run", "--rm", "--pull=missing", "--security-opt=label=disable", "--network=none", "-v", "/a:/b", "img", "sh"] args
    let dag f = Dag.foldDag Dag.sameRepresentative (evalDeps (image silent podmanTrack f build (standIn build)))
        kinds f = sort [Text.takeWhile (/= ' ') (n.extension).help | n <- Map.elems (Dag.dagNodes (dag f))]
    assertEqual "the same nodes for tests" (kinds Serving) (kinds ForTests)
    let notes' f = concat [(n.extension).notes | n <- Map.elems (Dag.dagNodes (dag f))]
    assertBool "one says so" (any ("FOR TESTS" `Text.isPrefixOf`) (notes' ForTests) && not (any ("FOR TESTS" `Text.isPrefixOf`) (notes' Serving)))

{- | Another text is another representative, so a machine that is built already
would be built again. The digests are of what was rendered before there was a
general image; a change of the kernel or the programs' script is theirs to change.
-}
pinnedRendering :: Assertion
pinnedRendering =
    assertEqual
        "every node, by kind, text and notes"
        [ "4198c6d2cfeb6cafa1527bb00cc6063a337a1e48746a6aa367f905b674524ef8"
        , "4a75a7880032b5c264bb935858f0b36680125601e417d17ba77ed30fa642821d"
        , "9cdf343aae607f78825f7aaca0ccdd9d0c01c22bec5475c7842918e8515adaa3"
        , "314a09755f245db95b0abc60c30d5dc75a56d30b9899e7ec766dec335f1ec800"
        ]
        [ Follow.unDigest (Follow.digestOf (LByteString.fromStrict (Text.encodeUtf8 (Text.unlines (concat [act.shorthand : act.extension.help : act.extension.notes | act <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps g)))])))))
        | s <- [Small, RunBySalmon "/salmon-machine"]
        , f <- [Serving, ForTests]
        , let g = imageWith s silent podmanTrack f (Build "/src" "/out") (standIn (Build "/src" "/out"))
        ]
