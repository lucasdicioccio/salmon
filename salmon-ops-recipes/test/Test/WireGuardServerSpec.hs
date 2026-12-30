{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | 'WG.server''s @check@: an interface re-created without its private key, a
changed listen port and a changed key file are noticed, by @run up@ and under
@run serve@.

Layer 0: the decision and the parsers (cases and properties), and the check
and @up@ against a stand-in for @wg@ that records how it was called.

Layer 2: rootless podman, @alpine:3@ run @--privileged@, a real WireGuard
interface in the container's own network namespace, every process forwarded
with @podman exec@. The key file is in a directory mounted at the same path in
the container, since the check reads it from salmon's file system and @wg set@
from the container's.
-}
module Test.WireGuardServerSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_, unless, void)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isAlphaNum)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import System.CPUTime (getCPUTime)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import System.Process (CmdSpec (..), CreateProcess (..), readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (Gen, Property, arbitrary, choose, conjoin, counterexample, elements, forAll, frequency, oneof, property, testProperty, vectorOf, (===))
import qualified Test.Tasty.QuickCheck as QC

import Salmon.Actions.UpDown (CheckResult (..), Report (..))
import qualified Salmon.Actions.Upkeep as Upkeep
import Salmon.Builtin.Extension (Extension (..), Op, deps, evalDeps, ignoreTrack, op)
import Salmon.Builtin.Nodes.NetNamespace (NetNs (..), NetSite (..))
import Salmon.Builtin.Nodes.WireGuard (WgAnswer (..))
import qualified Salmon.Builtin.Nodes.WireGuard as WG
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Status (Direction (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter, ReporterM (..), silent)

import qualified SreBox.WireGuardMesh as Mesh

import Test.Harness (requireExecutable, runUpCapturing, withTempDir)

tests :: TestTree
tests =
    testGroup
        "WG.server's check"
        [ testGroup "Layer 0" layer0
        , testGroup "Layer 0 (QuickCheck)" properties
        , testGroup "Layer 0 (a stand-in for wg)" standIn
        , testGroup "Layer 2 (rootless podman, a real interface)" layer2
        ]

keyA, keyB :: Text
keyA = keyOf 1
keyB = keyOf 2

keyOf :: Int -> Text
keyOf n = b64 (ByteString.replicate 32 (fromIntegral n))

b64 :: ByteString.ByteString -> Text
b64 = Text.pack . BS8.unpack . B64.encode

-------------------------------------------------------------------------------

layer0 :: [TestTree]
layer0 =
    [ testCase "in place: the declared port and the key file's key" $
        assertEqual "" Success (WG.serverVerdict 51820 (WgSays 51820) (WgSays (Just keyA)) (Just keyA))
    , testCase "a re-created interface: no key, on a port of the kernel's" $
        assertEqual "" (Failure "the interface has no private key") (WG.serverVerdict 51820 (WgSays 34205) (WgSays Nothing) Nothing)
    , testCase "another port" $
        assertEqual "" (Failure "listen-port is 34205, not 51820") (WG.serverVerdict 51820 (WgSays 34205) (WgSays (Just keyA)) (Just keyA))
    , testCase "another key than the file's" $
        assertEqual "" (Failure "the interface's key is not the key file's") (WG.serverVerdict 51820 (WgSays 51820) (WgSays (Just keyB)) (Just keyA))
    , testCase "no interface" $
        assertEqual "" (Failure "no such interface") (WG.serverVerdict 51820 WgNoInterface WgNoInterface Nothing)
    , testCase "may not ask: Unknown" $
        assertEqual "" Unknown (WG.serverVerdict 51820 WgUnreadable WgUnreadable Nothing)
    , testCase "a key on the interface and none in the file: Unknown" $
        assertEqual "" Unknown (WG.serverVerdict 51820 (WgSays 51820) (WgSays (Just keyA)) Nothing)
    , testCase "a port declared as 0 is any port" $
        assertEqual "" Success (WG.serverVerdict 0 (WgSays 34205) (WgSays (Just keyA)) (Just keyA))
    , testCase "what wg prints" $ do
        let failed = WG.wgAnswer WG.parseListenPort (ExitFailure 1) ""
        assertEqual "" (WgSays 51820) (WG.wgAnswer WG.parseListenPort ExitSuccess "51820\n" "")
        assertEqual "" WgUnreadable (WG.wgAnswer WG.parseListenPort ExitSuccess "" "")
        assertEqual "" WgUnreadable (WG.wgAnswer WG.parseListenPort ExitSuccess "65536\n" "")
        assertEqual "" (WgSays Nothing) (WG.wgAnswer WG.parsePublicKey ExitSuccess "(none)\n" "")
        assertEqual "" (WgSays (Just keyA)) (WG.wgAnswer WG.parsePublicKey ExitSuccess (keyA <> "\n") "")
        assertEqual "" WgNoInterface (failed "Unable to access interface: No such device\n")
        assertEqual "" WgUnreadable (failed "Unable to access interface: Operation not permitted\n")
        assertEqual "" WgUnreadable (failed "nsenter: cannot open /run/netns/x: No such file or directory\n")
    , testCase "a mesh host's server node has the check" $ do
        let seed =
                Mesh.MeshSeed
                    { Mesh.mesh_subnet = "10.66.0.0/24"
                    , Mesh.mesh_iface = "salmon-none"
                    , Mesh.mesh_port = 51820
                    , Mesh.mesh_privkey_path = "/nonexistent/wg.key"
                    , Mesh.mesh_peers = []
                    , Mesh.mesh_policies = []
                    , Mesh.mesh_routers = []
                    }
            peer = Mesh.PeerDecl{Mesh.peer_name = "spoke", Mesh.peer_addr = "10.66.0.2", Mesh.peer_pubkey = keyA, Mesh.peer_endpoint = Nothing, Mesh.peer_groups = [], Mesh.peer_keepalive = Nothing, Mesh.peer_follow_endpoint = Nothing}
        h <- either (fail . show . map Mesh.renderError) pure (Mesh.genHost seed{Mesh.mesh_peers = [peer]} "spoke")
        v <- (theNode "wireguard-server" (Mesh.hostOp silent (Mesh.Binaries ignoreTrack ignoreTrack ignoreTrack ignoreTrack) h)).check
        assertBool (show v) (v /= Immaterial && v /= Success)
    ]

-------------------------------------------------------------------------------

genKey :: Gen Text
genKey = b64 . ByteString.pack <$> vectorOf 32 arbitrary

genAnswer :: Gen a -> Gen (WgAnswer a)
genAnswer g = frequency [(4, WgSays <$> g), (1, pure WgNoInterface), (1, pure WgUnreadable)]

-- | Bytes a command could print, the given key among them or not.
genOutput :: Text -> Gen Text
genOutput key = do
    pieces <- QC.listOf (oneof [pure key, Text.pack <$> arbitrary, elements ["\n", "\t", " ", "(none)", "51820", "No such device", "Key is not the correct length or format: `"]])
    pure (Text.concat pieces)

properties :: [TestTree]
properties =
    [ testProperty "Success exactly when port and key are the declared ones; Unknown exactly when nothing known is wrong" $
        forAll inputs $ \(port, p, k, file) ->
            let v = WG.serverVerdict port p k file
                portOk = case p of WgSays n -> Just (port == 0 || n == port); WgNoInterface -> Just False; WgUnreadable -> Nothing
                keyOk = case (k, file) of
                    (WgSays (Just a), Just b) -> Just (a == b)
                    (WgSays (Just _), Nothing) -> Nothing
                    (WgSays Nothing, _) -> Just False
                    (WgNoInterface, _) -> Just False
                    (WgUnreadable, _) -> Nothing
             in QC.classify (v == Success) "success" $
                    QC.classify (v == Unknown) "unknown" $
                        counterexample (show v) $
                            case (portOk, keyOk) of
                                (Just True, Just True) -> v === Success
                                (Just False, _) -> isFailure v
                                (_, Just False) -> isFailure v
                                _ -> v === Unknown
    , testProperty "whatever wg prints, no verdict quotes it: neither the key nor anything around it" $
        forAll genKey $ \key ->
            forAll ((,,,,) <$> code <*> code <*> oneof [pure "51820", genOutput key] <*> oneof [pure keyA, genOutput key] <*> genOutput key) $ \(c1, c2, out1, out2, err) ->
                -- the key as the file's public one: a wg pubkey that repeated its input
                forAll (elements [Nothing, Just key]) $ \file ->
                    let v = WG.serverVerdict 51820 (WG.wgAnswer WG.parseListenPort c1 out1 err) (WG.wgAnswer WG.parsePublicKey c2 out2 err) file
                     in conjoin
                            [ counterexample (show v) (not (Text.unpack (Text.take 43 key) `isInfixOf` show v))
                            , counterexample (show v) (fixedText v)
                            ]
    , testProperty "a port and a key are read back from what wg prints" $
        forAll ((,) <$> choose (0, 65535) <*> genKey) $ \(p, k) ->
            conjoin
                [ WG.parseListenPort (Text.pack (show p) <> "\n") === Just p
                , WG.parsePublicKey (k <> "\n") === Just (Just k)
                ]
    , testProperty "a key is 32 bytes in base64 and nothing else, spare bits included" $
        forAll (oneof [genKey, almostKey, Text.pack <$> arbitrary]) $ \k ->
            WG.looksLikeKey k === (either (const False) (\bytes -> ByteString.length bytes == 32 && b64 bytes == k) (B64.decode (utf8ish k)))
    ]
  where
    code = elements [ExitSuccess, ExitFailure 1]
    inputs = do
        port <- elements [0, 51820, 51821]
        p <- genAnswer (elements [51820, 51821, 34205])
        k <- genAnswer (elements [Nothing, Just keyA, Just keyB])
        file <- elements [Nothing, Just keyA, Just keyB]
        pure (port, p, k, file)
    isFailure :: CheckResult -> Property
    isFailure (Failure _) = property True
    isFailure v = counterexample (show v) False
    -- a reason is one of the sentences below, with nothing in it but numbers
    fixedText (Failure t) = Text.filter (`notElem` ['0' .. '9']) t `elem` ["no such interface", "the interface has no private key", "listen-port is , not ", "the interface's key is not the key file's"]
    fixedText _ = True
    almostKey = do
        k <- genKey
        i <- choose (0, 43)
        c <- elements (['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "+/= ")
        pure (Text.take i k <> Text.singleton c <> Text.drop (i + 1) k)
    -- bytes outside ASCII are no base64 either way
    utf8ish = BS8.pack . map (\c -> if c > '\DEL' then '!' else c) . Text.unpack

-------------------------------------------------------------------------------

{- | A stand-in for @wg@: a script given what each call prints, which logs its
arguments. The body runs with the directory, the wrapper that starts it and
the log's reader.
-}
withStandIn :: String -> (FilePath -> (CreateProcess -> CreateProcess) -> IO [String] -> IO a) -> IO a
withStandIn body act = withTempDir $ \dir -> do
    let script = dir </> "wg"
        logged = dir </> "log"
    writeFile logged ""
    writeFile script (unlines ["#!/bin/sh", "echo \"$*\" >> '" <> logged <> "'", "case \"$*\" in", body, "esac"])
    setFileMode script 0o755
    let wrap p = case cmdspec p of
            RawCommand _ args -> p{cmdspec = RawCommand "sh" (script : args)}
            ShellCommand _ -> error "a shell command"
    act dir wrap (lines . BS8.unpack <$> BS8.readFile logged)

answering :: Text -> String -> String
answering pub pubkey =
    unlines
        [ "  *listen-port) echo 51820 ;;"
        , "  *public-key) echo '" <> Text.unpack pub <> "' ;;"
        , "  pubkey) " <> pubkey <> " ;;"
        ]

standIn :: [TestTree]
standIn =
    [ testCase "the check asks for the port and the public key, and gives the private key on standard input only" $
        withStandIn (answering keyB ("[ \"$(cat)\" = '" <> Text.unpack keyA <> "' ] && echo '" <> Text.unpack keyB <> "'")) $ \dir wrap calls -> do
            let path = dir </> "wg0.key"
            writeFile path (Text.unpack keyA <> "\n")
            v <- WG.checkServerVia wrap HostNetwork "wg0" path 51820
            assertEqual "" Success v
            calls >>= assertEqual "" ["show wg0 listen-port", "show wg0 public-key", "pubkey"]
    , testCase "a wg pubkey that fails and repeats the key: Unknown, without the key" $
        withStandIn (answering keyB "cat; cat >&2; exit 1") $ \dir wrap _ -> do
            writeFile (dir </> "wg0.key") (Text.unpack keyA)
            WG.checkServerVia wrap HostNetwork "wg0" (dir </> "wg0.key") 51820 >>= assertEqual "" Unknown
    , testCase "a wg pubkey that repeats the key as its answer: the reason does not have it" $
        withStandIn (answering keyB "cat") $ \dir wrap _ -> do
            writeFile (dir </> "wg0.key") (Text.unpack keyA)
            v <- WG.checkServerVia wrap HostNetwork "wg0" (dir </> "wg0.key") 51820
            assertEqual "" (Failure "the interface's key is not the key file's") v
    , testCase "a missing key file: Unknown; on an interface without a key, Failure, and the file is not looked for" $ do
        withStandIn (answering keyB "cat") $ \dir wrap calls -> do
            WG.checkServerVia wrap HostNetwork "wg0" (dir </> "absent") 51820 >>= assertEqual "" Unknown
            calls >>= assertEqual "" ["show wg0 listen-port", "show wg0 public-key"]
        withStandIn (answering "(none)" "cat") $ \dir wrap _ ->
            WG.checkServerVia wrap HostNetwork "wg0" (dir </> "absent") 51820 >>= assertEqual "" (Failure "the interface has no private key")
    , testCase "no wg on the machine: Unknown, not an exception" $
        WG.checkServerVia (\p -> p{cmdspec = RawCommand "/nonexistent/wg" []}) HostNetwork "wg0" "/nonexistent/key" 51820 >>= assertEqual "" Unknown
    , testCase "up refuses a file that is there and holds no key, without quoting it or starting wg" $
        forM_ ["", "\n", Text.take 43 keyA, Text.take 43 keyA <> "!", Text.take 42 keyA <> "B=", keyA <> "x", " " <> keyA] $ \content ->
            withStandIn "  *) ;;" $ \dir wrap calls -> do
                let path = dir </> "wg0.key"
                writeFile path (Text.unpack content)
                r <- try (serverNode wrap silent path).up
                case r of
                    Right () -> assertFailure ("accepted " <> show content)
                    Left (e :: SomeException) -> do
                        assertBool (show e) (path `isInfixOf` show e)
                        assertBool "quoted" (not (take 20 (Text.unpack keyA) `isInfixOf` show e))
                calls >>= assertEqual "" []
    , testCase "up takes a key with or without its line end, and leaves a missing file to wg" $
        withStandIn "  *) ;;" $ \dir wrap calls -> do
            forM_ [keyA, keyA <> "\n"] $ \content -> do
                writeFile (dir </> "wg0.key") (Text.unpack content)
                (serverNode wrap silent (dir </> "wg0.key")).up
            (serverNode wrap silent (dir </> "absent")).up
            length <$> calls >>= assertEqual "" 3
    ]
  where
    serverNode wrap r path = theNode "wireguard-server" (WG.serverVia wrap HostNetwork r ignoreTrack ignoreTrack ignoreTrack "wg0" path 51820)

-------------------------------------------------------------------------------

dagOf :: Op -> Dag.Dag Extension
dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps

theNode :: Text -> Op -> Extension
theNode short o = case [a.extension | a <- Map.elems (Dag.dagNodes (dagOf o)), a.shorthand == short] of
    [e] -> e
    es -> error ("expected one " <> Text.unpack short <> " node, got " <> show (length es))

-------------------------------------------------------------------------------
-- Layer 2

podman :: [String] -> IO (ExitCode, String, String)
podman args = readProcessWithExitCode "podman" args ""

must :: String -> [String] -> IO String
must name argv = do
    (code, out, err) <- podman (["exec", "-i", name] <> argv)
    assertEqual (unwords argv <> ": " <> err) ExitSuccess code
    pure (Text.unpack (Text.strip (Text.pack out)))

inContainerAs :: [String] -> String -> CreateProcess -> CreateProcess
inContainerAs opts name p = case cmdspec p of
    RawCommand exe args -> p{cmdspec = RawCommand "podman" (["exec", "-i"] <> opts <> [name, exe] <> args)}
    ShellCommand _ -> error "inContainer: a shell command"

{- | A container of this test's own, the directory mounted at its own path.
@wg@ is copied away from @\/usr\/bin@: the AppArmor profile some hosts have
for that path lets it read under @\/etc\/wireguard@ only, in a container too.
-}
withContainer :: (String -> FilePath -> IO a) -> IO a
withContainer act = withTempDir $ \dir -> do
    t <- getCPUTime
    let name = "salmon-wgserver-l2-" <> filter isAlphaNum (show t)
    (code, _, err) <- podman ["run", "-d", "--rm", "--privileged", "--name", name, "-v", dir <> ":" <> dir, "docker.io/library/alpine:3", "sleep", "900"]
    ( do
            assertEqual ("podman run: " <> err) ExitSuccess code
            _ <- must name ["apk", "add", "-q", "iproute2", "wireguard-tools-wg"]
            _ <- must name ["cp", "/usr/bin/wg", "/usr/local/bin/wg"]
            act name dir
        )
        `finally` void (podman ["rm", "-f", "-t", "0", name])

layer2 :: [TestTree]
layer2 =
    [ testCase "run up: a lost key, another port, another key file; nothing when in place; the peers stay" $
        requireExecutable "podman" $ withContainer $ \name dir -> do
            fx <- fixture name dir
            shows <- newIORef []
            let r = ReporterM (\rep -> modifyIORef' shows (show rep :)) :: Reporter WG.Report
                node = graph fx r
                check = (theNode "wireguard-server" node).check
                up = runUpCapturing node
                inPlace pub = do
                    must name ["wg", "show", "wg0", "public-key"] >>= assertEqual "the interface's key" pub
                    must name ["wg", "show", "wg0", "listen-port"] >>= assertEqual "the port" "51820"
                    peersOf name >>= assertEqual "the peers" (sort [fx.peer1 <> "\t10.66.0.2/32", fx.peer2 <> "\t10.66.0.3/32"])
                    check >>= assertEqual "check" Success
            check >>= assertEqual "before anything" (Failure "no such interface")
            applied <$> up >>= assertEqual "first pass" (sort ("wireguard-iface" : "wireguard-server" : replicate 2 "wireguard-peer"))
            inPlace fx.pubA
            applied <$> up >>= assertEqual "second pass: nothing" []

            -- made again by somebody else, up and with its address
            recreate name
            check >>= assertEqual "re-created" (Failure "the interface has no private key")
            applied <$> up >>= assertEqual "the key and the port, and the peers that went with the interface" ["wireguard-peer", "wireguard-peer", "wireguard-server"]
            inPlace fx.pubA

            -- the key taken away under the peers
            _ <- must name ["wg", "set", "wg0", "private-key", "/dev/null"]
            check >>= assertEqual "no key" (Failure "the interface has no private key")
            applied <$> up >>= assertEqual "the server only" ["wireguard-server"]
            inPlace fx.pubA

            _ <- must name ["wg", "set", "wg0", "listen-port", "40000"]
            check >>= assertEqual "another port" (Failure "listen-port is 40000, not 51820")
            applied <$> up >>= assertEqual "the server only" ["wireguard-server"]
            inPlace fx.pubA

            -- another key in the declared file
            _ <- must name ["cp", dir </> "b.key", dir </> "wg0.key"]
            check >>= assertEqual "a changed key file" (Failure "the interface's key is not the key file's")
            applied <$> up >>= assertEqual "the server only" ["wireguard-server"]
            inPlace fx.pubB
            applied <$> up >>= assertEqual "nothing" []

            -- what cannot be told, and a file without a key
            WG.checkServerVia (inContainerAs ["-u", "nobody"] name) HostNetwork "wg0" (dir </> "wg0.key") 51820 >>= assertEqual "not root" Unknown
            WG.checkServerVia (inContainerAs [] name) (InNetNs (NetNs "absent")) "wg0" (dir </> "wg0.key") 51820 >>= assertEqual "no namespace" Unknown
            _ <- must name ["mv", dir </> "wg0.key", dir </> "aside.key"]
            check >>= assertEqual "the file is gone" Unknown
            keyFile <- readFile (dir </> "aside.key")
            let spoilt = take 43 keyFile <> "!"
            _ <- writeFile (dir </> "wg0.key") spoilt
            check >>= assertEqual "a spoilt file" Unknown
            reports <- up
            assertBool "up fails on a spoilt file" (not (null [() | Failed _ _ <- reports]))
            must name ["wg", "show", "wg0", "public-key"] >>= assertEqual "the interface keeps its key" fx.pubB

            -- what wg set itself says of such a file: why up looks first
            (_, _, said) <- podman ["exec", name, "wg", "set", "wg0", "private-key", dir </> "wg0.key"]
            assertBool "wg set quotes a spoilt key file (if it no longer does, refuseKeyFile has one reason less)" (take 43 keyFile `isInfixOf` said)

            keys <- mapM (readFile . (dir </>)) ["a.key", "b.key"]
            everything <- (<> map show reports) <$> readIORef shows
            assertBool "something was reported" (not (null everything))
            forM_ keys $ \k -> assertBool "a private key in a report" (not (any (take 43 k `isInfixOf`) everything))
    , testCase "run serve: an interface deleted and re-created gets its key, port and peers back" $
        requireExecutable "podman" $ withContainer $ \name dir -> do
            fx <- fixture name dir
            let tended = const (Just (Upkeep.Tend TurnUp Upkeep.Unsettled))
                good = do
                    (c1, k, _) <- podman ["exec", name, "wg", "show", "wg0", "public-key"]
                    (c2, p, _) <- podman ["exec", name, "wg", "show", "wg0", "listen-port"]
                    (c3, ps, _) <- podman ["exec", name, "wg", "show", "wg0", "peers"]
                    pure ((c1, c2, c3) == (ExitSuccess, ExitSuccess, ExitSuccess) && lines k == [fx.pubA] && lines p == ["51820"] && length (lines ps) == 2)
            Upkeep.withUpkeep silent tended (dagOf (graph fx silent)) $ \_ -> do
                eventually "brought up" 60 good
                _ <- must name ["ip", "link", "del", "wg0"]
                eventually "back after a deletion" 180 good
                recreate name
                eventually "back after a re-creation by somebody else" 180 good
    ]

data Fixture = Fixture
    { wrapped :: CreateProcess -> CreateProcess
    , keyPath :: FilePath
    , pubA, pubB, peer1, peer2 :: String
    }

fixture :: String -> FilePath -> IO Fixture
fixture name dir = do
    _ <- must name ["sh", "-c", "umask 077; cd '" <> dir <> "' && for k in a b p1 p2; do wg genkey > $k.key && wg pubkey < $k.key > $k.pub; done; cp a.key wg0.key"]
    let pub k = must name ["cat", dir </> (k <> ".pub")]
    Fixture (inContainerAs [] name) (dir </> "wg0.key") <$> pub "a" <*> pub "b" <*> pub "p1" <*> pub "p2"

-- | The interface, its server node, two peers standing on it, as a mesh host has them.
graph :: Fixture -> Reporter WG.Report -> Op
graph fx r = op "wg-test" (deps [peerOp fx.peer1 "10.66.0.2/32", peerOp fx.peer2 "10.66.0.3/32"]) (\a -> a{ref = mkRef "wg-test" ("wg0" :: Text)})
  where
    iface = Track $ \n -> WG.ifaceVia fx.wrapped HostNetwork r ignoreTrack n (WG.Ipv4Cidr "10.66.0.1" 24)
    server = WG.serverVia fx.wrapped HostNetwork r ignoreTrack ignoreTrack iface "wg0" fx.keyPath 51820
    peerOp k ips = WG.peerWithVia fx.wrapped HostNetwork r ignoreTrack iface ignoreTrack "wg0" (WG.PeerKeyValue (Text.pack k)) Nothing ips Nothing `inject` server

-- | The wireguard nodes a pass applied, sorted.
applied :: [Report Extension] -> [Text]
applied reports = sort [a.shorthand | Done a <- reports, "wireguard-" `Text.isPrefixOf` a.shorthand]

peersOf :: String -> IO [String]
peersOf name = sort . lines <$> must name ["wg", "show", "wg0", "allowed-ips"]

recreate :: String -> IO ()
recreate name =
    void (must name ["sh", "-c", "ip link del wg0 && ip link add dev wg0 type wireguard && ip address add 10.66.0.1/24 dev wg0 && ip link set up wg0"])

eventually :: String -> Int -> IO Bool -> IO ()
eventually what seconds act = go (seconds * 2)
  where
    go :: Int -> IO ()
    go 0 = assertFailure ("not within " <> show seconds <> " s: " <> what)
    go n = do
        ok <- act
        unless ok (threadDelay 500000 >> go (n - 1))
