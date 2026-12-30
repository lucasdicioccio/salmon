{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 3: "SreBox.WireGuardMesh" between two real qemu guests, with real
traffic through the tunnel.

Two guests on the test bridge ('testVmAddr5', 'testVmAddr6'), each running
@salmon-wireguard-mesh-fixture@ (see @salmon-ops-recipes\/fixtures\/WireGuardMeshFixture.hs@)
copied over ssh, since the guests have no salmon of their own. What
'passesTraffic' claims, in order:

* each guest makes its own private key (fresh every run, and never read off
  the guest); only the public halves come back, into a 'MeshSeed' declared
  here ('twoGuestMesh'), which 'genHost' fans out to one 'HostSpec' each;
* after one @up@ on each guest, ICMP crosses the tunnel both ways and the
  interface has recorded a handshake, so it went through WireGuard and not
  around it;
* TCP crosses it where a policy allows it (@left@ to @right@'s sshd) and is
  dropped where none does (@right@ to @left@'s), which is the mesh's input
  chain doing its work;
* a second @up@ succeeds and leaves the peers as they were;
* the left interface re-created by hand comes back without its key, and one
  @up@ gives it its key, port and peer again, and the traffic returns;
* a partition at the bridge ('detachFromBridge', the right guest's tap taken
  off the bridge) stops the traffic, and held past WireGuard's
  Reject-After-Time (180 s) the session is dead, so once healed the traffic
  comes back only through a /new/ handshake, which the spec checks the
  timestamp of;
* @down@ removes the peers, and the traffic stops; it keeps the private key
  and its directory (feature @4c2a80a0@), and the key read afterwards is the
  same.

Needs what every spec of this tier needs ("Test.QemuSmokeSpec") and two
rootfses with @wireguard-tools@, @nftables@ and @ping@ baked in (the test
bridge has no route out of a guest), which the fixture builds:

> sudo $(cabal list-bin salmon-wireguard-mesh-fixture) rootfs "$USER" /var/lib/salmon-test-vms/wg-left/root
> sudo $(cabal list-bin salmon-wireguard-mesh-fixture) rootfs "$USER" /var/lib/salmon-test-vms/wg-right/root

Missing any of it skips loudly, not fails. The fixture binary is built on the
host and runs on the guest, so the guest's libc must be at least as new as
the symbols it was linked against need: a fixture linked against glibc 2.43
does not load on a Debian stable (2.41) guest (see the module notes).

'tests' is the Layer 0 half: the seed the VM spec declares, the public-key
reader, and the bridge commands, with no VM.
-}
module Test.WireGuardMeshVmsSpec (
    tests,
    vmTests,

    -- * exposed for the Layer 0 half
    Guest (..),
    twoGuestMesh,
    readPublicKey,
) where

import Control.Exception (finally)
import Control.Monad (forM_, unless)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isSpace)
import Data.List (isInfixOf, sort)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (CmdSpec (..), cmdspec)
import Test.QuickCheck
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.LinuxBridge as LinuxBridge
import SreBox.WireGuardMesh
import Test.Harness
import Test.PostgresVms (sshOrDie, waitFor, waitForUpTo)

-------------------------------------------------------------------------------
-- the declaration (pure)

-- | One guest as the seed needs it.
data Guest = Guest
    { guest_name :: Text
    , guest_underlay :: Text
    -- ^ its address on the test bridge, where the other one dials it
    , guest_mesh_addr :: Text
    , guest_pubkey :: Text
    }
    deriving (Eq, Show)

meshIface :: Text
meshIface = "wgmesh"

meshPort :: Int
meshPort = 51820

meshKeyPath :: FilePath
meshKeyPath = "/root/salmon-wg-mesh/mesh.key"

{- | The mesh the VM spec declares: two peers, both with an endpoint on the
test bridge, ICMP allowed both ways, TCP 22 only from the first (group
@left@) to the second (group @right@). Anything else arriving over the mesh
is dropped by the receiver's input chain.
-}
twoGuestMesh :: Guest -> Guest -> MeshSeed
twoGuestMesh l r =
    MeshSeed
        { mesh_subnet = "10.66.0.0/24"
        , mesh_iface = meshIface
        , mesh_port = meshPort
        , mesh_privkey_path = meshKeyPath
        , mesh_peers = [peer l "left", peer r "right"]
        , mesh_policies =
            [ Policy ["left", "right"] ["left", "right"] Icmp []
            , Policy ["left"] ["right"] Tcp [PortRange 22 22]
            ]
        , mesh_routers = []
        }
  where
    peer g grp =
        PeerDecl
            { peer_name = g.guest_name
            , peer_addr = g.guest_mesh_addr
            , peer_pubkey = g.guest_pubkey
            , peer_endpoint = Just (g.guest_underlay <> ":" <> Text.pack (show meshPort))
            , peer_groups = [grp]
            , peer_keepalive = Nothing
            , peer_follow_endpoint = Nothing
            }

{- | What @wg pubkey@ printed, if it is a key: the canonical base64 of 32
bytes (43 characters, the last carrying no stray bits, then @=@), around
whitespace. Anything else -- an error message, an empty file, a private key
file's path -- is refused before it gets into a seed.
-}
readPublicKey :: String -> Either String Text
readPublicKey raw =
    let k = BS8.pack (trim raw)
     in case B64.decode k of
            Right bytes | BS.length bytes == 32 && B64.encode bytes == k -> Right (Text.pack (BS8.unpack k))
            _ -> Left ("not a WireGuard public key: " <> show (take 60 raw))
  where
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-------------------------------------------------------------------------------
-- Layer 0

newtype Key32 = Key32 BS.ByteString deriving (Show)

instance Arbitrary Key32 where
    arbitrary = Key32 . BS.pack <$> vectorOf 32 arbitrary

b64 :: BS.ByteString -> Text
b64 = Text.pack . BS8.unpack . B64.encode

-- | Two guests on the bridge with distinct keys and distinct addresses in the mesh.
data TwoGuests = TwoGuests Guest Guest deriving (Show)

instance Arbitrary TwoGuests where
    arbitrary = do
        Key32 ka <- arbitrary
        Key32 kb <- arbitrary `suchThat` (\(Key32 k) -> k /= ka)
        ua <- chooseInt (2, 254)
        ub <- chooseInt (2, 254) `suchThat` (/= ua)
        ma <- chooseInt (1, 254)
        mb <- chooseInt (1, 254) `suchThat` (/= ma)
        let g n u m k = Guest n ("10.99.0." <> tshow u) ("10.66.0." <> tshow m) (b64 k)
        pure (TwoGuests (g "left" ua ma ka) (g "right" ub mb kb))

tshow :: Show a => a -> Text
tshow = Text.pack . show

theVmGuests :: Text -> Text -> (Guest, Guest)
theVmGuests pkL pkR =
    ( Guest "left" testVmAddr5 "10.66.0.1" pkL
    , Guest "right" testVmAddr6 "10.66.0.2" pkR
    )

hostOf :: MeshSeed -> Text -> HostSpec
hostOf s n = either (error . show) id (genHost s n)

-- | Does this host's input chain accept TCP on port 22 from that address?
acceptsSshFrom :: HostSpec -> Text -> Bool
acceptsSshFrom h addr =
    any
        (\(NftRuleSpec ws) -> addr `elem` ws && "tcp" `elem` ws && "22" `elem` ws)
        h.host_input_rules

argvOf :: LinuxBridge.IpLinkCommand -> [String]
argvOf cmd = case cmdspec (Binary.prepare LinuxBridge.ipLinkCommand cmd) of
    RawCommand bin args -> bin : args
    ShellCommand sh -> [sh]

tests :: TestTree
tests =
    testGroup
        "WireGuard mesh between VMs (Layer 0 half)"
        [ testCase "the VM spec's seed is sound and pairs the two guests" $ do
            let (l, r) = theVmGuests (b64 (BS.replicate 32 1)) (b64 (BS.replicate 32 2))
                s = twoGuestMesh l r
            assertEqual "refusals" [] (map renderError (validate s))
            let hl = hostOf s "left"
                hr = hostOf s "right"
            assertEqual "left's links" [("right", Just (testVmAddr6 <> ":51820"), ["10.66.0.2/32"])] (linkSummary hl)
            assertEqual "right's links" [("left", Just (testVmAddr5 <> ":51820"), ["10.66.0.1/32"])] (linkSummary hr)
            assertEqual "left's address" "10.66.0.1/24" hl.host_addr
            assertEqual "no routes beyond the mesh" [] (hl.host_routes <> hr.host_routes)
            assertEqual "no keepalive: both sides have an endpoint" [Nothing, Nothing] (map link_keepalive (hl.host_peers <> hr.host_peers))
        , testCase "right accepts ssh from left over the mesh, left accepts none from right" $ do
            let (l, r) = theVmGuests (b64 (BS.replicate 32 1)) (b64 (BS.replicate 32 2))
                s = twoGuestMesh l r
            assertBool "right accepts left's ssh" (acceptsSshFrom (hostOf s "right") "10.66.0.1")
            assertBool "left accepts no ssh from right" (not (acceptsSshFrom (hostOf s "left") "10.66.0.2"))
        , testCase "a public key is read from wg's output and anything else is refused" $ do
            let k = b64 (BS.replicate 32 7)
            assertEqual "" (Right k) (readPublicKey (Text.unpack k <> "\n"))
            forM_ ["", "\n", "wg: command not found", Text.unpack (Text.dropEnd 1 k), Text.unpack k <> "A", "/root/salmon-wg-mesh/mesh.key"] $ \bad ->
                case readPublicKey bad of
                    Left _ -> pure ()
                    Right got -> assertFailure ("accepted " <> show bad <> " as " <> show got)
        , testCase "a bridge partition is the tap taken off the bridge, and healed by putting it back" $ do
            let off = argvOf (LinuxBridge.SetNoMaster "vmtap123456")
                on = argvOf (LinuxBridge.SetMaster "vmtap123456" testBridge)
            -- through capsh, as every ip call of LinuxBridge, so one quoted string
            assertBool (show off) ("'ip' 'link' 'set' 'vmtap123456' 'nomaster'" `elem` off)
            assertBool (show on) ("'ip' 'link' 'set' 'vmtap123456' 'master' 'salmontest0'" `elem` on)
        , testProperty "any two guests make a sound seed whose two hosts link to each other only" $
            \(TwoGuests l r) ->
                let s = twoGuestMesh l r
                 in case genAll s of
                        Left errs -> counterexample (show (map renderError errs)) False
                        Right hs ->
                            let byName n = head [h | h <- hs, h.host_name == n]
                                hl = byName "left"
                                hr = byName "right"
                             in conjoin
                                    [ map link_pubkey hl.host_peers === [r.guest_pubkey]
                                    , map link_pubkey hr.host_peers === [l.guest_pubkey]
                                    , map link_allowed_ips hl.host_peers === [[r.guest_mesh_addr <> "/32"]]
                                    , map link_allowed_ips hr.host_peers === [[l.guest_mesh_addr <> "/32"]]
                                    , property (acceptsSshFrom hr l.guest_mesh_addr)
                                    , property (not (acceptsSshFrom hl r.guest_mesh_addr))
                                    ]
        , testProperty "a host spec survives the trip to the guest (JSON, as the fixture reads it)" $
            \(TwoGuests l r) ->
                let s = twoGuestMesh l r
                 in conjoin [Aeson.decode (Aeson.encode h) === Just h | Right h <- [genHost s "left", genHost s "right"]]
        , testProperty "every 32-byte key is read back as itself" $
            \(Key32 k) -> readPublicKey (BS8.unpack (B64.encode k) <> "\n") === Right (b64 k)
        , testProperty "a key with a byte too many or too few is refused" $
            \(Key32 k) (Positive n) ->
                let shorter = BS.take (32 - (n `mod` 32) - 1) k
                    longer = k <> BS.replicate (n `mod` 8 + 1) 0
                 in conjoin
                        [ counterexample "shorter" (isLeft' (readPublicKey (BS8.unpack (B64.encode shorter))))
                        , counterexample "longer" (isLeft' (readPublicKey (BS8.unpack (B64.encode longer))))
                        ]
        ]
  where
    linkSummary h = [(p.link_name, p.link_endpoint, p.link_allowed_ips) | p <- h.host_peers]
    isLeft' = either (const True) (const False)

-------------------------------------------------------------------------------
-- Layer 3

leftRootfs, rightRootfs :: FilePath
leftRootfs = vmRootfs "wg-left"
rightRootfs = vmRootfs "wg-right"

vmTests :: TestTree
vmTests =
    sequentialTestGroup
        "WireGuard mesh (Layer 3, real traffic between two VMs)"
        AllFinish
        [testCase "passes ICMP and TCP through the tunnel, honours policy, re-handshakes after a partition" passesTraffic]

requireWgVmPrereqs :: (FilePath -> IO ()) -> IO ()
requireWgVmPrereqs act = do
    optedIn <- vmTierOptedIn
    privileged <- hasVmPrivileges
    hasQemu <- (/= Nothing) <$> findExecutable "qemu-system-x86_64"
    fixture <- findExecutable "salmon-wireguard-mesh-fixture"
    hasL <- doesFileExist (leftRootfs <> "/etc/issue")
    hasR <- doesFileExist (rightRootfs <> "/etc/issue")
    case fixture of
        _
            | not optedIn -> skip vmTierOptInSkip
            | not privileged -> skip "needs root, or ip/qemu-system-x86_64 setcap'd (see Test.Harness.hasVmPrivileges)"
            | not hasQemu -> skip "qemu-system-x86_64 not found on PATH"
            | not hasL -> skip ("no VM rootfs at " <> leftRootfs <> " (see Test.WireGuardMeshVmsSpec)")
            | not hasR -> skip ("no VM rootfs at " <> rightRootfs <> " (see Test.WireGuardMeshVmsSpec)")
        Nothing -> skip "salmon-wireguard-mesh-fixture not on PATH (cabal test puts it there)"
        -- the container build when there is one: the host's may need a newer glibc than the guest's
        Just bin -> guestBinary "salmon-wireguard-mesh-fixture" (pure bin) >>= act
  where
    skip msg = hPutStrLn stderr ("SKIPPED: " <> msg)

passesTraffic :: IO ()
passesTraffic = requireWgVmPrereqs $ \fixture ->
    withVmAt testVmAddr5 leftRootfs $ \vmL ->
        withVmAt testVmAddr6 rightRootfs $ \vmR -> withTempDir $ \tmp -> do
            forM_ [vmL, vmR] $ \vm -> do
                scpToVm vm fixture "/root/wg-mesh-fixture"
                sshOrDie vm ["chmod", "+x", "/root/wg-mesh-fixture"]
                -- a rootfs outlives its VM, and so would last run's key
                sshOrDie vm ["rm", "-f", meshKeyPath, meshKeyPath <> ".pub"]
            pkL <- publicKeyOf vmL
            pkR <- publicKeyOf vmR
            let (l, r) = theVmGuests pkL pkR
                s = twoGuestMesh l r
            specs <- either (fail . show . map renderError) pure (genAll s)
            let specOf n = head [h | h <- specs, h.host_name == n]
                deliver vm h = do
                    let local = tmp </> Text.unpack h.host_name <> ".json"
                    LBS.writeFile local (Aeson.encode h)
                    scpToVm vm local "/root/wg-mesh-host.json"
                    fixtureOrDie vm "up"
            deliver vmL (specOf "left")
            deliver vmR (specOf "right")

            -- ICMP both ways, through WireGuard
            waitFor "left never reached right over the mesh" (pings vmL r.guest_mesh_addr)
            waitFor "right never reached left over the mesh" (pings vmR l.guest_mesh_addr)
            hsL0 <- latestHandshake vmL pkR
            hsR0 <- latestHandshake vmR pkL
            assertBool ("no handshake recorded on left: " <> show hsL0) (hsL0 > 0)
            assertBool ("no handshake recorded on right: " <> show hsR0) (hsR0 > 0)

            -- TCP where a policy allows it, and not where none does
            (_, banner, _) <- tcpBanner vmL r.guest_mesh_addr
            assertBool ("right's sshd did not answer left over the mesh: " <> banner) ("SSH-2.0" `isInfixOf` banner)
            (code, refused, _) <- tcpBanner vmR l.guest_mesh_addr
            assertBool ("left's sshd answered right over the mesh, which no policy allows: " <> refused) (code /= ExitSuccess && not ("SSH-2.0" `isInfixOf` refused))

            -- a second pass changes nothing
            peersL <- peersOf vmL
            fixtureOrDie vmL "up"
            fixtureOrDie vmR "up"
            peersL' <- peersOf vmL
            assertEqual "a second up moved left's peers" peersL peersL'
            assertEqual "left's peers" [Text.unpack pkR] peersL

            -- the interface deleted and made again by somebody else, up and
            -- with its address, so that its own check is content: WG.server's
            -- must not be, and one more pass puts the key and port back. (A
            -- fixture from before that check passes too: it always applied.
            -- See the NOTE line for which one ran.)
            forM_
                [ ["ip", "link", "del", meshIf]
                , ["ip", "link", "add", "dev", meshIf, "type", "wireguard"]
                , ["ip", "address", "add", Text.unpack (specOf "left").host_addr, "dev", meshIf]
                , ["ip", "link", "set", "up", meshIf]
                ]
                (sshOrDie vmL)
            wgShow vmL "public-key" >>= assertEqual "the new interface has no key" "(none)"
            fixtureOrDie vmL "up"
            wgShow vmL "public-key" >>= assertEqual "left's key is back" (Text.unpack pkL)
            wgShow vmL "listen-port" >>= assertEqual "left's port is back" (show meshPort)
            peersOf vmL >>= assertEqual "left's peer is back" [Text.unpack pkR]
            waitFor "left never reached right again over the re-created interface" (pings vmL r.guest_mesh_addr)

            -- a partition at the bridge, held past Reject-After-Time: the
            -- handshake read just before it is the last the old session had
            hsBefore <- latestHandshake vmL pkR
            (detachFromBridge vmR >> partitioned vmL r) `finally` reattachToBridge vmR
            waitForUpTo 60 "left never reached right again after the partition healed" (pings vmL r.guest_mesh_addr)
            hsL1 <- latestHandshake vmL pkR
            assertBool ("the traffic came back without a new handshake: " <> show (hsBefore, hsL1)) (hsL1 >= hsBefore + 180)

            -- down takes the peers away, and the traffic with them
            fixtureOrDie vmL "down"
            peersAfter <- peersOf vmL
            assertEqual "left still has peers after down" [] peersAfter
            (downCode, _, _) <- ping1 vmL r.guest_mesh_addr
            assertBool "left still reaches right after down" (downCode /= ExitSuccess)

            -- the down succeeded (fixtureOrDie) and kept the private key with
            -- its directory (feature 4c2a80a0, the owner's answer): the next
            -- key read is the same key, which a later up reuses
            (keyCode, _, _) <- sshToVm vmL ["test", "-f", meshKeyPath]
            assertEqual "left's private key was kept by down" ExitSuccess keyCode
            pkL' <- publicKeyOf vmL
            assertEqual "the kept key is the key the peers carry" pkL pkL'
  where
    meshIf = Text.unpack meshIface

    wgShow vm field = do
        (code, out, err) <- sshToVm vm ["wg", "show", meshIf, field]
        unless (code == ExitSuccess) (fail ("wg show " <> field <> " failed: " <> out <> err))
        pure (filter (not . isSpace) out)

    fixtureOrDie vm mode = sshOrDie vm ["/root/wg-mesh-fixture", mode, "/root/wg-mesh-host.json"]

    publicKeyOf vm = do
        (code, out, err) <- sshToVm vm ["/root/wg-mesh-fixture", "pubkey", meshKeyPath]
        unless (code == ExitSuccess) (fail ("pubkey failed: " <> out <> err))
        -- the fixture prints its pass's reports first; the key is the last line
        either fail pure (readPublicKey (lastLine out))

    lastLine out = case filter (not . all isSpace) (lines out) of
        [] -> ""
        ls -> last ls

    ping1 vm addr = sshToVm vm ["ping", "-c", "1", "-W", "2", Text.unpack addr]
    pings vm addr = do
        (code, out, err) <- ping1 vm addr
        pure (code == ExitSuccess, out <> err)

    -- the first bytes sshd sends; bash's /dev/tcp so the guest needs no nc
    tcpBanner vm addr =
        sshToVm
            vm
            [ "timeout"
            , "5"
            , "bash"
            , "-c"
            , quoteForRemoteShell ("exec 3<>/dev/tcp/" <> Text.unpack addr <> "/22 && head -c 7 <&3")
            ]

    peersOf vm = do
        (code, out, err) <- sshToVm vm ["wg", "show", Text.unpack meshIface, "peers"]
        unless (code == ExitSuccess) (fail ("wg show peers failed: " <> out <> err))
        pure (sort (filter (not . null) (lines out)))

    -- seconds since the epoch of the last handshake with that peer; 0 is none
    latestHandshake :: VmAccess -> Text -> IO Integer
    latestHandshake vm pk = do
        (code, out, err) <- sshToVm vm ["wg", "show", Text.unpack meshIface, "latest-handshakes"]
        unless (code == ExitSuccess) (fail ("wg show latest-handshakes failed: " <> out <> err))
        case [ts | [k, ts] <- map words (lines out), k == Text.unpack pk] of
            [ts] | [(n, "")] <- reads ts -> pure n
            _ -> fail ("no handshake line for the peer in: " <> out)

    -- while the right guest is off the bridge: the left one cannot reach it,
    -- and keeps trying long enough for the session's keys to be refused
    partitioned vmL r = do
        (code, _, _) <- ping1 vmL r.guest_mesh_addr
        assertBool "left reached right through a partition" (code /= ExitSuccess)
        -- 190 s: past Reject-After-Time (180 s), so no packet may use the
        -- old session, and what follows the heal is a fresh handshake
        sshOrDie vmL ["bash", "-c", quoteForRemoteShell ("for i in $(seq 1 38); do ping -c 1 -W 1 " <> Text.unpack r.guest_mesh_addr <> " >/dev/null 2>&1; sleep 4; done; true")]
