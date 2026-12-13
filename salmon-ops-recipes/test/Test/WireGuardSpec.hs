{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "Salmon.Builtin.Nodes.WireGuard"'s checks and
commands: what @wg show IF dump@ and @ip -o ...@ output has to say about a
declared peer or interface, and the argv of the new @wg@ commands. The dump
lines are tab separated, as @wg@ prints them (interface line: 4 fields;
peer line: 8).
-}
module Test.WireGuardSpec (tests) where

import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..), Op, opAct, realNoop)
import Salmon.Builtin.Nodes.Binary (Command (..))
import Salmon.Builtin.Nodes.WireGuard
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Eval (expand)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import System.Process.ListLike (CreateProcess (..), CmdSpec (..))

import Control.Exception (SomeException, try)
import Data.Bits ((.&.))
import qualified Data.ByteString as ByteString
import Numeric (showOct)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Op.Ref (mkRef)
import System.FilePath ((</>))
import System.IO (Handle)
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import System.Process (ProcessHandle, StdStream (UseHandle), createProcess, proc)
import Test.Harness (withTempDir, withUmask)
import Test.Tasty.HUnit (assertFailure)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.WireGuard"
        [ testGroup
            "interpretWgDump"
            [ testCase "a peer as declared is satisfied" $
                assertEqual "" Success (interpretWgDump spec dump)
            , testCase "a peer that is not on the interface is missing" $
                assertEqual "" (Failure "peer not on the interface") (interpretWgDump spec{specKey = "zzz="} dump)
            , testCase "changed allowed-ips are reported" $
                assertEqual "" (Failure "allowed-ips differ") (interpretWgDump spec{specAllowedIps = "10.0.0.2/32,10.9.0.0/16"} dump)
            , testCase "allowed-ips compare as a set, a bare address is its /32" $
                assertEqual "" Success (interpretWgDump spec{specAllowedIps = "10.1.0.0/24, 10.0.0.2"} dump)
            , testCase "a different endpoint address is reported" $
                assertEqual "" (Failure "endpoint differs") (interpretWgDump spec{specEndpoint = Just "5.6.7.8:51820"} dump)
            , testCase "an endpoint given as a host name is not compared" $
                assertEqual "" Success (interpretWgDump spec{specEndpoint = Just "vpn.example:51820"} dump)
            , testCase "no declared endpoint or keepalive means not compared" $
                assertEqual "" Success (interpretWgDump spec{specEndpoint = Nothing, specKeepalive = Nothing} dump)
            , testCase "a different keepalive is reported" $
                assertEqual "" (Failure "persistent-keepalive differs") (interpretWgDump spec{specKeepalive = Just 60} dump)
            , testCase "a declared keepalive of 0 matches the dump's off" $
                assertEqual "" Success (interpretWgDump (PeerSpec "peer2=" Nothing "(none)" (Just 0)) dump)
            , testCase "a declared keepalive of 0 against one that is set is reported" $
                assertEqual "" (Failure "persistent-keepalive differs") (interpretWgDump spec{specKeepalive = Just 0} dump)
            , testCase "several differences are all named" $
                assertEqual
                    ""
                    (Failure "allowed-ips differ; persistent-keepalive differs")
                    (interpretWgDump spec{specAllowedIps = "1.1.1.1/32", specKeepalive = Just 5} dump)
            , testCase "the reason never quotes the dump" $
                case interpretWgDump spec{specKey = "zzz="} dump of
                    Failure msg -> assertBool "private key leaked" (not ("PRIVATEKEY" `Text.isInfixOf` msg))
                    other -> assertBool ("expected Failure, got " <> show other) False
            ]
        , testGroup
            "interpretIface"
            [ testCase "an up link with its address is satisfied" $
                assertEqual "" Success (interpretIface "wg0" net upLink addrs)
            , testCase "a link that is down is reported" $
                assertEqual "" (Failure "link not up: wg0") (interpretIface "wg0" net downLink addrs)
            , testCase "a missing address is reported" $
                assertEqual "" (Failure "address missing on wg0: 10.0.0.1/24") (interpretIface "wg0" net upLink "")
            , testCase "another address on the link does not count" $
                assertEqual
                    ""
                    (Failure "address missing on wg0: 10.0.0.1/24")
                    (interpretIface "wg0" net upLink "5: wg0    inet 10.0.0.9/24 scope global wg0\\       valid_lft forever\n")
            ]
        , testGroup
            "planPrune"
            [ testCase "nothing undeclared, nothing to remove" $
                assertEqual "" (PruneRemove []) (planPrune dedicated (Set.fromList ["peer1=", "peer2="]) dump addrs)
            , testCase "an undeclared peer is removed, a declared one kept" $
                assertEqual "" (PruneRemove ["peer2="]) (planPrune dedicated (Set.fromList ["peer1="]) dump addrs)
            , testCase "a declared key absent from the interface removes nothing" $
                assertEqual "" (PruneRemove ["peer2="]) (planPrune dedicated (Set.fromList ["peer1=", "peer3="]) dump addrs)
            , testCase "no declared peer: every peer goes, in dump order" $
                assertEqual "" (PruneRemove ["peer1=", "peer2="]) (planPrune dedicated Set.empty dump addrs)
            , testCase "an interface with no peers has nothing to remove" $
                assertEqual "" (PruneRemove []) (planPrune dedicated Set.empty "PRIVATEKEY=\tpubself=\t51820\toff\n" addrs)
            , testCase "another listen port: refused, not pruned" $
                assertEqual
                    ""
                    (PruneRefused "wg0 listens on 51821, not the declared 51820: not the dedicated interface")
                    (planPrune dedicated Set.empty (Text.replace "\t51820\toff" "\t51821\toff" dump) addrs)
            , testCase "another address: refused, not pruned" $
                assertEqual
                    ""
                    (PruneRefused "wg0 does not carry the declared address 10.0.0.1/24: not the dedicated interface")
                    (planPrune dedicated Set.empty dump "5: wg0    inet 10.0.0.9/24 scope global wg0\n")
            , testCase "a dump without the interface line: refused" $
                assertEqual "" (PruneRefused "no interface line in the dump of wg0") (planPrune dedicated Set.empty "" addrs)
            , testCase "check: satisfied when nothing is undeclared" $
                assertEqual "" Success (pruneCheck (planPrune dedicated (Set.fromList ["peer1=", "peer2="]) dump addrs))
            , testCase "check: names how many undeclared peers and their public keys" $
                assertEqual "" (Failure "2 undeclared peer(s): peer1=, peer2=") (pruneCheck (planPrune dedicated Set.empty dump addrs))
            , testCase "check: a refusal is a failure, so up runs and throws" $
                assertEqual
                    ""
                    (Failure "no interface line in the dump of wg0")
                    (pruneCheck (planPrune dedicated Set.empty "" addrs))
            , testCase "no plan or reason quotes the private key" $
                mapM_
                    (\p -> assertBool (show p) (not ("PRIVATEKEY" `Text.isInfixOf` Text.pack (show p))))
                    [ planPrune dedicated Set.empty dump addrs
                    , planPrune dedicated Set.empty (Text.replace "\t51820\toff" "\t1\toff" dump) addrs
                    , planPrune dedicated Set.empty dump ""
                    ]
            ]
        , testGroup
            "peersExactly"
            [ testCase "help, notes and ref name the interface, its identity and the declared keys" $
                assertEqual
                    ""
                    [
                        ( "peers of wg0 exactly as declared (2)"
                        ,
                            [ "dedicated interface wg0, listen-port 51820, address 10.0.0.1/24"
                            , "declared peer peer1="
                            , "declared peer key file /keys/peer2.pub"
                            ]
                        )
                    ]
                    (pruneNodes (peersExactly silent noBin noBin dedicated [PeerKeyValue "peer1=", PeerKeyFile noFile "/keys/peer2.pub"]))
            , testCase "a changed declared set changes the notes, so serve sees a new representative" $
                assertBool
                    ""
                    ( pruneNodes (peersExactly silent noBin noBin dedicated [PeerKeyValue "peer1="])
                        /= pruneNodes (peersExactly silent noBin noBin dedicated [PeerKeyValue "peer1=", PeerKeyValue "peer2="])
                    )
            ]
        , testGroup
            "peer"
            [ testCase "help, notes and ref: the keepalive is always in the notes, none when unset" $ do
                assertEqual "" [("wireguard peer on wg0", ["persistent-keepalive none"])] (peerNodes (valuePeer Nothing))
                assertEqual "" [("wireguard peer on wg0", ["persistent-keepalive 25"])] (peerNodes (valuePeer (Just 25)))
                assertEqual "" [("wireguard peer on wg0", ["persistent-keepalive 0"])] (peerNodes (valuePeer (Just 0)))
                assertEqual "" [("wireguard peer on wg0", ["persistent-keepalive 25"])] (peerNodes (peerKeepalive silent noBin noFile noIface noEndpoint "wg0" "/keys/peer.pub" Nothing "10.0.0.2/32" (Just 25)))
            , testCase "two peers that differ only in keepalive are different representatives, so serve sees the change" $ do
                let reps o = [act | n <- toList (runIdentity (expand o)), Just act <- [opAct n], act.extension.help == "wireguard peer on wg0"]
                    differ a b = and [not (Dag.sameRepresentative x y) | x <- reps (valuePeer a), y <- reps (valuePeer b)]
                assertBool "unset vs 25" (differ Nothing (Just 25))
                assertBool "25 vs 60" (differ (Just 25) (Just 60))
                assertBool "0 vs unset" (differ (Just 0) Nothing)
                assertBool "same keepalive, same representative" (not (differ (Just 25) (Just 25)))
                assertEqual "the ref is the same" (refsOf (valuePeer Nothing)) (refsOf (valuePeer (Just 25)))
            ]
        , testGroup
            "commands"
            [ testCase "removing a peer removes only that peer" $
                assertEqual "" (RawCommand "wg" ["set", "wg0", "peer", "abc=", "remove"]) (cmdspec (prepare wgcommand (RemovePeer "wg0" "abc=")))
            , testCase "a peer without a keepalive renders no persistent-keepalive" $
                assertEqual
                    ""
                    (RawCommand "wg" ["set", "wg0", "peer", "abc=", "endpoint", "1.2.3.4:51820", "allowed-ips", "10.0.0.2/32"])
                    (cmdspec (prepare wgcommand (AddPeer "wg0" "abc=" (Just "1.2.3.4:51820") "10.0.0.2/32" Nothing)))
            , testCase "a keepalive, 0 included, is rendered as given" $ do
                assertEqual
                    ""
                    (RawCommand "wg" ["set", "wg0", "peer", "abc=", "allowed-ips", "10.0.0.2/32", "persistent-keepalive", "25"])
                    (cmdspec (prepare wgcommand (AddPeer "wg0" "abc=" Nothing "10.0.0.2/32" (Just 25))))
                assertEqual
                    ""
                    (RawCommand "wg" ["set", "wg0", "peer", "abc=", "allowed-ips", "10.0.0.2/32", "persistent-keepalive", "0"])
                    (cmdspec (prepare wgcommand (AddPeer "wg0" "abc=" Nothing "10.0.0.2/32" (Just 0))))
            , testCase "the dump is read from the named interface" $
                assertEqual "" (RawCommand "wg" ["show", "wg0", "dump"]) (cmdspec (prepare wgcommand (ShowDump "wg0")))
            , testCase "the address is set, not added, so a second run is a no-op" $
                assertEqual
                    ""
                    (RawCommand "ip" ["address", "replace", "dev", "wg0", "10.0.0.1/24"])
                    (cmdspec (prepare ipcommand (SetWgAddr "wg0" net)))
            ]
        , testGroup
            "followEndpoint"
            [ testCase "a peer's session from the dump: its endpoint and latest handshake; (none) and 0 read as none" $ do
                assertEqual "" (Just (Session (Just "1.2.3.4:51820") 1700000000)) (peerSession "peer1=" dump)
                assertEqual "" (Just (Session Nothing 0)) (peerSession "peer2=" dump)
                assertEqual "an unknown key" Nothing (peerSession "zzz=" dump)
                assertEqual "the interface line is no peer" Nothing (peerSession "pubself=" dump)
            , testCase "stale: at 135 s, never handshaken, or no endpoint yet; fresh below" $ do
                let s = Session (Just "1.2.3.4:51820") 1000
                assertBool "134 s" (not (sessionStale 135 1134 s))
                assertBool "135 s" (sessionStale 135 1135 s)
                assertBool "never" (sessionStale 135 1001 s{sessionHandshake = 0})
                assertBool "no endpoint" (sessionStale 135 1001 s{sessionEndpoint = Nothing})
            , testCase "the name still giving the address in use holds, among several answers too" $ do
                let s = Session (Just "1.2.3.4:51820") 1000
                assertEqual "" (FollowHolds "1.2.3.4:51820") (followVerdict ep s (Right ["1.2.3.4:51820"]))
                assertEqual "" (FollowHolds "1.2.3.4:51820") (followVerdict ep s (Right ["5.6.7.8:51820", "1.2.3.4:51820"]))
            , testCase "the name giving other addresses moves; no endpoint yet moves too" $ do
                let s = Session (Just "1.2.3.4:51820") 1000
                assertEqual "" (FollowMove (Just "1.2.3.4:51820") ["5.6.7.8:51820"]) (followVerdict ep s (Right ["5.6.7.8:51820"]))
                assertEqual "" (FollowMove Nothing ["[2001:db8::7]:51820"]) (followVerdict ep s{sessionEndpoint = Nothing} (Right ["[2001:db8::7]:51820"]))
            , testCase "a failed or empty lookup keeps the address in use (Unknown)" $ do
                let s = Session (Just "1.2.3.4:51820") 1000
                assertEqual "" (FollowLookupFailed "cannot look up vpn.example") (followVerdict ep s (Left "cannot look up vpn.example"))
                assertEqual "" (FollowLookupFailed "no address for vpn.example:51820") (followVerdict ep s (Right []))
                assertEqual "" Unknown (followCheck (followVerdict ep s (Right [])))
            , testCase "check verdicts: fresh, holding and literal are satisfied; a move fails naming both; the rest is Unknown" $ do
                assertEqual "" Success (followCheck (FollowFresh 10))
                assertEqual "" Success (followCheck (FollowHolds "1.2.3.4:51820"))
                assertEqual "" Success (followCheck FollowLiteral)
                assertEqual "" (Failure "the name now gives 5.6.7.8:51820, not the address in use (1.2.3.4:51820)") (followCheck (FollowMove (Just "1.2.3.4:51820") ["5.6.7.8:51820"]))
                assertEqual "" (Failure "the name now gives 5.6.7.8:51820, not the address in use (none)") (followCheck (FollowMove Nothing ["5.6.7.8:51820"]))
                assertEqual "" [Unknown, Unknown] (followCheck <$> [FollowNoPeer, FollowUnreadable])
            , testCase "set endpoint argv: wg set IF peer KEY endpoint NAME:PORT (wg resolves it)" $
                assertEqual
                    ""
                    (RawCommand "wg" ["set", "wg0", "peer", "peer1=", "endpoint", "vpn.example:51820"])
                    (cmdspec (prepare wgcommand (SetEndpoint "wg0" "peer1=" "vpn.example:51820")))
            , testCase "the node: help names the endpoint, notes the rule and the key, ref by interface and key" $ do
                let [e] = followNodes (followEndpoint silent noBin "wg0" (PeerKeyValue "peer1=") ep)
                assertEqual "" "follow vpn.example:51820 for a peer on wg0" e.help
                assertEqual
                    ""
                    [ "looked up again when the peer's latest handshake is older than 135 s; the endpoint is set again when the name no longer gives the address in use"
                    , "peer peer1="
                    ]
                    e.notes
                assertEqual "" (mkRef "wg-peer-endpoint-follow-value" ("wg0" :: Text, "peer1=" :: Text)) e.ref
                let [f] = followNodes (followEndpoint silent noBin "wg0" (PeerKeyFile noFile "/keys/p.pub") ep)
                assertEqual "" (mkRef "wg-peer-endpoint-follow" ("wg0" :: Text, "/keys/p.pub" :: FilePath)) f.ref
            , testCase "a literal endpoint is never followed: check Success, up does nothing (no wg run)" $ do
                let [e] = followNodes (followEndpoint silent noBin "wg0" (PeerKeyValue "peer1=") "1.2.3.4:51820")
                c <- e.check
                assertEqual "" Success c
                e.up
            , testCase "a key file not there yet: check Unknown, up throws, before any wg runs" $
                withTempDir $ \dir -> do
                    let [e] = followNodes (followEndpoint silent noBin "wg0" (PeerKeyFile noFile (dir </> "absent.pub")) ep)
                    c <- e.check
                    assertEqual "" Unknown c
                    r <- try e.up
                    case r of
                        Left (_ :: SomeException) -> pure ()
                        Right () -> assertFailure "expected up to throw"
            , testCase "the system resolver renders answers as wg prints them; a name that cannot exist fails by name" $ do
                answers <- resolveEndpoint "localhost" 51820
                case answers of
                    Right as -> assertBool (show as) ("127.0.0.1:51820" `elem` as && all (\a -> a `elem` ["127.0.0.1:51820", "[::1]:51820"]) as)
                    Left why -> assertFailure (Text.unpack why)
                failed <- resolveEndpoint "salmon-follow-test.invalid" 51820
                assertEqual "" (Left "cannot look up salmon-follow-test.invalid") failed
            ]
        , testGroup
            "privateKey"
            [ testCase "a new key file is created 0600 under umask 022, and holds what the writer printed" $
                withTempDir $ \dir -> do
                    let path = dir </> "wg0.key"
                    withUmask 0o022 (writePrivateKey (fakeGenkey 0) path)
                    mode <- permissions path
                    assertEqual "mode" "600" (showOct mode "")
                    bytes <- ByteString.readFile path
                    assertBool "the writer's output is in the file" (bytes == fakeKey)
            , testCase "the umask is in force: a plain write under it is 0644 (what the key used to get)" $
                withTempDir $ \dir -> do
                    let path = dir </> "plain"
                    withUmask 0o022 (ByteString.writeFile path "x")
                    mode <- permissions path
                    assertEqual "mode" "644" (showOct mode "")
            , testCase "a key written over an existing 0644 file leaves it 0600, the old bytes gone" $
                withTempDir $ \dir -> do
                    let path = dir </> "wg0.key"
                    ByteString.writeFile path "OLD-BYTES-LONGER-THAN-THE-NEW-ONES-OLD-BYTES\n"
                    setFileMode path 0o644
                    withUmask 0o022 (writePrivateKey (fakeGenkey 0) path)
                    mode <- permissions path
                    assertEqual "mode" "600" (showOct mode "")
                    bytes <- ByteString.readFile path
                    assertBool "truncated, then written" (bytes == fakeKey)
            , testCase "a writer exiting non-zero fails up, and the file it got is still 0600" $
                withTempDir $ \dir -> do
                    let path = dir </> "wg0.key"
                    r <- try (withUmask 0o022 (writePrivateKey (fakeGenkey 1) path))
                    case r of
                        Left (_ :: SomeException) -> pure ()
                        Right () -> assertFailure "expected up to throw"
                    mode <- permissions path
                    assertEqual "mode" "600" (showOct mode "")
            , testCase "the node's help and ref are what they were" $ do
                let nodes =
                        [ act.extension
                        | n <- toList (runIdentity (expand (privateKey noBin "/etc/wireguard/wg0.key")))
                        , Just act <- [opAct n]
                        , act.extension.ref == mkRef "wg-write-pk" ("/etc/wireguard/wg0.key" :: FilePath)
                        ]
                assertEqual "one node" 1 (length nodes)
                assertEqual "help" ["privkey at /etc/wireguard/wg0.key"] (map (.help) nodes)
                assertEqual "notes" [[]] (map (.notes) nodes)
            ]
        ]
  where
    fakeKey = "FAKE-NOT-A-KEY\n" :: ByteString.ByteString
    fakeGenkey :: Int -> PrivateKeyForWriting -> IO (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle)
    fakeGenkey code (PrivateKeyForWriting h) =
        Binary.detachedStdin ((proc "sh" ["-c", "printf 'FAKE-NOT-A-KEY\\n'; exit " <> show code]){std_out = UseHandle h}) createProcess
    permissions path = (.&. 0o777) . fileMode <$> getFileStatus path
    net = Ipv4Cidr "10.0.0.1" 24
    dedicated = DedicatedIface "wg0" 51820 net
    noBin = Track (const realNoop)
    noFile = Track (const realNoop)
    noIface = Track (const realNoop)
    noEndpoint = Track (const realNoop)
    ep = "vpn.example:51820"
    followNodes :: Op -> [Extension]
    followNodes o = [act.extension | n <- toList (runIdentity (expand o)), Just act <- [opAct n], "follow " `Text.isPrefixOf` act.extension.help]
    valuePeer = peerWith silent noBin noIface noEndpoint "wg0" (PeerKeyValue "peer1=") Nothing "10.0.0.2/32"
    peerNodes :: Op -> [(Text, [Text])]
    peerNodes o =
        [ (act.extension.help, act.extension.notes)
        | n <- toList (runIdentity (expand o))
        , Just act <- [opAct n]
        , act.extension.help == "wireguard peer on wg0"
        ]
    refsOf o = [act.extension.ref | n <- toList (runIdentity (expand o)), Just act <- [opAct n], act.extension.help == "wireguard peer on wg0"]
    pruneNodes :: Op -> [(Text, [Text])]
    pruneNodes o =
        [ (act.extension.help, act.extension.notes)
        | n <- toList (runIdentity (expand o))
        , Just act <- [opAct n]
        , "peers of " `Text.isPrefixOf` act.extension.help
        ]
    spec = PeerSpec "peer1=" (Just "1.2.3.4:51820") "10.0.0.2/32, 10.1.0.0/24" (Just 25)
    dump =
        "PRIVATEKEY=\tpubself=\t51820\toff\n\
        \peer1=\t(none)\t1.2.3.4:51820\t10.0.0.2/32,10.1.0.0/24\t1700000000\t100\t200\t25\n\
        \peer2=\t(none)\t(none)\t(none)\t0\t0\t0\toff\n"
    upLink = "5: wg0: <POINTOPOINT,NOARP,UP,LOWER_UP> mtu 1420 qdisc noqueue state UNKNOWN mode DEFAULT group default qlen 1000\\    link/none \n"
    downLink = "5: wg0: <POINTOPOINT,NOARP> mtu 1420 qdisc noop state DOWN mode DEFAULT group default qlen 1000\\    link/none \n"
    addrs = "5: wg0    inet 10.0.0.1/24 scope global wg0\\       valid_lft forever preferred_lft forever\n"
