{-# LANGUAGE FlexibleContexts #-}
{- | "Salmon.Builtin.Netlink" and "Salmon.Builtin.Nodes.NetInterface" without a
kernel to change: the bytes, and what is decided from what there is. Against a
real kernel: @Test.SmallMachineNetworkSpec@ (salmon-apps) and
"Test.SmallMachineVmSpec".
-}
module Test.NetInterfaceSpec (tests) where

import Control.Exception (IOException, try)
import Data.Bits (shiftR, xor, (.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.Either (isLeft)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (doesPathExist, pathIsSymbolicLink)
import System.FilePath ((</>))
import qualified System.Posix.Files as Posix
import Test.QuickCheck (Gen, Property, arbitrary, chooseInt, conjoin, counterexample, elements, forAll, listOf, oneof, property, suchThat, vectorOf, (===), (==>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)
import Text.Printf (printf)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..), deps, evalDeps, op)
import Salmon.Builtin.Netlink
import Salmon.Builtin.Nodes.NetInterface hiding (link)
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Reporter (silent)
import Test.Harness (runDown, runUp, withTempDir)

tests :: TestTree
tests =
    testGroup
        "network interface nodes (Layer 0)"
        [ testGroup
            "bytes"
            [ testCase "the requests are those the kernel's headers describe" pinned
            , testProperty "messages in a buffer are read back, whatever is behind them" propMessages
            , testProperty "no bytes make the readers fail" propAnyBytes
            , testProperty "an interface is read as written" (forAll genLink $ \l -> decodeLink (encodeLink l) === Just l)
            , testProperty "an address is read as written" (forAll genAddress $ \a -> decodeAddress (encodeAddress a) === Just a)
            , testProperty "a default route is read as written" (forAll genRoute $ \r -> decodeRoute (encodeRoute r) === Just r)
            , testCase "routes that are not the main table's default are not read as one" otherRoutes
            , testProperty "an IPv4 address and its text are one to one" (forAll genIPv4 $ \a -> parseIPv4 (showIPv4 a) === Just a)
            , testProperty "an address with a prefix and its text are one to one" (forAll genCidr $ \c -> parseCidr (showCidr c) === Just c)
            , testProperty "a network is the addresses that differ only after the prefix" propSameNetwork
            ]
        , testGroup
            "decisions"
            [ testProperty "what is so already is left alone: twice is once" propTwice
            , testCase "an interface is found by name or hardware address; none or two is said" finding
            , testProperty "up and MTU are what the check reads" propCheckLink
            , testProperty "careful: nothing is added to an interface with somebody's address" propCareful
            , testProperty "careful: somebody's default route stays" propCarefulRoute
            , testProperty "down removes only what has the mark" propOnlyOurs
            , testCase "careful: the address one is logged in through stays, and the route" login
            , testCase "the first address of a network goes without the others" others
            , testProperty "a session is seen on its own address, over IPv4 and IPv6 sockets" propSessions
            , testCase "sessions of something else are not SSH's" notSessions
            , testCase "a declaration that cannot be is refused" badNetworks
            ]
        , testGroup
            "the file of name servers"
            [ testCase "written, left when it is so, corrected, removed" resolverOwn
            , testCase "somebody's is not touched, be it a file or a link" resolverCareful
            , testCase "taken over, it comes back" resolverTakeOver
            ]
        , testCase "two declarations of one network are one graph, the route on the addresses" graph
        ]

-------------------------------------------------------------------------------

genLink :: Gen Link
genLink =
    Link
        <$> chooseInt (1, 100000)
        <*> elements ["lo", "eth0", "wlan0", "caf\233"]
        <*> arbitrary
        <*> arbitrary
        <*> chooseInt (68, 65536)
        <*> oneof [pure "", ByteString.pack <$> vectorOf 6 arbitrary]

genIPv4 :: Gen IPv4
genIPv4 = fromIntegral <$> chooseInt (0, 0xffffffff)

genCidr :: Gen Cidr
genCidr = Cidr <$> genIPv4 <*> chooseInt (0, 32)

genAddress :: Gen Address
genAddress = do
    f <- elements [V4, V6]
    Address <$> chooseInt (1, 1000) <*> pure f <*> (ByteString.pack <$> vectorOf (if f == V4 then 4 else 16) arbitrary) <*> chooseInt (0, if f == V4 then 32 else 128) <*> elements [0, 200, 253, 254] <*> arbitrary <*> elements [0, 1, 2, 3, salmonMark]

genRoute :: Gen Route
genRoute = Route <$> oneof [pure Nothing, Just <$> chooseInt (1, 1000)] <*> oneof [pure Nothing, Just <$> genIPv4] <*> chooseInt (0, 5000) <*> elements [2, 3, 4, 16, salmonMark]

bytesOf :: IPv4 -> ByteString.ByteString
bytesOf a = ByteString.pack [fromIntegral (a `shiftR` s) | s <- [24, 16, 8, 0]]

{- | By hand from @linux\/rtnetlink.h@ and its neighbours: what the two sides
of a round trip have wrong together would not show there.
-}
pinned :: Assertion
pinned = do
    let bytes = ByteString.pack
        c = Cidr 0x0a00020f 24
    assertEqual "link" (Request 16 0 (bytes ([0, 0, 0, 0, 2, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0] <> [8, 0, 4, 0, 0x78, 5, 0, 0]))) (setLink 2 (Just 1400))
    let addr = [2, 24, 0, 0, 2, 0, 0, 0, 8, 0, 2, 0, 10, 0, 2, 15, 8, 0, 1, 0, 10, 0, 2, 15]
    assertEqual "address" (Request 20 0x600 (bytes (addr <> [5, 0, 11, 0, 83, 0, 0, 0]))) (addAddress 2 c)
    assertEqual "no address" (Request 21 0 (bytes addr)) (removeAddress 2 c)
    let route = [2, 0, 0, 0, 254, 83, 0, 1, 0, 0, 0, 0, 8, 0, 5, 0, 10, 0, 2, 2, 8, 0, 4, 0, 2, 0, 0, 0]
    assertEqual "route" (Request 24 0x500 (bytes route)) (setDefaultRoute 2 0x0a000202)
    assertEqual "no route" (Request 25 0 (bytes route)) (removeDefaultRoute 2 0x0a000202)
    assertEqual "a header" (bytes [18, 0, 0, 0, 20, 0, 5, 0, 7, 0, 0, 0, 0, 0, 0, 0, 1, 2, 0, 0]) (encodeMessage (Message 20 5 7 (bytes [1, 2])))
    assertEqual "an errno" (Just 1) (errorCode (bytes [255, 255, 255, 255]))

propMessages :: Property
propMessages = forAll (listOf one) $ \ms ->
    forAll (ByteString.pack <$> (chooseInt (0, 15) >>= (`vectorOf` arbitrary))) $ \rest ->
        decodeMessages (ByteString.concat (map encodeMessage ms) <> rest) === ms
  where
    one = Message <$> arbitrary <*> arbitrary <*> arbitrary <*> (ByteString.pack <$> listOf arbitrary)

propAnyBytes :: Property
propAnyBytes = forAll (ByteString.pack <$> listOf (elements [0, 1, 2, 4, 5, 8, 10, 16, 254, 255])) $ \b ->
    conjoin
        [ property (length (show (decodeMessages b, attributes b)) >= 0)
        , property (length (show (decodeLink b, decodeAddress b, decodeRoute b, errorCode b)) >= 0)
        ]

otherRoutes :: Assertion
otherRoutes = do
    let good = encodeRoute (Route (Just 2) (Just 1) 0 3)
        with at b = ByteString.concat [ByteString.take at good, ByteString.singleton b, ByteString.drop (at + 1) good]
    assertBool "it is one" (decodeRoute good /= Nothing)
    assertEqual "a network, another table, a blackhole, IPv6" [Nothing, Nothing, Nothing, Nothing] (map decodeRoute [with 1 24, with 4 100, with 7 6, with 0 10])
    assertEqual "a table too large for its byte" Nothing (decodeRoute (good <> attribute 15 (ByteString.pack [0, 1, 0, 0])))

propSameNetwork :: Property
propSameNetwork = forAll genCidr $ \c -> forAll (chooseInt (0, 31)) $ \bit ->
    sameNetwork c (c.cidr_address `xor` (2 ^ bit)) === (bit < 32 - c.cidr_prefix)

-------------------------------------------------------------------------------
-- A machine with an interface or two

eth0, eth1 :: Link
eth0 = Link 2 "eth0" True False 1500 (ByteString.pack [0x52, 0x54, 0, 0x12, 0x34, 0x56])
eth1 = Link 3 "eth1" False False 1500 (ByteString.pack [0x52, 0x54, 0, 0x12, 0x34, 0x57])

i0 :: Interface
i0 = interface (ByName "eth0")

takingOver :: Interface -> Interface
takingOver i = i{interface_care = TakeOver}

entry :: Int -> Cidr -> Address
entry maker c = Address 2 V4 (bytesOf c.cidr_address) c.cidr_prefix 0 False maker

kernel0 :: Kernel
kernel0 = Kernel [Link 1 "lo" True True 65536 "", eth0, eth1] [] [] []

-- | What the kernel would have after the requests that this module makes.
apply :: Kernel -> [Request] -> Kernel
apply = foldl one
  where
    one k q = case q.request_type of
        16 | Just l <- decodeLink' q.request_body -> k{kernel_links = map (\x -> if x.link_index == fst l then x{link_up = True, link_mtu = maybe x.link_mtu id (snd l)} else x) k.kernel_links}
        20 | Just a <- decodeAddress q.request_body -> k{kernel_addresses = k.kernel_addresses <> [a]}
        24 | Just r <- decodeRoute q.request_body -> k{kernel_routes = r : filter ((/= 0) . (.route_metric)) k.kernel_routes}
        _ -> k
    -- a change names no interface but by its number
    decodeLink' b = Just (fromIntegral (ByteString.index b 4) :: Int, number' <$> lookup 4 (attributes (ByteString.drop 16 b)))
    number' v = sum [fromIntegral x * 256 ^ e | (x, e) <- zip (ByteString.unpack v) [0 :: Int ..]]

propTwice :: Property
propTwice = forAll genCidr $ \c -> forAll genIPv4 $ \g -> forAll (elements [Nothing, Just 1400]) $ \mtu -> forAll (elements ["eth0", "eth1"]) $ \n ->
    let i = (interface (ByName n)){interface_mtu = mtu}
        steps = [(planLink i, checkLink i), (planAddress i c, checkAddress i c), (planDefaultRoute i g, checkDefaultRoute i g)]
        go _ [] = property True
        go k ((plan, check') : rest) = case plan k of
            Left why -> counterexample (show why) False
            Right qs ->
                let k' = apply k qs
                 in conjoin [check' k' === Success, plan k' === Right [], go k' rest]
     in go kernel0 steps

finding :: Assertion
finding = do
    let ls = kernel0.kernel_links
    assertEqual "name" (Right eth0) (findLink (ByName "eth0") ls)
    assertEqual "hardware address, in capitals" (Right eth0) (findLink (ByHardwareAddress "52:54:00:12:34:56") ls)
    assertEqual "the same" (Right eth1) (findLink (ByHardwareAddress "52:54:00:12:34:57") ls)
    case findLink (ByName "eth7") ls of
        Left why -> assertBool ("says what there is: " <> show why) (all (`Text.isInfixOf` why) ["eth7", "eth0 (52:54:00:12:34:56)", "eth1"])
        Right l -> assertFailure (show l)
    assertBool "two" (isLeft (findLink (ByHardwareAddress "52:54:00:12:34:56") (eth1{link_mac = eth0.link_mac} : ls)))
    let missing = i0{interface_select = ByName "eth7"}
        isFailure r = case r of Failure _ -> True; _ -> False
    assertBool "a missing one is a failure of each check" (all isFailure [checkLink missing kernel0, checkAddress missing (Cidr 1 24) kernel0, checkDefaultRoute missing 1 kernel0])

propCheckLink :: Property
propCheckLink = forAll genLink $ \l0 -> forAll (oneof [pure Nothing, Just <$> chooseInt (68, 65535)]) $ \mtu ->
    let l = l0{link_name = "x"}
        good = l.link_up && maybe True (== l.link_mtu) mtu
     in (checkLink (interface (ByName "x")){interface_mtu = mtu} kernel0{kernel_links = [l]} == Success) === good

-- | An address of somebody's: any maker but salmon.
genForeign :: Gen Address
genForeign = (\c m -> entry m c) <$> genCidr <*> elements [0, 1, 2, 3, 4]

propCareful :: Property
propCareful = forAll genForeign $ \a -> forAll (genCidr `suchThat` (\c -> bytesOf c.cidr_address /= a.address_bytes)) $ \c ->
    let k = kernel0{kernel_addresses = [a]}
        i = i0{interface_mtu = Just 1400}
     in conjoin
            [ property (isLeft (planAddress i c k))
            , property (isLeft (planLink i k))
            , -- the protection is what refuses it
              planAddress (takingOver i) c k === Right [addAddress 2 c]
            , planLink (takingOver i) k === Right [setLink 2 (Just 1400)]
            , -- salmon's own is nobody else's
              planAddress i c k{kernel_addresses = [a{address_maker = salmonMark}]} === Right [addAddress 2 c]
            , -- and it is of this interface
              planAddress i c k{kernel_addresses = [a{address_link = 3}]} === Right [addAddress 2 c]
            , -- which is not made to go down or be given to two
              property (null (foreignOn eth1 k))
            ]

propCarefulRoute :: Property
propCarefulRoute = forAll (genRoute `suchThat` ((/= salmonMark) . (.route_maker))) $ \r -> forAll genIPv4 $ \g ->
    let k = kernel0{kernel_routes = [r]}
        same = r.route_link == Just 2 && r.route_gateway == Just g && r.route_metric == 0
     in not same
            ==> conjoin
                [ property (isLeft (planDefaultRoute i0 g k))
                , planDefaultRoute (takingOver i0) g k === Right [setDefaultRoute 2 g]
                , planDefaultRoute i0 g k{kernel_routes = [r{route_maker = salmonMark}]} === Right [setDefaultRoute 2 g]
                ]

propOnlyOurs :: Property
propOnlyOurs = forAll genCidr $ \c -> forAll genIPv4 $ \g -> forAll (elements [Careful, TakeOver]) $ \care -> forAll (elements [0, 2, 3, 4, salmonMark]) $ \maker ->
    let i = i0{interface_care = care}
        k = kernel0{kernel_addresses = [entry maker c], kernel_routes = [Route (Just 2) (Just g) 0 maker]}
        ours = maker == salmonMark
     in conjoin
            [ planAddressDown i c k === Right (if ours then Remove (removeAddress 2 c) else LeaveIt)
            , planDefaultRouteDown i g k === Right [removeDefaultRoute 2 g | ours]
            , -- elsewhere, or gone with its interface, there is nothing to do
              planAddressDown i c k{kernel_addresses = [(entry maker c){address_link = 3}]} === Right LeaveIt
            , planAddressDown i c k{kernel_links = []} === Right LeaveIt
            , planDefaultRouteDown i g k{kernel_links = []} === Right []
            ]

login :: Assertion
login = do
    let c = Cidr 0x0a00020f 24
        k = kernel0{kernel_addresses = [entry salmonMark c], kernel_routes = [Route (Just 2) (Just 1) 0 salmonMark], kernel_sessions = [0x0a00020f]}
    assertBool "the address" (isLeft (planAddressDown i0 c k))
    assertBool "the route" (isLeft (planDefaultRouteDown i0 1 k))
    assertEqual "taken over: the address" (Right (Remove (removeAddress 2 c))) (planAddressDown (takingOver i0) c k)
    assertEqual "taken over: the route" (Right [removeDefaultRoute 2 1]) (planDefaultRouteDown (takingOver i0) 1 k)
    let elsewhere = k{kernel_sessions = [0x0a000210]}
    assertEqual "through another address" (Right (Remove (removeAddress 2 c))) (planAddressDown i0 c elsewhere)

others :: Assertion
others = do
    let c = Cidr 0x0a00020f 24
        second = (entry salmonMark (Cidr 0x0a000210 24)){address_secondary = True}
        with as = planAddressDown i0 c kernel0{kernel_addresses = entry salmonMark c : as}
        gone' = removeAddress 2 c
    assertEqual "one of the same network" (Right (RemoveAndKeepOthers eth0 gone')) (with [second])
    assertEqual "of another network" (Right (Remove gone')) (with [(entry 0 (Cidr 0x0a000310 24)){address_secondary = True}])
    assertEqual "on another interface" (Right (Remove gone')) (with [second{address_link = 3}])
    assertEqual "the second one itself" (Right (Remove gone')) (planAddressDown i0 c kernel0{kernel_addresses = [(entry salmonMark c){address_secondary = True}, second{address_secondary = False}]})

tcpLine :: String -> Int -> String -> C8.ByteString
tcpLine address' port state = C8.pack ("   0: " <> address' <> ":" <> printf "%04X" port <> " 0202000A:D431 " <> state <> " 00000000:00000000 02:000A 00000000 0 0 1 2 0\n")

-- | As @\/proc\/net\/tcp@ prints it: the four bytes as this machine's number.
printed :: IPv4 -> String
printed a = concat [printf "%02X" (a `shiftR` s .&. 255) | s <- [0, 8, 16, 24]]

propSessions :: Property
propSessions = forAll (listOf genIPv4) $ \as ->
    let header' = "  sl  local_address rem_address   st tx_queue\n"
        four = header' <> mconcat [tcpLine (printed a) 22 "01" | a <- as]
        six = header' <> mconcat [tcpLine ("0000000000000000FFFF0000" <> printed a) 22 "01" | a <- as]
     in conjoin [sessionsIn four === nub as, sessionsIn six === nub as]

notSessions :: Assertion
notSessions = do
    assertEqual "10.0.2.15, as the kernel prints it" [0x0a00020f] (sessionsIn (tcpLine "0F02000A" 22 "01"))
    assertEqual "a listener, another port, a real IPv6 address, nothing" [] (concatMap sessionsIn [tcpLine "00000000" 22 "0A", tcpLine "0F02000A" 8080 "01", tcpLine "B80D0120000000000000000001000000" 22 "01", "", "x y"])

badNetworks :: Assertion
badNetworks = do
    let good = Network i0{interface_mtu = Just 1400} ["10.0.2.15/24", "192.0.2.1/32"] (Just "10.0.2.2") (Just (systemResolver ["10.0.2.3"]))
        bad why n = assertBool why (networkProblems n /= [])
    assertEqual "good" [] (networkProblems good)
    bad "a name with a slash" good{network_interface = i0{interface_select = ByName "a/b"}}
    bad "a short hardware address" good{network_interface = i0{interface_select = ByHardwareAddress "52:54:00:12:34"}}
    bad "an MTU" good{network_interface = i0{interface_mtu = Just 10}}
    bad "no prefix" good{network_addresses = ["10.0.2.15"]}
    bad "twice" good{network_addresses = ["10.0.2.15/24", "10.0.2.15/24"]}
    bad "a gateway elsewhere" good{network_gateway = Just "10.0.3.2"}
    bad "no servers" good{network_resolver = Just (systemResolver [])}
    bad "a server by name" good{network_resolver = Just (systemResolver ["ns.example"])}
    bad "a domain with a line in it" good{network_resolver = Just (Resolver "/x" ["10.0.0.1"] ["a\nnameserver 1.2.3.4"])}

-------------------------------------------------------------------------------
-- The file

servers :: FilePath -> [Text] -> Resolver
servers path ss = Resolver path ss ["example.org"]

resolverOwn :: Assertion
resolverOwn = withTempDir $ \dir -> do
    let path = dir </> "resolv.conf"
        d = resolver silent Careful (servers path ["10.0.0.1", "10.0.0.2"])
        wanted = "# written by salmon\nsearch example.org\nnameserver 10.0.0.1\nnameserver 10.0.0.2\n"
    runUp d >>= assertBool "up"
    ByteString.readFile path >>= assertEqual "its bytes" wanted
    before <- Posix.fileID <$> Posix.getFileStatus path
    runUp d >>= assertBool "up again"
    after <- Posix.fileID <$> Posix.getFileStatus path
    assertEqual "not written again" before after
    ByteString.appendFile path "nameserver 6.6.6.6\n"
    runUp d >>= assertBool "a change"
    ByteString.readFile path >>= assertEqual "is put right" wanted
    runDown d >>= assertBool "down"
    doesPathExist path >>= assertBool "gone" . not
    runDown d >>= assertBool "down again"

resolverCareful :: Assertion
resolverCareful = withTempDir $ \dir -> do
    let path = dir </> "resolv.conf"
        d = resolver silent Careful (servers path ["10.0.0.1"])
    ByteString.writeFile path "nameserver 192.0.2.1\n"
    runUp d >>= assertBool "a file: up fails" . not
    _ <- runDown d
    ByteString.readFile path >>= assertEqual "as it was" "nameserver 192.0.2.1\n"
    let linked = dir </> "linked"
    Posix.createSymbolicLink "stub-resolv.conf" linked
    runUp (resolver silent Careful (servers linked ["10.0.0.1"])) >>= assertBool "a link to nothing: up fails" . not
    pathIsSymbolicLink linked >>= assertBool "still a link"

resolverTakeOver :: Assertion
resolverTakeOver = withTempDir $ \dir -> do
    let path = dir </> "resolv.conf"
        d = resolver silent TakeOver (servers path ["10.0.0.1"])
        theirs = "nameserver 192.0.2.1\n"
    ByteString.writeFile path theirs
    runUp d >>= assertBool "up"
    ByteString.readFile path >>= assertBool "ours" . isOurs
    ByteString.writeFile path "nameserver 192.0.2.9\n"
    runUp d >>= assertBool "theirs again, while the first is kept: said, not lost" . not
    ByteString.readFile (path <> ".before-salmon") >>= assertEqual "the first" theirs
    ByteString.writeFile path ""
    runUp d >>= assertBool "up"
    runDown d >>= assertBool "down"
    ByteString.readFile path >>= assertEqual "back" theirs
    r <- try (ByteString.readFile (path <> ".before-salmon")) :: IO (Either IOException ByteString.ByteString)
    assertBool "nothing beside" (isLeft r)

graph :: Assertion
graph = do
    let n = Network i0 ["10.0.2.15/24", "10.0.3.1/24"] (Just "10.0.2.2") (Just (systemResolver ["10.0.2.3"]))
        dag = Dag.foldDag Dag.sameRepresentative (evalDeps (op "both" (deps [network silent n, network silent n{network_resolver = Nothing}]) id))
        names = Map.map (.shorthand) (Dag.dagNodes dag)
        standsOn x = [Map.lookup d names | (r, ds) <- Map.toList (Dag.dagDependencies dag), Map.lookup r names == Just x, d <- ds]
    assertEqual "each once" ["both", "net-address", "net-address", "net-default-route", "net-link", "net-resolver", "network"] (sort (Map.elems names))
    assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
    assertEqual "the route stands on the addresses" [Just "net-address", Just "net-address"] (standsOn "net-default-route")
    assertEqual "an address on the link" [Just "net-link", Just "net-link"] (standsOn "net-address")
