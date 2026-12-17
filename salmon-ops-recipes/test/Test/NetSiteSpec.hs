{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for step 2 of @specs/netns-traffic-pinning.md@: 'Routes.routeAt'
and 'WG.ifaceAt' take a 'NetSite'. On 'HostNetwork' they render exactly what
'Routes.route' and 'WG.iface' always did (argv, 'ref', @help@); in a
namespace the argv goes through @capsh@ + @nsenter --net=...@ and the 'ref'
and @help@ carry the namespace. The Layer 2 run (a namespace in a rootless
podman container) is in "Test.NetNamespaceSpec", next to its container.
-}
module Test.NetSiteSpec (tests) where

import Control.Exception (SomeException, try)
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import System.FilePath ((</>))
import System.Process (CmdSpec (..), CreateProcess (..), proc, shell)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (Gen, choose, elements, forAll, listOf, oneof, testProperty, vectorOf, (=/=), (===))
import qualified Test.Tasty.QuickCheck as QC

import Salmon.Builtin.Extension (Extension (..), Op, deps, evalDeps, ignoreTrack, op)
import Salmon.Builtin.Nodes.Binary (Command (..))
import Salmon.Builtin.Nodes.NetNamespace (NetNs (..), NetSite (..))
import qualified Salmon.Builtin.Nodes.NetNamespace as NetNs
import qualified Salmon.Builtin.Nodes.Routes as IpRoute
import qualified Salmon.Builtin.Nodes.WireGuard as WG
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)

import Test.Harness (withTempDir)

tests :: TestTree
tests =
    testGroup
        "NetSite: Routes.routeAt and WireGuard.ifaceAt"
        [ testGroup "Layer 0" layer0
        , testGroup "Layer 0 (QuickCheck)" properties
        ]

appNs :: NetNs
appNs = NetNs "ns-app-0"

capsh :: String -> CmdSpec
capsh s = RawCommand "capsh" ["--inh=cap_net_admin,cap_sys_admin", "--addamb=cap_net_admin,cap_sys_admin", "--", "-c", s]

defaultWg0 :: IpRoute.Route
defaultWg0 = IpRoute.Route IpRoute.Default "wg0" Nothing

layer0 :: [TestTree]
layer0 =
    [ testCase "route on the host: the argv, ref and help it always had" $ do
        let ext = theNode "ip-route" (IpRoute.route silent ignoreTrack defaultWg0)
        assertEqual "ref" (mkRef "ip-route" ("default" :: Text, "wg0" :: Text, Nothing :: Maybe Text)) ext.ref
        assertEqual "help" "route default dev wg0" ext.help
        assertEqual "notes" [] ext.notes
        assertEqual
            "argv"
            (RawCommand "ip" ["route", "replace", "default", "dev", "wg0"])
            (cmdspec (prepare (IpRoute.routeCommand HostNetwork) (IpRoute.ReplaceRoute defaultWg0)))
    , testCase "routeIn: nsenter under capsh, the namespace in ref and help" $ do
        let r = IpRoute.Route (IpRoute.RawNetwork "10.0.0.0/8") "wg0" (Just "10.0.0.1")
            ext = theNode "ip-route" (IpRoute.routeIn appNs silent ignoreTrack r)
        assertEqual "ref" (mkRef "ip-route" ("ns-app-0" :: Text, "10.0.0.0/8" :: Text, "wg0" :: Text, Just ("10.0.0.1" :: Text))) ext.ref
        assertEqual "help" "route 10.0.0.0/8 dev wg0 via 10.0.0.1 in network namespace ns-app-0" ext.help
        assertEqual "notes" [] ext.notes
        assertEqual
            "argv"
            (capsh "'nsenter' '--net=/run/netns/ns-app-0' 'ip' 'route' 'replace' '10.0.0.0/8' 'dev' 'wg0' 'via' '10.0.0.1'")
            (cmdspec (prepare (IpRoute.routeCommand (InNetNs appNs)) (IpRoute.ReplaceRoute r)))
    , testCase "one route on the host, in one namespace and in another: three nodes, no conflict" $ do
        let dag =
                dagOf $
                    op "routes" (deps [IpRoute.route silent ignoreTrack defaultWg0, IpRoute.routeIn appNs silent ignoreTrack defaultWg0, IpRoute.routeIn (NetNs "ns-b") silent ignoreTrack defaultWg0]) id
        assertEqual
            ""
            ["route default dev wg0", "route default dev wg0 in network namespace ns-app-0", "route default dev wg0 in network namespace ns-b"]
            (helpsOf "ip-route" dag)
        assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
    , testCase "routeIn's up runs the namespace's command (seen through the wrapper)" $
        withTempDir $ \dir -> do
            let out = dir </> "argv"
                record p = case cmdspec p of
                    RawCommand exe args -> p{cmdspec = RawCommand "sh" (["-c", "printf '%s\\n' \"$@\" > " <> out, "sh", exe] <> args)}
                    ShellCommand _ -> error "a shell command"
                ext = theNode "ip-route" (IpRoute.routeThrough record (InNetNs appNs) silent ignoreTrack defaultWg0)
            ext.up
            got <- lines <$> readFile out
            case cmdspec (prepare (IpRoute.routeCommand (InNetNs appNs)) (IpRoute.ReplaceRoute defaultWg0)) of
                RawCommand exe args -> assertEqual "" (exe : args) got
                other -> assertFailure (show other)
    , testCase "routeIn and ifaceIn with an impossible namespace name: up fails before running anything" $ do
        let exploding _ = error "nothing may run"
            bad = InNetNs (NetNs "a/b")
        r <- try (theNode "ip-route" (IpRoute.routeThrough exploding bad silent ignoreTrack defaultWg0)).up
        case r of
            Left (e :: SomeException) -> assertBool (show e) ("contains /" `isInfixOf` show e)
            Right () -> assertFailure "routeIn up succeeded"
        w <- try (theNode "wireguard-iface" (WG.ifaceVia exploding bad silent ignoreTrack "wg0" net)).up
        case w of
            Left (e :: SomeException) -> assertBool (show e) ("contains /" `isInfixOf` show e)
            Right () -> assertFailure "ifaceIn up succeeded"
    , testCase "iface on the host: the argv, ref and help it always had" $ do
        let ext = theNode "wireguard-iface" (WG.iface silent ignoreTrack "wg0" net)
        assertEqual "ref" (mkRef "wg-iface" ("wg0" :: Text)) ext.ref
        assertEqual "help" "wireguard interface wg0 at 10.0.0.1/24" ext.help
        assertEqual "notes" [] ext.notes
        mapM_
            (\c -> assertEqual (show c) (cmdspec (prepare WG.ipcommand c)) (cmdspec (prepare (WG.ifaceCommand HostNetwork) c)))
            [WG.AddWg "wg0", WG.SetWgAddr "wg0" net, WG.UpWg "wg0"]
    , testCase "ifaceIn: nsenter under capsh, the namespace in ref and help" $ do
        let ext = theNode "wireguard-iface" (WG.ifaceIn appNs silent ignoreTrack "wg0" net)
        assertEqual "ref" (mkRef "wg-iface" ("ns-app-0" :: Text, "wg0" :: Text)) ext.ref
        assertEqual "help" "wireguard interface wg0 at 10.0.0.1/24 in network namespace ns-app-0" ext.help
        assertEqual
            "add"
            (capsh "'nsenter' '--net=/run/netns/ns-app-0' 'ip' 'link' 'add' 'dev' 'wg0' 'type' 'wireguard'")
            (cmdspec (prepare (WG.ifaceCommand (InNetNs appNs)) (WG.AddWg "wg0")))
    , testCase "ifaceIn's check asks inside the namespace (seen through the wrapper)" $
        withTempDir $ \dir -> do
            -- every probe writes down its argv, then fails
            let out = dir </> "argv"
                record p = case cmdspec p of
                    RawCommand exe args -> p{cmdspec = RawCommand "sh" (["-c", "printf '%s\\n' \"$@\" >> " <> out <> "; exit 3", "sh", exe] <> args)}
                    ShellCommand _ -> error "a shell command"
            res <- (theNode "wireguard-iface" (WG.ifaceVia record (InNetNs appNs) silent ignoreTrack "wg0" net)).check
            assertEqual "" "Failure \"no such link: wg0\"" (show res)
            got <- lines <$> readFile out
            assertBool
                (show got)
                ("'nsenter' '--net=/run/netns/ns-app-0' 'ip' '-o' 'link' 'show' 'dev' 'wg0'" `elem` got)
            ok <- WG.linkExistsVia (\p -> p{cmdspec = RawCommand "true" []}) "wg0"
            assertBool "a probe that exits 0 says the link exists" ok
    , testCase "enterNetNs: a shell command runs under sh -c; env and cwd are kept" $ do
        let p = (shell "ip route show"){env = Just [("A", "b")], cwd = Just "/tmp"}
            q = NetNs.enterNetNs appNs p
        assertEqual "" (capsh "'nsenter' '--net=/run/netns/ns-app-0' 'sh' '-c' 'ip route show'") (cmdspec q)
        assertEqual "env" (Just [("A", "b")]) (env q)
        assertEqual "cwd" (Just "/tmp") (cwd q)
    , testCase "siteSuffix" $ do
        assertEqual "host" "" (NetNs.siteSuffix HostNetwork)
        assertEqual "ns" " in network namespace ns-app-0" (NetNs.siteSuffix (InNetNs appNs))
    ]

net :: WG.IpNet
net = WG.Ipv4Cidr "10.0.0.1" 24

-------------------------------------------------------------------------------

properties :: [TestTree]
properties =
    [ testProperty "route = routeAt HostNetwork, and both render what route always did (ref, help, argv)" $
        forAll genRoute $ \r ->
            let a = theNode "ip-route" (IpRoute.route silent ignoreTrack r)
                b = theNode "ip-route" (IpRoute.routeAt HostNetwork silent ignoreTrack r)
             in (a.ref, a.help) === (b.ref, b.help)
                    QC..&&. a.ref === mkRef "ip-route" (dstOf r, r.routeDevice, r.routeVia)
                    QC..&&. a.help === oldHelp r
                    QC..&&. cmdspec (prepare (IpRoute.routeCommand HostNetwork) (IpRoute.ReplaceRoute r)) === RawCommand "ip" (oldArgv r)
    , testProperty "routeIn's argv: capsh, nsenter into the namespace, then the host argv" $
        forAll ((,) <$> genName <*> genRoute) $ \(n, r) ->
            cmdspec (prepare (IpRoute.routeCommand (InNetNs (NetNs n))) (IpRoute.ReplaceRoute r))
                === cmdspec (NetNs.capshAmbientCaps NetNs.netnsCaps (["nsenter", "--net=/run/netns/" <> Text.unpack n, "ip"] <> oldArgv r))
    , testProperty "a route's ref differs between the host and a namespace, and between two namespaces" $
        forAll ((,,) <$> genName <*> genName <*> genRoute) $ \(n1, n2, r) ->
            let refAt s = (theNode "ip-route" (IpRoute.routeAt s silent ignoreTrack r)).ref
             in refAt HostNetwork =/= refAt (InNetNs (NetNs n1))
                    QC..&&. (n1 /= n2 QC.==> refAt (InNetNs (NetNs n1)) =/= refAt (InNetNs (NetNs n2)))
    , testProperty "routeIn's ref and help: the namespace, then the host's" $
        forAll ((,) <$> genName <*> genRoute) $ \(n, r) ->
            let e = theNode "ip-route" (IpRoute.routeIn (NetNs n) silent ignoreTrack r)
             in (e.ref, e.help) === (mkRef "ip-route" (n, dstOf r, r.routeDevice, r.routeVia), oldHelp r <> " in network namespace " <> n)
    , testProperty "the wrapper changes neither ref nor help" $
        forAll ((,) <$> genSite <*> genRoute) $ \(s, r) ->
            let w p = p{cmdspec = RawCommand "podman" ["exec", "c"]}
                a = theNode "ip-route" (IpRoute.routeAt s silent ignoreTrack r)
                b = theNode "ip-route" (IpRoute.routeThrough w s silent ignoreTrack r)
             in (a.ref, a.help) === (b.ref, b.help)
    , testProperty "iface = ifaceAt HostNetwork, with iface's old ref, help and argv" $
        forAll ((,) <$> genName <*> genNet) $ \(wg, ipnet) ->
            let a = theNode "wireguard-iface" (WG.iface silent ignoreTrack wg ipnet)
                b = theNode "wireguard-iface" (WG.ifaceAt HostNetwork silent ignoreTrack wg ipnet)
                cmds = [WG.AddWg wg, WG.SetWgAddr wg ipnet, WG.UpWg wg]
             in (a.ref, a.help) === (b.ref, b.help)
                    QC..&&. a.ref === mkRef "wg-iface" wg
                    QC..&&. a.help === "wireguard interface " <> wg <> " at " <> WG.nettxt ipnet
                    QC..&&. map (cmdspec . prepare (WG.ifaceCommand HostNetwork)) cmds === map (cmdspec . prepare WG.ipcommand) cmds
    , testProperty "ifaceIn: ref (namespace, name), help suffixed, every argv entered" $
        forAll ((,,) <$> genName <*> genName <*> genNet) $ \(n, wg, ipnet) ->
            let e = theNode "wireguard-iface" (WG.ifaceIn (NetNs n) silent ignoreTrack wg ipnet)
                cmds = [WG.AddWg wg, WG.SetWgAddr wg ipnet, WG.UpWg wg]
                entered c = case cmdspec (prepare WG.ipcommand c) of
                    RawCommand exe args -> cmdspec (NetNs.capshAmbientCaps NetNs.netnsCaps (["nsenter", "--net=/run/netns/" <> Text.unpack n, exe] <> args))
                    other -> other
             in (e.ref, e.help) === (mkRef "wg-iface" (n, wg), "wireguard interface " <> wg <> " at " <> WG.nettxt ipnet <> " in network namespace " <> n)
                    QC..&&. map (cmdspec . prepare (WG.ifaceCommand (InNetNs (NetNs n)))) cmds === map entered cmds
    , testProperty "atSite HostNetwork leaves a process alone; enterNetNs keeps its fields" $
        forAll ((,,) <$> genName <*> listOf genArg <*> genArg) $ \(n, args, dir) ->
            let p = (proc "ip" args){cwd = Just dir, env = Just [("K", dir)]}
                q = NetNs.enterNetNs (NetNs n) p
             in cmdspec (NetNs.atSite HostNetwork p) === cmdspec p
                    QC..&&. (cwd q, env q) === (cwd p, env p)
                    QC..&&. cmdspec (NetNs.atSite (InNetNs (NetNs n)) p) === cmdspec q
    ]

dstOf :: IpRoute.Route -> Text
dstOf r = case r.routeDestination of IpRoute.Default -> "default"; IpRoute.RawNetwork d -> d

-- | 'Routes.route''s help and argv, as written before 'NetSite'.
oldHelp :: IpRoute.Route -> Text
oldHelp r = mconcat ["route ", dstOf r, " dev ", r.routeDevice, maybe "" (\gw -> " via " <> gw) r.routeVia]

oldArgv :: IpRoute.Route -> [String]
oldArgv r =
    ["route", "replace", Text.unpack (dstOf r), "dev", Text.unpack r.routeDevice]
        <> maybe [] (\gw -> ["via", Text.unpack gw]) r.routeVia

genName :: Gen Text
genName = do
    n <- choose (1, 15)
    s <- vectorOf n (elements (['a' .. 'z'] <> ['0' .. '9'] <> "-_"))
    pure (Text.pack s)

genOctet :: Gen Text
genOctet = Text.pack . show <$> choose (0 :: Int, 255)

genAddr :: Gen Text
genAddr = Text.intercalate "." <$> vectorOf 4 genOctet

genRoute :: Gen IpRoute.Route
genRoute =
    IpRoute.Route
        <$> oneof [pure IpRoute.Default, pure (IpRoute.RawNetwork "default"), (\a p -> IpRoute.RawNetwork (a <> "/" <> Text.pack (show (p :: Int)))) <$> genAddr <*> choose (0, 32)]
        <*> genName
        <*> oneof [pure Nothing, Just <$> genAddr]

genNet :: Gen WG.IpNet
genNet = WG.Ipv4Cidr <$> genAddr <*> choose (0, 32)

genSite :: Gen NetSite
genSite = oneof [pure HostNetwork, InNetNs . NetNs <$> genName]

genArg :: Gen String
genArg = listOf (elements ("ab -'\"$/" <> ['0' .. '9']))

-------------------------------------------------------------------------------

dagOf :: Op -> Dag.Dag Extension
dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps

helpsOf :: Text -> Dag.Dag Extension -> [Text]
helpsOf short dag = sort [help a.extension | a <- Map.elems (Dag.dagNodes dag), a.shorthand == short]

theNode :: Text -> Op -> Extension
theNode short o = case [a.extension | a <- Map.elems (Dag.dagNodes (dagOf o)), a.shorthand == short] of
    [e] -> e
    es -> error ("expected one " <> Text.unpack short <> " node, got " <> show (length es))
