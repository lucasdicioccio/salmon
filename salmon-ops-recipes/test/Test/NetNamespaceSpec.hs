{-# LANGUAGE OverloadedStrings #-}

{- | "Salmon.Builtin.Nodes.NetNamespace": persistent network namespaces,
moving an interface into one, and running a process inside one.

Layer 0: argv of every command (all changing ones under @capsh@), the
node's ref, help and notes (and that the wrapper of the @Via@ variants
changes none of them), the graph shape of 'NetNamespace.moveInterface',
'NetNamespace.inNetNamespace' and 'NetNamespace.wrapCommand', the parsing
of @ip netns list@ and of the inside probe, name validation. QuickCheck
properties for the pure parts.

Layer 2: rootless podman, @alpine:3@ with iproute2, util-linux (@nsenter@)
and libcap (@capsh@) added, run @--privileged@ so the container's root holds
@cap_sys_admin@ over its own user, mount and network namespaces. Every
process the nodes start is forwarded with @podman exec@ (the @Via@
variants), including the @capsh@ wrapping: nothing here runs @ip@ on the
host or touches the host's network. A dummy device stands for the interface.
-}
module Test.NetNamespaceSpec (tests) where

import Control.Exception (finally)
import Control.Monad (void)
import Data.Char (isAlphaNum)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import System.CPUTime (getCPUTime)
import System.Exit (ExitCode (..))
import System.Process (CmdSpec (..), CreateProcess (..), proc, readProcessWithExitCode, shell)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (Gen, Property, choose, elements, forAll, listOf, listOf1, testProperty, vectorOf, (===))
import qualified Test.Tasty.QuickCheck as QC

import Salmon.Actions.UpDown (CheckResult (..), Report (..))
import Salmon.Builtin.Extension (Extension (..), Op, deps, evalDeps, ignoreTrack, nodeps, op)
import Salmon.Builtin.Nodes.Binary (Command (..))
import Salmon.Builtin.Nodes.NetNamespace (NetNs (..))
import qualified Salmon.Builtin.Nodes.NetNamespace as NetNs
import qualified Salmon.Builtin.Nodes.Routes as IpRoute
import qualified Salmon.Builtin.Nodes.WireGuard as WG
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)

import Test.Harness (requireExecutable, runDown, runUp, runUpCapturing)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.NetNamespace"
        [ testGroup "Layer 0" layer0
        , testGroup "Layer 0 (QuickCheck)" properties
        , testGroup "Layer 2 (rootless podman, the container's own namespaces)" layer2
        ]

appNs :: NetNs
appNs = NetNs "ns-app-0"

-------------------------------------------------------------------------------
-- Layer 0

layer0 :: [TestTree]
layer0 =
    [ testCase "argv: every changing command runs under capsh with net_admin and sys_admin" $ do
        let capsh s = RawCommand "capsh" ["--inh=cap_net_admin,cap_sys_admin", "--addamb=cap_net_admin,cap_sys_admin", "--", "-c", s]
            at c = cmdspec (prepare NetNs.netnsCommand c)
        assertEqual "add" (capsh "'ip' 'netns' 'add' 'ns-app-0'") (at (NetNs.AddNetNs appNs))
        assertEqual "delete" (capsh "'ip' 'netns' 'delete' 'ns-app-0'") (at (NetNs.DeleteNetNs appNs))
        assertEqual "move in" (capsh "'ip' 'link' 'set' 'dev' 'wg0' 'netns' 'ns-app-0'") (at (NetNs.MoveInto appNs "wg0"))
        assertEqual
            "move out"
            (capsh "'nsenter' '--net=/run/netns/ns-app-0' 'ip' 'link' 'set' 'dev' 'wg0' 'netns' '1'")
            (at (NetNs.MoveOut appNs "wg0"))
        assertEqual
            "loopback up"
            (capsh "'nsenter' '--net=/run/netns/ns-app-0' 'ip' 'link' 'set' 'dev' 'lo' 'up'")
            (at (NetNs.LoopbackUp appNs))
    , testCase "argv: the probes" $ do
        assertEqual "list" (RawCommand "ip" ["netns", "list"]) (cmdspec NetNs.listCommand)
        assertEqual
            "inside"
            ( RawCommand
                "capsh"
                [ "--inh=cap_net_admin,cap_sys_admin"
                , "--addamb=cap_net_admin,cap_sys_admin"
                , "--"
                , "-c"
                , "'nsenter' '--net=/run/netns/ns-app-0' 'ip' 'link' 'show' 'dev' 'wg0'"
                ]
            )
            (cmdspec (NetNs.linkProbeCommand appNs "wg0"))
        assertEqual
            "loopback"
            ( RawCommand
                "capsh"
                [ "--inh=cap_net_admin,cap_sys_admin"
                , "--addamb=cap_net_admin,cap_sys_admin"
                , "--"
                , "-c"
                , "'nsenter' '--net=/run/netns/ns-app-0' 'ip' '-o' 'link' 'show' 'dev' 'lo'"
                ]
            )
            (cmdspec (NetNs.loopbackProbeCommand appNs))
    , testCase "netnsPath" $ assertEqual "" "/run/netns/ns-app-0" (NetNs.netnsPath appNs)
    , testCase "netns node: shorthand, ref, help, notes" $ do
        let ext = theNode "netns" (NetNs.netns silent ignoreTrack appNs)
        assertEqual "ref" (mkRef "netns" ("ns-app-0" :: Text.Text)) ext.ref
        assertEqual "help" "creates network namespace ns-app-0" ext.help
        assertEqual "notes" [] ext.notes
    , testCase "moveInterface node: ref, help, notes; depends on the namespace and the interface" $ do
        let o = NetNs.moveInterface silent ignoreTrack appNs "wg0" fakeIface
            ext = theNode "netns-interface" o
            dag = foldOp o
            moveRef = mkRef "netns-interface" ("ns-app-0" :: Text.Text, "wg0" :: Text.Text)
        assertEqual "ref" moveRef ext.ref
        assertEqual "help" "moves interface wg0 into network namespace ns-app-0" ext.help
        assertEqual "notes" [] ext.notes
        assertEqual
            "dependencies"
            (Just (sortRefs [fakeIfaceRef, mkRef "netns" ("ns-app-0" :: Text.Text)]))
            (fmap sortRefs (Map.lookup moveRef (Dag.dagDependencies dag)))
    , testCase "loopbackUp node: ref, help, notes; depends on the namespace only; no down" $ do
        let o = NetNs.loopbackUp silent ignoreTrack appNs
            ext = theNode "netns-loopback" o
            loRef = mkRef "netns-loopback" ("ns-app-0" :: Text.Text)
        assertEqual "ref" loRef ext.ref
        assertEqual "help" "brings loopback up in network namespace ns-app-0" ext.help
        assertEqual "notes" [] ext.notes
        assertEqual "dependencies" (Just [mkRef "netns" ("ns-app-0" :: Text.Text)]) (Map.lookup loRef (Dag.dagDependencies (foldOp o)))
        ext.down -- the default: nothing to do, nothing thrown
    , testCase "loopback probe: UP among the flags is Success, a fresh namespace's lo is Failure, a failed probe is Unknown" $ do
        assertEqual "up" Success' (shape (NetNs.interpretLoopbackProbe appNs ExitSuccess "1: lo: <LOOPBACK,UP,LOWER_UP> mtu 65536 qdisc noqueue state UNKNOWN mode DEFAULT group default qlen 1000\\    link/loopback 00:00:00:00:00:00 brd 00:00:00:00:00:00\n"))
        case NetNs.interpretLoopbackProbe appNs ExitSuccess "1: lo: <LOOPBACK> mtu 65536 qdisc noop state DOWN mode DEFAULT group default qlen 1000\\    link/loopback 00:00:00:00:00:00 brd 00:00:00:00:00:00\n" of
            Failure why -> assertEqual "" "loopback is down in network namespace ns-app-0" why
            other -> assertFailure ("expected Failure, got " <> show other)
        assertEqual "LOWER_UP alone is not UP" Failure' (shape (NetNs.interpretLoopbackProbe appNs ExitSuccess "1: lo: <LOOPBACK,LOWER_UP> mtu 65536"))
        assertEqual "no privilege" Unknown' (shape (NetNs.interpretLoopbackProbe appNs (ExitFailure 1) ""))
        NetNs.checkLoopbackUp (\_ -> error "a bad name must not run anything") (NetNs "a/b") >>= assertEqual "bad ns" Failure' . shape
    , testCase "the Via wrapper changes neither ref, help nor notes" $ do
        let w p = p{cmdspec = RawCommand "podman" ["exec", "x"]}
            pairs =
                [ (theNode "netns" (NetNs.netns silent ignoreTrack appNs), theNode "netns" (NetNs.netnsVia w silent ignoreTrack appNs))
                , (theNode "netns-interface" (NetNs.moveInterface silent ignoreTrack appNs "wg0" fakeIface), theNode "netns-interface" (NetNs.moveInterfaceVia w silent ignoreTrack appNs "wg0" fakeIface))
                , (theNode "netns-loopback" (NetNs.loopbackUp silent ignoreTrack appNs), theNode "netns-loopback" (NetNs.loopbackUpVia w silent ignoreTrack appNs))
                ]
        mapM_ (\(a, b) -> assertEqual "ref" a.ref b.ref >> assertEqual "help" a.help b.help >> assertEqual "notes" a.notes b.notes) pairs
    , testCase "inNetNamespace: a raw command keeps its argv after ip netns exec NAME" $ do
        let p = (proc "nft" ["list", "ruleset"]){cwd = Just "/srv", env = Just [("A", "b")]}
            q = NetNs.inNetNamespace appNs p
        assertEqual "argv" (RawCommand "ip" ["netns", "exec", "ns-app-0", "nft", "list", "ruleset"]) (cmdspec q)
        assertEqual "cwd kept" (Just "/srv") (cwd q)
        assertEqual "env kept" (Just [("A", "b")]) (env q)
    , testCase "inNetNamespace: a shell command runs under sh -c" $
        assertEqual
            ""
            (RawCommand "ip" ["netns", "exec", "ns-app-0", "sh", "-c", "ip route add default dev wg0"])
            (cmdspec (NetNs.inNetNamespace appNs (shell "ip route add default dev wg0")))
    , testCase "wrapCommand: every prepared process runs inside" $ do
        let c = Command (\a -> proc "ip" ["route", "replace", a]) :: Command "ip" String
        assertEqual
            ""
            (RawCommand "ip" ["netns", "exec", "ns-app-0", "ip", "route", "replace", "default"])
            (cmdspec (prepare (NetNs.wrapCommand appNs c) "default"))
    , testCase "ip netns list: names with and without an id" $
        assertEqual "" ["a", "ns-app-0", "b"] (NetNs.listedNamespaces "a (id: 0)\nns-app-0\n\nb (id: 12)\n")
    , testCase "inside probe: exit 0 is Success, does-not-exist is Failure, other errors are Unknown" $ do
        assertEqual "ok" Success' (shape (NetNs.interpretLinkProbe appNs "wg0" ExitSuccess ""))
        case NetNs.interpretLinkProbe appNs "wg0" (ExitFailure 1) "Device \"wg0\" does not exist.\n" of
            Failure why -> assertEqual "" "interface wg0 is not in network namespace ns-app-0" why
            other -> assertFailure ("expected Failure, got " <> show other)
        assertEqual
            "no privilege"
            Unknown'
            (shape (NetNs.interpretLinkProbe appNs "wg0" (ExitFailure 1) "nsenter: reassociate to namespace 'ns/net' failed: Operation not permitted"))
    , testCase "checks: ip that cannot start is Unknown; a bad name is Failure without running" $ do
        let nowhere p = p{cmdspec = RawCommand "/nonexistent/salmon-test-no-ip" []}
            exploding _ = error "a bad name must not run anything"
        NetNs.checkNetNs nowhere appNs >>= assertEqual "unstartable" Unknown' . shape
        NetNs.checkNetNs exploding (NetNs "a/b") >>= assertEqual "bad ns" Failure' . shape
        NetNs.checkInterfaceIn exploding appNs "much-too-long-name" >>= assertEqual "bad dev" Failure' . shape
    , testCase "validation: namespace names" $ do
        assertEqual "fine" [] (NetNs.netnsNameProblems "ns-app-0")
        mapM_
            (\n -> assertBool (show n) (not (null (NetNs.netnsNameProblems n))))
            ["", ".", "..", "a/b", "a b", "a\nb", Text.replicate 256 "x"]
    , testCase "validation: interface names (kernel dev_valid_name)" $ do
        assertEqual "15 bytes" [] (NetNs.devNameProblems "wg-internal-a-0")
        mapM_
            (\n -> assertBool (show n) (not (null (NetNs.devNameProblems n))))
            ["", ".", "..", "eth0:1", "a/b", "a b", "wg-internaltool-a-0"]
    ]

fakeIface :: Op
fakeIface = op "test-iface" nodeps $ \a -> a{ref = fakeIfaceRef, help = "a test interface"}

fakeIfaceRef :: Ref
fakeIfaceRef = mkRef "test-iface" ("wg0" :: Text.Text)

sortRefs :: [Ref] -> [Ref]
sortRefs = Map.keys . Map.fromList . map (\r -> (r, ()))

foldOp :: Op -> Dag.Dag Extension
foldOp o = Dag.foldDag Dag.sameRepresentative (evalDeps o)

theNode :: Text.Text -> Op -> Extension
theNode short o = case [a.extension | a <- Map.elems (Dag.dagNodes (foldOp o)), a.shorthand == short] of
    [e] -> e
    es -> error ("expected one " <> Text.unpack short <> " node, got " <> show (length es))

-- 'CheckResult' has no 'Eq'.
data Shape = Success' | Failure' | Unknown' | Other' String deriving (Eq, Show)

shape :: CheckResult -> Shape
shape r = case r of
    Success -> Success'
    Failure _ -> Failure'
    Unknown -> Unknown'
    other -> Other' (show other)

-------------------------------------------------------------------------------
-- QuickCheck

genName :: Gen Text.Text
genName = do
    n <- choose (1, 15)
    s <- vectorOf n (elements (['a' .. 'z'] <> ['0' .. '9'] <> "-_."))
    pure (if s `elem` [".", ".."] then "x" else Text.pack s)

genArg :: Gen String
genArg = listOf (elements ("ab -'\"$`\\\n;*" <> ['0' .. '9']))

-- | A POSIX shell's reading of words made only of single-quoted pieces and @\\'@.
unquoteWords :: String -> [String]
unquoteWords = go
  where
    go s = case dropWhile (== ' ') s of
        "" -> []
        s' -> let (w, rest) = word s' in w : go rest
    word ('\'' : s) = let (q, rest) = break (== '\'') s in let (w, r) = word (drop 1 rest) in (q <> w, r)
    word ('\\' : c : s) = let (w, r) = word s in (c : w, r)
    word s = ("", s)

properties :: [TestTree]
properties =
    [ testProperty "ip netns list: rendered names, with or without an id, parse back" $
        forAll (listOf ((,) <$> genName <*> QC.arbitrary)) $ \entries ->
            let render (n, Nothing) = n
                render (n, Just (i :: Int)) = n <> " (id: " <> Text.pack (show (abs i)) <> ")"
             in NetNs.listedNamespaces (Text.unlines (map render entries)) === map fst entries
    , testProperty "valid generated names have no problems, as namespace or interface" $
        forAll genName $ \n -> (NetNs.netnsNameProblems n, NetNs.devNameProblems n) === ([], [])
    , testProperty "a name with a slash or whitespace is refused" $
        forAll ((,,) <$> genName <*> elements ["/", " ", "\t", "\n"] <*> genName) $ \(a, bad, b) ->
            let n = a <> bad <> b in not (null (NetNs.netnsNameProblems n)) && not (null (NetNs.devNameProblems n))
    , testProperty "an interface name longer than 15 bytes is refused" $
        forAll (choose (16, 64)) $ \k -> not (null (NetNs.devNameProblems (Text.replicate k "a")))
    , testProperty "inNetNamespace on a raw command: ip netns exec NAME, then the original argv" $
        forAll ((,,) <$> genName <*> listOf1 (elements ['a' .. 'z']) <*> listOf genArg) $ \(n, exe, args) ->
            cmdspec (NetNs.inNetNamespace (NetNs n) (proc exe args))
                === RawCommand "ip" (["netns", "exec", Text.unpack n, exe] <> args)
    , testProperty "wrapCommand is inNetNamespace after prepare" $
        forAll ((,) <$> genName <*> listOf genArg) $ \(n, args) ->
            let c = Command (proc "nft") :: Command "nft" [String]
             in cmdspec (prepare (NetNs.wrapCommand (NetNs n) c) args)
                    === cmdspec (NetNs.inNetNamespace (NetNs n) (prepare c args))
    , testProperty "capsh's -c string reads back, word for word, as the argv" $
        forAll (listOf1 genArg) $ \argv ->
            case cmdspec (NetNs.capshAmbientCaps NetNs.netnsCaps argv) of
                RawCommand "capsh" [_, _, "--", "-c", s] -> unquoteWords s === argv
                other -> QC.counterexample (show other) False
    , testProperty "ref and help depend on the names only, never on the wrapper" $
        forAll ((,) <$> genName <*> genName) $ \(n, d) ->
            let w p = p{cmdspec = RawCommand "podman" ["exec", "c"]}
                a = theNode "netns-interface" (NetNs.moveInterface silent ignoreTrack (NetNs n) d fakeIface)
                b = theNode "netns-interface" (NetNs.moveInterfaceVia w silent ignoreTrack (NetNs n) d fakeIface)
             in (a.ref, a.help) === (b.ref, b.help)
                    QC..&&. a.ref === mkRef "netns-interface" (n, d)
    ]

-------------------------------------------------------------------------------
-- Layer 2

image :: String
image = "docker.io/library/alpine:3"

podman :: [String] -> IO (ExitCode, String, String)
podman args = readProcessWithExitCode "podman" args ""

inContainer :: String -> CreateProcess -> CreateProcess
inContainer name p = case cmdspec p of
    RawCommand exe args -> p{cmdspec = RawCommand "podman" (["exec", "-i", name, exe] <> args)}
    ShellCommand _ -> error "inContainer: a shell command"

inside :: String -> [String] -> IO (ExitCode, String, String)
inside name argv = podman (["exec", "-i", name] <> argv)

-- | A privileged container of this test's own, with the tools installed, removed by its exact name afterwards.
withNetnsContainer :: (String -> IO a) -> IO a
withNetnsContainer act = do
    t <- getCPUTime
    let name = "salmon-netns-l2-" <> filter isAlphaNum (show t)
    (code, _, err) <- podman ["run", "-d", "--rm", "--privileged", "--name", name, image, "sleep", "600"]
    let cleanup = void (podman ["rm", "-f", "-t", "0", name])
    case code of
        ExitSuccess ->
            ( do
                (ok, _, apkErr) <- inside name ["apk", "add", "-q", "iproute2", "util-linux-misc", "libcap-utils", "bash"]
                assertEqual ("apk add (needs network): " <> apkErr) ExitSuccess ok
                act name
            )
                `finally` cleanup
        _ -> cleanup >> assertFailure ("podman run " <> name <> ": " <> err)

-- | A dummy device, made and deleted in the container's own namespace.
dummyIface :: String -> Text.Text -> Op
dummyIface name dev =
    op "test-dummy" nodeps $ \a ->
        a
            { ref = mkRef "test-dummy" dev
            , help = "a dummy device " <> dev
            , check = do
                (here, _, _) <- inside name ["ip", "link", "show", "dev", Text.unpack dev]
                (moved, _, _) <- inside name ["nsenter", "--net=/run/netns/salmon-l2", "ip", "link", "show", "dev", Text.unpack dev]
                pure (if ExitSuccess `elem` [here, moved] then Success else Failure "no dummy")
            , up = run ["ip", "link", "add", Text.unpack dev, "type", "dummy"]
            , down = void (inside name ["ip", "link", "delete", Text.unpack dev])
            }
  where
    run argv = do
        (code, _, err) <- inside name argv
        assertEqual (unwords argv <> ": " <> err) ExitSuccess code

layer2 :: [TestTree]
layer2 =
    [ testCase "netns, a dummy moved in, check says Success, a second run up skips, down moves it out and deletes all" $
        requireExecutable "podman" $ withNetnsContainer $ \name -> do
            let wrap = inContainer name
                ns = NetNs "salmon-l2"
                dev = "salmon-d0"
                node = NetNs.moveInterfaceVia wrap silent ignoreTrack ns dev (dummyIface name dev)
            NetNs.checkNetNs wrap ns >>= assertEqual "no namespace before up" Failure' . shape
            runUp node >>= assertBool "run up"
            (_, listed, _) <- inside name ["ip", "netns", "list"]
            assertBool ("listed: " <> listed) ("salmon-l2" `isInfixOf` listed)
            (inNs, _, _) <- inside name ["nsenter", "--net=/run/netns/salmon-l2", "ip", "link", "show", "dev", "salmon-d0"]
            assertEqual "the device is inside" ExitSuccess inNs
            (onHost, _, _) <- inside name ["ip", "link", "show", "dev", "salmon-d0"]
            assertBool "the device left the container's namespace" (onHost /= ExitSuccess)
            NetNs.checkNetNs wrap ns >>= assertEqual "netns check" Success' . shape
            NetNs.checkInterfaceIn wrap ns dev >>= assertEqual "interface check" Success' . shape
            NetNs.checkInterfaceIn wrap ns "salmon-nope" >>= assertEqual "another device is not inside" Failure' . shape
            reports <- runUpCapturing node
            assertEqual "nothing re-applied" [] [a.shorthand | Eval a <- reports, a.shorthand `elem` ["netns", "netns-interface"]]
            assertEqual "both skipped" ["netns", "netns-interface"] (sortT [a.shorthand | Skip a <- reports, a.shorthand `elem` ["netns", "netns-interface"]])
            runDown node >>= assertBool "run down"
            (_, listedAfter, _) <- inside name ["ip", "netns", "list"]
            assertBool ("namespace deleted: " <> listedAfter) (not ("salmon-l2" `isInfixOf` listedAfter))
            (gone, _, _) <- inside name ["ip", "link", "show", "dev", "salmon-d0"]
            assertBool "the dummy was moved back out, then deleted by its own down" (gone /= ExitSuccess)
            NetNs.checkNetNs wrap ns >>= assertEqual "netns check after down" Failure' . shape
            runDown node >>= assertBool "a second run down has nothing to do and succeeds"
    , testCase "loopbackUp: a new namespace's lo is down, check says so, run up sets it up, a second run up skips" $
        requireExecutable "podman" $ withNetnsContainer $ \name -> do
            let wrap = inContainer name
                ns = NetNs "salmon-l2"
                node = NetNs.loopbackUpVia wrap silent ignoreTrack ns
                nsenter = ["nsenter", "--net=/run/netns/salmon-l2"]
            NetNs.checkLoopbackUp wrap ns >>= assertEqual "no namespace: Failure" Failure' . shape
            runUp (NetNs.netnsVia wrap silent ignoreTrack ns) >>= assertBool "run up (namespace only)"
            NetNs.checkLoopbackUp wrap ns >>= assertEqual "a fresh namespace's lo is down" Failure' . shape
            runUp node >>= assertBool "run up"
            NetNs.checkLoopbackUp wrap ns >>= assertEqual "lo up" Success' . shape
            (pinged, _, pingErr) <- inside name (nsenter <> ["ping", "-c", "1", "-W", "2", "127.0.0.1"])
            assertEqual ("127.0.0.1 answers inside: " <> pingErr) ExitSuccess pinged
            reports <- runUpCapturing node
            assertEqual "a second run up skips it" ["netns", "netns-loopback"] (sortT [a.shorthand | Skip a <- reports])
            (downd, _, _) <- inside name (nsenter <> ["ip", "link", "set", "dev", "lo", "down"])
            assertEqual "lo set down by hand" ExitSuccess downd
            NetNs.checkLoopbackUp wrap ns >>= assertEqual "check notices" Failure' . shape
            runUp node >>= assertBool "run up puts it back"
            NetNs.checkLoopbackUp wrap ns >>= assertEqual "lo up again" Success' . shape
            runDown node >>= assertBool "run down (namespace deleted)"
            NetNs.checkNetNs wrap ns >>= assertEqual "namespace gone" Failure' . shape
    , testCase "routeIn and ifaceIn act inside the namespace, not in the container's own" $
        requireExecutable "podman" $ withNetnsContainer $ \name -> do
            let wrap = inContainer name
                ns = NetNs "salmon-l2"
                site = NetNs.InNetNs ns
                dev = "salmon-d0"
                moved = NetNs.moveInterfaceVia wrap silent ignoreTrack ns dev (dummyIface name dev)
                nsenter = ["nsenter", "--net=/run/netns/salmon-l2"]
                routes =
                    [ IpRoute.routeThrough wrap site silent ignoreTrack (IpRoute.Route IpRoute.Default dev Nothing)
                    , IpRoute.routeThrough wrap site silent ignoreTrack (IpRoute.Route (IpRoute.RawNetwork "10.99.0.0/24") dev Nothing)
                    ]
                wg = WG.ifaceVia wrap site silent ignoreTrack "salmon-wg0" (WG.Ipv4Cidr "10.98.0.1" 24)
            runUp moved >>= assertBool "run up (namespace, dummy moved in)"
            (upd, _, upErr) <- inside name (nsenter <> ["ip", "link", "set", "up", "dev", Text.unpack dev])
            assertEqual ("link up inside: " <> upErr) ExitSuccess upd
            let both = op "routes" (deps routes) id
            runUp both >>= assertBool "run up (routes inside)"
            (_, inRoutes, _) <- inside name (nsenter <> ["ip", "route", "show"])
            assertBool ("default route inside: " <> inRoutes) ("default dev salmon-d0" `isInfixOf` inRoutes)
            assertBool ("network route inside: " <> inRoutes) ("10.99.0.0/24 dev salmon-d0" `isInfixOf` inRoutes)
            (_, outRoutes, _) <- inside name ["ip", "route", "show"]
            assertBool ("nothing in the container's own table: " <> outRoutes) (not ("10.99.0.0/24" `isInfixOf` outRoutes))
            runUp both >>= assertBool "a second run up (ip route replace) succeeds"
            runUp wg >>= assertBool "run up (wireguard interface inside)"
            WG.checkIfaceVia (wrap . NetNs.atSite site) "salmon-wg0" (WG.Ipv4Cidr "10.98.0.1" 24) >>= assertEqual "checked inside" Success' . shape
            (onHost, _, _) <- inside name ["ip", "link", "show", "dev", "salmon-wg0"]
            assertBool "not in the container's own namespace" (onHost /= ExitSuccess)
            reports <- runUpCapturing wg
            assertEqual "a second run up skips it" ["wireguard-iface"] [a.shorthand | Skip a <- reports, a.shorthand == "wireguard-iface"]
            runDown moved >>= assertBool "run down (namespace deleted, with the wireguard link in it)"
    ]
  where
    sortT = Map.keys . Map.fromList . map (\x -> (x, ()))
