{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "Salmon.Builtin.Nodes.Debian.Package"'s @check@.

The check exists so that a graph naming packages it already has can run as an
ordinary user (@apt-get install@ wants root even with nothing to do). Its one
subtlety is virtual packages: 'Salmon.Builtin.Nodes.Debian.OS' asks for
@ssh-client@, which @apt-get@ resolves to @openssh-client@ while
@dpkg-query@ answers @not-installed@ for that name forever. Sample lines
below are real @dpkg-query -W@ output.
-}
module Test.DebianPackageSpec (tests) where

import Control.Exception (SomeException, try)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import GHC.IO.Exception (ExitCode (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..), Op, deps, evalDeps, op)
import qualified Data.List.NonEmpty as NEList
import qualified Data.Set as Set
import System.Process (CmdSpec (..), CreateProcess (..))

import Salmon.Builtin.Nodes.Debian.Package (
    Package (..),
    RemovalRefused (..),
    aptInstallProcess,
    aptSimulateRemoveProcess,
    aptUninstallProcess,
    batchPackages,
    deb,
    debs,
    interpretAptPolicy,
    interpretDpkgCatalog,
    interpretRemovalSimulation,
    isPackageNode,
    packagesKept,
    packagesKeptTrack,
    packagesKeptTracked,
    packagesRemovedOnDown,
 )
import Salmon.Op.KeptOnDown (isKeptOnDown, isKeptOnDownDynamic)
import Salmon.Op.Track (Track (..), Tracked (..), trackedGraph)
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef, unRef)
import Salmon.Op.Rewrite (Phase (..))
import qualified Salmon.Op.Rewrite as Rewrite
import Salmon.Reporter (silent)

tests :: TestTree
tests = testGroup "Salmon.Builtin.Nodes.Debian.Package" [catalogTests, policyTests, defaultDownTests, keptTests, removalTests, renderingPinned]

{- | A package node's @down@ by default (escalation @adaf4623@, option C,
2026-12-20): nothing, unless the graph opts in with 'packagesRemovedOnDown'.
The package does not exist, so a @down@ that ran anything would fail here
(no @apt-get@ on the test's @PATH@, or apt not knowing the name), not touch
the machine.
-}
defaultDownTests :: TestTree
defaultDownTests =
    testGroup
        "a package graph's down is a no-op unless asked"
        [ testCase "deb and debs: down runs nothing, and the node is marked KeptOnDown" $ do
            let nodes = Map.elems (Dag.dagNodes (fold root))
            assertEqual "the deb, the debs, their two index nodes and the root" 5 (length nodes)
            mapM_
                ( \a -> do
                    r <- try a.extension.down
                    either (\e -> assertFailure (show a.extension.ref <> ": down ran something: " <> show (e :: SomeException))) pure r
                )
                nodes
            assertEqual "the deb and the debs are marked kept" 2 (length (filter (isKeptOnDown . (.extension)) nodes))
        , testCase "packagesRemovedOnDown: the deb and the debs get their removal back, and lose the marker" $ do
            let nodes = Map.elems (Dag.dagNodes (fold (packagesRemovedOnDown root)))
                packageNodes = filter (\a -> a.shorthand `elem` ["deb", "debs"]) nodes
            assertEqual "two package nodes" 2 (length packageNodes)
            assertEqual "none is marked kept" 0 (length (filter (isKeptOnDown . (.extension)) nodes))
            mapM_
                ( \a -> do
                    r <- try a.extension.down
                    either (\(_ :: SomeException) -> pure ()) (\_ -> assertFailure (show a.extension.ref <> ": an opted-in down ran no removal")) r
                )
                packageNodes
        , testCase "packagesKept over packagesRemovedOnDown keeps them again: the outer wrapper wins" $ do
            let nodes = Map.elems (Dag.dagNodes (fold (packagesKept (packagesRemovedOnDown root))))
            assertEqual "both marked kept" 2 (length (filter (isKeptOnDown . (.extension)) nodes))
            mapM_ (\a -> either (\e -> assertFailure (show (e :: SomeException))) pure =<< try a.extension.down) nodes
        , testCase "batchPackages: an opted-in graph's removal batch runs a removal; a default graph has no removal batch" $ do
            let retiring o = Rewrite.rewrite [batchPackages silent] Phase{phaseDesired = Set.empty, phaseIgnored = Set.empty} (fold o)
                batches c = [a | (r, a) <- Map.toList (Dag.dagNodes (Rewrite.computedDag c)), Map.member r (Rewrite.computedMembers c)]
            assertEqual "default: no batch" 0 (length (batches (retiring root)))
            case batches (retiring (packagesRemovedOnDown root)) of
                [a] -> do
                    r <- try a.extension.down
                    either (\(_ :: SomeException) -> pure ()) (\_ -> assertFailure "the removal batch's down ran no removal") r
                other -> assertFailure ("expected one removal batch, got " <> show (length other))
        , testCase "neither wrapper changes a representative" $ do
            let reps o = Dag.representative <$> Dag.dagNodes (fold o)
            assertEqual "removed on down" (reps root) (reps (packagesRemovedOnDown root))
            assertEqual "kept" (reps root) (reps (packagesKept root))
        ]
  where
    fold :: Op -> Dag.Dag Extension
    fold o = Dag.foldDag Dag.sameRepresentative (evalDeps o)
    root =
        op "root" (deps [deb (Package "salmon-test-no-such-package"), debs (NEList.fromList [Package "salmon-test-no-such-a", Package "salmon-test-no-such-b"])]) $ \x ->
            x{ref = mkRef "debian-package-spec" ("default-down" :: Text)}

{- | 'interpretAptPolicy': whether the apt index has a candidate for every
package, which is what decides if @apt-get update@ runs before an install.
The stanzas are real @LC_ALL=C apt-cache policy@ output (Ubuntu 24.04).
-}
policyTests :: TestTree
policyTests =
    testGroup
        "interpretAptPolicy"
        [ testCase "a candidate for every package needs no refresh" $
            assertEqual "" Success (interpretAptPolicy False ["podman", "rsync"] ExitSuccess policy)
        , testCase "Candidate: (none) is no candidate" $
            -- what a fresh cloud image says of a universe package it has
            -- only heard of through another package's dependencies
            assertEqual
                ""
                (Failure "no installation candidate in the apt index for: pgbouncer")
                (interpretAptPolicy False ["podman", "pgbouncer"] ExitSuccess policy)
        , testCase "a name apt prints no stanza for is no candidate" $
            assertEqual
                ""
                (Failure "no installation candidate in the apt index for: nosuchpkg")
                (interpretAptPolicy False ["rsync", "nosuchpkg"] ExitSuccess policy)
        , testCase "an empty index has no candidate for anything" $
            assertEqual
                ""
                (Failure "no installation candidate in the apt index for: podman, rsync")
                (interpretAptPolicy False ["podman", "rsync"] ExitSuccess "")
        , testCase "an installed version is not a candidate" $
            -- "Installed:" and the version table both carry version strings;
            -- only the Candidate line decides
            assertBool "" (isFailure (interpretAptPolicy False ["orphan"] ExitSuccess policy))
        , testCase "after a recent refresh there is nothing more a refresh can do" $
            -- a virtual name (ssh-client) or a typo: left to the install to report
            assertEqual "" Success (interpretAptPolicy True ["pgbouncer", "nosuchpkg"] ExitSuccess policy)
        , testCase "apt-cache failing outright is 'cannot tell'" $
            assertEqual "" Unknown (interpretAptPolicy False ["rsync"] (ExitFailure 100) "")
        ]
  where
    isFailure (Failure _) = True
    isFailure _ = False

    policy =
        "pgbouncer:\n\
        \  Installed: (none)\n\
        \  Candidate: (none)\n\
        \  Version table:\n\
        \podman:\n\
        \  Installed: 4.9.3+ds1-1ubuntu0.2\n\
        \  Candidate: 4.9.3+ds1-1ubuntu0.2\n\
        \  Version table:\n\
        \ *** 4.9.3+ds1-1ubuntu0.2 500\n\
        \        500 http://archive.ubuntu.com/ubuntu noble-updates/universe amd64 Packages\n\
        \        100 /var/lib/dpkg/status\n\
        \     4.9.3+ds1-1build2 500\n\
        \        500 http://archive.ubuntu.com/ubuntu noble/universe amd64 Packages\n\
        \orphan:\n\
        \  Installed: 1.0-1\n\
        \  Candidate: (none)\n\
        \  Version table:\n\
        \ *** 1.0-1 -1\n\
        \        100 /var/lib/dpkg/status\n\
        \rsync:\n\
        \  Installed: (none)\n\
        \  Candidate: 3.2.7-1ubuntu1.5\n\
        \  Version table:\n\
        \     3.2.7-1ubuntu1.5 500\n\
        \        500 http://archive.ubuntu.com/ubuntu noble-updates/main amd64 Packages\n"

catalogTests :: TestTree
catalogTests =
    testGroup
        "interpretDpkgCatalog"
        [ testCase "an installed package is satisfied" $
            assertEqual "" Success (interpretDpkgCatalog ["rsync"] ExitSuccess catalogue)
        , testCase "a virtual name counts as installed when its provider is" $
            assertEqual
                "apt-get install ssh-client resolves to openssh-client"
                Success
                (interpretDpkgCatalog ["ssh-client"] ExitSuccess catalogue)
        , testCase "a provides entry carrying a version still matches" $
            assertEqual "" Success (interpretDpkgCatalog ["awk"] ExitSuccess catalogue)
        , testCase "a package present but not installed is not satisfied" $
            assertBool "" (isFailure (interpretDpkgCatalog ["podman"] ExitSuccess catalogue))
        , testCase "a package dpkg has never heard of is not satisfied" $
            assertBool "" (isFailure (interpretDpkgCatalog ["nosuchpkg"] ExitSuccess catalogue))
        , testCase "every wanted package must be installed, not just one" $
            assertBool "" (isFailure (interpretDpkgCatalog ["rsync", "podman"] ExitSuccess catalogue))
        , testCase "the reason names what is missing" $
            case interpretDpkgCatalog ["podman", "rsync"] ExitSuccess catalogue of
                Failure msg -> assertEqual "" "not installed: podman" msg
                other -> assertBool ("expected Failure, got " <> show other) False
        , testCase "dpkg-query failing outright is 'cannot tell', not 'missing'" $
            -- It exits non-zero when something else holds the dpkg lock
            -- (unattended-upgrades, typically). Reading that as "missing"
            -- makes the node run apt-get, which fails on the same lock --
            -- seen for real in a full test-suite run.
            assertEqual "" Unknown (interpretDpkgCatalog ["rsync"] (ExitFailure 2) "")
        ]
  where
    isFailure (Failure _) = True
    isFailure _ = False

    -- real `dpkg-query -W -f='${db:Status-Status}|${binary:Package}|${Provides}\n'` lines
    catalogue =
        "installed|rsync|\n\
        \installed|openssh-client|ssh-client\n\
        \installed|original-awk|awk (= 2020-05-22)\n\
        \not-installed|podman|\n\
        \installed|libc6:i386|libc6-i386\n"

{- | 'packagesKept': what a recipe whose packages are the machine's wraps its
graph in so @run down@ keeps them (escalation @202e9103@, option B). Moved
from @SreBox.TunnelEdge@; wrapping must not change any representative, or an
existing declaration that adopts it would restart what depends on it.
-}
keptTests :: TestTree
keptTests =
    testGroup
        "packagesKept"
        [ testCase "a package node's down removes nothing (a package that does not exist, so a regression fails here, not on the machine)" $ do
            down <- newIORef (0 :: Int)
            let dag = fold (packagesKept (consumer down))
            assertBool "the deb node is there" (any (isPackageNode . (.extension)) (Map.elems (Dag.dagNodes dag)))
            mapM_
                ( \a ->
                    if isPackageNode a.extension
                        then do
                            r <- try a.extension.down
                            either (\e -> assertFailure ("a package node's down ran something: " <> show (e :: SomeException))) pure r
                        else a.extension.down
                )
                (Map.elems (Dag.dagNodes dag))
            ran <- readIORef down
            assertEqual "every other node's down still runs" 1 ran
        , testCase "same refs, and every representative the same as unwrapped (ref, help, notes, dynamics)" $ do
            down <- newIORef (0 :: Int)
            let plain = Dag.dagNodes (fold (consumer down))
                kept = Dag.dagNodes (fold (packagesKept (consumer down)))
            assertEqual "refs" (Map.keys plain) (Map.keys kept)
            assertEqual "three nodes: the consumer, the deb, the apt index" 3 (Map.size kept)
            assertBool "representatives" (and (Map.elems (Map.intersectionWith Dag.sameRepresentative plain kept)))
            assertEqual
                "rendered representatives (what /dag and the cards show)"
                (Dag.representative <$> plain)
                (Dag.representative <$> kept)
        , testCase "the package node is marked KeptOnDown, once however many times it is wrapped; no other node is" $ do
            down <- newIORef (0 :: Int)
            let marks o = [(isPackageNode a.extension, length (filter isKeptOnDownDynamic a.extension.dynamics)) | a <- Map.elems (Dag.dagNodes (fold o))]
            assertEqual "unwrapped (marked by deb itself since escalation adaf4623, option C)" [(True, 1)] (filter ((> 0) . snd) (marks (consumer down)))
            assertEqual "wrapped" [(True, 1)] (filter ((> 0) . snd) (marks (packagesKept (consumer down))))
            assertEqual "wrapped twice" [(True, 1)] (filter ((> 0) . snd) (marks (packagesKept (packagesKept (consumer down)))))
        , testCase "batchPackages leaves kept nodes out of the removal batch, and batches the rest" $ do
            let root = op "root" (deps [packagesKept (deb (Package "rsync")), packagesRemovedOnDown (deb (Package "git"))]) $ \x -> x{ref = mkRef "debian-package-spec" ("root-kept" :: Text)}
                dag = fold root
                retiring = Rewrite.rewrite [batchPackages silent] Phase{phaseDesired = Set.empty, phaseIgnored = Set.empty} dag
                upward = Rewrite.rewrite [batchPackages silent] Phase{phaseDesired = Set.fromList (Map.keys (Dag.dagNodes dag)), phaseIgnored = Set.empty} dag
                debRef p = mkRef "debian-deb" (p :: Text)
                members c = Map.elems (Rewrite.computedMembers c)
            assertBool "git is in a removal batch" (any (Set.member (debRef "git")) (members retiring))
            assertBool "rsync is in no removal batch" (all (Set.notMember (debRef "rsync")) (members retiring))
            assertBool "rsync stays as declared, its down a no-op" $
                maybe False (isKeptOnDown . (.extension)) (Map.lookup (debRef "rsync") (Dag.dagNodes (Rewrite.computedDag retiring)))
            assertBool "going up, both are installed in one batch" (any (\m -> Set.member (debRef "git") m && Set.member (debRef "rsync") m) (members upward))
        , testCase "packagesKeptTrack and packagesKeptTracked reach the same nodes" $ do
            down <- newIORef (0 :: Int)
            let viaTrack = run (packagesKeptTrack (Track (const (consumer down)))) ()
                viaTracked = trackedGraph (packagesKeptTracked (Tracked (Track (const (consumer down))) ()))
                keptRefs o = [r | (r, a) <- Map.toList (Dag.dagNodes (fold o)), isKeptOnDown a.extension]
            assertEqual "track" (keptRefs (packagesKept (consumer down))) (keptRefs viaTrack)
            assertEqual "tracked" (keptRefs (packagesKept (consumer down))) (keptRefs viaTracked)
        ]
  where
    fold :: Op -> Dag.Dag Extension
    fold o = Dag.foldDag Dag.sameRepresentative (evalDeps o)

    consumer counter =
        op "consumer" (deps [deb (Package "salmon-test-no-such-package")]) $ \x ->
            x
                { help = "uses the package"
                , ref = mkRef "debian-package-spec" ("consumer" :: Text)
                , down = modifyIORef' counter (+ 1)
                }

{- | 'interpretRemovalSimulation': what @run down@ of a package node reads
from @apt-get -s remove@ before removing anything (bug @15bfcaba@, the
owner's answer to escalation @adaf4623@). The samples are @LC_ALL=C apt-get
-s remove@ output (Debian 13, the Layer 3 smoke guest's synthetic packages,
and @ssh-client@ on Ubuntu 24.04).
-}
removalTests :: TestTree
removalTests =
    testGroup
        "interpretRemovalSimulation"
        [ testCase "exactly the declared packages: removed" $
            assertEqual "" (Right ["salmon-smoke-app", "salmon-smoke-extra"]) (interpretRemovalSimulation ["salmon-smoke-app", "salmon-smoke-extra"] declaredOnly)
        , testCase "a package depending on a declared one would go too: refused, naming it" $
            assertEqual
                ""
                (Left (WouldAlsoRemove ["salmon-smoke-base"] ["salmon-smoke-app"]))
                (interpretRemovalSimulation ["salmon-smoke-base"] withDependant)
        , testCase "the refusal's failure text names the declared and the undeclared" $
            assertEqual
                ""
                "refusing to remove salmon-smoke-base: apt-get would also remove packages not declared here: salmon-smoke-app (apt-get -s remove); nothing was removed"
                (show (WouldAlsoRemove ["salmon-smoke-base"] ["salmon-smoke-app"]))
        , testCase "declaring the dependant too: both removed" $
            assertEqual "" (Right ["salmon-smoke-app", "salmon-smoke-base"]) (interpretRemovalSimulation ["salmon-smoke-base", "salmon-smoke-app"] withDependant)
        , testCase "nothing installed: nothing to remove" $
            assertEqual "" (Right []) (interpretRemovalSimulation ["salmon-smoke-app"] notInstalled)
        , testCase "a virtual name apt resolves to its provider counts as declared" $
            assertEqual "" (Right ["openssh-client"]) (interpretRemovalSimulation ["ssh-client"] virtualName)
        , testCase "but the provider's own dependants do not" $
            assertEqual
                ""
                (Left (WouldAlsoRemove ["ssh-client"] ["openssh-server"]))
                (interpretRemovalSimulation ["ssh-client"] virtualWithDependant)
        , testCase "an architecture suffix is not a different package" $
            assertEqual "" (Right ["libfoo"]) (interpretRemovalSimulation ["libfoo"] "0 upgraded, 0 newly installed, 1 to remove and 0 not upgraded.\nRemv libfoo:amd64 [1.2-1]\n")
        , testCase "Purg lines are removals too" $
            assertEqual
                ""
                (Left (WouldAlsoRemove ["a"] ["b"]))
                (interpretRemovalSimulation ["a"] "0 upgraded, 0 newly installed, 2 to remove and 0 not upgraded.\nPurg a [1]\nPurg b [1]\n")
        , testCase "no summary line: refused, not guessed" $
            assertBool "" (isUnreadable (interpretRemovalSimulation ["salmon-smoke-app"] "Remv salmon-smoke-app [1.0-1]\n"))
        , testCase "a count that disagrees with the lines: refused" $
            -- e.g. a Remv line this does not recognise
            assertBool "" (isUnreadable (interpretRemovalSimulation ["salmon-smoke-app"] "0 upgraded, 0 newly installed, 2 to remove and 0 not upgraded.\nRemv salmon-smoke-app [1.0-1]\n"))
        , testCase "the commands: a simulation in the C locale, then remove -y" $ do
            let pkgs = NEList.fromList [Package "a", Package "b"]
                env0 = [("LC_ALL", "fr_FR.UTF-8"), ("HOME", "/root")]
                sim = aptSimulateRemoveProcess pkgs env0
                real = aptUninstallProcess pkgs env0
            assertEqual "simulation argv" (RawCommand "apt-get" ["-s", "remove", "-q", "a", "b"]) (cmdspec sim)
            assertEqual "simulation env" (Just [("LC_ALL", "C"), ("DEBIAN_FRONTEND", "noninteractive"), ("HOME", "/root")]) (env sim)
            assertEqual "removal argv" (RawCommand "apt-get" ["remove", "-y", "-q", "a", "b"]) (cmdspec real)
            assertEqual "removal env" (Just (("DEBIAN_FRONTEND", "noninteractive") : env0)) (env real)
        ]
  where
    isUnreadable (Left (UnreadableSimulation _ _)) = True
    isUnreadable _ = False

    preamble =
        "NOTE: This is only a simulation!\n\
        \      apt-get needs root privileges for real execution.\n\
        \      Keep also in mind that locking is deactivated,\n\
        \      so don't depend on the relevance to the real current situation!\n\
        \Reading package lists...\n\
        \Building dependency tree...\n\
        \Reading state information...\n"

    declaredOnly =
        preamble
            <> "The following packages will be REMOVED:\n\
               \  salmon-smoke-app salmon-smoke-extra\n\
               \0 upgraded, 0 newly installed, 2 to remove and 0 not upgraded.\n\
               \Remv salmon-smoke-app [1.0-1]\n\
               \Remv salmon-smoke-extra [1.0-1]\n"

    withDependant =
        preamble
            <> "The following packages will be REMOVED:\n\
               \  salmon-smoke-app salmon-smoke-base\n\
               \0 upgraded, 0 newly installed, 2 to remove and 0 not upgraded.\n\
               \Remv salmon-smoke-app [1.0-1]\n\
               \Remv salmon-smoke-base [1.0-1]\n"

    notInstalled =
        preamble
            <> "Package 'salmon-smoke-app' is not installed, so not removed\n\
               \0 upgraded, 0 newly installed, 0 to remove and 0 not upgraded.\n"

    virtualName =
        preamble
            <> "Note, selecting 'openssh-client' instead of 'ssh-client'\n\
               \The following packages will be REMOVED:\n\
               \  openssh-client\n\
               \0 upgraded, 0 newly installed, 1 to remove and 3 not upgraded.\n\
               \Remv openssh-client [1:9.6p1-3ubuntu13.5]\n"

    virtualWithDependant =
        preamble
            <> "Note, selecting 'openssh-client' instead of 'ssh-client'\n\
               \The following packages will be REMOVED:\n\
               \  openssh-client openssh-server\n\
               \0 upgraded, 0 newly installed, 2 to remove and 3 not upgraded.\n\
               \Remv openssh-server [1:9.6p1-3ubuntu13.5]\n\
               \Remv openssh-client [1:9.6p1-3ubuntu13.5]\n"

{- | What a package declaration renders, pinned: the guarded @down@ (bug
@15bfcaba@) changes what @down@ does and nothing else, so no existing
declaration gets a changed representative. Refs, shorthands, help, notes and
the @up@ argv of 'deb', 'debs', their 'aptIndex' and 'batchPackages'' batches.
-}
renderingPinned :: TestTree
renderingPinned =
    testCase "deb, debs and their batches render as before (refs, help, notes, up argv)" $ do
        let rendered :: Dag.Dag Extension -> [(Text, Text, Text, [Text])]
            rendered dag = [(unRef r, a.shorthand, a.extension.help, a.extension.notes) | (r, a) <- Map.toList (Dag.dagNodes dag)]
            one = fold (deb (Package "rsync"))
            set = fold (debs (NEList.fromList [Package "rsync", Package "git", Package "rsync"]))
            root = op "root" (deps [deb (Package "rsync"), deb (Package "git")]) $ \x -> x{ref = mkRef "debian-package-spec" ("root" :: Text)}
            rootDag = fold root
            batched = Rewrite.computedDag (Rewrite.rewrite [batchPackages silent] Phase{phaseDesired = Set.fromList (Map.keys (Dag.dagNodes rootDag)), phaseIgnored = Set.empty} rootDag)
            -- the removal batch exists only for a graph that opted in
            -- (escalation adaf4623, option C); opted in, it renders as before
            retiredWith o = Rewrite.computedDag (Rewrite.rewrite [batchPackages silent] Phase{phaseDesired = Set.empty, phaseIgnored = Set.empty} (fold o))
            retired = retiredWith (packagesRemovedOnDown root)
        assertEqual
            "batched down, not opted in: no removal batch, the package nodes stay as declared"
            (Map.keys (Dag.dagNodes rootDag))
            (Map.keys (Dag.dagNodes (retiredWith root)))
        assertEqual
            "deb, debs, batched up, batched down"
            pinned
            [("deb", rendered one), ("debs", rendered set), ("batched up", rendered batched), ("batched down", rendered retired)]
        assertEqual
            "the install argv"
            (RawCommand "apt-get" ["install", "-y", "-q", "git", "rsync"])
            (cmdspec (aptInstallProcess (NEList.fromList [Package "git", Package "rsync"]) []))
  where
    fold :: Op -> Dag.Dag Extension
    fold o = Dag.foldDag Dag.sameRepresentative (evalDeps o)

    pinned :: [(Text, [(Text, Text, Text, [Text])])]
    pinned =
        [
            ( "deb"
            ,
                [ ("7866670298324315791", "apt-index", "refreshes apt's package lists unless they already offer rsync", ["rsync"])
                , ("n7317622203793908302", "deb", "installs rsync", [])
                ]
            )
        ,
            ( "debs"
            ,
                [ ("6881095996732004822", "apt-index", "refreshes apt's package lists unless they already offer 2 packages", ["git", "rsync"])
                , ("8268738023789026633", "debs", "installs 2 packages", ["git", "rsync"])
                ]
            )
        ,
            ( "batched up"
            ,
                [ ("7077666148582725471", "apt-index", "refreshes apt's package lists unless they already offer 2 packages", ["git", "rsync"])
                , ("n1871763029778972136", "root", "", [])
                , ("n8493715055222510669", "debs", "installs 2 packages in one apt-get", ["git", "rsync"])
                ]
            )
        ,
            ( "batched down"
            ,
                [ ("7866670298324315791", "apt-index", "refreshes apt's package lists unless they already offer rsync", ["rsync"])
                , ("8030173341066284109", "debs", "removes 2 packages in one apt-get", ["git", "rsync"])
                , ("n1871763029778972136", "root", "", [])
                , ("n5365511233963519020", "apt-index", "refreshes apt's package lists unless they already offer git", ["git"])
                ]
            )
        ]
