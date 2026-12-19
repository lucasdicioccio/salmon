{- | A Debian package graph converges on a clean machine (projectz feature
@48d02cd9@, "Layer 3: Debian package graph converges on a clean VM").

"SreBox.DebianPackageSmoke"'s graph, one 'Salmon.Builtin.Nodes.Debian.Package.deb'
per package, run by @salmon-debian-packages-fixture@ (a real
seed → directive → ops binary) on the smoke guest with real @apt-get@ and
@dpkg@. Two cases, each on its own boot: once with
'Salmon.Builtin.Nodes.Debian.Package.batchPackages' registered (as
@salmon-migrator@ does) and once without (as any binary built on plain
@execCommandOrSeed@). Each declares @salmon-smoke-app@ (which depends on
@salmon-smoke-base@, not declared) and @salmon-smoke-extra@, and checks:

* the first @run up@ starts from an apt index that has never heard of them,
  refreshes it once, installs both (and the dependency, whose @postinst@
  runs);
* a second @run up@ calls @apt-get@ not at all;
* @run down@ first simulates (@apt-get -s remove@), then removes the two
  declared packages with @-y@ (one simulation and one removal batched, one
  each unbatched): both are gone and the dependency apt pulled in stays
  (@remove@, not @autoremove@). Before bug @15bfcaba@ was fixed the removal
  stopped at apt's "Do you want to continue? [Y/n]" and removed nothing.

A third case, on its own boot, declares only @salmon-smoke-base@ while
@salmon-smoke-app@ (installed by hand, not declared) depends on it: @run
down@, batched and unbatched, refuses, naming @salmon-smoke-app@, runs no
removal, and both stay installed.

Every @apt-get@ the passes run is logged by a shim ahead of it on @PATH@, so
"refreshed once" and "not at all" are counted, not inferred.

__Where it runs.__ The guests have no route out (the test bridge is
host-only), so the packages come from a flat repository the guest builds with
its own @dpkg-deb@ and @apt-ftparchive@ ('Smoke.renderRepoScript'), made apt's
only source ('Smoke.renderAptSourcesScript'). And the smoke guest's root is a
9p export of a shared tree that every VM spec boots: a package installed
there would be installed for all of them, and the host user could not delete
it. So nothing runs on that root: the guest mounts a tmpfs, an overlay with
@lowerdir=\/@ and its upper layer on that tmpfs, binds @\/proc@, @\/sys@ and
@\/dev@ into it, and runs everything in a @chroot@ of the merged tree. What
apt and dpkg write is in guest memory and gone at power-off. The host checks
it: the tree's @var\/lib\/dpkg\/status@ is the same file (size and mtime)
after the boot as before, and none of the packages' files are in it.

What a chroot does not exercise: a package whose maintainer scripts start a
service (@invoke-rc.d@\/@systemctl@ refuse in a chroot); none of these has one.

Opt-in with @SALMON_TEST_VMS=1@, with the smoke rootfs and its prerequisites
("Test.QemuSmokeSpec"); without the fixture built (a default guest-fixture
target) the cases skip loudly, naming the command that builds it.
-}
module Test.DebianPackageVmSpec (
    tests,
    vmTests,
) where

import Control.Monad (forM_, unless)
import qualified Data.Aeson as Aeson
import Data.Char (isSpace)
import Data.List (isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (doesFileExist, doesPathExist, findExecutable, getFileSize, getModificationTime)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.QuickCheck
import Test.Tasty (DependencyType (AllFinish), TestTree, sequentialTestGroup, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension (..), Op, evalDeps)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Rewrite (Phase (..))
import qualified Salmon.Op.Rewrite as Rewrite
import qualified Salmon.Builtin.Nodes.Debian.Package as Debian
import Salmon.Reporter (silent)
import qualified SreBox.DebianPackageSmoke as Smoke
import qualified SreBox.GuestFixtures as GuestFixtures
import Test.Harness (VmAccess, hasVmPrivileges, quoteForRemoteShell, scpToVm, sshToVm, vmTierOptInSkip, vmTierOptedIn, withTempDir, withVm)

tests :: TestTree
tests =
    testGroup
        "DebianPackageSmoke (Layer 0: the package graph and its local repository)"
        [ testCase "graph shape: a deb and an apt index per package, under the root" graphShape
        , testCase "batched: one install, one index refresh, the root on the install" batchedShape
        , testCase "the control file of a package with a dependency" renderedControl
        , testCase "the repository script builds each package, then indexes" repoScriptShape
        , testCase "the sources script leaves apt one source and no lists" sourcesScript
        , testCase "the synthetic packages: valid names, dependencies among themselves" syntheticSane
        , testCase "a package's tree, written by the script, is what was declared" repoScriptWritesFiles
        , testProperty "the spec's JSON round-trips" propSpecJson
        , testProperty "any package set: no conflict, a deb and an index each" propGraph
        , testProperty "any package set, batched: one install of exactly those" propBatched
        , testProperty "control: one field per line, Depends only when there are some" propControl
        , testProperty "shellQuote: sh reads back exactly what was quoted" propShellQuote
        ]

vmTests :: TestTree
vmTests =
    sequentialTestGroup
        "DebianPackageSmoke (Layer 3, a package graph on a clean smoke guest)"
        AllFinish
        [ testCase "batched: converges from an empty index, then nothing, then run down" (converges Batched)
        , testCase "unbatched: converges from an empty index, then nothing, then run down" (converges Unbatched)
        , testCase "run down refuses when apt would also remove an undeclared dependant (batched, then unbatched)" refusesDependant
        ]

-------------------------------------------------------------------------------
-- Layer 0

declared :: [Text]
declared = ["salmon-smoke-app", "salmon-smoke-extra"]

spec0 :: Smoke.Spec
spec0 = Smoke.Spec declared

dagOf :: Op -> Dag.Dag Extension
dagOf o = Dag.foldDag Dag.sameRepresentative (evalDeps o)

rootRef :: [Text] -> Ref
rootRef = mkRef "debian-package-smoke"

graphShape :: Assertion
graphShape = do
    let dag = dagOf (Smoke.packagesGraph silent spec0)
        debRef = mkRef "debian-deb"
        idxRef n = mkRef "debian-apt-index" [n]
    sort (Map.keys (Dag.dagNodes dag))
        @?= sort ([rootRef declared] <> fmap debRef declared <> fmap idxRef declared)
    assertBool "no conflicts" (null (Dag.dagConflicts dag))
    sort (Dag.dependenciesOf dag (rootRef declared)) @?= sort (fmap debRef declared)
    forM_ declared $ \n -> Dag.dependenciesOf dag (debRef n) @?= [idxRef n]

batched :: [Text] -> Rewrite.Rewritten Extension
batched names =
    Rewrite.rewrite [Debian.batchPackages silent] phase (dagOf o)
  where
    o = Smoke.packagesGraph silent (Smoke.Spec names)
    phase = Phase{phaseDesired = Set.fromList (Map.keys (Dag.dagNodes (dagOf o))), phaseIgnored = Set.empty}

shorthandsOf :: Dag.Dag Extension -> [Text]
shorthandsOf dag = sort [a.shorthand | a <- Map.elems (Dag.dagNodes dag)]

batchedShape :: Assertion
batchedShape = do
    let c = batched declared
        dag = Rewrite.computedDag c
        install = mkRef "debian-deb-batch" ("install" :: Text, declared)
        index = mkRef "debian-apt-index-batch" declared
    shorthandsOf dag @?= sort ["debian-packages", "debs", "apt-index"]
    Dag.dependenciesOf dag (rootRef declared) @?= [install]
    Dag.dependenciesOf dag install @?= [index]
    let ext = (Dag.dagNodes dag Map.! install).extension
    ext.notes @?= declared

renderedControl :: Assertion
renderedControl =
    Smoke.renderControl (Smoke.syntheticPackages !! 1)
        @?= Text.unlines
            [ "Package: salmon-smoke-app"
            , "Version: 1.0-1"
            , "Architecture: all"
            , "Maintainer: salmon tests <salmon-tests@localhost>"
            , "Section: misc"
            , "Priority: optional"
            , "Depends: salmon-smoke-base"
            , "Description: salmon package-graph smoke test: a command with a dependency"
            ]

repoScriptShape :: Assertion
repoScriptShape = do
    let ls = Text.lines (Smoke.renderRepoScript "/srv/repo" Smoke.syntheticPackages)
        at p = [i | (i, l) <- zip [0 :: Int ..] ls, p `Text.isPrefixOf` l]
    take 3 ls @?= ["set -eu", "rm -rf '/srv/repo'", "mkdir -p '/srv/repo/build'"]
    length (at "dpkg-deb --root-owner-group --build ") @?= length Smoke.syntheticPackages
    forM_ Smoke.syntheticPackages $ \p ->
        assertBool (Smoke.debFileName p <> " not built") (any (Text.isInfixOf (Text.pack ("/srv/repo/" <> Smoke.debFileName p))) ls)
    let builds = at "dpkg-deb"
        [packages] = at "apt-ftparchive packages"
    assertBool "indexed before the last package was built" (all (< packages) builds)
    last ls @?= "chmod -R a+rX '/srv/repo'"

sourcesScript :: Assertion
sourcesScript =
    Smoke.renderAptSourcesScript "/srv/repo"
        @?= Text.unlines
            [ "set -eu"
            , "rm -f /etc/apt/sources.list.d/*.list /etc/apt/sources.list.d/*.sources"
            , "printf '%s\\n' 'deb [trusted=yes] file:/srv/repo ./' > /etc/apt/sources.list"
            , "rm -rf /var/lib/apt/lists"
            , "mkdir -p /var/lib/apt/lists/partial"
            , "rm -f /var/cache/apt/*.bin"
            ]

syntheticSane :: Assertion
syntheticSane = do
    let names = fmap (.synName) Smoke.syntheticPackages
    assertBool "invalid names" (all Smoke.validPackageName names)
    forM_ Smoke.syntheticPackages $ \p ->
        forM_ p.synDepends $ \d -> assertBool (show d <> " is not one of the synthetic packages") (d `elem` names)
    forM_ declared $ \d -> assertBool (show d <> " is not offered") (d `elem` names)
    -- the dependency is not declared: apt has to pull it in
    assertBool "the dependency is declared" ("salmon-smoke-base" `notElem` declared)

{- | Runs the script's file-writing half locally (everything before the
first @dpkg-deb@, which the host may not have), and compares the trees.
-}
repoScriptWritesFiles :: Assertion
repoScriptWritesFiles = withTempDir $ \tmp -> do
    let repo = tmp </> "repo"
        script = Text.unlines (takeWhile (not . Text.isPrefixOf "dpkg-deb") (Text.lines (Smoke.renderRepoScript repo [p])))
        p = Smoke.syntheticPackages !! 0
        root = repo </> "build" </> Text.unpack p.synName
    (code, _, err) <- localSh (Text.unpack script)
    assertEqual ("the script: " <> err) ExitSuccess code
    control <- readFile (root </> "DEBIAN/control")
    control @?= Text.unpack (Smoke.renderControl p)
    forM_ p.synFiles $ \f -> do
        got <- readFile (root </> f.fileRelPath)
        got @?= Text.unpack f.fileContents
    postinst <- readFile (root </> "DEBIAN/postinst")
    Just (Text.pack postinst) @?= p.synPostinst
    (mc, mode, _) <- localSh ("stat -c %a " <> quoteForRemoteShell (root </> "DEBIAN/postinst"))
    mc @?= ExitSuccess
    trim mode @?= "755"

genName :: Gen Text
genName = do
    c <- elements (['a' .. 'z'] <> ['0' .. '9'])
    rest <- listOf1 (elements (['a' .. 'z'] <> ['0' .. '9'] <> "+-."))
    pure (Text.pack (c : take 20 rest))

genNames :: Gen [Text]
genNames = Set.toList . Set.fromList <$> listOf1 genName

propSpecJson :: Property
propSpecJson = forAll (listOf genName) $ \ns ->
    Aeson.eitherDecode (Aeson.encode (Smoke.Spec ns)) === Right (Smoke.Spec ns)

propGraph :: Property
propGraph = forAll genNames $ \ns ->
    let dag = dagOf (Smoke.packagesGraph silent (Smoke.Spec ns))
     in conjoin
            [ counterexample "conflicts" (null (Dag.dagConflicts dag))
            , Map.size (Dag.dagNodes dag) === 1 + 2 * length ns
            , sort (Dag.dependenciesOf dag (rootRef ns)) === sort (fmap (mkRef "debian-deb") ns)
            , conjoin [Smoke.validPackageName n === True | n <- ns]
            ]

propBatched :: Property
propBatched = forAll genNames $ \ns ->
    let dag = Rewrite.computedDag (batched ns)
        installs = [a | a <- Map.elems (Dag.dagNodes dag), a.shorthand == "debs"]
     in conjoin
            [ shorthandsOf dag === sort ["debian-packages", "debs", "apt-index"]
            , fmap (\a -> a.extension.notes) installs === [sort ns]
            ]

genPackage :: Gen Smoke.SyntheticPackage
genPackage = do
    n <- genName
    ds <- listOf genName
    desc <- Text.pack <$> listOf1 (elements (['a' .. 'z'] <> " :,"))
    pure (Smoke.SyntheticPackage n "1.0" ds (Text.strip desc <> "x") [] Nothing)

propControl :: Property
propControl = forAll genPackage $ \p ->
    let ls = Text.lines (Smoke.renderControl p)
        field l = Text.takeWhile (/= ':') l
        dependsLines = filter (Text.isPrefixOf "Depends: ") ls
     in conjoin
            [ counterexample "a line that is not a field" (all (\l -> ": " `Text.isInfixOf` l && not (Text.any isSpace (field l))) ls)
            , take 1 ls === ["Package: " <> p.synName]
            , length dependsLines === (if null p.synDepends then 0 else 1)
            , fmap (Text.splitOn ", " . Text.drop 9) dependsLines === [p.synDepends | not (null p.synDepends)]
            , length ls === Set.size (Set.fromList (fmap field ls))
            ]

propShellQuote :: Property
propShellQuote = withMaxSuccess 30 $ forAll (listOf (elements ("ab '\"$`\\\n*;&|" :: String))) $ \s ->
    ioProperty $ do
        (code, out, _) <- localSh ("printf '%s' " <> Text.unpack (Smoke.shellQuote (Text.pack s)))
        pure (code === ExitSuccess .&&. out === s)

-- | @sh -c@ locally, nothing inherited but the three pipes.
localSh :: String -> IO (ExitCode, String, String)
localSh s = readCreateProcessWithExitCode (proc "sh" ["-c", s]){close_fds = True} ""

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-------------------------------------------------------------------------------
-- Layer 3

data Mode = Batched | Unbatched
    deriving (Show, Eq)

fixtureName :: String
fixtureName = "salmon-debian-packages-fixture"

smokeRootfs :: FilePath
smokeRootfs = "/var/lib/salmon-test-vms/smoke/root"

-- | The tmpfs holding the overlay; everything the passes write is under it.
guestWork :: FilePath
guestWork = "/run/salmon-debian-packages"

-- | The chroot: the guest's root with an upper layer in 'guestWork'.
merged :: FilePath
merged = guestWork </> "merged"

-- | Inside the chroot.
repoDir, fixtureBin, aptLog :: FilePath
repoDir = "/srv/salmon-smoke-repo"
fixtureBin = "/usr/local/bin/" <> fixtureName
aptLog = "/root/apt-get.calls"

requireGuest :: (FilePath -> IO ()) -> IO ()
requireGuest act = do
    optedIn <- vmTierOptedIn
    privileged <- hasVmPrivileges
    hasQemu <- (/= Nothing) <$> findExecutable "qemu-system-x86_64"
    hasRootfs <- doesFileExist (smokeRootfs <> "/etc/issue")
    fixture <- GuestFixtures.lookupGuestBinary fixtureName
    root <- GuestFixtures.defaultOutputRoot
    case fixture of
        _
            | not optedIn -> skip vmTierOptInSkip
            | not privileged -> skip "needs root, or ip/qemu-system-x86_64 setcap'd (see Test.Harness.hasVmPrivileges)"
            | not hasQemu -> skip "qemu-system-x86_64 not found on PATH"
            | not hasRootfs -> skip ("no VM rootfs at " <> smokeRootfs <> " (build it with salmon-qemu-smoke-rootfs-fixture, see Test.QemuSmokeSpec)")
        Nothing ->
            skip
                ( "no container-built "
                    <> fixtureName
                    <> " under "
                    <> root
                    <> " (salmon-guest-fixtures config build --static | salmon-guest-fixtures run up)"
                )
        Just path -> act path

skip :: String -> IO ()
skip msg = hPutStrLn stderr ("SKIPPED: " <> msg)

q :: String -> String
q = quoteForRemoteShell

-- | @sh -c SCRIPT@ on the guest (outside the chroot), cut at five minutes there.
guestSh :: VmAccess -> String -> IO (ExitCode, String, String)
guestSh access s = sshToVm access ["timeout", "300", "sh", "-c", q s]

guestOk :: VmAccess -> String -> String -> IO String
guestOk access what s = do
    (code, out, err) <- guestSh access s
    unless (code == ExitSuccess) $
        assertFailure (what <> ": " <> show code <> "\nstdout: " <> out <> "\nstderr: " <> err)
    pure out

{- | @sh -c SCRIPT@ in the chroot, with a clean environment whose @PATH@ puts
the @apt-get@ shim first.
-}
inChroot :: String -> String
inChroot s =
    unwords
        [ "env -i HOME=/root LANG=C.UTF-8"
        , "PATH=/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin"
        , "/usr/sbin/chroot " <> q merged <> " /bin/sh -c " <> q s
        ]

chrootOk :: VmAccess -> String -> String -> IO String
chrootOk access what s = guestOk access what (inChroot s)

{- | The overlay, its mounts, and the @apt-get@ shim (each call's argv, one
line, appended to 'aptLog').
-}
prepareScript :: String
prepareScript =
    unlines
        [ "set -eu"
        , "mkdir -p " <> q guestWork
        , "mount -t tmpfs -o size=256m,mode=0755 salmon-debian-packages " <> q guestWork
        , "mkdir -p " <> q (guestWork </> "upper") <> " " <> q (guestWork </> "work") <> " " <> q merged
        , "mount -t overlay overlay -o lowerdir=/,upperdir=" <> guestWork </> "upper" <> ",workdir=" <> guestWork </> "work" <> " " <> q merged
        , "for d in proc sys dev; do mount --bind /$d " <> q merged <> "/$d; done"
        , "mkdir -p " <> q (merged </> "usr/local/sbin") <> " " <> q (merged </> "usr/local/bin")
        , "cat > " <> q (merged </> "usr/local/sbin/apt-get") <> " <<'SHIM'"
        , "#!/bin/sh"
        , "echo \"$*\" >> " <> aptLog
        , "exec /usr/bin/apt-get \"$@\""
        , "SHIM"
        , "chmod 0755 " <> q (merged </> "usr/local/sbin/apt-get")
        , ": > " <> q (merged <> aptLog)
        ]

-- | What the host can see of the smoke tree: the dpkg database's size and mtime, and whether any package file is there.
hostView :: IO (Integer, String, [FilePath])
hostView = do
    let status = smokeRootfs </> "var/lib/dpkg/status"
    size <- getFileSize status
    mtime <- show <$> getModificationTime status
    let paths =
            [smokeRootfs </> f.fileRelPath | p <- Smoke.syntheticPackages, f <- p.synFiles]
                <> [smokeRootfs </> "var/lib/salmon-smoke-base", smokeRootfs </> drop 1 repoDir, smokeRootfs </> drop 1 fixtureBin]
    present <- filterM' doesPathExist paths
    pure (size, mtime, present)
  where
    filterM' f = fmap concat . mapM (\x -> (\b -> [x | b]) <$> f x)

converges :: Mode -> Assertion
converges mode = requireGuest $ \fixture -> do
    before@(_, _, presentBefore) <- hostView
    unless (null presentBefore) $
        assertFailure ("the smoke tree already holds files of the synthetic packages (left by an earlier run?): " <> show presentBefore)
    withGuest fixture $ \access -> do
        policy <- chrootOk access "apt-cache policy" ("LC_ALL=C apt-cache policy " <> unwords (fmap Text.unpack declared))
        assertBool ("apt already has a candidate before the first pass:\n" <> policy) (not ("Candidate: 1.0-1" `Text.isInfixOf` Text.pack policy))
        _ <- chrootOk access "config" (fixtureCmd mode <> " config " <> unwords ["--package " <> Text.unpack n | n <- declared] <> " > /root/directive.json")

        -- first pass: converges
        (c1, out1) <- pass access mode "up"
        assertEqual ("the first run up:\n" <> out1) ExitSuccess c1
        calls1 <- aptCalls access
        let installs1 = [c | c <- calls1, "install " `isPrefixOf` c]
        assertEqual ("apt-get update, once, in the first pass: " <> show calls1) 1 (length (filter ("update" `isPrefixOf`) calls1))
        assertBool ("the refresh ran after an install: " <> show calls1) (take 1 calls1 == ["update -q"])
        case mode of
            Batched -> installs1 @?= ["install -y -q salmon-smoke-app salmon-smoke-extra"]
            Unbatched -> sort installs1 @?= ["install -y -q salmon-smoke-app", "install -y -q salmon-smoke-extra"]
        forM_ ["salmon-smoke-app", "salmon-smoke-extra", "salmon-smoke-base"] $ \n -> do
            st <- status access n
            assertEqual (Text.unpack n <> " after the first pass") "installed" st
        ran <- chrootOk access "the dependency's postinst" "cat /var/lib/salmon-smoke-base/postinst-ran"
        trim ran @?= "configured"
        app <- chrootOk access "the installed command" "salmon-smoke-app"
        app @?= "installed by salmon's package-graph smoke test\n"

        -- second pass: nothing to do
        resetCalls access
        (c2, out2) <- pass access mode "up"
        assertEqual ("the second run up:\n" <> out2) ExitSuccess c2
        calls2 <- aptCalls access
        assertEqual "apt-get in the second pass" [] calls2

        -- down: simulated, then the declared packages go, the dependency stays
        resetCalls access
        (c3, out3) <- pass access mode "down"
        calls3 <- aptCalls access
        assertEqual ("run down:\n" <> out3) ExitSuccess c3
        forM_ declared $ \n -> do
            st <- status access n
            assertBool (Text.unpack n <> " is still installed after run down (" <> st <> ")") (st /= "installed")
        base <- status access "salmon-smoke-base"
        assertEqual "the dependency after run down (apt-get remove does not autoremove)" "installed" base
        case mode of
            Batched -> calls3 @?= ["-s remove -q salmon-smoke-app salmon-smoke-extra", "remove -y -q salmon-smoke-app salmon-smoke-extra"]
            Unbatched -> do
                sort calls3 @?= sort ["-s remove -q salmon-smoke-app", "remove -y -q salmon-smoke-app", "-s remove -q salmon-smoke-extra", "remove -y -q salmon-smoke-extra"]
                -- each package's removal after its own simulation
                forM_ ["salmon-smoke-app", "salmon-smoke-extra"] $ \n ->
                    assertBool ("removed before simulated: " <> show calls3) $
                        indexOf ("-s remove -q " <> n) calls3 < indexOf ("remove -y -q " <> n) calls3
    after <- hostView
    assertEqual "the smoke tree changed (dpkg status size/mtime, package files present)" before after
  where
    indexOf x xs = length (takeWhile (/= x) xs)

{- | Only @salmon-smoke-base@ declared, and @salmon-smoke-app@, which depends
on it, installed by hand: @run down@ must refuse (apt would remove the app
too), name the app, run no removal, and leave both installed. Batched, then
unbatched, on one boot.
-}
refusesDependant :: Assertion
refusesDependant = requireGuest $ \fixture -> do
    before@(_, _, presentBefore) <- hostView
    unless (null presentBefore) $
        assertFailure ("the smoke tree already holds files of the synthetic packages (left by an earlier run?): " <> show presentBefore)
    withGuest fixture $ \access -> do
        _ <- chrootOk access "config" (fixtureBin <> " config --package salmon-smoke-base > /root/directive.json")
        (c1, out1) <- pass access Batched "up"
        assertEqual ("run up of the base alone:\n" <> out1) ExitSuccess c1
        -- the undeclared dependant, behind salmon's back (and the shim's)
        _ <- chrootOk access "installing salmon-smoke-app by hand" "DEBIAN_FRONTEND=noninteractive /usr/bin/apt-get install -y -q salmon-smoke-app"
        forM_ ["salmon-smoke-base", "salmon-smoke-app"] $ \n -> do
            st <- status access n
            assertEqual (Text.unpack n <> " before run down") "installed" st
        forM_ [Batched, Unbatched] $ \mode -> do
            resetCalls access
            (c, out) <- pass access mode "down"
            calls <- aptCalls access
            assertBool ("run down " <> show mode <> " succeeded:\n" <> out) (c /= ExitSuccess)
            assertBool
                ("run down " <> show mode <> " does not name the undeclared dependant:\n" <> out)
                ("apt-get would also remove packages not declared here: salmon-smoke-app" `Text.isInfixOf` Text.pack out)
            assertEqual ("apt-get calls of run down " <> show mode) ["-s remove -q salmon-smoke-base"] calls
            forM_ ["salmon-smoke-base", "salmon-smoke-app"] $ \n -> do
                st <- status access n
                assertEqual (Text.unpack n <> " after the refused run down " <> show mode) "installed" st
    after <- hostView
    assertEqual "the smoke tree changed (dpkg status size/mtime, package files present)" before after

{- | A booted smoke guest with the overlay and its chroot, the fixture in it,
the local repository built and made apt's only source, and none of the
synthetic packages installed.
-}
withGuest :: FilePath -> (VmAccess -> IO ()) -> IO ()
withGuest fixture act =
    withTempDir $ \tmp -> withVm smokeRootfs $ \access -> do
        _ <- guestOk access "the overlay and the chroot" prepareScript
        let repoScript = tmp </> "repo.sh"
            sourcesScript' = tmp </> "sources.sh"
        writeFile repoScript (Text.unpack (Smoke.renderRepoScript repoDir Smoke.syntheticPackages))
        writeFile sourcesScript' (Text.unpack (Smoke.renderAptSourcesScript repoDir))
        scpToVm access fixture (merged <> fixtureBin)
        scpToVm access repoScript (merged </> "root/repo.sh")
        scpToVm access sourcesScript' (merged </> "root/sources.sh")
        _ <- chrootOk access "building the local repository" "sh /root/repo.sh"
        _ <- chrootOk access "making it apt's only source" "sh /root/sources.sh"
        -- clean: none installed
        forM_ (fmap (.synName) Smoke.syntheticPackages) $ \n -> do
            st <- status access n
            assertEqual (Text.unpack n <> " is installed before the first pass") "" st
        act access

status :: VmAccess -> Text -> IO String
status access n =
    trim
        <$> chrootOk
            access
            ("dpkg-query " <> Text.unpack n)
            ("dpkg-query -W -f='${db:Status-Status}' " <> Text.unpack n <> " 2>/dev/null || true")

aptCalls :: VmAccess -> IO [String]
aptCalls access = filter (not . null) . lines <$> chrootOk access "the apt-get log" ("cat " <> aptLog)

resetCalls :: VmAccess -> IO ()
resetCalls access = () <$ chrootOk access "resetting the apt-get log" (": > " <> aptLog)

fixtureCmd :: Mode -> String
fixtureCmd Batched = fixtureBin
fixtureCmd Unbatched = fixtureBin <> " --unbatched"

-- | A pass, in the chroot; its exit code and output.
pass :: VmAccess -> Mode -> String -> IO (ExitCode, String)
pass access mode verb = do
    (code, out, err) <- guestSh access (inChroot (fixtureCmd mode <> " run " <> verb <> " < /root/directive.json 2>&1"))
    pure (code, out <> err)
