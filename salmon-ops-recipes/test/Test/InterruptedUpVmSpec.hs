{- | @kill -9@ in the middle of a real @run up@, then the next pass converges
(projectz feature @bc0341d3@, "Layer 3: kill -9 a service mid-up").

The pass is "SreBox.InterruptedUp" (a systemd service that takes a while to
become ready, a @wait-until@ on it, a marker file after that), run on a qemu
guest by @salmon-interrupted-up-fixture@, a static binary copied in. Two
interruptions, each on its own boot of the guest:

* __The driver is killed.__ @kill -9@ the @run up@ process while it waits for
  the service. The next @run up@ must succeed, write the marker, and leave
  the service as it was (same @MainPID@, one start): the service node is
  judged by its @check@, not re-applied. A third pass changes nothing, and
  @run down@ then takes it all away.
* __The service is killed.__ @kill -9@ the service's main process every few
  seconds while the pass waits for it, so it never becomes ready and the
  pass fails at its deadline (a failure, not a hang, and not the driver
  killed). Once the killing stops, the next @run up@ must succeed and a third
  changes nothing. The interval keeps systemd under its default start limit
  (5 starts in 10 s), so this is not the start-limit case.

No root needed, and its own tree: the guest boots @interrupted-up@
('ownRootfs', @SALMON_TEST_VMS_ROOT\/interrupted-up\/root@), a tree built
the way the smoke one is (@salmon-qemu-smoke-rootfs-fixture "$USER" TREE@,
or rootless under @salmon-qemu-rootless-rootfs build@; see
"Test.QemuSmokeSpec"), and booted by no other spec. Its root is a writable
9p export, so the unit file and the @enable@ link land in that tree for
real, and @run down@ takes them out of it: after each case the host checks
that nothing named after the unit is left under the tree's
@etc\/systemd\/system@. A case that fails before its @run down@ leaves
them behind, so each boot first removes, in the guest, whatever an earlier
run left under the unit's name ('clearLeftovers', said on stderr when it
finds any). The passes' state is under @\/run@ and the fixture in @\/tmp@
(both tmpfs). Opt-in with @SALMON_TEST_VMS=1@; without the tree or the
fixture the cases skip loudly, naming the command that builds it.

Layer 0 here: the graph's shape and what it renders, the spec's JSON, and
the shell the host sends the guest (the background launch and the kill loop),
run locally against stand-ins.
-}
module Test.InterruptedUpVmSpec (
    tests,
    vmTests,
    launchPass,
    killWhileAlive,
) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.Aeson as Aeson
import Data.Char (isSpace)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (doesDirectoryExist, doesFileExist, findExecutable, listDirectory, pathIsSymbolicLink)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.QuickCheck
import Test.Tasty (TestTree, inOrderTestGroup, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension (..), Op, deps, evalDeps, noop)
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import Salmon.Op.OpGraph (OpGraph (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)
import qualified SreBox.GuestFixtures as GuestFixtures
import qualified SreBox.InterruptedUp as IU
import Test.Harness (vmRootfs, VmAccess, hasVmPrivileges, quoteForRemoteShell, scpToVm, sshToVm, vmTierOptInSkip, vmTierOptedIn, withTempDir, withVm)

tests :: TestTree
tests =
    testGroup
        "InterruptedUp (Layer 0: the guest pass and the host's shell)"
        [ testCase "graph shape: marker <- wait <- service <- unit file and script" graphShape
        , testCase "the unit file it renders" renderedUnit
        , testCase "the service script it renders" renderedScript
        , testCase "node help and notes" helpAndNotes
        , testProperty "the spec's JSON round-trips" propSpecJson
        , testProperty "two names in one graph: no conflict, only the unit directory shared" propTwoNames
        , testProperty "the script removes ready, sleeps, then creates it" propScriptOrder
        , testCase "launchPass: a SIGKILLed pass leaves rc 137" (launchedRc "sleep 30" True "137")
        , testCase "launchPass: a pass's own exit code is kept" (launchedRc "exit 3" False "3")
        , testCase "killWhileAlive: kills the victim until the pass ends" killLoopStops
        ]

vmTests :: TestTree
vmTests =
    inOrderTestGroup
        "InterruptedUp (Layer 3, kill -9 mid-up on its own guest)"
        [ testCase "kill -9 the run up driver mid-pass: the next pass converges, the service untouched" killTheDriver
        , testCase "kill -9 the service mid-pass: the pass fails, the next one converges" killTheService
        ]

-------------------------------------------------------------------------------
-- Layer 0: the graph

spec0 :: IU.Spec
spec0 = IU.defaultSpec "salmon-iu-test" 20 90

refsOf :: Op -> [Ref]
refsOf o = Map.keys (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o)))

graphShape :: Assertion
graphShape = do
    let dag = Dag.foldDag Dag.sameRepresentative (evalDeps (IU.interruptedUp silent spec0))
        state = mkRef "shared-directory" ("/run/salmon-iu-test" :: FilePath)
        script = mkRef "file-contents" ("/run/salmon-iu-test/service.sh" :: FilePath)
        unitDir = mkRef "systemd-unit-dir" ("/etc/systemd/system" :: FilePath)
        unitFile = mkRef "file-contents" ("/etc/systemd/system/salmon-iu-test.service" :: FilePath)
        service = mkRef "systemd-unit" ("salmon-iu-test.service" :: Text)
        wait = mkRef "wait-until" ("salmon-iu-test" :: Text)
        marker = mkRef "file-contents" ("/run/salmon-iu-test/converged" :: FilePath)
    sort (Map.keys (Dag.dagNodes dag)) @?= sort [state, script, unitDir, unitFile, service, wait, marker]
    assertBool "no conflicts" (null (Dag.dagConflicts dag))
    sort (Dag.dependenciesOf dag marker) @?= sort [wait, state]
    Dag.dependenciesOf dag wait @?= [service]
    sort (Dag.dependenciesOf dag service) @?= sort [unitFile, script]
    Dag.dependenciesOf dag script @?= [state]
    Dag.dependenciesOf dag unitFile @?= [unitDir]

renderedUnit :: Assertion
renderedUnit =
    Systemd.render_config (IU.serviceConfig spec0)
        @?= Text.unlines
            [ "[Unit]"
            , "Description=salmon interrupted-up test service salmon-iu-test"
            , "After=local-fs.target"
            , ""
            , ""
            , "[Service]"
            , "Type=simple"
            , "User=root"
            , "Group=root"
            , "UMask=0022"
            , "ExecStart=/bin/sh /run/salmon-iu-test/service.sh"
            , "Restart=on-failure"
            , "KillMode=process"
            , "WorkingDirectory=/run/salmon-iu-test"
            , ""
            , ""
            , "[Install]"
            , "WantedBy=multi-user.target"
            , ""
            ]

renderedScript :: Assertion
renderedScript =
    IU.renderScript spec0
        @?= Text.unlines
            [ "#!/bin/sh"
            , "# the slow service of salmon's interrupted-up test"
            , "echo start >> /run/salmon-iu-test/starts"
            , "rm -f /run/salmon-iu-test/ready"
            , "sleep 20"
            , "touch /run/salmon-iu-test/ready"
            , "exec sleep infinity"
            ]

helpAndNotes :: Assertion
helpAndNotes = do
    let wait = theNode "wait-until" (IU.interruptedUp silent spec0)
    wait.help @?= "waits until /run/salmon-iu-test/ready exists (up to 90s)"
    let service = theNode "systemd-service" (IU.interruptedUp silent spec0)
    service.help @?= "installs a systemd-unit and up it"

theNode :: Text -> Op -> Extension
theNode short o = case [a.extension | a <- Map.elems (Dag.dagNodes dag), a.shorthand == short] of
    [e] -> e
    es -> error ("expected one " <> Text.unpack short <> " node, found " <> show (length es))
  where
    dag = Dag.foldDag Dag.sameRepresentative (evalDeps o)

genName :: Gen Text
genName = Text.pack <$> ((:) <$> elements ['a' .. 'z'] <*> listOf (elements ('-' : ['a' .. 'z'] <> ['0' .. '9'])))

genSpec :: Gen IU.Spec
genSpec = do
    name <- genName
    dir <- elements ["/run", "/var/lib", "/tmp/x y"]
    unitDir <- elements ["/etc/systemd/system", "/run/systemd/system"]
    IU.Spec name (dir </> Text.unpack name) unitDir <$> chooseInt (0, 600) <*> chooseInt (0, 600)

propSpecJson :: Property
propSpecJson = forAll genSpec $ \s -> Aeson.eitherDecode (Aeson.encode s) === Right s

propTwoNames :: Property
propTwoNames = forAll ((,) <$> genName <*> genName) $ \(a, b) ->
    a /= b ==>
        let sa = IU.defaultSpec a 5 10
            sb = IU.defaultSpec b 5 10
            both = (noop "both"){predecessors = deps [IU.interruptedUp silent sa, IU.interruptedUp silent sb]}
            dag = Dag.foldDag Dag.sameRepresentative (evalDeps both)
            shared = [r | r <- refsOf (IU.interruptedUp silent sa), r `elem` refsOf (IU.interruptedUp silent sb)]
         in conjoin
                [ counterexample "conflicts" (null (Dag.dagConflicts dag))
                , Map.size (Dag.dagNodes dag) === 14 -- seven each, the unit directory once, and the root
                , shared === [mkRef "systemd-unit-dir" ("/etc/systemd/system" :: FilePath)]
                ]

propScriptOrder :: Property
propScriptOrder = forAll genSpec $ \s ->
    let ls = Text.lines (IU.renderScript s)
        at l = length (takeWhile (/= l) ls)
        rm = at ("rm -f " <> Text.pack (IU.readyPath s))
        sl = at ("sleep " <> Text.pack (show s.specStartSeconds))
        tc = at ("touch " <> Text.pack (IU.readyPath s))
        ex = at "exec sleep infinity"
     in counterexample (Text.unpack (IU.renderScript s)) (rm < sl && sl < tc && tc < ex && ex < length ls)

-------------------------------------------------------------------------------
-- the shell the host sends the guest

{- | Starts @BIN up SPEC@ in the background and returns at once: the pass's
pid in @W\/TAG.pid@, its output in @W\/TAG.log@, and its exit status in
@W\/TAG.rc@ once it ends (137 for a @SIGKILL@). Each file appears whole
(written beside, then renamed). Every descriptor is redirected, so an ssh
session that sent this ends without waiting for the pass.
-}
launchPass :: FilePath -> FilePath -> FilePath -> String -> String
launchPass bin specFile w tag =
    unwords
        [ "cd " <> q w <> " &&"
        , "( " <> q bin <> " up " <> q specFile <> " > " <> tag <> ".log 2>&1 < /dev/null &"
        , "echo $! > " <> tag <> ".pid.tmp; mv " <> tag <> ".pid.tmp " <> tag <> ".pid;"
        , "wait $!; echo $? > " <> tag <> ".rc.tmp; mv " <> tag <> ".rc.tmp " <> tag <> ".rc"
        , ") > /dev/null 2>&1 < /dev/null &"
        ]

{- | While the process in @PIDFILE@ lives, every @SECONDS@: @kill -9@ the pid
@VICTIM@ (a command) prints, when it prints one, and append a line to
@KILLS@. Returns once the process is gone.
-}
killWhileAlive :: Int -> String -> FilePath -> FilePath -> String
killWhileAlive seconds victim pidFile kills =
    unwords
        [ "p=$(cat " <> q pidFile <> ");"
        , "while kill -0 \"$p\" 2>/dev/null; do"
        , "v=$(" <> victim <> ");"
        , "if [ -n \"$v\" ] && [ \"$v\" -gt 0 ] 2>/dev/null && kill -9 \"$v\" 2>/dev/null; then echo \"$v\" >> " <> q kills <> "; fi;"
        , "sleep " <> show seconds <> ";"
        , "done"
        ]

q :: String -> String
q = quoteForRemoteShell

-- | @sh -c@ locally, nothing inherited but the three pipes.
localSh :: String -> IO (ExitCode, String, String)
localSh s = readCreateProcessWithExitCode (proc "sh" ["-c", s]){close_fds = True} ""

{- | Asks @cond@ (a shell test) once a second, through @run@, until it holds
or @seconds@ have passed.
-}
waitFor :: (String -> IO (ExitCode, String, String)) -> Int -> String -> IO Bool
waitFor run seconds cond = go seconds
  where
    go n = do
        (code, _, _) <- run cond
        if code == ExitSuccess
            then pure True
            else
                if n <= 0
                    then pure False
                    else threadDelay 1000000 >> go (n - 1)

launchedRc :: String -> Bool -> String -> Assertion
launchedRc body killIt expected = withTempDir $ \w -> do
    let bin = w </> "stand-in"
    writeFile bin ("#!/bin/sh\n" <> body <> "\n")
    _ <- localSh ("chmod +x " <> q bin)
    (code, _, err) <- localSh (launchPass bin (w </> "spec.json") w "t")
    code @?= ExitSuccess
    assertBool ("launch wrote to stderr: " <> err) (null err)
    okPid <- waitFor localSh 10 ("test -s " <> q (w </> "t.pid"))
    assertBool "no pid file" okPid
    when killIt $ do
        pid <- trim <$> readFile (w </> "t.pid")
        (kc, _, _) <- localSh ("kill -9 " <> pid)
        kc @?= ExitSuccess
    okRc <- waitFor localSh 40 ("test -s " <> q (w </> "t.rc"))
    assertBool "no rc file" okRc
    rc <- trim <$> readFile (w </> "t.rc")
    rc @?= expected

killLoopStops :: Assertion
killLoopStops = withTempDir $ \w -> do
    -- the pass: three seconds; the victim: restarted by us after each kill
    let bin = w </> "pass"
    writeFile bin "#!/bin/sh\nsleep 3\n"
    _ <- localSh ("chmod +x " <> q bin)
    _ <- localSh (launchPass bin "-" w "p")
    okPid <- waitFor localSh 10 ("test -s " <> q (w </> "p.pid"))
    assertBool "no pid file" okPid
    -- a victim that is always there: a fresh short sleep each time asked
    let victim = "sleep 5 > /dev/null 2>&1 < /dev/null & echo $!"
    (code, _, err) <- localSh (killWhileAlive 1 victim (w </> "p.pid") (w </> "kills"))
    assertEqual ("the loop: " <> err) ExitSuccess code
    -- the loop ends with the pass; the shell around the pass writes this just after
    okRc <- waitFor localSh 10 ("test -s " <> q (w </> "p.rc"))
    assertBool "no rc file" okRc
    rc <- trim <$> readFile (w </> "p.rc")
    rc @?= "0"
    kills <- lines <$> readFile (w </> "kills")
    assertBool ("kills: " <> show kills) (length kills >= 2)

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-------------------------------------------------------------------------------
-- Layer 3

fixtureName :: String
fixtureName = "salmon-interrupted-up-fixture"

-- | This spec's own tree, booted by no other spec (see the module header).
ownRootfs :: FilePath
ownRootfs = vmRootfs "interrupted-up"

-- | Where the guest keeps the passes' files (a tmpfs).
guestWork :: FilePath
guestWork = "/run/salmon-interrupted-up"

guestBin :: FilePath
guestBin = "/tmp/" <> fixtureName

-- | Every reason this cannot run here, each skipped loudly; else the fixture's path.
requireGuest :: (FilePath -> IO ()) -> IO ()
requireGuest act = do
    optedIn <- vmTierOptedIn
    privileged <- hasVmPrivileges
    hasQemu <- (/= Nothing) <$> findExecutable "qemu-system-x86_64"
    hasRootfs <- doesFileExist (ownRootfs <> "/etc/issue")
    fixture <- GuestFixtures.lookupGuestBinary fixtureName
    root <- GuestFixtures.defaultOutputRoot
    case fixture of
        _
            | not optedIn -> skip vmTierOptInSkip
            | not privileged -> skip "needs root, or ip/qemu-system-x86_64 setcap'd (see Test.Harness.hasVmPrivileges)"
            | not hasQemu -> skip "qemu-system-x86_64 not found on PATH"
            | not hasRootfs -> skip ("no VM rootfs at " <> ownRootfs <> " (build it with salmon-qemu-smoke-rootfs-fixture \"$USER\" " <> ownRootfs <> ", as root or under salmon-qemu-rootless-rootfs build; see Test.QemuSmokeSpec)")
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

-- | @sh -c SCRIPT@ on the guest, cut at two minutes there.
guestSh :: VmAccess -> String -> IO (ExitCode, String, String)
guestSh access s = sshToVm access ["timeout", "120", "sh", "-c", q s]

guestOk :: VmAccess -> String -> String -> IO String
guestOk access what s = do
    (code, out, err) <- guestSh access s
    unless (code == ExitSuccess) $
        assertFailure (what <> ": " <> show code <> "\nstdout: " <> out <> "\nstderr: " <> err)
    pure out

{- | Boots the guest's own tree, clears what an earlier run left there
('clearLeftovers'), copies the fixture and the spec in, runs the action,
and then checks on the host that the tree holds nothing named after the
unit any more.
-}
withPreparedGuest :: FilePath -> IU.Spec -> (VmAccess -> FilePath -> IO ()) -> IO ()
withPreparedGuest fixture s act = do
    withTempDir $ \tmp ->
        withVm ownRootfs $ \access -> do
            clearLeftovers access s
            _ <- guestOk access "the work directory" ("mkdir -p " <> q (guestWork </> "w"))
            let local = tmp </> "spec.json"
                guestSpec = guestWork </> "spec.json"
            Aeson.encodeFile local s
            scpToVm access fixture guestBin
            scpToVm access local guestSpec
            act access guestSpec
    left <- unitFilesInTree s
    assertEqual ("left in " <> ownRootfs <> " after run down") [] left

{- | Disables the unit and removes every file or link named after it under
@\/etc\/systemd\/system@, in the guest: what a run that failed before its
@run down@ left in the tree. Not salmon's @down@ (that is what the cases test).
-}
clearLeftovers :: VmAccess -> IU.Spec -> IO ()
clearLeftovers access s = do
    let unit = q (Text.unpack (IU.unitName s))
    out <-
        guestOk access "clearing an earlier run's unit" $
            unwords
                [ "systemctl disable --now " <> unit <> " >/dev/null 2>&1 || true;"
                , "find " <> q s.specUnitDir <> " -name " <> unit <> " -print -delete;"
                , "systemctl daemon-reload; systemctl reset-failed " <> unit <> " >/dev/null 2>&1 || true"
                ]
    unless (all isSpace out) $
        hPutStrLn stderr ("NOTE: removed what an earlier run left in " <> ownRootfs <> ":\n" <> out)

-- | The host's view: every path under the tree's unit directory named after the unit.
unitFilesInTree :: IU.Spec -> IO [FilePath]
unitFilesInTree s = findNamed (ownRootfs </> dropWhile (== '/') s.specUnitDir) (Text.unpack (IU.unitName s))

findNamed :: FilePath -> String -> IO [FilePath]
findNamed dir name = do
    isDir <- doesDirectoryExist dir
    if not isDir
        then pure []
        else do
            entries <- listDirectory dir
            fmap concat . forM entries $ \e -> do
                let p = dir </> e
                link <- pathIsSymbolicLink p
                sub <- if link then pure False else doesDirectoryExist p
                below <- if sub then findNamed p name else pure []
                pure ([p | e == name] <> below)

-- | Runs a pass in the foreground on the guest; its exit code and output.
passOnGuest :: VmAccess -> String -> FilePath -> IO (ExitCode, String)
passOnGuest access verb guestSpec = do
    (code, out, err) <- guestSh access (q guestBin <> " " <> verb <> " " <> q guestSpec <> " 2>&1")
    pure (code, out <> err)

mainPid :: VmAccess -> IU.Spec -> IO String
mainPid access s = trim <$> guestOk access "MainPID" ("systemctl show -p MainPID --value " <> q (Text.unpack (IU.unitName s)))

startCount :: VmAccess -> IU.Spec -> IO Int
startCount access s = read . trim <$> guestOk access "starts" ("cat " <> q (IU.startsPath s) <> " 2>/dev/null | wc -l")

readGuest :: VmAccess -> FilePath -> IO String
readGuest access path = trim <$> guestOk access ("reading " <> path) ("cat " <> q path)

absentOnGuest :: VmAccess -> FilePath -> IO Bool
absentOnGuest access path = (\(c, _, _) -> c == ExitSuccess) <$> guestSh access ("test ! -e " <> q path)

-- | The marker, the service active, and a third pass that changes nothing.
assertConverged :: VmAccess -> IU.Spec -> FilePath -> IO ()
assertConverged access s guestSpec = do
    marker <- readGuest access (IU.markerPath s)
    marker @?= trim (Text.unpack (IU.markerContents s))
    _ <- guestOk access "the unit is active" ("systemctl is-active " <> q (Text.unpack (IU.unitName s)))
    pid <- mainPid access s
    starts <- startCount access s
    (code3, out3) <- passOnGuest access "up" guestSpec
    assertEqual ("a third run up after convergence:\n" <> out3) ExitSuccess code3
    pid3 <- mainPid access s
    starts3 <- startCount access s
    assertEqual "the third pass restarted the service (MainPID)" pid pid3
    assertEqual "the third pass restarted the service (starts)" starts starts3

-- | @run down@ takes it all away, after whatever happened.
assertDown :: VmAccess -> IU.Spec -> FilePath -> IO ()
assertDown access s guestSpec = do
    (code, out) <- passOnGuest access "down" guestSpec
    assertEqual ("run down:\n" <> out) ExitSuccess code
    (active, _, _) <- guestSh access ("systemctl is-active --quiet " <> q (Text.unpack (IU.unitName s)))
    assertBool "the unit is still active after run down" (active /= ExitSuccess)
    forM_ [s.specUnitDir </> Text.unpack (IU.unitName s), IU.markerPath s, IU.scriptPath s] $ \p -> do
        gone <- absentOnGuest access p
        assertBool (p <> " is still there after run down") gone

killTheDriver :: Assertion
killTheDriver = requireGuest $ \fixture -> do
    let s = IU.defaultSpec "salmon-iu-driver" 20 90
        unit = q (Text.unpack (IU.unitName s))
        w = guestWork </> "w"
    withPreparedGuest fixture s $ \access guestSpec -> do
        _ <- guestOk access "launching the first pass" (launchPass guestBin guestSpec w "up1")
        -- in the wait: the service started once and is not ready yet
        inWait <-
            waitFor (guestSh access) 120 $
                unwords
                    [ "test -s " <> q (w </> "up1.pid") <> " &&"
                    , "systemctl is-active --quiet " <> unit <> " &&"
                    , "[ \"$(cat " <> q (IU.startsPath s) <> " | wc -l)\" -ge 1 ] &&"
                    , "test ! -e " <> q (IU.readyPath s)
                    ]
        unless inWait $ do
            (_, out, _) <- guestSh access ("cat " <> q (w </> "up1.log") <> "; systemctl status " <> unit)
            assertFailure ("the first pass never reached the wait:\n" <> out)
        pidBefore <- mainPid access s
        passPid <- readGuest access (w </> "up1.pid")
        _ <- guestOk access "kill -9 the pass" ("kill -9 " <> passPid)
        ended <- waitFor (guestSh access) 30 ("test -s " <> q (w </> "up1.rc"))
        assertBool "the killed pass never ended" ended
        rc1 <- readGuest access (w </> "up1.rc")
        rc1 @?= "137"
        markerAbsent <- absentOnGuest access (IU.markerPath s)
        assertBool "the marker was written before the kill: the kill was not mid-up" markerAbsent
        (code2, out2) <- passOnGuest access "up" guestSpec
        assertEqual ("the run up after the kill:\n" <> out2) ExitSuccess code2
        pidAfter <- mainPid access s
        assertEqual "the next pass restarted the service" pidBefore pidAfter
        starts <- startCount access s
        starts @?= 1
        assertConverged access s guestSpec
        assertDown access s guestSpec

killTheService :: Assertion
killTheService = requireGuest $ \fixture -> do
    let s = IU.defaultSpec "salmon-iu-service" 6 15
        unit = q (Text.unpack (IU.unitName s))
        w = guestWork </> "w"
    withPreparedGuest fixture s $ \access guestSpec -> do
        _ <- guestOk access "launching the first pass" (launchPass guestBin guestSpec w "up1")
        started <-
            waitFor (guestSh access) 120 $
                "test -s " <> q (w </> "up1.pid") <> " && systemctl is-active --quiet " <> unit
        unless started $ do
            (_, out, _) <- guestSh access ("cat " <> q (w </> "up1.log") <> "; systemctl status " <> unit)
            assertFailure ("the first pass never started the service:\n" <> out)
        -- every four seconds: at most four starts in any ten, under systemd's
        -- default StartLimitBurst=5
        _ <-
            guestOk access "the kill loop" $
                killWhileAlive 4 ("systemctl show -p MainPID --value " <> unit) (w </> "up1.pid") (w </> "kills")
        ended <- waitFor (guestSh access) 30 ("test -s " <> q (w </> "up1.rc"))
        assertBool "the first pass never ended" ended
        rc1 <- readGuest access (w </> "up1.rc")
        log1 <- readGuest access (w </> "up1.log")
        assertBool ("the first pass succeeded although its service was killed (rc " <> rc1 <> "):\n" <> log1) (rc1 /= "0")
        assertBool "the first pass was killed itself" (rc1 /= "137")
        kills <- length . lines <$> readGuest access (w </> "kills")
        assertBool ("only " <> show kills <> " kills") (kills >= 2)
        markerAbsent <- absentOnGuest access (IU.markerPath s)
        assertBool "the marker was written although the service never became ready" markerAbsent
        (code2, out2) <- passOnGuest access "up" guestSpec
        assertEqual ("the run up after the kills:\n" <> out2) ExitSuccess code2
        assertConverged access s guestSpec
        assertDown access s guestSpec
