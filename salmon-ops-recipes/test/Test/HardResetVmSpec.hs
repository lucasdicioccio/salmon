{- | A hard reset of a qemu guest, and a system-scope unit coming back by its
@WantedBy=@ (projectz feature @76900bdc@, "Layer 3: hard reset a VM;
System-scope units return via WantedBy=").

The pass is "SreBox.InterruptedUp" again (a system-scope @systemd-service@
with @WantedBy=multi-user.target@, a @wait-until@ on it, a marker), run on the
guest's own tree, @hard-reset@ ('ownRootfs'), by
@salmon-interrupted-up-fixture@, the static binary "Test.InterruptedUpVmSpec"
already copies in. No new fixture; the tree is the smoke one's recipe at its
own path (@salmon-qemu-smoke-rootfs-fixture "$USER" TREE@, or rootless under
@salmon-qemu-rootless-rootfs build@), booted by no other spec, as for the
other Layer 3 specs that write into their guest's root.
One boot of qemu, three guest boots:

1. @run up@. Then, with no @sync@, @system_reset@ through qemu's monitor: the
   guest's CPUs are reset and it boots again, no shutdown of any kind. A new
   @boot_id@ and a marker in @\/run@ gone say it was a reboot. The unit is
   active again with no salmon pass in between, and its script has logged a
   second start: systemd started it at boot, through the @enable@ link in
   @multi-user.target.wants@. The next @run up@ changes nothing (same
   @MainPID@, still two starts).
2. The control: @systemctl disable@ (the unit keeps running, its link goes),
   reset again. The unit stays down and no start is logged: the link is what
   brought it back. The next @run up@ enables and starts it (third start).
3. @run down@, then from the host: the unit file, its link, the script and
   the marker are gone from the tree.

__Why this test writes its tree.__ The root is a 9p @passthrough@ export
of a root-owned tree (qemu carries @cap_dac_override,cap_chown@, so the
guest's root writes it as root). A reset empties @\/run@, and the unit has to
be in place before PID 1 reads its unit directories at boot, so the unit file
and the @enable@ link go into the tree's own @\/etc\/systemd\/system@, and the state directory into
@\/var\/lib\/salmon-hard-reset@ (on the tree; @\/tmp@ and @\/run@ are tmpfs).
The mount has no @cache=@ option (so @cache=none@): a write in the guest has
reached the qemu process, which a reset does not touch, before the write
returns. To keep the tree clean: before the first pass, anything left by an
earlier run is removed in the guest ('scrubScript', said on stderr); after the
last, or on any failure while the guest answers, the same again; and the
journal is moved to @\/run@ (@journalctl --relinquish-var@) before each reset,
so no half-written journal file is left in the tree. If qemu dies mid-test
the unit stays in the tree (the host cannot remove root's files) and starts,
harmlessly, on later boots of this tree until this test runs again: the skip and
failure messages name the paths.

Layer 0 here: the spec's paths, the unit's @[Install]@, and 'scrubScript'
run locally against a stand-in root.
-}
module Test.HardResetVmSpec (
    tests,
    vmTests,
    hardResetSpec,
    scrubPaths,
    scrubScript,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally, try, SomeException)
import Control.Monad (forM_, unless, void, when)
import qualified Data.Aeson as Aeson
import Data.Char (isSpace)
import Data.List (isPrefixOf)
import qualified Data.Text as Text
import System.Directory (createDirectoryIfMissing, createFileLink, doesFileExist, doesPathExist, findExecutable, pathIsSymbolicLink)
import System.Exit (ExitCode (..))
import System.FilePath (makeRelative, takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, readProcessWithExitCode)
import Test.QuickCheck
import Test.Tasty (DependencyType (AllFinish), TestTree, sequentialTestGroup, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Builtin.Nodes.Qemu as Qemu
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified SreBox.GuestFixtures as GuestFixtures
import qualified SreBox.InterruptedUp as IU
import Test.Harness (vmRootfs, VmAccess (..), hasVmPrivileges, quoteForRemoteShell, scpToVm, sshArgv, sshToVm, vmTierOptInSkip, vmTierOptedIn, withTempDir, withVm)

tests :: TestTree
tests =
    testGroup
        "HardReset (Layer 0: the paths it writes and scrubs)"
        [ testCase "the spec: unit in /etc/systemd/system, state on the tree, not tmpfs" specPaths
        , testCase "the unit is wanted by multi-user.target" wantedBy
        , testCase "scrubScript removes exactly the test's paths, twice" scrubLocally
        , testProperty "scrubPaths: the unit, its link and the state directory, nothing else" propScrubPaths
        ]

vmTests :: TestTree
vmTests =
    sequentialTestGroup
        "HardReset (Layer 3, system_reset of its own guest)"
        AllFinish
        [ testCase "system_reset: the enabled unit comes back by WantedBy=, a disabled one does not" hardReset
        ]

-------------------------------------------------------------------------------
-- Layer 0

-- | The pass this test runs: state on the tree (it must outlive a reset).
hardResetSpec :: IU.Spec
hardResetSpec =
    (IU.defaultSpec "salmon-hard-reset" 3 60)
        { IU.specStateDir = "/var/lib/salmon-hard-reset"
        }

wantsLink :: IU.Spec -> FilePath
wantsLink s = s.specUnitDir </> "multi-user.target.wants" </> Text.unpack (IU.unitName s)

unitFile :: IU.Spec -> FilePath
unitFile s = s.specUnitDir </> Text.unpack (IU.unitName s)

{- | Every path of the guest's root this test may leave behind: the enable
link, the unit file, and the state directory (script, marker, @starts@,
@ready@).
-}
scrubPaths :: IU.Spec -> [FilePath]
scrubPaths s = [wantsLink s, unitFile s, s.specStateDir]

{- | Removes 'scrubPaths' under @root@ (@\"\"@ on the guest). Never fails:
a path that is not there is fine.
-}
scrubScript :: FilePath -> IU.Spec -> String
scrubScript root s =
    unwords ["rm -rf " <> q (root <> p) <> ";" | p <- scrubPaths s] <> " true"

specPaths :: Assertion
specPaths = do
    let s = hardResetSpec
    unitFile s @?= "/etc/systemd/system/salmon-hard-reset.service"
    wantsLink s @?= "/etc/systemd/system/multi-user.target.wants/salmon-hard-reset.service"
    IU.startsPath s @?= "/var/lib/salmon-hard-reset/starts"
    forM_ [IU.scriptPath s, IU.startsPath s, IU.markerPath s, IU.readyPath s] $ \p ->
        assertBool (p <> " is on a tmpfs: it would not outlive the reset") (not (any (`isPrefixOf` p) ["/run/", "/tmp/"]))

wantedBy :: Assertion
wantedBy = do
    let rendered = Systemd.render_config (IU.serviceConfig hardResetSpec)
    assertBool (Text.unpack rendered) ("[Install]\nWantedBy=multi-user.target\n" `Text.isInfixOf` rendered)
    assertBool "a system-scope unit" (Systemd.config_scope (IU.serviceConfig hardResetSpec) == Systemd.System)

scrubLocally :: Assertion
scrubLocally = withTempDir $ \root -> do
    let s = hardResetSpec
        at p = root <> p
        sibling = s.specUnitDir </> "other.service"
        siblingLink = s.specUnitDir </> "multi-user.target.wants" </> "other.service"
    forM_ [unitFile s, sibling, IU.scriptPath s, IU.startsPath s] $ \p -> do
        createDirectoryIfMissing True (takeDirectory (at p))
        writeFile (at p) "x\n"
    createDirectoryIfMissing True (takeDirectory (at (wantsLink s)))
    createFileLink (unitFile s) (at (wantsLink s))
    createFileLink sibling (at siblingLink)
    forM_ [1 :: Int, 2] $ \n -> do
        (code, _, err) <- localSh (scrubScript root s)
        assertEqual ("scrub " <> show n <> ": " <> err) ExitSuccess code
        forM_ (scrubPaths s) $ \p -> do
            gone <- not <$> (orLink (at p))
            assertBool (p <> " still there after scrub " <> show n) gone
        assertBool "the sibling unit is gone" =<< doesFileExist (at sibling)
        assertBool "the sibling's link is gone" =<< pathIsSymbolicLink (at siblingLink)
        assertBool "the unit directory is gone" =<< doesPathExist (at s.specUnitDir)

-- | Exists, or is a link (dangling included).
orLink :: FilePath -> IO Bool
orLink p = do
    e <- doesPathExist p
    l <- either (const False) id <$> (try (pathIsSymbolicLink p) :: IO (Either SomeException Bool))
    pure (e || l)

genName :: Gen Text.Text
genName = Text.pack <$> ((:) <$> elements ['a' .. 'z'] <*> listOf (elements ('-' : ['a' .. 'z'] <> ['0' .. '9'])))

propScrubPaths :: Property
propScrubPaths = forAll ((,) <$> genName <*> elements ["/var/lib", "/srv/x y"]) $ \(name, dir) ->
    let s = (IU.defaultSpec name 1 1){IU.specStateDir = dir </> Text.unpack name}
        ps = scrubPaths s
     in conjoin
            [ length ps === 3
            , counterexample "the link" (wantsLink s `elem` ps)
            , counterexample "every path is named after the unit"
                (all (\p -> Text.unpack name `isPrefixOf` reverse (takeWhile (/= '/') (reverse p)) || p == s.specStateDir) ps)
            , counterexample "never a directory others share" (all (`notElem` ["/", "/etc/systemd/system", "/var/lib", dir]) ps)
            ]

q :: String -> String
q = quoteForRemoteShell

localSh :: String -> IO (ExitCode, String, String)
localSh s = readCreateProcessWithExitCode (proc "sh" ["-c", s]){close_fds = True} ""

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-------------------------------------------------------------------------------
-- Layer 3

fixtureName :: String
fixtureName = "salmon-interrupted-up-fixture"

-- | This spec's own tree, booted by no other spec (see the module header).
ownRootfs :: FilePath
ownRootfs = vmRootfs "hard-reset"

guestBin :: FilePath
guestBin = "/tmp/" <> fixtureName

guestSpecPath :: FilePath
guestSpecPath = "/tmp/salmon-hard-reset.json"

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
  where
    skip msg = do
        hPutStrLn stderr ("SKIPPED: " <> msg)
        leftovers <- hostLeftovers hardResetSpec
        unless (null leftovers) $
            hPutStrLn stderr ("NOTE: an earlier run of this test left in its tree (removed by its next run): " <> unwords leftovers)

-- | The 'scrubPaths' present in its tree, read from the host.
hostLeftovers :: IU.Spec -> IO [FilePath]
hostLeftovers s = do
    present <- mapM (\p -> (,) p <$> orLink (ownRootfs <> p)) (scrubPaths s)
    pure [ownRootfs <> p | (p, True) <- present]

guestSh :: VmAccess -> String -> IO (ExitCode, String, String)
guestSh access s = sshToVm access ["timeout", "120", "sh", "-c", q s]

guestOk :: VmAccess -> String -> String -> IO String
guestOk access what s = do
    (code, out, err) <- guestSh access s
    unless (code == ExitSuccess) $
        assertFailure (what <> ": " <> show code <> "\nstdout: " <> out <> "\nstderr: " <> err)
    pure out

passOnGuest :: VmAccess -> String -> IO (ExitCode, String)
passOnGuest access verb = do
    (code, out, err) <- guestSh access (q guestBin <> " " <> verb <> " " <> q guestSpecPath <> " 2>&1")
    pure (code, out <> err)

-- | The fixture and the spec into the guest's @\/tmp@ (again after each reset: it is a tmpfs).
copyIn :: VmAccess -> FilePath -> FilePath -> IO ()
copyIn access fixture localSpec = do
    scpToVm access fixture guestBin
    scpToVm access localSpec guestSpecPath

bootIdPath :: FilePath
bootIdPath = "/proc/sys/kernel/random/boot_id"

-- | A marker in the guest's @\/run@: a reboot takes it away.
runMarker :: FilePath
runMarker = "/run/salmon-hard-reset-boot"

{- | @system_reset@, then waits for the guest to answer SSH with another
@boot_id@ and to have finished booting (@is-system-running --wait@, whatever
it says). Returns the new @boot_id@.
-}
hardResetAndWait :: VmAccess -> String -> IO String
hardResetAndWait access oldBoot = do
    -- the journal to /run: no half-written journal file left in the tree
    void (guestSh access "journalctl --relinquish-var")
    sent <- Qemu.reset access.vmMonitorSocket
    assertBool "qemu's monitor did not take system_reset" sent
    newBoot <- go (90 :: Int)
    void (guestSh access "systemctl is-system-running --wait")
    pure newBoot
  where
    go 0 = assertFailure "the guest never came back with a new boot_id after system_reset" >> pure ""
    go n = do
        r <- readProcessWithExitCode "timeout" ("15" : "ssh" : sshArgv access ["-o", "ConnectTimeout=2", "cat", bootIdPath]) ""
        case r of
            (ExitSuccess, out, _)
                | let b = trim out, not (null b), b /= oldBoot -> pure b
            _ -> threadDelay 2000000 >> go (n - 1)

unitOf :: IU.Spec -> String
unitOf s = q (Text.unpack (IU.unitName s))

mainPid :: VmAccess -> IU.Spec -> IO String
mainPid access s = trim <$> guestOk access "MainPID" ("systemctl show -p MainPID --value " <> unitOf s)

startCount :: VmAccess -> IU.Spec -> IO Int
startCount access s = read . trim <$> guestOk access "starts" ("cat " <> q (IU.startsPath s) <> " 2>/dev/null | wc -l")

isActive :: VmAccess -> IU.Spec -> IO Bool
isActive access s = (\(c, _, _) -> c == ExitSuccess) <$> guestSh access ("systemctl is-active --quiet " <> unitOf s)

enabledState :: VmAccess -> IU.Spec -> IO String
enabledState access s = (\(_, out, _) -> trim out) <$> guestSh access ("systemctl is-enabled " <> unitOf s)

waitFor :: Int -> IO Bool -> IO Bool
waitFor n cond = do
    ok <- cond
    if ok || n <= 0 then pure ok else threadDelay 1000000 >> waitFor (n - 1) cond

-- | Removes what this test writes in the tree, in the guest; reports, never throws.
scrubOnGuest :: VmAccess -> IU.Spec -> IO ()
scrubOnGuest access s = do
    r <-
        try
            ( guestSh access $
                unwords
                    [ "systemctl disable --now " <> unitOf s <> " >/dev/null 2>&1;"
                    , scrubScript "" s <> ";"
                    , "systemctl daemon-reload"
                    ]
            ) ::
            IO (Either SomeException (ExitCode, String, String))
    case r of
        Right (ExitSuccess, _, _) -> pure ()
        other -> hPutStrLn stderr ("WARNING: scrubbing the tree in the guest failed: " <> show other)
    leftovers <- hostLeftovers s
    unless (null leftovers) $
        hPutStrLn stderr ("WARNING: left in its tree (root's; this test's next run removes them): " <> unwords leftovers)

hardReset :: Assertion
hardReset = requireGuest $ \fixture -> withTempDir $ \tmp -> do
    let s = hardResetSpec
        localSpec = tmp </> "spec.json"
    Aeson.encodeFile localSpec s
    withVm ownRootfs $ \access -> flip finally (scrubOnGuest access s) $ do
        before <- hostLeftovers s
        unless (null before) $ do
            hPutStrLn stderr ("NOTE: an earlier run left these in its tree, removing them first: " <> unwords before)
            scrubOnGuest access s
        mounts <- guestOk access "the root's mount options" "grep ' / ' /proc/mounts"
        hPutStrLn stderr ("NOTE: the guest's root: " <> trim mounts)
        copyIn access fixture localSpec

        -- 1. run up, then a hard reset with no sync
        (code1, out1) <- passOnGuest access "up"
        assertEqual ("the first run up:\n" <> out1) ExitSuccess code1
        starts1 <- startCount access s
        starts1 @?= 1
        boot0 <- trim <$> guestOk access "boot_id" ("cat " <> bootIdPath)
        _ <- guestOk access "the /run marker" ("touch " <> runMarker)
        boot1 <- hardResetAndWait access boot0
        assertBool "same boot_id after the reset" (boot1 /= boot0)
        (markerCode, _, _) <- guestSh access ("test ! -e " <> runMarker)
        assertEqual "the /run marker survived the reset: it was not a reboot" ExitSuccess markerCode
        back <- waitFor 60 ((&&) <$> isActive access s <*> ((>= 2) <$> startCount access s))
        unless back $ do
            (_, st, _) <- guestSh access ("systemctl status " <> unitOf s <> "; ls -l " <> q (wantsLink s) <> "; cat " <> q (IU.startsPath s))
            assertFailure ("the unit did not come back after the reset:\n" <> st)
        starts2 <- startCount access s
        assertEqual "starts after the reset (one at boot)" 2 starts2
        enabled2 <- enabledState access s
        enabled2 @?= "enabled"
        pid2 <- mainPid access s
        copyIn access fixture localSpec
        (code2, out2) <- passOnGuest access "up"
        assertEqual ("the run up after the reset:\n" <> out2) ExitSuccess code2
        pid2' <- mainPid access s
        assertEqual "the run up after the reset restarted the service" pid2 pid2'
        starts2' <- startCount access s
        assertEqual "the run up after the reset started the service again" 2 starts2'

        -- 2. control: no enable link, no start at boot
        _ <- guestOk access "systemctl disable" ("systemctl disable " <> unitOf s)
        stillUp <- isActive access s
        assertBool "systemctl disable stopped the unit" stillUp
        boot2 <- hardResetAndWait access boot1
        assertBool "same boot_id after the second reset" (boot2 /= boot1)
        active3 <- isActive access s
        assertBool "a disabled unit came back after the reset" (not active3)
        starts3 <- startCount access s
        assertEqual "starts after resetting with the unit disabled" 2 starts3
        copyIn access fixture localSpec
        (code3, out3) <- passOnGuest access "up"
        assertEqual ("the run up after the second reset:\n" <> out3) ExitSuccess code3
        enabled3 <- enabledState access s
        enabled3 @?= "enabled"
        active3' <- isActive access s
        assertBool "run up did not start the unit again" active3'
        starts3' <- startCount access s
        assertEqual "starts after run up re-enabled it" 3 starts3'

        -- 3. run down; the tree, seen from the host
        (code4, out4) <- passOnGuest access "down"
        assertEqual ("run down:\n" <> out4) ExitSuccess code4
        forM_ [wantsLink s, unitFile s, IU.scriptPath s, IU.markerPath s] $ \p -> do
            there <- orLink (ownRootfs <> p)
            assertBool (p <> " is still in the tree after run down") (not there)
        scrubOnGuest access s
        leftovers <- hostLeftovers s
        when (not (null leftovers)) $
            assertFailure ("left in its tree: " <> unwords (map (makeRelative ownRootfs) leftovers))
