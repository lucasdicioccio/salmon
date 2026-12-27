{-# LANGUAGE OverloadedStrings #-}

{- | Layer 2 for "Salmon.Builtin.Nodes.Podman.Quadlet": 'Quadlet.quadletContainer'
itself, run through 'upTree' and 'downTree' against this user's own systemd
manager and podman, in user scope. No root: the quadlet goes in
@~\/.config\/containers\/systemd@, every @systemctl@ is @--user@, and the
container is rootless.

What is asserted is what the node claims in its haddock: @up@ writes the
file, reloads and leaves the generated service running a container; a second
pass is a 'Skip'; a changed image reference and a changed env file each
restart the service (a new @InvocationID@ and a new container) and an
unchanged one does not; an env file rotated under a pass that rewrote the
quadlet without restarting the service is still a restart at the next pass; a
container started from a quadlet written before the watched files' digest was
keyed is reloaded and /not/ restarted by the pass that keys it, and is
restarted by a rotated env file afterwards; @down@ stops the service, removes the file and the
generated unit goes with it; and a declaration moved onto an image that
cannot be pulled fails at the pull, with the running container, its unit and
its file as they were.

Skipped loudly when @podman@, @podman-user-generator@, a running
@systemd --user@ or the image is missing. The image is one that needs no
registry login, and is only ever used if it is already on the machine; the
second reference the image-change case needs is a local tag of it, made and
removed here. Every container gets a random name, and a bracket removes its
quadlet file, stops its unit, removes its container and the tag, and reloads,
whatever the case did.
-}
module Test.QuadletUserSpec (tests, startLimitTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, finally, throwIO, try)
import Control.Monad (forM_, unless, void, when)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Numeric (showHex)
import System.Directory (XdgDirectory (XdgConfig), createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, getModificationTime, getXdgDirectory, listDirectory, removeDirectory, removeFile, renameFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (fileOwner, fileSize, getFileStatus)
import System.Posix.User (getRealUserID)
import System.Process (readProcessWithExitCode)
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.CPUTime (getCPUTime)
import System.Posix.Process (getProcessID)
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCaseSteps)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.Systemd.Job as Job
import qualified SreBox.TunnelSidecar as TunnelSidecar
import Salmon.Op.Actions (Act (..))
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Reporter (ReporterM (..), silent)
import Test.Harness (runDownCapturing, runUpCapturing, runUpGathered, withTempDir)

tests :: TestTree
tests =
    -- one after the other: both share the user's quadlet directory, which
    -- whichever case created it removes again only once it is empty
    sequentialTestGroup
        "Salmon.Builtin.Nodes.Podman.Quadlet (user scope, Layer 2)"
        AllFinish
        [ testCaseSteps "up runs it, a second pass skips, down removes it" $ \step ->
            withUserQuadlets $ \unitDir -> withFreshContainer unitDir $ \c -> lifecycle step c
        , testCaseSteps "a new image or env file restarts it, the same ones do not" $ \step ->
            withUserQuadlets $ \unitDir -> withFreshContainer unitDir $ \c -> restarts step c
        , testCaseSteps "two changed quadlets, one reload: the one not restarted is not skipped" $ \step ->
            withUserQuadlets $ \unitDir ->
                withFreshContainer unitDir $ \a -> withFreshContainer unitDir $ \b -> sharedReload step a b
        , testCaseSteps "several containers in one pass: one reload, watched at the same time, and the one that dies fails alone" $ \step ->
            withUserQuadlets $ \unitDir ->
                withFreshContainer unitDir $ \a -> withFreshContainer unitDir $ \b -> withFreshContainer unitDir $ \c -> watchedTogether step a b c
        , testCaseSteps "a rotated env file behind a failed predecessor, reloaded by a sibling, is not skipped" $ \step ->
            withUserQuadlets $ \unitDir ->
                withFreshContainer unitDir $ \a -> withFreshContainer unitDir $ \b -> rotatedEnv step a b
        , testCaseSteps "a quadlet from before the watched files' key is rewritten without a restart" $ \step ->
            withUserQuadlets $ \unitDir -> withFreshContainer unitDir $ \c -> keying step c
        , testCaseSteps "an image that cannot be pulled leaves the running container alone" $ \step ->
            withUserQuadlets $ \unitDir -> withFreshContainer unitDir $ \c -> unpullable step c
        , testCaseSteps "a stamped container job runs once, again after a change, and fails while its last run did" $ \step ->
            withUserQuadlets $ \unitDir -> withFreshContainer unitDir $ \c -> withTempDir $ \tmp -> completing step tmp c
        , testCaseSteps "under keep-id, what the container writes into a bind is the user's own" $ \step ->
            withUserQuadlets $ \unitDir -> withFreshContainer unitDir $ \c -> withTempDir $ \tmp -> keepingId step tmp c
        , testCaseSteps "a sidecar in the service's namespace reaches it on loopback, follows its restarts and a rotated key" $ \step ->
            withUserQuadlets $ \unitDir ->
                withFreshContainer unitDir $ \a -> withFreshContainer unitDir $ \b -> withTempDir $ \tmp -> sidecarOf step tmp a b
        ]

{- | Projectz feature 1bec4981: the container's restart, like an authored
service's, recovers a generated service systemd gave up on. A drop-in for
the generated service, written and removed here, makes its start limit two
starts in ten minutes and adds an @ExecStartPre=@ that fails until a file
exists; @Restart=on-failure@ (the quadlet's) drives it into the limit. Its
own case, so a @-p@ on it pulls in none of the cases above.
-}
startLimitTests :: TestTree
startLimitTests =
    testCaseSteps "Salmon.Builtin.Nodes.Podman.Quadlet (user scope, Layer 2): a container at its start limit is restarted by the next run up once its cause is fixed" $ \step ->
        withUserQuadlets $ \unitDir -> withFreshContainer unitDir $ \c0 -> withTempDir $ \tmp -> atStartLimit step tmp c0{Quadlet.containerRestart = Quadlet.RestartOnFailure}

atStartLimit :: (String -> IO ()) -> FilePath -> Quadlet.Container -> IO ()
atStartLimit step tmp c = do
    userUnits <- getXdgDirectory XdgConfig ("systemd" </> "user")
    let ok = tmp </> "ok"
        target = Text.unpack (Quadlet.serviceTarget c)
        dropInDir = userUnits </> (target <> ".d")
        dropIn = dropInDir </> "salmon-start-limit-test.conf"
        quietly :: IO () -> IO ()
        quietly act = void (try act :: IO (Either IOError ()))
        waitFailed :: Int -> IO Text
        waitFailed n = do
            st <- showProperty c "ActiveState"
            if st == "failed" || n <= 0 then pure st else threadDelay 200000 >> waitFailed (n - 1)
        recording = do
            ref <- newIORef []
            let r = ReporterM $ \rep -> case rep of
                    Systemd.CallSystemCtl call b | started b -> modifyIORef' ref (call :)
                    _ -> pure ()
                started (Binary.CommandStart _) = True
                started (Binary.Requested _ b) = started b
                started _ = False
            pure (r, reverse <$> readIORef ref)
        tagOf (Systemd.Up _ _) = Just "restart"
        tagOf (Systemd.ResetFailed _ _) = Just "reset-failed"
        tagOf _ = Nothing :: Maybe String
    createDirectoryIfMissing True dropInDir
    writeFile dropIn ("[Unit]\nStartLimitIntervalSec=600\nStartLimitBurst=2\n\n[Service]\nExecStartPre=/bin/sh -c 'test -e " <> ok <> "'\n")
    flip finally (quietly (removeFile dropIn) >> quietly (removeDirectory dropInDir)) $ do
        step "up while the start fails: the node fails, systemd restarts the unit until it gives up"
        first <- runUpCapturing (node c)
        assertBool "the first up succeeded with a failing ExecStartPre" (not (null (failures first)))
        st <- waitFailed 100
        assertEqual "the generated service did not end failed" "failed" st
        step "the cause fixed: a plain systemctl start is still refused (the start limit)"
        writeFile ok ""
        (startCode, _, _) <- readProcessWithExitCode "systemctl" ["--user", "start", target] ""
        assertBool "systemctl start was not refused: the unit is not at its start limit, so this test shows nothing" (startCode /= ExitSuccess)
        step "the next run up brings it up: restart (refused), reset-failed, restart"
        (r, recorded) <- recording
        reports <- runUpCapturing (Quadlet.quadletContainer r ignoreTrack ignoreTrack c)
        calls <- recorded
        step ("calls: " <> show calls)
        assertUp reports
        assertEqual "the restarts and resets, in order" ["restart", "reset-failed", "restart"] [t | Just t <- map tagOf calls]
        assertEqual "" "active" =<< showProperty c "ActiveState"
        assertBool "no container is running" =<< containerRunning c
        step "a further run up skips it"
        again <- runUpCapturing (node c)
        assertUp again
        assertEqual "the further pass was not a skip" (1, 0) (count isSkip again, count isEval again)
        step "down"
        down <- runDownCapturing (node c)
        assertBool ("down failed: " <> show (failures down)) (null (failures down))

-- | Small, long-running with no arguments, no published port, no login.
image :: Text
image = "docker.io/library/nginx:alpine"

-------------------------------------------------------------------------------

lifecycle :: (String -> IO ()) -> Quadlet.Container -> IO ()
lifecycle step c = do
    step "first up"
    reports <- runUpCapturing (node c)
    assertUp reports
    assertEqual "the quadlet node was not applied once" 1 (count isEval reports)
    present <- doesFileExist (Quadlet.quadletPath c)
    assertBool "no quadlet file was written" present
    active <- showProperty c "ActiveState"
    assertEqual "the generated service is not running" "active" active
    state <- showProperty c "UnitFileState"
    assertEqual "the service is not the generator's" "generated" state
    running <- containerRunning c
    assertBool "no container is running under the container's name" running
    invocation <- showProperty c "InvocationID"
    container <- containerId c
    -- where the generator put the unit, to check it is gone after down
    fragment <- Text.unpack <$> showProperty c "FragmentPath"
    generated <- doesFileExist fragment
    assertBool ("the generated unit is not at its FragmentPath " <> fragment) generated
    sourced <- showProperty c "SourcePath"
    assertEqual "the generated unit does not name the quadlet as its source" (Text.pack (Quadlet.quadletPath c)) sourced

    step "second up"
    again <- runUpCapturing (node c)
    assertUp again
    assertEqual "the second pass was not a skip" (1, 0) (count isSkip again, count isEval again)
    assertEqual "the second pass restarted the service" invocation =<< showProperty c "InvocationID"
    assertEqual "the second pass replaced the container" container =<< containerId c

    step "down"
    down <- runDownCapturing (node c)
    assertBool ("down failed: " <> show (failures down)) (null (failures down))
    gone <- not <$> doesFileExist (Quadlet.quadletPath c)
    assertBool "the quadlet file is still there" gone
    stillRunning <- containerRunning c
    assertBool "the container is still there" (not stillRunning)
    load <- showProperty c "LoadState"
    assertEqual "the generated unit outlived its file" "not-found" load
    leftover <- doesFileExist fragment
    assertBool ("the generator's output is still on disk at " <> fragment) (not leftover)

{- | Three containers held to stay up, run as the command line runs them
('runUpGathered'); the second one exits after a second. "At the same time" is
read off the reports: all three were begun before any was done.
-}
watchedTogether :: (String -> IO ()) -> Quadlet.Container -> Quadlet.Container -> Quadlet.Container -> IO ()
watchedTogether step a0 b0 c0 = do
    let holding c = c{Quadlet.containerReady = Just (Quadlet.stillUp 8)}
        (a, b, c) = (holding a0, holding b0, holding c0)
        dying = b{Quadlet.containerExec = ["sh", "-c", "sleep 1; exit 3"]}
        moved = c{Quadlet.containerExec = ["sleep", "1000"]}
        refs = [mkRef "systemd-unit" (Quadlet.serviceTarget x) | x <- [a, b, c]]
        pass xs = do
            ref <- newIORef (0 :: Int)
            let r = ReporterM $ \rep -> case rep of
                    Systemd.CallSystemCtl (Systemd.DaemonReload _) call | started call -> modifyIORef' ref (+ 1)
                    _ -> pure ()
                started (Binary.CommandStart _) = True
                started (Binary.Requested _ call) = started call
                started _ = False
            reports <- runUpGathered (op "all" (deps [Quadlet.quadletContainer r ignoreTrack ignoreTrack x | x <- xs]) $ \x -> x{ref = mkRef "all" ()})
            reloads <- readIORef ref
            step (show reloads <> " reload(s); " <> show [(act.shorthand, e) | UpDown.Failed act e <- reports])
            pure (reports, reloads)
        ofContainers reports = [e | rep <- reports, Just e <- [event rep]]
        event :: UpDown.Report Extension -> Maybe String
        event rep = case rep of
            UpDown.Eval act | act.extension.ref `elem` refs -> Just "begun"
            UpDown.Done act | act.extension.ref `elem` refs -> Just "done"
            UpDown.Failed act _ | act.extension.ref `elem` refs -> Just "failed"
            _ -> Nothing
        invocations = traverse (`showProperty` "InvocationID") [a, b, c]
    step "three new ones, the second exits after a second"
    (first, reloads) <- pass [a, dying, c]
    assertEqual "reloads" 1 reloads
    assertEqual "" ["begun", "begun", "begun", "failed", "done", "done"] (ofContainers first)
    assertEqual "the one that failed" [mkRef "systemd-unit" (Quadlet.serviceTarget b)] [act.extension.ref | UpDown.Failed act _ <- first]
    assertEqual "" ["active", "active"] =<< traverse (`showProperty` "ActiveState") [a, c]
    i1 <- invocations
    step "it is mended: one reload, the others are left alone"
    (second, reloads2) <- pass [a, b, c]
    assertUp second
    assertEqual "reloads" 1 reloads2
    i2 <- invocations
    assertEqual "restarted" [False, True, False] (zipWith (/=) i1 i2)
    step "nothing changed"
    (third, reloads3) <- pass [a, b, c]
    assertEqual "" ([], 0) (ofContainers third, reloads3)
    step "one stopped by somebody: started without a reload"
    void (readProcessWithExitCode "systemctl" ["--user", "stop", Text.unpack (Quadlet.serviceTarget a)] "")
    (fourth, reloads4) <- pass [a, b, c]
    assertUp fourth
    assertEqual "" (["begun", "done"], 0) (ofContainers fourth, reloads4)
    step "one changed, applied alone: its new command runs"
    (fifth, reloads5) <- pass [moved]
    assertUp fifth
    assertEqual "" (["begun", "done"], 1) (ofContainers fifth, reloads5)
    assertEqual "" (Just "[sleep 1000]") =<< podmanInspect moved "{{.Config.Cmd}}"

restarts :: (String -> IO ()) -> Quadlet.Container -> IO ()
restarts step c0 = withTempDir $ \dir -> withLocalTag $ \alias -> do
    let envFile = dir </> "env"
        c = c0{Quadlet.containerEnvFile = Just envFile}
    writeFile envFile "SALMON_QUADLET_TEST=one\n"

    step "first up"
    assertUp =<< runUpCapturing (node c)
    assertEqual "the env file was not handed to the container" "one" =<< containerEnv c
    (i1, k1) <- identity c

    step "unchanged up"
    again <- runUpCapturing (node c)
    assertUp again
    assertEqual "an unchanged declaration was applied" 0 (count isEval again)
    assertEqual "an unchanged declaration restarted it" (i1, k1) =<< identity c

    step "changed env file"
    writeFile envFile "SALMON_QUADLET_TEST=two\n"
    envChanged <- runUpCapturing (node c)
    assertUp envChanged
    assertEqual "a changed env file was not applied" 1 (count isEval envChanged)
    (i2, k2) <- identity c
    assertBool "a changed env file did not restart the service" (i2 /= i1)
    assertBool "a changed env file left the old container" (k2 /= k1)
    assertEqual "the restarted container has the old env" "two" =<< containerEnv c

    step "changed image reference"
    let moved = c{Quadlet.containerImage = alias}
    imageChanged <- runUpCapturing (node moved)
    assertUp imageChanged
    assertEqual "a changed image was not applied" 1 (count isEval imageChanged)
    (i3, k3) <- identity moved
    assertBool "a changed image did not restart the service" (i3 /= i2)
    assertBool "a changed image left the old container" (k3 /= k2)
    assertEqual "the container does not run the new reference" alias =<< containerImage moved

    step "unchanged up after the changes"
    settled <- runUpCapturing (node moved)
    assertUp settled
    assertEqual "an unchanged declaration was applied" 0 (count isEval settled)
    assertEqual "an unchanged declaration restarted it" (i3, k3) =<< identity moved

    step "down"
    down <- runDownCapturing (node moved)
    assertBool ("down failed: " <> show (failures down)) (null (failures down))
    stillRunning <- containerRunning moved
    assertBool "the container is still there" (not stillRunning)
  where
    -- the second reference the image change needs: a local tag of the same
    -- image, so the case needs nothing from a registry
    withLocalTag :: (Text -> IO a) -> IO a
    withLocalTag act = do
        let alias = "localhost/" <> Podman.getContainerName c0.containerName <> ":moved"
        (code, _, err) <- readProcessWithExitCode "podman" ["tag", Text.unpack image, Text.unpack alias] ""
        unless (code == ExitSuccess) $ assertFailure ("podman tag failed: " <> err)
        -- `podman untag IMAGE` with no name removes /every/ name the image
        -- has, the shared one included: name the alias twice, as the image
        -- and as the one name to remove
        act alias `finally` void (readProcessWithExitCode "podman" ["untag", Text.unpack alias, Text.unpack alias] "")

    identity c = (,) <$> showProperty c "InvocationID" <*> containerId c

{- | What an interrupted pass leaves behind: both quadlet files rewritten, and
a @daemon-reload@ run on behalf of one of them. systemd then reads
@NeedDaemonReload=no@ for /both/ units, and only the running container can
say that the second one was never restarted.
-}
sharedReload :: (String -> IO ()) -> Quadlet.Container -> Quadlet.Container -> IO ()
sharedReload step a0 b0 = do
    step "both up"
    assertUp =<< runUpCapturing (node a0)
    assertUp =<< runUpCapturing (node b0)
    invocation <- showProperty b0 "InvocationID"
    container <- containerId b0

    step "both files changed, one daemon-reload, neither service restarted"
    let a = a0{Quadlet.containerDescription = "changed (a)"}
        b = b0{Quadlet.containerDescription = "changed (b)"}
    Text.writeFile (Quadlet.quadletPath a) =<< Quadlet.renderQuadlet a
    Text.writeFile (Quadlet.quadletPath b) =<< Quadlet.renderQuadlet b
    (code, _, err) <- readProcessWithExitCode "systemctl" ["--user", "daemon-reload"] ""
    unless (code == ExitSuccess) $ assertFailure ("daemon-reload failed: " <> err)
    assertEqual "systemd still remembers the file changed; the case is not the one it means to be" "no" =<< showProperty b "NeedDaemonReload"
    assertEqual "the service was restarted by the reload" invocation =<< showProperty b "InvocationID"

    step "the check"
    verdict <- Quadlet.checkContainer b
    case verdict of
        UpDown.Failure _ -> pure ()
        other -> assertFailure ("a quadlet whose service was never restarted reads " <> show other)

    step "up"
    reports <- runUpCapturing (node b)
    assertUp reports
    assertEqual "the changed quadlet was skipped" (1, 0) (count isEval reports, count isSkip reports)
    assertBool "the service was not restarted" . (/= invocation) =<< showProperty b "InvocationID"
    assertBool "the old container is still the one running" . (/= container) =<< containerId b
    assertEqual "the restarted service is not satisfied" UpDown.Success =<< Quadlet.checkContainer b

    step "down"
    forM_ [a, b] $ \c -> do
        down <- runDownCapturing (node c)
        assertBool ("down failed: " <> show (failures down)) (null (failures down))

{- | 'sharedReload' as it was met in a deployment, with the env file and not
the declaration as what changed: two quadlets whose env files are rotated,
the second with a predecessor (a migration, say) that fails. Its quadlet
file is rewritten all the same -- the predecessor is injected on the node,
beside the file, not declared in the track -- its service is blocked, and
the first quadlet's @up@ reloads the machine. systemd then has no memory
that the second file changed, the image is the one it was, and only the
running container's label says it was started with the previous env file.

The two quadlets of the failing pass are walked one after the other, the
blocked one first, so that the order the case depends on is not left to the
walk.
-}
rotatedEnv :: (String -> IO ()) -> Quadlet.Container -> Quadlet.Container -> IO ()
rotatedEnv step a0 b0 = withTempDir $ \dir -> do
    let envOf name = dir </> name
        a = a0{Quadlet.containerEnvFile = Just (envOf "a.env")}
        b = b0{Quadlet.containerEnvFile = Just (envOf "b.env")}
        rotate value = forM_ ["a.env", "b.env"] $ \name -> writeFile (envOf name) ("SALMON_QUADLET_TEST=" <> value <> "\n")
    failing <- newIORef False
    let predecessor =
            op "quadlet-test-predecessor" nodeps $ \actions ->
                actions
                    { ref = mkRef "quadlet-test-predecessor" (Podman.getContainerName b.containerName)
                    , up = do
                        broken <- readIORef failing
                        when broken (throwIO (userError "the predecessor fails"))
                    }
        nodeB = node b `inject` predecessor

    step "both up"
    rotate "one"
    assertUp =<< runUpCapturing (node a)
    assertUp =<< runUpCapturing nodeB
    assertEqual "" "one" =<< containerEnv b
    invocation <- showProperty b "InvocationID"
    container <- containerId b

    step "both env files rotated; b's predecessor fails, a is brought up"
    rotate "two"
    writeIORef failing True
    blocked <- runUpCapturing nodeB
    assertEqual "the predecessor is not what failed" ["quadlet-test-predecessor"] [act.shorthand | UpDown.Failed act _ <- blocked]
    assertEqual "b's service was not blocked" 1 (length [() | UpDown.Blocked act <- blocked, act.shorthand == "podman-quadlet"])
    rotated <- Quadlet.renderQuadlet b
    assertEqual "b's quadlet was not rewritten; the case is not the one it means to be" rotated =<< Text.readFile (Quadlet.quadletPath b)
    assertUp =<< runUpCapturing (node a)
    assertEqual "" "two" =<< containerEnv a
    assertEqual "systemd still remembers b's file changed; the case is not the one it means to be" "no" =<< showProperty b "NeedDaemonReload"
    assertEqual "b was restarted by a's pass" invocation =<< showProperty b "InvocationID"
    assertEqual "" "one" =<< containerEnv b

    step "the check"
    verdict <- Quadlet.checkContainer b
    case verdict of
        UpDown.Failure _ -> pure ()
        other -> assertFailure ("a container still running on the previous env file reads " <> show other)

    step "the next pass, nothing failing"
    writeIORef failing False
    reports <- runUpCapturing nodeB
    assertUp reports
    assertEqual "b was skipped" (1, 0) (count isEval reports, count isSkip reports)
    assertBool "b's service was not restarted" . (/= invocation) =<< showProperty b "InvocationID"
    assertBool "b's old container is still the one running" . (/= container) =<< containerId b
    assertEqual "b still presents the previous env file" "two" =<< containerEnv b

    step "and then it is left alone"
    settled <- runUpCapturing nodeB
    assertUp settled
    assertEqual "a settled quadlet was applied again" (0, 1) (count isEval settled, count isSkip settled)

    step "down"
    forM_ [a, b] $ \c -> do
        down <- runDownCapturing (node c)
        assertBool ("down failed: " <> show (failures down)) (null (failures down))

{- | What an upgrade meets: a service running from a quadlet whose trailing
comment is a plain hash of its env file and whose label was made from it.
The file has to be rewritten (that hash is what must go) and the service has
no reason to restart: it runs this declaration with this env file.

The old file is spelled here as it was written then, from
'Quadlet.renderContainer' and 'Systemd.withWatchedFingerprint'.
-}
keying :: (String -> IO ()) -> Quadlet.Container -> IO ()
keying step c0 = withTempDir $ \dir -> do
    let envFile = dir </> "env"
        c = c0{Quadlet.containerEnvFile = Just envFile}
        labelled fingerprint = "Label=" <> Quadlet.quadletLabel <> "=" <> fingerprint
        identity = (,) <$> showProperty c "InvocationID" <*> containerId c
        label = podmanInspect c ("{{index .Config.Labels \"" <> Text.unpack Quadlet.quadletLabel <> "\"}}")
    writeFile envFile "SALMON_QUADLET_TEST=one\n"

    step "a service started from a quadlet written before the key"
    unkeyed <- Quadlet.unkeyedFingerprint c
    plain <- Text.strip <$> Systemd.withWatchedFingerprint [envFile] ""
    let old =
            Text.unlines $
                concat
                    [ [labelled unkeyed | "EnvironmentFile=" `Text.isPrefixOf` l] <> [l]
                    | l <- Text.lines (Quadlet.renderContainer c)
                    ]
                    <> [plain]
        target = Text.unpack (Quadlet.serviceTarget c)
    Text.writeFile (Quadlet.quadletPath c) old
    (reloaded, _, reloadErr) <- readProcessWithExitCode "systemctl" ["--user", "daemon-reload"] ""
    unless (reloaded == ExitSuccess) $ assertFailure ("daemon-reload failed: " <> reloadErr)
    (started, _, startErr) <- readProcessWithExitCode "systemctl" ["--user", "start", target] ""
    unless (started == ExitSuccess) $ assertFailure ("the old quadlet did not start: " <> startErr)
    assertEqual "" "one" =<< containerEnv c
    assertEqual "the container does not carry the old label" (Just unkeyed) =<< label
    before <- identity

    step "the pass that keys the digest"
    reports <- runUpCapturing (node c)
    assertUp reports
    assertEqual "the rewritten quadlet was not reloaded" 1 (count isEval reports)
    assertEqual "the service was restarted, or its container replaced" before =<< identity
    written <- Text.readFile (Quadlet.quadletPath c)
    declared <- Quadlet.quadletFingerprint c
    assertBool "the keyed fingerprint is the old one" (declared /= unkeyed)
    assertEqual "the file is not the keyed one" written =<< Quadlet.renderQuadlet c
    assertBool "the plain hash is still in the file" (not (plain `Text.isInfixOf` written))
    assertBool "the old label is still in the file" (not (unkeyed `Text.isInfixOf` written))
    execStart <- showProperty c "ExecStart"
    assertBool "the generated unit was not made from the keyed file" ((Quadlet.quadletLabel <> "=" <> declared) `Text.isInfixOf` execStart)
    assertBool "the generated unit still carries the old label" (not (unkeyed `Text.isInfixOf` execStart))
    assertEqual "" "no" =<< showProperty c "NeedDaemonReload"
    assertEqual "the adopted container is not satisfied" UpDown.Success =<< Quadlet.checkContainer c

    step "and then it is left alone"
    settled <- runUpCapturing (node c)
    assertUp settled
    assertEqual "a settled quadlet was applied again" (0, 1) (count isEval settled, count isSkip settled)
    assertEqual "a settled quadlet was restarted" before =<< identity

    step "a rotated env file still restarts it"
    writeFile envFile "SALMON_QUADLET_TEST=two\n"
    rotated <- runUpCapturing (node c)
    assertUp rotated
    assertEqual "a changed env file was not applied" 1 (count isEval rotated)
    after <- identity
    assertBool "a changed env file did not restart the service" (fst after /= fst before)
    assertBool "a changed env file left the old container" (snd after /= snd before)
    assertEqual "" "two" =<< containerEnv c
    now <- Quadlet.quadletFingerprint c
    assertEqual "the restarted container does not carry the keyed label" (Just now) =<< label

    step "down"
    down <- runDownCapturing (node c)
    assertBool ("down failed: " <> show (failures down)) (null (failures down))
    stillRunning <- containerRunning c
    assertBool "the container is still there" (not stillRunning)

{- | A healthy container re-declared onto an image no registry will hand
over. Left to the service's start, the pull came after the stop and the
restart took the container down; the pull is a node ahead of the file now,
so the pass fails there and nothing that was running or written changes.

The reference is on a port of this machine nothing listens on, so the pull
is refused at once and reaches nothing outside.
-}
unpullable :: (String -> IO ()) -> Quadlet.Container -> IO ()
unpullable step c = do
    step "first up"
    assertUp =<< runUpCapturing (node c)
    before <- identity
    written <- Text.readFile (Quadlet.quadletPath c)

    step "up onto an image that cannot be pulled"
    let moved = c{Quadlet.containerImage = "localhost:1/salmon-quadlet-test/unpullable:v1"}
    reports <- runUpCapturing (node moved)
    assertEqual
        "the pull is not what failed"
        ["podman-quadlet-image"]
        [act.shorthand | UpDown.Failed act _ <- reports]
    assertEqual "the quadlet node was not blocked" 1 (length [() | UpDown.Blocked act <- reports, act.shorthand == "podman-quadlet"])
    assertEqual "the quadlet node was applied" 0 (count isEval reports)
    assertEqual "the quadlet file was rewritten" written =<< Text.readFile (Quadlet.quadletPath c)
    assertEqual "the service is not running any more" "active" =<< showProperty c "ActiveState"
    assertEqual "the service was restarted, or its container replaced" before =<< identity
    assertEqual "systemd was told the unit changed" "no" =<< showProperty c "NeedDaemonReload"

    step "the previous declaration is still satisfied"
    again <- runUpCapturing (node c)
    assertUp again
    assertEqual "the previous declaration was applied again" 0 (count isEval again)
    assertEqual "the previous declaration restarted it" before =<< identity

    step "down"
    down <- runDownCapturing (node c)
    assertBool ("down failed: " <> show (failures down)) (null (failures down))
    stillRunning <- containerRunning c
    assertBool "the container is still there" (not stillRunning)
  where
    identity = (,) <$> showProperty c "InvocationID" <*> containerId c

{- | A container /job/ that leaves a stamp, under 'Quadlet.completedQuadletJob':
nothing keeps its generated unit loaded, so the stamp is all that remembers
a successful run.
-}
completing :: (String -> IO ()) -> FilePath -> Quadlet.Container -> IO ()
completing step tmp c0 = do
    let stamp = tmp </> "stamp"
        jobOf command =
            c0
                { Quadlet.containerExec = ["/bin/sh", "-c", command]
                , Quadlet.containerLifetime = Quadlet.RunToCompletion
                , Quadlet.containerStamp = Just stamp
                }
        c = jobOf "exit 0"
        completed = Quadlet.completedQuadletJob silent ignoreTrack ignoreTrack
        ran = "systemd-job-completed"
        countOf :: (UpDown.Report Extension -> Maybe (Act Extension)) -> [UpDown.Report Extension] -> Int
        countOf which reports = length [() | Just act <- map which reports, act.shorthand == ran]
        verdict = Job.checkLastRun . Quadlet.containerCompletion

    step "first up runs it"
    reports <- runUpCapturing (completed c)
    assertUp reports
    assertEqual "the job was not run once" 1 (countOf isEval reports)
    assertBool "the run left no stamp" =<< doesFileExist stamp
    assertBool "the run left its running stamp" . not =<< doesFileExist (Job.stampRunning stamp)
    assertBool "the job's container outlived its run" . not =<< containerRunning c
    -- nothing refers to the generated unit, so systemd has forgotten the run
    assertEqual "" "" =<< showProperty c "ExecMainStartTimestamp"
    assertEqual "" Completed =<< verdict c
    firstRun <- getModificationTime stamp

    step "second up skips it"
    again <- runUpCapturing (completed c)
    assertUp again
    assertEqual "the job was not skipped" (1, 0) (countOf isSkip again, countOf isEval again)
    assertEqual "a completed job was run again" firstRun =<< getModificationTime stamp

    step "a changed declaration runs it again"
    let changed = jobOf "true"
    rerun <- runUpCapturing (completed changed)
    assertUp rerun
    assertEqual "the job was not run again" 1 (countOf isEval rerun)
    assertEqual "the changed job was not installed again" 1 (length [() | UpDown.Eval act <- rerun, act.shorthand == "podman-quadlet-job"])
    secondRun <- getModificationTime stamp
    assertBool "the stamp did not move" (secondRun > firstRun)
    assertEqual "" Completed =<< verdict changed

    step "a failing command fails the pass"
    let failing = jobOf "exit 3"
    failed <- runUpCapturing (completed failing)
    -- systemd unloaded the unit when its last run ended; were the job not
    -- installed again, this would run the previous command and succeed
    assertEqual "the changed job was not installed again" 1 (length [() | UpDown.Eval act <- failed, act.shorthand == "podman-quadlet-job"])
    assertEqual "the failed run was not a failed up" [ran] [act.shorthand | UpDown.Failed act _ <- failed]
    said <- verdict failing
    case said of
        Failure why -> assertBool (Text.unpack why) ("exit status 3" `Text.isInfixOf` why)
        other -> assertFailure ("a failed job reads as " <> show other)
    assertEqual "a failed run moved the stamp" secondRun =<< getModificationTime stamp

    step "also once systemd has forgotten the failure"
    void (readProcessWithExitCode "systemctl" ["--user", "reset-failed", Text.unpack (Quadlet.serviceTarget c)] "")
    forgotten <- verdict failing
    case forgotten of
        Failure _ -> pure ()
        other -> assertFailure ("the failure was forgotten with systemd's record of it: " <> show other)

    step "a run that succeeds clears it"
    fixed <- runUpCapturing (completed c)
    assertUp fixed
    assertEqual "" Completed =<< verdict c

    step "down"
    down <- runDownCapturing (completed c)
    assertBool ("down failed: " <> show (failures down)) (null (failures down))
    assertBool "the stamp is still there" . not =<< doesFileExist stamp
    assertBool "the quadlet file is still there" . not =<< doesFileExist (Quadlet.quadletPath c)
    assertEqual "" "not-found" =<< showProperty c "LoadState"

{- | 'Quadlet.containerKeepId' on a real rootless container: a process running
as the image's unprivileged uid (101, nginx's) writes into a bind this module
created, and the file is this user's on the host, where the default mapping
would have made it a subordinate uid's.

The data directory is under the case's temporary directory and holds nothing
but files of this user, so the harness removes it as it removes any other.
-}
keepingId :: (String -> IO ()) -> FilePath -> Quadlet.Container -> IO ()
keepingId step tmp c0 = do
    let dataDir = tmp </> "data"
        written = dataDir </> "who"
        c =
            c0
                { Quadlet.containerKeepId = Just (Quadlet.keepIdAs 101 101)
                , Quadlet.containerBinds = [Quadlet.bind dataDir "/data"]
                , Quadlet.containerExec = ["sh", "-c", "id -u > /data/who && exec sleep 600"]
                }
    me <- getRealUserID

    step "up"
    assertUp =<< runUpCapturing (node c)
    assertEqual "the generated service is not running" "active" =<< showProperty c "ActiveState"

    step "the host user lists and reads what the container wrote"
    awaitFile written
    entries <- listDirectory dataDir
    assertEqual "" ["who"] entries
    inside <- Text.strip <$> Text.readFile written
    assertEqual "the container's process did not run as the mapped uid" "101" inside
    owner <- fileOwner <$> getFileStatus written
    assertEqual "what the container wrote is not this user's on the host" me owner
    dirOwner <- fileOwner <$> getFileStatus dataDir
    assertEqual "the bind's directory changed hands" me dirOwner

    step "second up"
    again <- runUpCapturing (node c)
    assertUp again
    assertEqual "the second pass was not a skip" (1, 0) (count isSkip again, count isEval again)

    step "down"
    down <- runDownCapturing (node c)
    assertBool ("down failed: " <> show (failures down)) (null (failures down))
    kept <- doesFileExist written
    assertBool "down removed the container's data" kept
  where
    -- the unit is started once the container exists, which is before its
    -- command has run
    awaitFile :: FilePath -> IO ()
    awaitFile path = go (50 :: Int)
      where
        go 0 = assertFailure ("the container never wrote " <> path)
        go n = do
            there <- doesFileExist path
            size <- if there then fileSize <$> getFileStatus path else pure 0
            unless (size > 0) (threadDelay 200000 >> go (n - 1))

{- | The tunnel kit's shape ("SreBox.TunnelSidecar") with a stand-in for the
kit: 'TunnelSidecar.kitContainer' for the service, with the service's own
image running @sleep@ in place of the kit, whose image is not built here, and
hardened as the kit is by default ('TunnelSidecar.sidecarHardened'). What
is asserted is the podman and systemd half: the sidecar reaches the service on
@127.0.0.1@ with nothing published, the files are bound read-only, a key
/rotated/ (a new file put in place, so a new inode the running bind does not
see) restarts the sidecar and not the service, and a restart of the service by
salmon restarts the sidecar into the new namespace (@PartOf=@).
-}
sidecarOf :: (String -> IO ()) -> FilePath -> Quadlet.Container -> Quadlet.Container -> IO ()
sidecarOf step tmp service fresh = withSidecarTag $ \sidecarImage -> do
    let joinFile = tmp </> "join.json"
        keyFile = tmp </> "private.key"
        kit =
            (TunnelSidecar.sidecar service image joinFile keyFile){TunnelSidecar.sidecarName = fresh.containerName}
        side =
            (TunnelSidecar.kitContainer service kit)
                { Quadlet.containerImage = sidecarImage
                , Quadlet.containerExec = ["sleep", "600"]
                , Quadlet.containerRestart = Quadlet.RestartNo
                }
        graph svc = Quadlet.quadletContainer silent ignoreTrack (TunnelSidecar.withService (node svc) ignoreTrack) side{Quadlet.containerNetworkOf = Just svc.containerName}
        identity c = (,) <$> showProperty c "InvocationID" <*> containerId c
        inside cmd = do
            (code, out, err) <- readProcessWithExitCode "podman" (["exec", Text.unpack (Podman.getContainerName side.containerName)] <> cmd) ""
            unless (code == ExitSuccess) $ assertFailure (unwords cmd <> " in the sidecar failed: " <> err)
            pure (Text.pack out)
        page = do
            got <- inside ["wget", "-qO-", "http://127.0.0.1:80/"]
            assertBool ("the sidecar did not get the service's page: " <> Text.unpack got) ("nginx" `Text.isInfixOf` got)
        awaitChange :: Int -> (Text, Text) -> IO (Text, Text)
        awaitChange n old = do
            active <- showProperty side "ActiveState"
            running <- containerRunning side
            now <- if active == "active" && running then identity side else pure old
            if now /= old || n <= 0 then pure now else threadDelay 200000 >> awaitChange (n - 1) old
        -- what kit-issue's rotation does: a new file put in place
        rotate bytes = do
            writeFile (keyFile <> ".new") bytes
            renameFile (keyFile <> ".new") keyFile
    writeFile joinFile "{\"version\":1}\n"
    writeFile keyFile "first-key\n"
    assertEqual "" [] (Quadlet.containerProblems side)

    step "up: the service, then the sidecar in its namespace"
    assertUp =<< runUpCapturing (graph service)
    assertEqual "" "active" =<< showProperty service "ActiveState"
    assertEqual "" "active" =<< showProperty side "ActiveState"
    page
    assertEqual "the key is not bound" "first-key\n" =<< inside ["cat", TunnelSidecar.kitKeyGuestPath]
    (code, _, _) <- readProcessWithExitCode "podman" ["exec", Text.unpack (Podman.getContainerName side.containerName), "sh", "-c", "echo x > " <> TunnelSidecar.kitKeyGuestPath] ""
    assertBool "the key is writable from the sidecar" (code /= ExitSuccess)
    s1 <- identity service
    k1 <- identity side

    step "second up"
    again <- runUpCapturing (graph service)
    assertUp again
    assertEqual "the second pass applied something" [] [(act.shorthand, act.extension.help) | UpDown.Eval act <- again, act.shorthand /= "podman-quadlet-dir"]
    assertEqual "" s1 =<< identity service
    assertEqual "" k1 =<< identity side

    step "a rotated key restarts the sidecar, not the service"
    rotate "second-key\n"
    rotated <- runUpCapturing (graph service)
    assertUp rotated
    assertEqual "the service was restarted" s1 =<< identity service
    k2 <- identity side
    assertBool "the sidecar was not restarted" (k2 /= k1)
    assertEqual "the sidecar reads the old key" "second-key\n" =<< inside ["cat", TunnelSidecar.kitKeyGuestPath]
    page

    step "a restarted service restarts the sidecar into its new namespace"
    let moved = service{Quadlet.containerDescription = "moved (salmon test)"}
    restarted <- runUpCapturing (graph moved)
    assertUp restarted
    s3 <- identity moved
    assertBool "the service was not restarted" (s3 /= s1)
    -- systemctl waits for the service's job; the sidecar's is in the same
    -- transaction and may still be under way
    k3 <- awaitChange 50 k2
    assertBool "the sidecar was not restarted with the service" (k3 /= k2)
    assertEqual "" "active" =<< showProperty side "ActiveState"
    page
    settled <- runUpCapturing (graph moved)
    assertUp settled
    assertEqual "the pass after the restart applied something" [] [(act.shorthand, act.extension.help) | UpDown.Eval act <- settled, act.shorthand /= "podman-quadlet-dir"]

    step "down"
    down <- runDownCapturing (graph moved)
    assertBool ("down failed: " <> show (failures down)) (null (failures down))
    containerRunning side >>= assertBool "the sidecar is still there" . not
    containerRunning moved >>= assertBool "the service is still there" . not
  where
    -- the sidecar's image under a name of its own: the image node is keyed
    -- on the reference, so one reference for both would be one node, which
    -- the sidecar's track (holding the service) would put under the service
    -- and above it at once, a cycle (a real kit's image is another anyway)
    withSidecarTag :: (Text -> IO a) -> IO a
    withSidecarTag act = do
        let alias = "localhost/" <> Podman.getContainerName fresh.containerName <> ":sidecar"
        (code, _, err) <- readProcessWithExitCode "podman" ["tag", Text.unpack image, Text.unpack alias] ""
        unless (code == ExitSuccess) $ assertFailure ("podman tag failed: " <> err)
        act alias `finally` void (readProcessWithExitCode "podman" ["untag", Text.unpack alias, Text.unpack alias] "")

-------------------------------------------------------------------------------

node :: Quadlet.Container -> Op
node = Quadlet.quadletContainer silent ignoreTrack ignoreTrack

assertUp :: [UpDown.Report Extension] -> IO ()
assertUp reports = do
    assertBool ("up failed: " <> show (failures reports)) (null (failures reports))
    assertEqual "nothing was blocked" 0 (length [() | UpDown.Blocked _ <- reports])

failures :: [UpDown.Report Extension] -> [String]
failures reports = [Text.unpack act.shorthand <> ": " <> show e | UpDown.Failed act e <- reports]

-- | How many reports about the quadlet node itself match.
count :: (UpDown.Report Extension -> Maybe (Act Extension)) -> [UpDown.Report Extension] -> Int
count which reports = length [() | Just act <- map which reports, act.shorthand == "podman-quadlet"]

isEval, isSkip :: UpDown.Report Extension -> Maybe (Act Extension)
isEval (UpDown.Eval act) = Just act
isEval _ = Nothing
isSkip (UpDown.Skip act) = Just act
isSkip _ = Nothing

-------------------------------------------------------------------------------

showProperty :: Quadlet.Container -> String -> IO Text
showProperty c property = do
    (_, out, _) <-
        readProcessWithExitCode
            "systemctl"
            ["--user", "show", Text.unpack (Quadlet.serviceTarget c), "--property=" <> property, "--value"]
            ""
    pure (Text.strip (Text.pack out))

podmanInspect :: Quadlet.Container -> String -> IO (Maybe Text)
podmanInspect c format = do
    (code, out, _) <-
        readProcessWithExitCode
            "podman"
            ["container", "inspect", "--format", format, Text.unpack (Podman.getContainerName c.containerName)]
            ""
    pure $ case code of
        ExitSuccess -> Just (Text.strip (Text.pack out))
        ExitFailure _ -> Nothing

containerRunning :: Quadlet.Container -> IO Bool
containerRunning c = (== Just "true") <$> podmanInspect c "{{.State.Running}}"

containerId :: Quadlet.Container -> IO Text
containerId c = maybe (assertFailure "no container to inspect") pure =<< podmanInspect c "{{.Id}}"

containerImage :: Quadlet.Container -> IO Text
containerImage c = maybe (assertFailure "no container to inspect") pure =<< podmanInspect c "{{.ImageName}}"

containerEnv :: Quadlet.Container -> IO Text
containerEnv c = do
    (code, out, err) <-
        readProcessWithExitCode
            "podman"
            ["exec", Text.unpack (Podman.getContainerName c.containerName), "printenv", "SALMON_QUADLET_TEST"]
            ""
    case code of
        ExitSuccess -> pure (Text.strip (Text.pack out))
        ExitFailure _ -> assertFailure ("printenv in the container failed: " <> err)

-------------------------------------------------------------------------------

userGenerator :: FilePath
userGenerator = "/usr/lib/systemd/user-generators/podman-user-generator"

{- | Runs the action with the user's quadlet directory, or skips loudly when
something it needs is missing. Creates the directory (and its parents under
@~\/.config@) if it is not there, and removes what it created again if it is
empty afterwards, along with the key of the watched files' digest if a case
made it.
-}
withUserQuadlets :: (FilePath -> IO ()) -> IO ()
withUserQuadlets act = do
    uid <- getRealUserID
    podman <- findExecutable "podman"
    generator <- doesFileExist userGenerator
    (managerCode, managerOut, _) <- readProcessWithExitCode "systemctl" ["--user", "is-system-running"] ""
    let manager = managerCode == ExitSuccess || Text.strip (Text.pack managerOut) `elem` ["degraded", "starting"]
    (imageCode, _, _) <-
        if podman == Nothing
            then pure (ExitFailure 1, "", "")
            else readProcessWithExitCode "podman" ["image", "exists", Text.unpack image] ""
    case () of
        _
            | uid == 0 -> skip "running as root; this test is the user-scope one"
            | podman == Nothing -> skip "`podman` not found on PATH"
            | not generator -> skip ("no " <> userGenerator <> "; podman's quadlet user generator is not installed")
            | not manager -> skip "no `systemd --user` manager is answering"
            | imageCode /= ExitSuccess -> skip (Text.unpack image <> " is not on this machine (`podman pull " <> Text.unpack image <> "` to run this test)")
            | otherwise -> do
                dir <- getXdgDirectory XdgConfig ("containers" </> "systemd")
                created <- missingAncestors dir
                createDirectoryIfMissing True dir
                -- the key of the watched files' digest is the directory's and
                -- outlives every `down`: one made here is removed here
                let key = Quadlet.watchKeyPath (Quadlet.container (Podman.ContainerName "any") image){Quadlet.containerUnitDir = dir}
                keyed <- doesFileExist key
                act dir `finally` do
                    unless keyed $ do
                        made <- doesFileExist key
                        when made (removeFile key)
                    mapM_ removeIfEmpty created
  where
    skip why = hPutStrLn stderr ("SKIPPED: " <> why <> "; the quadlet node was not run against a real systemd")

    -- the directories `createDirectoryIfMissing` is about to make, deepest first
    missingAncestors :: FilePath -> IO [FilePath]
    missingAncestors dir = do
        exists <- doesDirectoryExist dir
        if exists
            then pure []
            else do
                parents <- missingAncestors (parentOf dir)
                pure (dir : parents)

    parentOf :: FilePath -> FilePath
    parentOf = reverse . drop 1 . dropWhile (/= '/') . reverse

    removeIfEmpty :: FilePath -> IO ()
    removeIfEmpty dir = do
        exists <- doesDirectoryExist dir
        when exists $ do
            entries <- listDirectory dir
            when (null entries) (removeDirectory dir)

{- | A container under a name nothing real has, and a cleanup that does not
trust the node's own @down@: stop the unit, remove the file, reload, remove the
container.
-}
withFreshContainer :: FilePath -> (Quadlet.Container -> IO a) -> IO a
withFreshContainer unitDir act = bracket fresh cleanup act
  where
    fresh = do
        -- wall clock, CPU time and pid: two runs, or two cases of one run,
        -- never share a name
        now <- getPOSIXTime
        cpu <- getCPUTime
        pid <- getProcessID
        let suffix = showHex (floor (now * 1000000) :: Integer) "" <> "-" <> showHex (cpu `mod` 0xffffff) "" <> "-" <> show pid
            name = Podman.ContainerName (Text.pack ("salmon-quadlet-test-" <> suffix))
        pure
            (Quadlet.container name image)
                { Quadlet.containerScope = Systemd.User
                , Quadlet.containerUnitDir = unitDir
                , Quadlet.containerWantedBy = Nothing
                , Quadlet.containerRestart = Quadlet.RestartNo
                }
    cleanup c = do
        let name = Text.unpack (Podman.getContainerName c.containerName)
            quiet cmd args = void (readProcessWithExitCode cmd args "")
        quiet "systemctl" ["--user", "stop", Text.unpack (Quadlet.serviceTarget c)]
        present <- doesFileExist (Quadlet.quadletPath c)
        when present (removeFile (Quadlet.quadletPath c))
        quiet "systemctl" ["--user", "daemon-reload"]
        quiet "systemctl" ["--user", "reset-failed", Text.unpack (Quadlet.serviceTarget c)]
        quiet "podman" ["rm", "--force", "--ignore", name]
