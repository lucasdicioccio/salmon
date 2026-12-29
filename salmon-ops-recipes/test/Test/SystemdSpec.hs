{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "Salmon.Builtin.Nodes.Systemd"'s @check@.

'Systemd.checkService' is a @systemctl show@ away from being untestable
without a systemd, so the decision it draws from that output is split out as
'Systemd.interpretShow' and asserted here. What is /not/ here is that
@systemctl@ prints what these cases assume — the Layer 3 tiers
(@Test.QemuSmokeSpec@, @Test.PostgresReplicationSpec@) run real units on a
real init and are what actually exercise the shelling-out.

The interesting cases are the two that are not "is it running": a unit whose
file changed since systemd loaded it, and a unit part-way through a
transition. Both were what made this node worth giving a check at all.

'unitDirTests' is about the unit file's directory: a real @upTree@\/@downTree@
of the unit file in a temporary directory (no systemd), graph shape, and
QuickCheck properties that the file node renders what it rendered before.
-}
module Test.SystemdSpec (tests, userTests, startLimitPathTests, authoredServiceNotes, withUserUnits, withFreshServicesNamed) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, finally, try)
import Control.Monad (forM_, void, when)
import Data.Bits ((.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (intercalate, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Numeric (showHex)
import System.Directory (XdgDirectory (XdgConfig), createDirectoryIfMissing, createFileLink, doesDirectoryExist, doesFileExist, getSymbolicLinkTarget, getXdgDirectory, removeDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, readFile', stderr)
import System.Posix.Process (getProcessID)
import System.Posix.User (getRealUserID)
import System.Process (readProcessWithExitCode)
import System.Process.ListLike (CmdSpec (..), CreateProcess (..))
import System.Posix.Files (fileMode, getFileStatus, setFileMode, statusChangeTimeHiRes)
import Test.QuickCheck (Gen, choose, counterexample, elements, forAll, ioProperty, listOf, listOf1, (.&&.), (===), (==>))
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase, testCaseSteps)
import Test.Tasty.QuickCheck (testProperty)
import Test.Harness (askUserManager, runDown, runDownCapturing, runUp, runUpCapturing, runUpGathered, withTempDir)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Command (..))
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.Systemd.Job as Job
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter, ReporterM (..), silent)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Systemd"
        [ testCase "a running, enabled, loaded unit is satisfied" runningIsSuccess
        , testCase "a stopped or failed unit needs bringing up" stoppedIsFailure
        , testCase "a unit whose file changed needs bringing up, running or not" staleFileIsFailure
        , testCase "a unit in transition is Unknown, not Failure" transitionIsUnknown
        , testCase "a running but disabled unit is not satisfied" disabledIsFailure
        , testCase "a unit systemd has never heard of is not satisfied" unknownUnitIsFailure
        , testCase "properties are read by name, not by position" orderIndependent
        , testGroup "a restart refused for the start limit (restartPastStartLimit)" startLimitShapeTests
        , testCase "reset-failed, scoped (run by an authored service's up after a restart refused for the start limit)" $ do
            let argv c = case cmdspec (prepare Systemd.callSystemctl c) of
                    RawCommand x xs -> Just (x : xs)
                    _ -> Nothing
            assertEqual "" (Just ["systemctl", "reset-failed", "a.service"]) (argv (Systemd.ResetFailed Systemd.System "a.service"))
            assertEqual "" (Just ["systemctl", "--user", "reset-failed", "a.service"]) (argv (Systemd.ResetFailed Systemd.User "a.service"))
        , testGroup "the other restart paths past the start limit render as before (feature 1bec4981)" startLimitRenderTests
        , testGroup "watched config files" watchedTests
        , testGroup "the watched files' keyed digest" keyedTests
        , testGroup "the unit directory" unitDirTests
        , testGroup "restarting a unit a package owns when a file it reads changed" restartWatchingTests
        , testGroup "systemdServiceWatchingFresh: no lag, and no sibling's reload hides a change" freshTests
        , testGroup "disablingOnDown: run down removes the enable link" disablingTests
        , testGroup "the default down of every authored service (feature 1760ba6f)" defaultDownTests
        ]

{- | The unit file stands on a 'Systemd.unitDirectory', not on
'FS.dir': the directory holds every other unit on the machine, and
'FS.dir''s @down@ refuses a non-empty directory, so tearing one service down
among several reported the directory @Failed@ (and blocked whatever stood
under it). The teardown cases run real file IO in a temporary directory and
stop at the unit file: the service node's own @down@ is @systemctl stop@,
which is not run here.
-}
unitDirTests :: [TestTree]
unitDirTests =
    [ testCase "tearing down one unit file among several is clean and leaves the others" $ withTempDir $ \dir -> do
        let other = dir </> "other.service"
            cfg = service dir "mine.service"
        writeFile other "[Unit]\nDescription=not ours\n"
        upOk <- runUp (Systemd.unitFileNode [] cfg)
        assertBool "up failed" upOk
        assertBool "the unit file was not written" =<< doesFileExist (dir </> "mine.service")
        reports <- runDownCapturing (Systemd.unitFileNode [] cfg)
        assertEqual "failed or blocked nodes" [] [shorthandOf rep | rep <- reports, isBad rep]
        assertBool "our unit file is still there" . not =<< doesFileExist (dir </> "mine.service")
        assertBool "another unit was removed" =<< doesFileExist other
        assertBool "the shared directory was removed" =<< doesDirectoryExist dir
        downAgain <- runDown (Systemd.unitFileNode [] cfg)
        assertBool "a second down is not clean" downAgain
    , testCase "the same file over Filesystem.dir is the shape that failed" $ withTempDir $ \dir -> do
        -- pins why the predecessor was swapped: this is what systemdService
        -- declared before, and its teardown is not clean.
        let other = dir </> "other.service"
            plain = FS.filecontents (FS.FileContents (dir </> "mine.service") ("[Unit]\n" :: Text))
        writeFile other "[Unit]\nDescription=not ours\n"
        _ <- runUp plain
        reports <- runDownCapturing plain
        assertEqual "" ["directory"] [shorthandOf rep | rep <- reports, isBad rep]
    , testCase "a service's graph has a unit directory and no plain directory" $ do
        let dag = Dag.foldDag Dag.sameRepresentative (evalDeps (serviceNode (service "/etc/systemd/system" "a.service")))
        assertEqual "" ["file-contents", "systemd-service", "systemd-unit-dir"] (sort [act.shorthand | act <- Map.elems (Dag.dagNodes dag)])
    , testCase "a service and a job in one directory share it without a conflict" $ do
        let both = op "both" (deps [serviceNode (service Job.systemUnitDir "a.service"), Job.jobService silent ignoreTrack ignoreTrack (Job.job "b" ["/bin/true"])]) id
            dag = Dag.foldDag Dag.sameRepresentative (evalDeps both)
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        assertEqual "" 1 (length [() | act <- Map.elems (Dag.dagNodes dag), act.shorthand == "systemd-unit-dir"])
    , testProperty "the unit file renders what filecontents rendered" $
        forAll genService $ \(d, name) ->
            let cfg = service d name
                plain = FS.filecontents (FS.FileContents (d </> Text.unpack name) (Systemd.render_config cfg))
             in describe (Systemd.unitFileNode [] cfg) === describe plain
    , testProperty "the unit file stands on exactly one systemd-unit-dir, keyed on its directory" $
        forAll genService $ \(d, name) ->
            let preds = [fmap describe' (opAct o) | o <- predecessorsOf (Systemd.unitFileNode [] (service d name))]
             in preds === [Just ("systemd-unit-dir", mkRef "systemd-unit-dir" d)]
    , testProperty "any number of services in one directory share one directory node" $
        forAll genServices $ \(d, names) ->
            let root = op "all" (deps [serviceNode (service d n) | n <- names]) id
                dag = Dag.foldDag Dag.sameRepresentative (evalDeps root)
                dirs = [() | act <- Map.elems (Dag.dagNodes dag), act.shorthand == "systemd-unit-dir"]
             in counterexample (show names) (length dirs === 1 .&&. length (Dag.dagConflicts dag) === 0)
    ]
  where
    serviceNode :: Systemd.Config -> Op
    serviceNode = Systemd.systemdService silent ignoreTrack ignoreTrack

    describe :: Op -> Maybe (Text, Ref, Text, [Text])
    describe o = fmap (\act -> (act.shorthand, act.extension.ref, act.extension.help, act.extension.notes)) (opAct o)

    describe' :: Act Extension -> (Text, Ref)
    describe' act = (act.shorthand, act.extension.ref)

    predecessorsOf :: Op -> [Op]
    predecessorsOf o = toList (runIdentity o.predecessors)

    shorthandOf :: UpDown.Report Extension -> Text
    shorthandOf rep = case rep of
        UpDown.Failed act _ -> act.shorthand
        UpDown.Blocked act -> act.shorthand
        _ -> ""

    isBad :: UpDown.Report Extension -> Bool
    isBad rep = case rep of
        UpDown.Failed _ _ -> True
        UpDown.Blocked _ -> True
        _ -> False

    genDir :: Gen FilePath
    genDir = ("/" <>) . intercalate "/" <$> listOf1 (listOf1 (elements "abcxyz-_."))

    genName :: Gen Text
    genName = (\s -> Text.pack s <> ".service") <$> listOf1 (elements "abcxyz0123-_@")

    genService :: Gen (FilePath, Text)
    genService = (,) <$> genDir <*> genName

    genServices :: Gen (FilePath, [Text])
    genServices = (,) <$> genDir <*> (nub <$> listOf1 genName)

service :: FilePath -> Text -> Systemd.Config
service d name =
    Systemd.Config Systemd.System d name unit svc install
  where
    unit = Systemd.Unit "a service" "network-online.target"
    svc = Systemd.Service Systemd.Simple "nobody" "nogroup" "0022" (Systemd.Start "/bin/true" []) Systemd.OnFailure Systemd.Process "/" Systemd.noHardening
    install = Systemd.Install "multi-user.target"

{- | A service's config file leaves no trace in anything systemd knows, so
'Systemd.systemdServiceWatching' folds it into the unit file, where
@NeedDaemonReload@ already notices changes. These are assertions about that
fold: same bytes, same unit; different bytes, different unit.
-}
watchedTests :: [TestTree]
watchedTests =
    [ testCase "a changed config changes the unit file" $ withTempDir $ \dir -> do
        let ini = dir </> "pgbouncer.ini"
        writeFile ini "[databases]\nx = host=a\n"
        before <- Systemd.withWatchedFingerprint [ini] unit
        writeFile ini "[databases]\nx = host=b\n"
        after <- Systemd.withWatchedFingerprint [ini] unit
        assertBool "the unit did not change with the config" (before /= after)
    , testCase "an unchanged config leaves the unit alone" $ withTempDir $ \dir -> do
        let ini = dir </> "pgbouncer.ini"
        writeFile ini "[databases]\nx = host=a\n"
        before <- Systemd.withWatchedFingerprint [ini] unit
        after <- Systemd.withWatchedFingerprint [ini] unit
        assertEqual "" before after
    , testCase "a config appearing later is a change" $ withTempDir $ \dir -> do
        let ini = dir </> "userlist.txt"
        missing <- Systemd.withWatchedFingerprint [ini] unit
        writeFile ini "\"u\" \"secret\"\n"
        present <- Systemd.withWatchedFingerprint [ini] unit
        assertBool "a file appearing went unnoticed" (missing /= present)
    , testCase "the watched files are framed, not concatenated" $ withTempDir $ \dir -> do
        let (a, b) = (dir </> "a", dir </> "b")
        writeFile a "xy" >> writeFile b "z"
        one <- Systemd.withWatchedFingerprint [a, b] unit
        writeFile a "x" >> writeFile b "yz"
        two <- Systemd.withWatchedFingerprint [a, b] unit
        assertBool "moving a byte between two files went unnoticed" (one /= two)
    , testCase "the unit text itself is kept, with the hash appended" $ withTempDir $ \dir -> do
        let ini = dir </> "conf"
        writeFile ini "anything"
        out <- Systemd.withWatchedFingerprint [ini] unit
        assertBool (Text.unpack out) (unit `Text.isPrefixOf` out)
        assertBool (Text.unpack out) ("# salmon-watches: " `Text.isInfixOf` out)
    ]
  where
    unit :: Text
    unit = "[Unit]\nDescription=a service\n\n[Service]\nExecStart=/bin/true\n"

{- | 'Systemd.systemdServiceWatchingKeyed': the same change detection as the
plain line, with nothing in the (world-readable) unit file that lets a reader
check guesses at the watched files without the directory's key. And the
opt-in itself: 'Systemd.systemdServiceWatching' renders what it rendered
before, byte for byte and node for node.
-}
keyedTests :: [TestTree]
keyedTests =
    [ testCase "the keyed line is HMAC-SHA256, and the one quadlets write" $ do
        let frames = ["/etc/app/env:17:", "PASSWORD=hunter2\n"]
        -- the vector Test.QuadletSpec pins (python's hmac): the two share it
        assertEqual
            ""
            "# salmon-watches: hmac-sha256:1gecq1WMRz2R6OrB2pYA4e6aQiTPtJ9JB4aWUWugcz0=\n"
            (Systemd.keyedWatchLine "key one" frames)
        assertEqual "" (Systemd.keyedWatchLine "key one" frames) (Quadlet.keyedWatchLine "key one" frames)
    , testCase "the keyed unit carries no plain hash of the watched file, nor its contents" $ withTempDir $ \dir -> do
        let ini = dir </> "userlist.txt"
            key = Systemd.watchKeyFile dir
        Systemd.ensureWatchKeyAt key
        writeFile ini "\"u\" \"hunter2\"\n"
        plain <- Systemd.withWatchedFingerprint [ini] ""
        keyed <- Systemd.withKeyedWatchFingerprint key [ini] unit
        assertBool (Text.unpack keyed) (unit `Text.isPrefixOf` keyed)
        assertBool (Text.unpack keyed) ("# salmon-watches: hmac-sha256:" `Text.isInfixOf` keyed)
        assertBool "the plain digest is in the unit" (not (plainDigest plain `Text.isInfixOf` keyed))
        assertBool "the secret is in the unit" (not ("hunter2" `Text.isInfixOf` keyed))
    , testCase "a changed file changes the keyed unit, an unchanged one does not" $ withTempDir $ \dir -> do
        let ini = dir </> "pgbouncer.ini"
            key = Systemd.watchKeyFile dir
        Systemd.ensureWatchKeyAt key
        writeFile ini "[databases]\nx = host=a\n"
        before <- Systemd.withKeyedWatchFingerprint key [ini] unit
        again <- Systemd.withKeyedWatchFingerprint key [ini] unit
        writeFile ini "[databases]\nx = host=b\n"
        after <- Systemd.withKeyedWatchFingerprint key [ini] unit
        assertEqual "" before again
        assertBool "the unit did not change with the config" (before /= after)
    , testCase "no key, no unit: there is no fallback to a plain hash" $ withTempDir $ \dir -> do
        let ini = dir </> "conf"
            key = Systemd.watchKeyFile dir
        writeFile ini "anything"
        rendered <- try (Systemd.withKeyedWatchFingerprint key [ini] unit)
        case rendered of
            Left (Systemd.WatchKeyUnusable path _) -> assertEqual "" key path
            Right out -> assertBool ("rendered without a key: " <> Text.unpack out) False
    , testCase "the key is made once, owner-only, and never replaced" $ withTempDir $ \dir -> do
        let key = Systemd.watchKeyFile dir
        Systemd.ensureWatchKeyAt key
        first <- readFile' key
        mode <- fileMode <$> getFileStatus key
        assertEqual "the key is readable by others" 0 (mode .&. 0o077)
        assertEqual "" Success =<< Systemd.checkWatchKeyAt key
        setFileMode key 0o644
        assertBool "a world-readable key passed its check" . isFailure =<< Systemd.checkWatchKeyAt key
        Systemd.ensureWatchKeyAt key
        second <- readFile' key
        assertEqual "the key was replaced" first second
        assertEqual "" Success =<< Systemd.checkWatchKeyAt key
    , testCase "a keyed service, up for real (no systemd): the file has the keyed line and the key is 0600" $ withTempDir $ \dir -> do
        let ini = dir </> "conf"
            cfg = service dir "mine.service"
        writeFile ini "secret: hunter2\n"
        ok <- runUp (Systemd.unitFileNodeWith Systemd.KeyedDigest [ini] cfg)
        assertBool "up failed" ok
        key <- readKey (Systemd.watchKeyFile dir)
        written <- Text.pack <$> readFile' (dir </> "mine.service")
        frames <- Systemd.watchedFrames [ini]
        assertEqual "" (Systemd.render_config cfg <> Systemd.keyedWatchLine key frames) written
        mode <- fileMode <$> getFileStatus (Systemd.watchKeyFile dir)
        assertEqual "the key is readable by others" 0 (mode .&. 0o077)
    , testCase "the default is unchanged, up for real: the plain line, and no key made" $ withTempDir $ \dir -> do
        let ini = dir </> "conf"
            cfg = service dir "mine.service"
        writeFile ini "secret: hunter2\n"
        ok <- runUp (Systemd.unitFileNode [ini] cfg)
        assertBool "up failed" ok
        written <- Text.pack <$> readFile' (dir </> "mine.service")
        expected <- Systemd.withWatchedFingerprint [ini] (Systemd.render_config cfg)
        assertEqual "" expected written
        assertBool "a key was made for the plain digest" . not =<< doesFileExist (Systemd.watchKeyFile dir)
    , testCase "a keyed service's graph adds the key, once for the directory" $ do
        let svc n = Systemd.systemdServiceWatchingKeyed ["/etc/" <> Text.unpack n <> ".conf"] silent ignoreTrack ignoreTrack (service "/etc/systemd/system" n)
            dag = Dag.foldDag Dag.sameRepresentative (evalDeps (op "both" (deps [svc "a.service", svc "b.service"]) id))
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        assertEqual
            ""
            ["both", "file-contents", "file-contents", "systemd-service", "systemd-service", "systemd-unit-dir", "systemd-unit-watch-key"]
            (sort [act.shorthand | act <- Map.elems (Dag.dagNodes dag)])
    , testProperty "systemdServiceWatching renders the nodes it rendered before (the plain digest is the default)" $
        forAll genCase $ \(d, name, watched) ->
            let cfg = service d name
                path = d </> Text.unpack name
                before
                    | null watched = FS.filecontents (FS.FileContents path (Systemd.render_config cfg))
                    | otherwise = FS.filecontents (FS.FileContents path (Systemd.withWatchedFingerprint watched (Systemd.render_config cfg)))
                now = Systemd.systemdServiceWatching watched silent ignoreTrack ignoreTrack cfg
                fileOf :: Op -> [Op]
                fileOf o = [p | p <- toList (runIdentity o.predecessors), fmap (.shorthand) (opAct p) == Just "file-contents"]
             in map describeFull (fileOf now) === [describeFull before]
                    .&&. describeAll (Systemd.unitFileNode watched cfg) === [describeHead before, ("systemd-unit-dir", mkRef "systemd-unit-dir" d)]
    , testProperty "with nothing watched, keyed and plain are the same nodes and no key" $
        forAll genCase $ \(d, name, _) ->
            let cfg = service d name
             in describeAll (Systemd.unitFileNodeWith Systemd.KeyedDigest [] cfg) === describeAll (Systemd.unitFileNode [] cfg)
    , testProperty "a keyed file's node is the plain one's, standing on the key as well" $
        forAll genCase $ \(d, name, watched) ->
            let cfg = service d name
                keyed = describeAll (Systemd.unitFileNodeWith Systemd.KeyedDigest watched cfg)
             in not (null watched) ==>
                    take 1 keyed === take 1 (describeAll (Systemd.unitFileNode watched cfg))
                        .&&. sort (drop 1 keyed) === sort [("systemd-unit-dir", mkRef "systemd-unit-dir" d), ("systemd-unit-watch-key", mkRef "systemd-unit-watch-key" (d </> ".salmon-watch.key"))]
    , testProperty "the keyed line never holds the watched bytes or their plain digest, and moves with them" $
        forAll genSecret $ \(secret, other) -> ioProperty $ withTempDir $ \dir -> do
            let ini = dir </> "secrets"
                key = Systemd.watchKeyFile dir
            Systemd.ensureWatchKeyAt key
            writeFile ini ("secret:" <> secret)
            plain <- Systemd.withWatchedFingerprint [ini] ""
            keyed <- Systemd.withKeyedWatchFingerprint key [ini] ""
            again <- Systemd.withKeyedWatchFingerprint key [ini] ""
            writeFile ini ("secret:" <> other)
            moved <- Systemd.withKeyedWatchFingerprint key [ini] ""
            pure $
                counterexample (Text.unpack keyed) $
                    not (Text.pack ("secret:" <> secret) `Text.isInfixOf` keyed)
                        .&&. not (plainDigest plain `Text.isInfixOf` keyed)
                        .&&. keyed === again
                        .&&. (secret /= other ==> keyed /= moved)
    ]
  where
    unit :: Text
    unit = "[Unit]\nDescription=a service\n\n[Service]\nExecStart=/bin/true\n"

    -- the base64 of a plain line, without its comment prefix
    plainDigest :: Text -> Text
    plainDigest = Text.drop (Text.length "# salmon-watches: ") . Text.strip

    readKey :: FilePath -> IO ByteString.ByteString
    readKey path = C8.strip <$> ByteString.readFile path

    -- the node, then its predecessors, by shorthand and ref
    describeAll :: Op -> [(Text, Ref)]
    describeAll o = [describeHead x | x <- o : toList (runIdentity o.predecessors)]

    describeHead :: Op -> (Text, Ref)
    describeHead o = maybe ("", mkRef "none" ("" :: Text)) (\act -> (act.shorthand, act.extension.ref)) (opAct o)

    -- what the fold compares a representative on, short of dynamics
    describeFull :: Op -> Maybe (Text, Ref, Text, [Text])
    describeFull o = fmap (\act -> (act.shorthand, act.extension.ref, act.extension.help, act.extension.notes)) (opAct o)

    genCase :: Gen (FilePath, Text, [FilePath])
    genCase = do
        d <- ("/" <>) . intercalate "/" <$> listOf1 (listOf1 (elements "abcxyz-_."))
        name <- (\s -> Text.pack s <> ".service") <$> listOf1 (elements "abcxyz0123-_@")
        watched <- listOf (("/etc/" <>) <$> listOf1 (elements "abc.-"))
        pure (d, name, watched)

    -- ':' and ' ' are not base64, so the prefixed secret cannot show in a digest by chance
    genSecret :: Gen (String, String)
    genSecret = (,) <$> listOf1 (elements "abc xyz019") <*> listOf1 (elements "abc xyz019")

shown :: [Text] -> CheckResult
shown = Systemd.interpretShow

isFailure :: CheckResult -> Bool
isFailure (Failure _) = True
isFailure _ = False

runningIsSuccess :: IO ()
runningIsSuccess =
    assertEqual
        "active, enabled and loaded as written"
        Success
        (shown ["ActiveState=active", "UnitFileState=enabled", "NeedDaemonReload=no"])

stoppedIsFailure :: IO ()
stoppedIsFailure = do
    assertBool "inactive" (isFailure (shown ["ActiveState=inactive", "UnitFileState=enabled", "NeedDaemonReload=no"]))
    assertBool "failed" (isFailure (shown ["ActiveState=failed", "UnitFileState=enabled", "NeedDaemonReload=no"]))

{- | The case that keeps @run up@ meaning what it used to mean. This node's
own dependency rewrites the unit file before the check ever runs, so nothing
on disk can still say the running service is stale — only systemd's own
record of it.
-}
staleFileIsFailure :: IO ()
staleFileIsFailure =
    assertBool
        "running happily, against a unit file that is no longer the one on disk"
        (isFailure (shown ["ActiveState=active", "UnitFileState=enabled", "NeedDaemonReload=yes"]))

{- | A service part-way through starting has not gone away, and treating it
as gone is how a slow starter becomes a restart loop. 'Unknown' is the
verdict that makes "Salmon.Actions.Upkeep" wait and look again.
-}
transitionIsUnknown :: IO ()
transitionIsUnknown = do
    assertEqual "activating" Unknown (shown ["ActiveState=activating", "UnitFileState=enabled", "NeedDaemonReload=no"])
    assertEqual "deactivating" Unknown (shown ["ActiveState=deactivating", "UnitFileState=enabled", "NeedDaemonReload=no"])
    assertEqual "reloading" Unknown (shown ["ActiveState=reloading", "UnitFileState=enabled", "NeedDaemonReload=no"])

-- | Still running, so nothing is obviously wrong today; gone at the next
-- reboot, which is exactly the sort of drift nobody notices by hand.
disabledIsFailure :: IO ()
disabledIsFailure =
    assertBool
        "running but disabled"
        (isFailure (shown ["ActiveState=active", "UnitFileState=disabled", "NeedDaemonReload=no"]))

unknownUnitIsFailure :: IO ()
unknownUnitIsFailure = do
    -- what `systemctl show` says about a unit it has never heard of: a state,
    -- and no install state at all.
    assertBool "never heard of it" (isFailure (shown ["ActiveState=inactive", "NeedDaemonReload=no"]))
    assertBool "said nothing whatsoever" (isFailure (shown []))

orderIndependent :: IO ()
orderIndependent =
    assertEqual
        "the same three properties, whatever order systemd emits them in"
        Success
        (shown ["NeedDaemonReload=no", "UnitFileState=enabled", "ActiveState=active"])

{- | 'Systemd.restartServiceWatching': the verdict on @systemctl show@ and the
watched files' ctimes, the timestamp formats, and the node's shape. No
systemd runs here: nothing asserts what a real @systemctl show@ prints beyond
the lines written below (copied from systemd 255 under @TZ=UTC@), nor that a
real restart moves @InactiveExitTimestamp@.
-}
restartWatchingTests :: [TestTree]
restartWatchingTests =
    [ testCase "a file changed before the unit started is satisfied" $
        assertEqual "" Success (Systemd.interpretRestartWatch (active started) [(conf, 99)])
    , testCase "a file changed in the second the unit started, or after, is a change" $ do
        assertEqual "same second" (Failure ("changed since the unit started: " <> Text.pack conf)) (Systemd.interpretRestartWatch (active started) [(conf, 100.9)])
        assertBool "after" (isFailure (Systemd.interpretRestartWatch (active started) [("/etc/a", 10), (conf, 250)]))
    , testCase "no watched file that exists is no change" $
        assertEqual "" Success (Systemd.interpretRestartWatch (active started) [])
    , testCase "a unit that is not running needs a restart, one in transition is Unknown" $ do
        assertEqual "inactive" (Failure "the unit is inactive") (Systemd.interpretRestartWatch ["ActiveState=inactive", "InactiveExitTimestamp="] [])
        assertEqual "failed" (Failure "the unit is failed") (Systemd.interpretRestartWatch ["ActiveState=failed", "InactiveExitTimestamp=" <> started] [])
        assertEqual "activating" Unknown (Systemd.interpretRestartWatch ["ActiveState=activating", "InactiveExitTimestamp=" <> started] [(conf, 500)])
        assertBool "nothing said" (isFailure (Systemd.interpretRestartWatch [] []))
    , testCase "an active unit whose start cannot be read is Unknown" $ do
        assertEqual "empty" Unknown (Systemd.interpretRestartWatch ["ActiveState=active", "InactiveExitTimestamp="] [(conf, 1)])
        assertEqual "another zone" Unknown (Systemd.interpretRestartWatch ["ActiveState=active", "InactiveExitTimestamp=Mon 2026-11-02 12:32:37 CET"] [(conf, 1)])
    , testCase "timestamps as systemctl prints them under TZ=UTC" $ do
        assertEqual "default" (Just 1793622757) (Systemd.parseShowTimestamp "Mon 2026-11-02 12:32:37 UTC")
        assertEqual "microseconds" (Just 1793622757.5) (Systemd.parseShowTimestamp "Mon 2026-11-02 12:32:37.500000 UTC")
        assertEqual "unix" (Just 1793622757) (Systemd.parseShowTimestamp "@1793622757")
        assertEqual "zone" Nothing (Systemd.parseShowTimestamp "Mon 2026-11-02 12:32:37 CET")
    , testCase "a missing watched file is left out, an existing one has its ctime" $ withTempDir $ \dir -> do
        let there = dir </> "there.yaml"
        writeFile there "a: 1\n"
        ctime <- statusChangeTimeHiRes <$> getFileStatus there
        got <- Systemd.watchedChangeTimes [dir </> "missing.yaml", there]
        assertEqual "" [(there, ctime)] got
    , testCase "up waits past the second of the newest change" $ withTempDir $ \dir -> do
        let there = dir </> "there.yaml"
        writeFile there "a: 1\n"
        Systemd.waitPastChanges [there]
        ctime <- statusChangeTimeHiRes <$> getFileStatus there
        now <- getPOSIXTime
        assertBool "now is in a later second than the change" ((floor now :: Integer) > floor ctime)
    , testCase "the node: its ref is scope and unit, its notes name the files and nothing of them" $ withTempDir $ \dir -> do
        let secretFile = dir </> "secret.yaml"
        writeFile secretFile "password: hunter2\n"
        let wu = Systemd.WatchedUnit Systemd.System "google-cloud-ops-agent.service" [secretFile]
            node = Systemd.restartServiceWatching silent ignoreTrack ignoreTrack wu
            userNode = Systemd.restartServiceWatching silent ignoreTrack ignoreTrack wu{Systemd.watched_scope = Systemd.User}
        case (opAct node, opAct userNode) of
            (Just act, Just userAct) -> do
                assertEqual "shorthand" "systemd-restart-watching" act.shorthand
                assertEqual "ref" (mkRef "systemd-restart-watching" ("system" :: Text, "google-cloud-ops-agent.service" :: Text)) act.extension.ref
                assertBool "scopes are distinct effect sites" (act.extension.ref /= userAct.extension.ref)
                assertEqual "notes" ["scope: System", "watches " <> Text.pack secretFile] act.extension.notes
                assertBool "no content" (not (any ("hunter2" `Text.isInfixOf`) (act.extension.help : act.extension.notes)))
            _ -> assertBool "the node has an action" False
    ]
  where
    conf :: FilePath
    conf = "/etc/google-cloud-ops-agent/config.yaml"
    -- 1970-01-01 00:01:40 UTC, i.e. 100 seconds
    started :: Text
    started = "Thu 1970-01-01 00:01:40 UTC"
    active :: Text -> [Text]
    active t = ["ActiveState=active", "InactiveExitTimestamp=" <> t]

{- | 'Systemd.systemdServiceWatchingFresh' at Layer 0: the verdict of its
check on @systemctl show@ lines and the unit file's ctime, that it renders
what 'Systemd.systemdServiceWatchingWith' renders (so moving a caller changes
no representative), the one edge it adds, and a real @upTree@ of its unit
file (no systemd) picking up a watched file written by the 'Track'' in the
same pass. 'userTests' runs it against a real user manager.
-}
freshTests :: [TestTree]
freshTests =
    [ testCase "a unit file older than the unit's start is satisfied, a newer one is not (at microseconds)" $ do
        assertEqual "older" Success (Systemd.interpretShowFresh (shown started) [(path, 100.4)])
        assertEqual "same instant" Success (Systemd.interpretShowFresh (shown started) [(path, 100.5)])
        assertEqual
            "newer, in the same second"
            (Failure ("the unit file changed since the unit started: " <> Text.pack path))
            (Systemd.interpretShowFresh (shown started) [(path, 100.500001)])
        assertEqual "no unit file" Success (Systemd.interpretShowFresh (shown started) [])
    , testProperty "a file the unit reads: a Failure exactly when one changed after the start, naming those" $
        forAll (listOf ((,) <$> elements ["/a", "/b"] <*> (fromIntegral <$> choose (98 :: Int, 103)))) $ \files ->
            Systemd.interpretShowReading (shown started) files
                === case [p | (p, at) <- files, at > 100.5] of
                    [] -> Success
                    ps -> Failure ("changed since the unit started: " <> Text.intercalate ", " (map Text.pack ps))
    , testCase "systemdServiceReading renders what systemdService does: the files are nowhere" $ do
        let cfg = service "/etc/systemd/system" "app"
            reading = Systemd.systemdServiceReading ["/etc/k.pub"] silent ignoreTrack ignoreTrack cfg
            authored = Systemd.systemdService silent ignoreTrack ignoreTrack cfg
        assertEqual "the service" (describeFull authored) (describeFull reading)
        assertEqual "the unit file" (map describeFull (predecessorsOf authored)) (map describeFull (predecessorsOf reading))
    , testCase "what checkService refuses is still refused, whatever the times" $ do
        assertBool "needs a reload" (isFailure (Systemd.interpretShowFresh (reloadNeeded : drop 1 (shown started)) [(path, 1)]))
        assertBool "inactive" (isFailure (Systemd.interpretShowFresh ["ActiveState=inactive", "UnitFileState=enabled", "NeedDaemonReload=no", "InactiveExitTimestamp="] []))
        assertBool "disabled" (isFailure (Systemd.interpretShowFresh ["ActiveState=active", "UnitFileState=disabled", "NeedDaemonReload=no", "InactiveExitTimestamp=" <> started] []))
        assertEqual "activating" Unknown (Systemd.interpretShowFresh ["ActiveState=activating", "UnitFileState=enabled", "NeedDaemonReload=no", "InactiveExitTimestamp=" <> started] [(path, 500)])
    , testCase "an active unit whose start cannot be read is Unknown" $ do
        assertEqual "empty" Unknown (Systemd.interpretShowFresh (shown "") [(path, 1)])
        assertEqual "another zone" Unknown (Systemd.interpretShowFresh (shown "Thu 1970-01-01 00:01:40.500000 CET") [(path, 1)])
    , testProperty "it renders the nodes systemdServiceWatchingWith renders, for either digest" $
        forAll genCase $ \(digest, d, name, watched) ->
            let cfg = service d name
                before = Systemd.systemdServiceWatchingWith digest watched silent ignoreTrack ignoreTrack cfg
                now = Systemd.systemdServiceWatchingFresh digest watched silent ignoreTrack ignoreTrack cfg
             in describeFull now === describeFull before
                    .&&. map describeFull (predecessorsOf now) === map describeFull (predecessorsOf before)
    , testProperty "its unit file node stands on the Track' as well, and nothing else changes; systemdServiceWatchingAfter's too" $
        forAll ((,) <$> elements [False, True] <*> genCase) $ \(fresh, (digest, d, name, watched)) ->
            let cfg = service d name
                prereq = op "prereq" nodeps $ \actions -> actions{ref = mkRef "prereq" name}
                t = Track (const prereq)
                fileOf o = [p | p <- predecessorsOf o, fmap (.shorthand) (opAct p) == Just "file-contents"]
                filePreds o = map (map describeFull . predecessorsOf) (fileOf o)
                before = Systemd.systemdServiceWatchingWith digest watched silent ignoreTrack t cfg
                now = (if fresh then Systemd.systemdServiceWatchingFresh else Systemd.systemdServiceWatchingAfter) digest watched silent ignoreTrack t cfg
             in filePreds now === map (<> [describeFull prereq]) (filePreds before)
                    .&&. describeFull now === describeFull before
                    .&&. map describeFull (predecessorsOf now) === map describeFull (predecessorsOf before)
    , testCase "folded, the two variants' graphs have the same nodes and representatives" $ do
        let t = Track (\_ -> FS.filecontents (FS.FileContents "/etc/a.conf" ("x" :: Text)))
            both mk = op "both" (deps [mk n | n <- ["a.service", "b.service"]]) id
            plain n = Systemd.systemdServiceWatching ["/etc/a.conf"] silent ignoreTrack t (service "/etc/systemd/system" n)
            fresh n = Systemd.systemdServiceWatchingFresh Systemd.PlainDigest ["/etc/a.conf"] silent ignoreTrack t (service "/etc/systemd/system" n)
            nodesOf mk = sort [(act.shorthand, act.extension.ref, act.extension.help, act.extension.notes) | act <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps (both mk))))]
            conflicts mk = length (Dag.dagConflicts (Dag.foldDag Dag.sameRepresentative (evalDeps (both mk))))
        assertEqual "" (nodesOf plain) (nodesOf fresh)
        assertEqual "conflicts" (0, 0) (conflicts plain, conflicts fresh)
    , testCase "up for real (no systemd): the unit file has the digest of what the Track' wrote in the same pass" $ withTempDir $ \dir -> do
        let conf = dir </> "app.conf"
            cfg = service dir "app.service"
            unitFileOf :: Text -> Op
            unitFileOf contents =
                let t = Track (\_ -> FS.filecontents (FS.FileContents conf contents))
                    svc = Systemd.systemdServiceWatchingFresh Systemd.PlainDigest [conf] silent ignoreTrack t cfg
                 in case [p | p <- predecessorsOf svc, fmap (.shorthand) (opAct p) == Just "file-contents"] of
                        (f : _) -> f
                        [] -> error "no unit file node"
            expect = do
                expected <- Systemd.withWatchedFingerprint [conf] (Systemd.render_config cfg)
                written <- Text.pack <$> readFile' (dir </> "app.service")
                assertEqual "" expected written
        assertBool "first up failed" =<< runUp (unitFileOf "v1")
        expect
        first <- readFile' (dir </> "app.service")
        assertBool "second up failed" =<< runUp (unitFileOf "v2")
        expect
        second <- readFile' (dir </> "app.service")
        assertBool "the change waited for another pass" (first /= second)
    ]
  where
    path :: FilePath
    path = "/etc/systemd/system/app.service"
    -- 100.5 seconds after the epoch
    started :: Text
    started = "Thu 1970-01-01 00:01:40.500000 UTC"
    shown :: Text -> [Text]
    shown t = ["NeedDaemonReload=no", "ActiveState=active", "UnitFileState=enabled", "InactiveExitTimestamp=" <> t]
    reloadNeeded :: Text
    reloadNeeded = "NeedDaemonReload=yes"

    predecessorsOf :: Op -> [Op]
    predecessorsOf o = toList (runIdentity o.predecessors)

    describeFull :: Op -> Maybe (Text, Ref, Text, [Text])
    describeFull o = fmap (\act -> (act.shorthand, act.extension.ref, act.extension.help, act.extension.notes)) (opAct o)

    genCase :: Gen (Systemd.WatchDigest, FilePath, Text, [FilePath])
    genCase = do
        digest <- elements [Systemd.PlainDigest, Systemd.KeyedDigest]
        d <- ("/" <>) . intercalate "/" <$> listOf1 (listOf1 (elements "abcxyz-_."))
        name <- (\s -> Text.pack s <> ".service") <$> listOf1 (elements "abcxyz0123-_@")
        watched <- listOf (("/etc/" <>) <$> listOf1 (elements "abc.-"))
        pure (digest, d, name, watched)

{- | Layer 2: 'Systemd.systemdServiceWatchingFresh' against the user's own
systemd manager. Two uniquely named user services in one graph, each
watching its own file written by its 'Track''. Changing both files restarts
both in the same pass (the first service's @daemon-reload@ clears
@NeedDaemonReload@ for the second, which 'Systemd.checkService' alone would
read as up to date), and a pass with nothing changed restarts neither.
Skipped loudly without a user manager. Cleans up its two units by exact name.
-}
userTests :: TestTree
userTests =
    sequentialTestGroup
        "Salmon.Builtin.Nodes.Systemd.systemdServiceWatchingFresh (user scope, Layer 2)"
        AllFinish
        [ testCaseSteps "two services changed in one pass both restart in it, an unchanged pass restarts neither" $ \step ->
            withUserUnits $ \unitDir -> withTempDir $ \tmp -> withFreshServices unitDir $ \names -> samePass step unitDir tmp names
        , testCaseSteps "systemdServiceWatchingAfter: over a file somebody else left, one start, a second identical pass restarts nothing, a change is served by its own pass" $ \step ->
            withUserUnits $ \unitDir -> withTempDir $ \tmp -> withFreshServices unitDir $ \names -> mapM_ (afterPass step unitDir tmp) (take 1 names)
        , testCaseSteps "the default down (disablingOnDown's): run down stops, disables and leaves no link; a second run down is clean; the opt-out's dangling link is removed" $ \step ->
            withUserUnits $ \unitDir -> withFreshServices unitDir $ \names -> mapM_ (disablingPass step unitDir) (take 1 names)
        , testCaseSteps "a unit systemd gave up on (start-limit-hit) is brought up by the next run up once its cause is fixed" $ \step ->
            withUserUnits $ \unitDir -> withTempDir $ \tmp -> withFreshServices unitDir $ \names -> mapM_ (startLimitPass step unitDir tmp) (take 1 names)
        , testCaseSteps "the common path runs no reset-failed: a first up, a unit that failed below its start limit, and a restart refused by an assert" $ \step ->
            withUserUnits $ \unitDir -> withTempDir $ \tmp -> withFreshServices unitDir $ \names -> mapM_ (noResetPass step unitDir tmp) (take 1 names)
        , testCaseSteps "several changed units: one daemon-reload, before the first restart; none when nothing changed; a reload by somebody else in between hides nothing" $ \step ->
            withUserUnits $ \unitDir -> withFreshServicesNamed ["a", "b", "c"] unitDir $ \names -> oneReload step unitDir names
        ]

{- | Layer 0 for projectz feature 1bec4981: the restart paths that now go
through 'Systemd.pastStartLimit' declare what they declared before. Their
@reset-failed@ is untracked, so the folded graph has the same nodes; the
'Systemd.User' 'Systemd.restartServiceIn' is a node of its own.
-}
startLimitRenderTests :: [TestTree]
startLimitRenderTests =
    [ testCase "restartService: same shorthand, ref, help and notes" $
        assertEqual "" [("systemd-restart-service", mkRef "systemd-restart" ("nginx.service" :: Text), "restarts nginx.service", [])] (folded (Systemd.restartService silent ignoreTrack "nginx.service"))
    , testCase "restartServiceIn System is restartService" $
        assertEqual "" (folded (Systemd.restartService silent ignoreTrack "a.service")) (folded (Systemd.restartServiceIn Systemd.System silent ignoreTrack "a.service"))
    , testCase "restartServiceIn User is its own effect site" $ do
        let both = op "both" (deps [Systemd.restartServiceIn s silent ignoreTrack "a.service" | s <- [Systemd.System, Systemd.User]]) id
            dag = Dag.foldDag Dag.sameRepresentative (evalDeps both)
        assertEqual "conflicts" 0 (length (Dag.dagConflicts dag))
        assertEqual "" 2 (length [() | act <- Map.elems (Dag.dagNodes dag), act.shorthand == "systemd-restart-service"])
    , testCase "the reset-failed is untracked: one systemctl occurrence per declared call, as before" $ do
        let tm = Job.timer "t" "t.service" [Job.OnUnitActiveSec "1h"]
            c = (Quadlet.container (Podman.ContainerName "c") "img"){Quadlet.containerScope = Systemd.User}
        assertEqual "restartService" 1 (binaryOccurrences (Systemd.restartService silent binary "a.service"))
        assertEqual "restartServiceWatching" 1 (binaryOccurrences (Systemd.restartServiceWatching silent binary ignoreTrack (Systemd.WatchedUnit Systemd.User "a.service" [])))
        assertEqual "runJob" 1 (binaryOccurrences (Job.runJob silent binary Systemd.System "j.service"))
        assertEqual "completedRun" 1 (binaryOccurrences (Job.completedRun silent binary (Job.Completion Systemd.System "j.service" [] Nothing)))
        -- reload, enable, restart, disable
        assertEqual "timerUnit" 4 (binaryOccurrences (Job.timerUnit silent binary ignoreTrack tm))
        -- reload, restart, stop
        assertEqual "quadletContainer" 3 (binaryOccurrences (Quadlet.quadletContainer silent binary ignoreTrack c))
    ]
  where
    folded :: Op -> [(Text, Ref, Text, [Text])]
    folded o = sort [(act.shorthand, act.extension.ref, act.extension.help, act.extension.notes) | act <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o)))]
    marker :: Op
    marker = op "systemctl-marker" nodeps $ \actions -> actions{ref = mkRef "systemctl-marker" ("" :: Text)}
    binary = Track (const marker)
    -- the node's own predecessors that are the binary's node
    binaryOccurrences :: Op -> Int
    binaryOccurrences o = length [() | p <- toList (runIdentity o.predecessors), fmap (.shorthand) (opAct p) == Just "systemctl-marker"]

{- | Layer 2 for projectz feature 1bec4981: each restart path other than an
authored service's, against the user's own systemd manager, driven into its
start limit (two starts in ten minutes, set in the unit or a drop-in written
here), its cause then fixed, and a plain @systemctl start@ shown refused. The
node's next @up@ then makes the refused call, @reset-failed@, and the call
again, in that order, and leaves the unit up. Skipped loudly without a user
manager. The quadlet container's case is in "Test.QuadletUserSpec".
-}
startLimitPathTests :: TestTree
startLimitPathTests =
    sequentialTestGroup
        "the other restart paths past start-limit-hit (user scope, Layer 2, feature 1bec4981)"
        AllFinish
        [ testCaseSteps "restartServiceIn User: a crash-looping unit at its start limit is restarted once its cause is fixed" $ \step ->
            withUserUnits $ \unitDir -> withTempDir $ \tmp -> withFreshServices unitDir $ \names ->
                forM_ (take 1 names) $ \name ->
                    serviceAtLimit step unitDir tmp name (\r -> Systemd.restartServiceIn Systemd.User r ignoreTrack name) False
        , testCaseSteps "restartServiceWatching User: the same, and a further run up skips it" $ \step ->
            withUserUnits $ \unitDir -> withTempDir $ \tmp -> withFreshServices unitDir $ \names ->
                forM_ (take 1 names) $ \name -> do
                    let conf = tmp </> "app.conf"
                    writeFile conf "x\n"
                    serviceAtLimit step unitDir tmp name (\r -> Systemd.restartServiceWatching r ignoreTrack ignoreTrack (Systemd.WatchedUnit Systemd.User name [conf])) True
        , testCaseSteps "Job.runJob: a oneshot job at its start limit runs once its cause is fixed" $ \step ->
            withUserUnits $ \unitDir -> withTempDir $ \tmp -> withFreshServices unitDir $ \names ->
                forM_ (take 1 names) $ \name ->
                    jobAtLimit step unitDir tmp name (\r -> Job.runJob r ignoreTrack Systemd.User name)
        , testCaseSteps "Job.completedRun: the same" $ \step ->
            withUserUnits $ \unitDir -> withTempDir $ \tmp -> withFreshServices unitDir $ \names ->
                forM_ (take 1 names) $ \name ->
                    jobAtLimit step unitDir tmp name (\r -> Job.completedRun r ignoreTrack (Job.Completion Systemd.User name [] Nothing))
        , testCaseSteps "Job.timerUnit: a timer restarted into its start limit is brought back by the next run up" $ \step ->
            withUserUnits $ \unitDir -> withFreshServices unitDir $ \names ->
                forM_ (take 1 names) $ \name -> timerAtLimit step unitDir name
        ]

-- | What a call was, for the order of calls a run made.
callTag :: Systemd.SystemCtlCall -> String
callTag (Systemd.StartUnit _ _) = "start"
callTag c = tag c

-- | The calls a run made that are restarts, starts or resets, in order.
restartsAndResets :: [Systemd.SystemCtlCall] -> [String]
restartsAndResets calls = [t | c <- calls, let t = callTag c, t /= "other"]

writeUnitAtLimit :: FilePath -> Text -> String -> IO ()
writeUnitAtLimit unitDir name serviceSection = do
    writeFile (unitDir </> Text.unpack name) ("[Unit]\nDescription=salmon start-limit test unit\nStartLimitIntervalSec=600\nStartLimitBurst=2\n\n[Service]\n" <> serviceSection)
    void (readProcessWithExitCode "systemctl" ["--user", "daemon-reload"] "")

{- | A @Type=simple@ unit salmon does not author, whose script exits 1 until
@ok@ exists and whose @Restart=on-failure@ drives it into its start limit.
-}
serviceAtLimit :: (String -> IO ()) -> FilePath -> FilePath -> Text -> (Reporter Systemd.Report -> Op) -> Bool -> IO ()
serviceAtLimit step unitDir tmp name mkNode skipsWhenUp = do
    let script = tmp </> "start.sh"
        ok = tmp </> "ok"
        waitFailed :: Int -> IO Text
        waitFailed n = do
            st <- showProperty name "ActiveState"
            restarts <- showProperty name "NRestarts"
            if (st == "failed" && restarts == "2") || n <= 0 then pure st else threadDelay 200000 >> waitFailed (n - 1)
    writeFile script ("#!/bin/sh\n[ -e " <> ok <> " ] && exec /bin/sleep infinity\nexit 1\n")
    setFileMode script 0o755
    writeUnitAtLimit unitDir name ("ExecStart=" <> script <> "\nRestart=on-failure\nRestartSec=100ms\n")
    flip finally (void (readProcessWithExitCode "systemctl" ["--user", "stop", Text.unpack name] "")) $ do
        step "start it while it crashes: systemd restarts it until it gives up"
        _ <- readProcessWithExitCode "systemctl" ["--user", "start", Text.unpack name] ""
        st <- waitFailed 100
        assertEqual "the unit did not end failed" "failed" st
        step "the cause fixed: a plain systemctl start is still refused (the start limit)"
        writeFile ok ""
        (startCode, _, _) <- readProcessWithExitCode "systemctl" ["--user", "start", Text.unpack name] ""
        assertBool "systemctl start was not refused: the unit is not at its start limit, so this test shows nothing" (startCode /= ExitSuccess)
        step "the node's run up: restart (refused), reset-failed, restart"
        (r, recorded) <- recordingCalls
        upOk <- runUp (mkNode r)
        calls <- recorded
        step ("calls: " <> show calls)
        assertBool "run up failed on a unit at its start limit" upOk
        assertEqual "" "active" =<< showProperty name "ActiveState"
        assertEqual "the restarts and resets, in order" ["restart", "reset-failed", "restart"] (restartsAndResets calls)
        when skipsWhenUp $ do
            step "a further run up skips it"
            before <- showProperty name "InactiveExitTimestampMonotonic"
            (r', recorded') <- recordingCalls
            assertBool "a further run up failed" =<< runUp (mkNode r')
            assertEqual "a further run up made calls" [] . restartsAndResets =<< recorded'
            assertEqual "a satisfied unit was restarted" before =<< showProperty name "InactiveExitTimestampMonotonic"

{- | A @Type=oneshot@ unit whose command exits 1 until @ok@ exists, started
twice by hand (both runs fail), which is its start limit.
-}
jobAtLimit :: (String -> IO ()) -> FilePath -> FilePath -> Text -> (Reporter Systemd.Report -> Op) -> IO ()
jobAtLimit step unitDir tmp name mkNode = do
    let ok = tmp </> "ok"
    writeUnitAtLimit unitDir name ("Type=oneshot\nExecStart=/bin/sh -c 'test -e " <> ok <> "'\n")
    step "two runs that fail"
    forM_ [1 :: Int, 2] $ \_ -> readProcessWithExitCode "systemctl" ["--user", "start", Text.unpack name] ""
    assertEqual "the job did not end failed" "failed" =<< showProperty name "ActiveState"
    step "the cause fixed: a plain systemctl start is still refused (the start limit)"
    writeFile ok ""
    (startCode, _, _) <- readProcessWithExitCode "systemctl" ["--user", "start", Text.unpack name] ""
    assertBool "systemctl start was not refused: the job is not at its start limit, so this test shows nothing" (startCode /= ExitSuccess)
    step "the node's run up: start (refused), reset-failed, start"
    (r, recorded) <- recordingCalls
    upOk <- runUp (mkNode r)
    calls <- recorded
    step ("calls: " <> show calls)
    assertBool "run up failed on a job at its start limit" upOk
    assertEqual "the job's last run did not succeed" "success" =<< showProperty name "Result"
    assertEqual "the starts and resets, in order" ["start", "reset-failed", "start"] (restartsAndResets calls)

{- | A 'Job.timerUnit' (written by the node) over a oneshot unit written here,
with a drop-in giving the timer a start limit of two starts in ten minutes:
the node's first @up@ and one restart by hand are the two, a further
restart is refused, and the node's next @up@ brings it back.
-}
timerAtLimit :: (String -> IO ()) -> FilePath -> Text -> IO ()
timerAtLimit step unitDir name = do
    let stem = Text.dropEnd (Text.length ".service") name
        tm =
            (Job.timer stem name [Job.OnUnitActiveSec "1h"])
                { Job.timerScope = Systemd.User
                , Job.timerUnitDir = unitDir
                , Job.timerWantedBy = "default.target"
                }
        target = Job.timerTarget tm
        dropInDir = unitDir </> (Text.unpack target <> ".d")
        dropIn = dropInDir </> "start-limit.conf"
        node r = Job.timerUnit r ignoreTrack ignoreTrack tm
        quietly act = void (try act :: IO (Either IOError ()))
    writeFile (unitDir </> Text.unpack name) "[Service]\nType=oneshot\nExecStart=/bin/true\n"
    createDirectoryIfMissing True dropInDir
    writeFile dropIn "[Unit]\nStartLimitIntervalSec=600\nStartLimitBurst=2\n"
    flip finally (cleanupTimer target dropIn dropInDir quietly) $ do
        step "up: the timer is written, enabled and started (its first start)"
        assertBool "the first run up failed" =<< runUp (node silent)
        assertEqual "" "active" =<< showProperty target "ActiveState"
        step "a restart by hand (its second start), then one refused for the start limit"
        (c1, _, _) <- readProcessWithExitCode "systemctl" ["--user", "restart", Text.unpack target] ""
        assertEqual "the second start" ExitSuccess c1
        (c2, _, _) <- readProcessWithExitCode "systemctl" ["--user", "restart", Text.unpack target] ""
        assertBool "a third restart was not refused: the timer is not at its start limit, so this test shows nothing" (c2 /= ExitSuccess)
        step "the node's run up: restart (refused), reset-failed, restart"
        (r, recorded) <- recordingCalls
        upOk <- runUp (node r)
        calls <- recorded
        step ("calls: " <> show calls)
        assertBool "run up failed on a timer at its start limit" upOk
        assertEqual "" "active" =<< showProperty target "ActiveState"
        assertEqual "the restarts and resets, in order" ["restart", "reset-failed", "restart"] (restartsAndResets calls)
        step "down"
        assertBool "down failed" =<< runDown (node silent)
  where
    cleanupTimer target dropIn dropInDir quietly = do
        void (readProcessWithExitCode "systemctl" ["--user", "disable", "--now", Text.unpack target] "")
        quietly (removeFile dropIn)
        quietly (removeDirectory dropInDir)
        quietly (removeFile (unitDir </> Text.unpack target))
        quietly (removeFile (unitDir </> "default.target.wants" </> Text.unpack target))
        void (readProcessWithExitCode "systemctl" ["--user", "daemon-reload"] "")
        void (readProcessWithExitCode "systemctl" ["--user", "reset-failed", Text.unpack target] "")

{- | Layer 0 for 'Systemd.refusedAtStartLimit', on the three properties as
systemd 259 printed them (user scope) before and after a @systemctl restart@
that the start limit refused.
-}
startLimitShapeTests :: [TestTree]
startLimitShapeTests =
    [ testCase "asserts passed again and the unit never left inactive: refused for the start limit" $
        assertBool "" (Systemd.refusedAtStartLimit (Just before) (Just refused))
    , testCase "the unit left inactive (it started, then failed): not the start limit" $
        assertBool "" (not (Systemd.refusedAtStartLimit (Just before) (Just ["AssertResult=yes", "AssertTimestampMonotonic=1668531279892", "InactiveExitTimestampMonotonic=1668531280001"])))
    , testCase "an assert failed: not the start limit" $
        assertBool "" (not (Systemd.refusedAtStartLimit (Just before) (Just ["AssertResult=no", "AssertTimestampMonotonic=1668531279892", "InactiveExitTimestampMonotonic=1668528616226"])))
    , testCase "the asserts were not evaluated (a dependency failed first): not the start limit" $
        assertBool "" (not (Systemd.refusedAtStartLimit (Just before) (Just before)))
    , testCase "systemctl show failed, or a property is missing: not the start limit" $ do
        assertBool "before" (not (Systemd.refusedAtStartLimit Nothing (Just refused)))
        assertBool "after" (not (Systemd.refusedAtStartLimit (Just before) Nothing))
        assertBool "missing" (not (Systemd.refusedAtStartLimit (Just before) (Just (take 2 refused))))
    , testCase "properties are read by name, not by position" $
        assertBool "" (Systemd.refusedAtStartLimit (Just (reverse before)) (Just (reverse refused)))
    ]
  where
    before = ["AssertResult=yes", "AssertTimestampMonotonic=1668528599100", "InactiveExitTimestampMonotonic=1668528616226"]
    refused = ["AssertResult=yes", "AssertTimestampMonotonic=1668531279892", "InactiveExitTimestampMonotonic=1668528616226"]

-- | The @systemctl@ calls a run made, in order, from the node's reporter.
recordingCalls :: IO (Reporter Systemd.Report, IO [Systemd.SystemCtlCall])
recordingCalls = do
    ref <- newIORef []
    let r = ReporterM $ \rep -> case rep of
            Systemd.CallSystemCtl call b | started b -> atomicModifyIORef' ref (\xs -> (call : xs, ()))
            _ -> pure ()
        started (Binary.CommandStart _) = True
        started (Binary.Requested _ b) = started b
        started _ = False
    pure (r, reverse <$> readIORef ref)

isResetFailed :: Systemd.SystemCtlCall -> Bool
isResetFailed (Systemd.ResetFailed _ _) = True
isResetFailed _ = False

tag :: Systemd.SystemCtlCall -> String
tag c
    | isRestart c = "restart"
    | isResetFailed c = "reset-failed"
    | otherwise = "other"

isRestart :: Systemd.SystemCtlCall -> Bool
isRestart (Systemd.Up _ _) = True
isRestart _ = False

{- | The owner's answer on #414: @reset-failed@ only after a restart the start
limit refused. A first @run up@, a unit that crashed once (below its limit)
and is brought back, and a restart an assert refuses (a refusal, but not the
start limit, so the node fails and nothing is reset): none runs
@reset-failed@, and each restarts once.
-}
noResetPass :: (String -> IO ()) -> FilePath -> FilePath -> Text -> IO ()
noResetPass step unitDir tmp name = do
    let script = tmp </> "start.sh"
        ok = tmp </> "ok"
        dropInDir = unitDir </> (Text.unpack name <> ".d")
        noRestart = dropInDir </> "no-restart.conf"
        dropIn = dropInDir </> "assert.conf"
        crasher = Systemd.Service Systemd.Simple "" "" "0022" (Systemd.Start script []) Systemd.OnFailure Systemd.Process "/" Systemd.noHardening
        cfg = (service unitDir name){Systemd.config_scope = Systemd.User, Systemd.config_service = crasher, Systemd.config_install = Systemd.Install "default.target"}
        svcWith r = Systemd.systemdService r ignoreTrack ignoreTrack cfg
        upRecording = do
            (r, calls) <- recordingCalls
            ok' <- runUp (svcWith r)
            (,) ok' <$> calls
        waitState :: Text -> Int -> IO Text
        waitState want n = do
            st <- showProperty name "ActiveState"
            if st == want || n <= 0 then pure st else threadDelay 100000 >> waitState want (n - 1)
    writeFile script ("#!/bin/sh\n[ -e " <> ok <> " ] && exec /bin/sleep infinity\nexit 1\n")
    setFileMode script 0o755
    writeFile ok ""
    -- Restart=no in a drop-in: a crash leaves the unit failed with no
    -- restart of systemd's own, so its start count stays far below the limit.
    createDirectoryIfMissing True dropInDir
    writeFile noRestart "[Service]\nRestart=no\n"
    let quietly act = void (try act :: IO (Either IOError ()))
    flip finally (quietly (removeFile dropIn) >> quietly (removeFile noRestart) >> quietly (removeDirectory dropInDir)) $ do
        step "a first run up"
        (upOk, calls) <- upRecording
        step ("calls: " <> show calls)
        assertBool "the first run up failed" upOk
        assertEqual "restarts" 1 (length (filter isRestart calls))
        assertBool "the first run up ran reset-failed" (not (any isResetFailed calls))
        step "the unit crashes once (SIGKILL, Restart=no: far below its start limit), then the next run up"
        _ <- readProcessWithExitCode "systemctl" ["--user", "kill", "--signal=KILL", Text.unpack name] ""
        st <- waitState "failed" 50
        assertEqual "the unit did not end failed" "failed" st
        (upOk', calls') <- upRecording
        step ("calls: " <> show calls')
        assertBool "run up failed" upOk'
        assertEqual "" "active" =<< showProperty name "ActiveState"
        assertEqual "restarts" 1 (length (filter isRestart calls'))
        assertBool "run up ran reset-failed on a unit below its start limit" (not (any isResetFailed calls'))
        step "a restart refused by a failing assert: the node fails, one restart, no reset-failed"
        writeFile dropIn ("[Unit]\nAssertPathExists=" <> tmp </> "absent" <> "\n")
        _ <- readProcessWithExitCode "systemctl" ["--user", "stop", Text.unpack name] ""
        (upOk'', calls'') <- upRecording
        step ("calls: " <> show calls'')
        assertBool "run up succeeded with a failing assert" (not upOk'')
        assertEqual "AssertResult" "no" =<< showProperty name "AssertResult"
        assertEqual "restarts" 1 (length (filter isRestart calls''))
        assertBool "a refusal that is not the start limit ran reset-failed" (not (any isResetFailed calls''))
        removeFile dropIn
        removeFile noRestart
        step "down"
        _ <- readProcessWithExitCode "systemctl" ["--user", "daemon-reload"] ""
        assertBool "down failed" =<< runDown (svcWith silent)

{- | Projectz feature 39d86f48: a unit that crashed often enough for systemd
to stop restarting it (@start-limit-hit@) is refused by @systemctl restart@
too ("Start request repeated too quickly") until the limit's interval
passes, also once whatever made it crash is fixed. The unit is the one
'Systemd.systemdService' renders (its own @Restart=on-failure@ is what drives
it into the limit), with a drop-in, written and removed here, that makes the
limit two starts in ten minutes so the test does not race the interval.
-}
startLimitPass :: (String -> IO ()) -> FilePath -> FilePath -> Text -> IO ()
startLimitPass step unitDir tmp name = do
    let script = tmp </> "start.sh"
        ok = tmp </> "ok"
        dropInDir = unitDir </> (Text.unpack name <> ".d")
        cfg = (service unitDir name){Systemd.config_scope = Systemd.User, Systemd.config_service = crasher, Systemd.config_install = Systemd.Install "default.target"}
        crasher = Systemd.Service Systemd.Simple "" "" "0022" (Systemd.Start script []) Systemd.OnFailure Systemd.Process "/" Systemd.noHardening
        svc = Systemd.systemdService silent ignoreTrack ignoreTrack cfg
        state = (,) <$> showProperty name "ActiveState" <*> showProperty name "Result"
        waitFailed :: Int -> IO (Text, Text)
        waitFailed n = do
            st <- state
            restarts <- showProperty name "NRestarts"
            if (fst st == "failed" && restarts == "2") || n <= 0 then pure st else threadDelay 200000 >> waitFailed (n - 1)
    writeFile script ("#!/bin/sh\n[ -e " <> ok <> " ] && exec /bin/sleep infinity\nexit 1\n")
    setFileMode script 0o755
    createDirectoryIfMissing True dropInDir
    writeFile (dropInDir </> "start-limit.conf") "[Unit]\nStartLimitIntervalSec=600\nStartLimitBurst=2\n"
    flip finally (void (try (removeFile (dropInDir </> "start-limit.conf")) :: IO (Either IOError ())) >> void (try (removeDirectory dropInDir) :: IO (Either IOError ()))) $ do
        step "up while the service crashes: systemd restarts it until it gives up"
        _ <- runUp svc
        st <- waitFailed 100
        restarts <- showProperty name "NRestarts"
        step ("the unit after crashing: " <> show st <> ", NRestarts=" <> Text.unpack restarts)
        assertEqual "the unit did not end failed" "failed" (fst st)
        -- systemd 259 keeps Result=exit-code when it refuses a start for the
        -- limit (only the journal says "Start request repeated too quickly"),
        -- so the limit is shown by what it does: with the cause fixed, a
        -- plain start is still refused.
        step "the cause fixed: a plain systemctl start is still refused (the start limit)"
        writeFile ok ""
        (startCode, _, _) <- readProcessWithExitCode "systemctl" ["--user", "start", Text.unpack name] ""
        assertBool "systemctl start was not refused: the unit is not at its start limit, so this test shows nothing" (startCode /= ExitSuccess)
        step "the next run up brings it up: restart (refused), reset-failed, restart"
        (r, recorded) <- recordingCalls
        upOk <- runUp (Systemd.systemdService r ignoreTrack ignoreTrack cfg)
        calls <- recorded
        after <- state
        step ("the unit after that run up: " <> show after <> "; calls: " <> show calls)
        assertBool "run up failed on a unit at its start limit" upOk
        assertEqual "" "active" (fst after)
        assertEqual "the restarts and resets, in order" ["restart", "reset-failed", "restart"] [tag c | c <- calls, tag c /= "other"]
        step "a further run up skips it"
        before <- showProperty name "InactiveExitTimestampMonotonic"
        assertBool "a further run up failed" =<< runUp svc
        assertEqual "a satisfied unit was restarted" before =<< showProperty name "InactiveExitTimestampMonotonic"
        step "down"
        assertBool "down failed" =<< runDown svc

disablingPass :: (String -> IO ()) -> FilePath -> Text -> IO ()
disablingPass step unitDir name = do
    let cfg = (service unitDir name){Systemd.config_scope = Systemd.User, Systemd.config_service = sleeper, Systemd.config_install = Systemd.Install "default.target"}
        sleeper = Systemd.Service Systemd.Simple "" "" "0022" (Systemd.Start "/bin/sleep" ["infinity"]) Systemd.OnFailure Systemd.Process "/" Systemd.noHardening
        -- the default since feature 1760ba6f: no amendment
        disabling = Systemd.systemdService silent ignoreTrack ignoreTrack cfg
        -- the opt-out: the plain systemctl stop of before
        plain = Systemd.stoppingOnDown silent cfg disabling
        link = unitDir </> "default.target.wants" </> Text.unpack name
        linkThere = isRightLink <$> try (getSymbolicLinkTarget link)
        isRightLink :: Either IOError FilePath -> Bool
        isRightLink = either (const False) (const True)
        enabled = showProperty name "UnitFileState"
    step "up: installed, enabled and running"
    assertBool "up failed" =<< runUp disabling
    assertEqual "" "active" =<< showProperty name "ActiveState"
    assertEqual "" "enabled" =<< enabled
    assertBool "no enable link after up" =<< linkThere
    step "down: stopped, disabled, unit file and link gone"
    assertBool "down failed" =<< runDown disabling
    assertBool "the enable link is left after run down" . not =<< linkThere
    assertBool "the unit file is left after run down" . not =<< doesFileExist (unitDir </> Text.unpack name)
    void (readProcessWithExitCode "systemctl" ["--user", "daemon-reload"] "")
    assertBool "the unit still runs" . (/= "active") =<< showProperty name "ActiveState"
    step "a second down does nothing and succeeds"
    assertBool "second down failed" =<< runDown disabling
    step "the opt-out's plain down leaves the link dangling; the default down removes it"
    assertBool "up again failed" =<< runUp plain
    assertBool "plain down failed" =<< runDown plain
    assertBool "the plain down left no dangling link (the case this pins is gone)" =<< linkThere
    assertBool "the disabling down over a dangling link failed" =<< runDown disabling
    assertBool "the dangling link was not removed" . not =<< linkThere
    void (readProcessWithExitCode "systemctl" ["--user", "daemon-reload"] "")
    assertBool "the unit still runs after the dangling case" . (/= "active") =<< showProperty name "ActiveState"

{- | Plain 'Systemd.systemdService's in one graph, run as the command line
runs them ('runUpGathered'), their calls counted. The last two steps are what
'Systemd.writingUnit' is for: the files are written, somebody else reloads
(the manager then says that nothing needs a reload), and only then is the
service asked about, by a pass of either kind.
-}
oneReload :: (String -> IO ()) -> FilePath -> [Text] -> IO ()
oneReload step unitDir names = do
    let cfgOf (seconds, n) =
            (service unitDir n)
                { Systemd.config_scope = Systemd.User
                , Systemd.config_service = Systemd.Service Systemd.Simple "" "" "0022" (Systemd.Start "/bin/sleep" [seconds]) Systemd.OnFailure Systemd.Process "/" Systemd.noHardening
                , Systemd.config_install = Systemd.Install "default.target"
                }
        graph r vs = op "all" (deps [Systemd.systemdService r ignoreTrack ignoreTrack (cfgOf x) | x <- zip vs names]) $ \x -> x{ref = mkRef "all" ()}
        files vs = op "files" (deps [Systemd.unitFileNode [] (cfgOf x) | x <- zip vs names]) $ \x -> x{ref = mkRef "files" ()}
        starts = traverse (\n -> showProperty n "InvocationID") names
        runsWith vs = forM_ (zip vs names) $ \(v, n) -> do
            pid <- showProperty n "MainPID"
            command <- readFile ("/proc/" <> Text.unpack pid <> "/cmdline")
            assertEqual (Text.unpack n <> " runs") ("/bin/sleep\0" <> Text.unpack v <> "\0") command
        pass run vs = do
            (r, recorded) <- recordingCalls
            reports <- run (graph r vs)
            assertBool "the pass failed" (null [() | UpDown.Failed _ _ <- reports])
            calls <- recorded
            step ("calls: " <> show calls)
            pure [case c of Systemd.DaemonReload _ -> "reload"; Systemd.Up _ _ -> "restart"; _ -> "other" :: String | c <- calls]
        restarted before = zipWith (/=) before <$> starts
        reloadsOf = length . filter (== "reload")
    step "three new units"
    first <- pass runUpGathered ["1001", "1002", "1003"]
    assertBool "more than one reload" (reloadsOf first <= 1)
    assertEqual "" 3 (length (filter (== "restart") first))
    runsWith ["1001", "1002", "1003"]
    forM_ names $ \n -> assertEqual "" "enabled" =<< showProperty n "UnitFileState"
    -- else the next pass, of whatever graph, restarts what it finds running
    forM_ names $ \n -> assertEqual "enabling left a reload to do" "no" =<< showProperty n "NeedDaemonReload"
    s1 <- starts
    step "nothing changed"
    assertEqual "" [] =<< pass runUpGathered ["1001", "1002", "1003"]
    assertEqual "" [False, False, False] =<< restarted s1
    step "two of them changed"
    second <- pass runUpGathered ["2001", "2002", "1003"]
    assertEqual "" ["reload", "restart", "restart"] second
    assertEqual "" [True, True, False] =<< restarted s1
    runsWith ["2001", "2002", "1003"]
    forM_ [("one pass over all", runUpGathered, "3"), ("one after the other", runUpCapturing, "4")] $ \(how, run, v) -> do
        step ("the files alone, then somebody's reload, then " <> how)
        s2 <- starts
        let vs = [v <> "001", v <> "002", "1003"]
        assertBool "the files were not written" . null . (\rs -> [() | UpDown.Failed _ _ <- rs]) =<< runUpCapturing (files vs)
        void (readProcessWithExitCode "systemctl" ["--user", "daemon-reload"] "")
        forM_ names $ \n -> assertEqual "" "no" =<< showProperty n "NeedDaemonReload"
        assertEqual "" ["restart", "restart"] =<< pass run vs
        assertEqual "" [True, True, False] =<< restarted s2
        runsWith vs
        assertEqual "it is said once" [] =<< pass run vs
    step "a file written by a pass that went no further, its service restarted by hand"
    void (runUpCapturing (files ["5001", "3002", "1003"]))
    void (readProcessWithExitCode "systemctl" ["--user", "daemon-reload"] "")
    void (readProcessWithExitCode "systemctl" ["--user", "restart", Text.unpack (head names)] "")
    s3 <- starts
    _ <- pass runUpGathered ["5001", "4002", "1003"]
    assertEqual "" False . head =<< restarted s3
    runsWith ["5001", "4002", "1003"]
    step "down"
    assertBool "down failed" =<< runDown (graph silent ["5001", "4002", "1003"])
    assertEqual "notes left" [Nothing, Nothing, Nothing] =<< traverse (Systemd.outdatedInvocation Systemd.User) names

samePass :: (String -> IO ()) -> FilePath -> FilePath -> [Text] -> IO ()
samePass step unitDir tmp names = do
    let confOf n = tmp </> Text.unpack n <> ".conf"
        cfgOf n = (service unitDir n){Systemd.config_scope = Systemd.User, Systemd.config_service = sleeper, Systemd.config_install = Systemd.Install "default.target"}
        sleeper = Systemd.Service Systemd.Simple "" "" "0022" (Systemd.Start "/bin/sleep" ["infinity"]) Systemd.OnFailure Systemd.Process "/" Systemd.noHardening
        svc v n =
            Systemd.systemdServiceWatchingFresh
                Systemd.PlainDigest
                [confOf n]
                silent
                ignoreTrack
                (Track (\_ -> FS.filecontents (FS.FileContents (confOf n) v)))
                (cfgOf n)
        graph :: Text -> Op
        graph v = op "both" (deps [svc v n | n <- names]) id
        starts = traverse (\n -> showProperty n "InactiveExitTimestampMonotonic") names
        actives = traverse (\n -> showProperty n "ActiveState") names
    step "first pass: both installed and started"
    assertBool "first up failed" =<< runUp (graph ("v1" :: Text))
    assertEqual "" ["active", "active"] =<< actives
    first <- starts
    step "second pass, both watched files changed: both restarted in that pass"
    assertBool "second up failed" =<< runUp (graph "v2")
    assertEqual "" ["active", "active"] =<< actives
    second <- starts
    forM_ (zip3 names first second) $ \(n, a, b) ->
        assertBool (Text.unpack n <> " was not restarted in the pass its file changed") (a /= b)
    forM_ names $ \n -> assertEqual "" "no" =<< showProperty n "NeedDaemonReload"
    step "third pass, nothing changed: neither restarted"
    assertBool "third up failed" =<< runUp (graph "v2")
    third <- starts
    assertEqual "an unchanged pass restarted a unit" second third

-- | 'Systemd.systemdServiceWatchingAfter' over four passes.
afterPass :: (String -> IO ()) -> FilePath -> FilePath -> Text -> IO ()
afterPass step unitDir tmp name = do
    let conf = tmp </> "app.conf"
        cfg = (service unitDir name){Systemd.config_scope = Systemd.User, Systemd.config_service = sleeper, Systemd.config_install = Systemd.Install "default.target"}
        sleeper = Systemd.Service Systemd.Simple "" "" "0022" (Systemd.Start "/bin/sleep" ["infinity"]) Systemd.OnFailure Systemd.Process "/" Systemd.noHardening
        graph :: Text -> Op
        graph v = Systemd.systemdServiceWatchingAfter Systemd.PlainDigest [conf] silent ignoreTrack (Track (\_ -> FS.filecontents (FS.FileContents conf v))) cfg
        started = (,) <$> showProperty name "ActiveState" <*> showProperty name "InactiveExitTimestampMonotonic"
    writeFile conf "somebody else's"
    step "first pass"
    assertBool "first up failed" =<< runUp (graph "v1")
    first <- started
    assertEqual "" "active" (fst first)
    step "second identical pass"
    assertBool "second up failed" =<< runUp (graph "v1")
    assertEqual "restarted" first =<< started
    step "a change, then the same again"
    assertBool "third up failed" =<< runUp (graph "v2")
    third <- started
    assertBool "the change was not served by its own pass" (third /= first)
    assertBool "fourth up failed" =<< runUp (graph "v2")
    assertEqual "restarted" third =<< started

{- | 'Systemd.disablingOnDown' at Layer 0: the steps its @down@ takes, the
argv, and what the amendment leaves alone. The same @down@ runs against a
real user manager in 'userTests'.
-}
disablingTests :: [TestTree]
disablingTests =
    [ testCase "the unit file there: disable --now, scoped" $ do
        let cfg = service "/etc/systemd/system" "a.service"
        assertEqual "" [Just ["systemctl", "disable", "--now", "a.service"]] (map Systemd.disableStepArgv (Systemd.disableSteps cfg True Nothing))
        assertEqual "" [Just ["systemctl", "--user", "disable", "--now", "a.service"]] (map Systemd.disableStepArgv (Systemd.disableSteps cfg{Systemd.config_scope = Systemd.User} True (Just "/elsewhere")))
    , testCase "the unit file gone: stop if active, and the link only when it points at this unit file" $ do
        let cfg = service "/etc/systemd/system" "a.service"
            shown = map show . Systemd.disableSteps cfg False
        assertEqual "" "/etc/systemd/system/multi-user.target.wants/a.service" (Systemd.wantsLinkPath cfg)
        assertEqual "" [show (Systemd.StopIfActive Systemd.System "a.service"), show (Systemd.RemoveWantsLink "/etc/systemd/system/multi-user.target.wants/a.service")] (shown (Just "/etc/systemd/system/a.service"))
        assertEqual "" [show (Systemd.StopIfActive Systemd.System "a.service")] (shown (Just "/usr/lib/systemd/system/a.service"))
        assertEqual "" [show (Systemd.StopIfActive Systemd.System "a.service")] (shown Nothing)
    , testCase "on an authored service it is the default already: it changes nothing; over stoppingOnDown it puts back the default" $ do
        let cfg = service "/etc/systemd/system" "a.service"
            other = Systemd.systemdService silent ignoreTrack ignoreTrack (service "/etc/systemd/system" "b.service")
            plain = Systemd.systemdService silent ignoreTrack (Track (const other)) cfg
            folded g = Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps g)))
            row :: Act Extension -> (Ref, Text, Text, [Text])
            row act = (act.extension.ref, act.shorthand, act.extension.help, act.extension.notes)
            target = mkRef "systemd-unit" ("a.service" :: Text)
            opted = Systemd.stoppingOnDown silent cfg plain
        assertEqual "" (map row (folded plain)) (map row (folded (Systemd.disablingOnDown cfg plain)))
        assertEqual "" (map row (folded plain)) (map row (folded (Systemd.disablingOnDown cfg opted)))
        assertEqual "stoppingOnDown touches only its own unit's node" [r | r@(ref, _, _, _) <- map row (folded plain), ref /= target] [r | r@(ref, _, _, _) <- map row (folded opted), ref /= target]
        assertBool "the note names no more than the unit and the link" ("multi-user.target.wants/a.service" `Text.isInfixOf` Systemd.disablingNote cfg)
    , testCase "the link removal for real on a temporary directory: the dangling link to this unit goes, another stays" $ withTempDir $ \dir -> do
        let cfg = service dir "salmon-disabling-test-nonexistent.service"
            wants = dir </> "multi-user.target.wants"
            mine = Systemd.wantsLinkPath cfg
            theirs = wants </> "x.service"
        createDirectoryIfMissing True wants
        createFileLink (Systemd.unitFilePath cfg) mine
        createFileLink "/usr/lib/systemd/system/x.service" theirs
        mapM_ Systemd.runDisableStep [s | s@(Systemd.RemoveWantsLink _) <- Systemd.disableSteps cfg False (Just (Systemd.unitFilePath cfg))]
        assertBool "our dangling link stayed" . not =<< pathExists mine
        assertBool "a link not to this unit was removed" =<< pathExists theirs
    ]
  where
    pathExists p = either (const False) (const True) <$> (try (getSymbolicLinkTarget p) :: IO (Either IOError FilePath))

{- | Every authored service (the four entry points, either scope) has
'Systemd.disablingOnDown''s @down@ without asking (projectz feature
1760ba6f, the owner's option A), and the representative changes by exactly
one note on the service node: its @ref@ and @help@, and its unit file node
(@ref@, @help@, @notes@, the bytes it writes), are what they were. Pinned
both ways: against literals for one config, and against
'Systemd.stoppingOnDown', the opt-out, which renders what the node rendered
before.
-}
defaultDownTests :: [TestTree]
defaultDownTests =
    [ testProperty "every entry point, either scope: the service node is as before but for one note, and the opt-out takes it off" $
        forAll genCase $ \(builder, scope, d, name, watched) ->
            let cfg = (service d name){Systemd.config_scope = scope}
                g = build builder watched cfg
                opted = Systemd.stoppingOnDown silent cfg g
                target = mkRef "systemd-unit" name
                rows o = [(act.extension.ref, act.shorthand, act.extension.help, act.extension.notes) | act <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o)))]
                svc o = [(sh, h, ns) | (r, sh, h, ns) <- rows o, r == target]
             in counterexample (show (builder, scope, d, name, watched)) $
                    svc g === [("systemd-service", "installs a systemd-unit and up it", [Systemd.disablingNote cfg])]
                        .&&. svc opted === [("systemd-service", "installs a systemd-unit and up it", [])]
                        .&&. [r | r@(ref, _, _, _) <- rows g, ref /= target] === [r | r@(ref, _, _, _) <- rows opted, ref /= target]
    , testCase "pinned: the unit file and the service's ref and help for one config, and its one new note" $ do
        let cfg = service "/etc/systemd/system" "pinned.service"
            dag = Dag.foldDag Dag.sameRepresentative (evalDeps (Systemd.systemdService silent ignoreTrack ignoreTrack cfg))
            nodes = Map.elems (Dag.dagNodes dag)
            pick sh = [(act.extension.ref, act.extension.help, act.extension.notes) | act <- nodes, act.shorthand == sh]
        assertEqual
            "the unit file's bytes"
            "[Unit]\nDescription=a service\nAfter=network-online.target\n\n\n[Service]\nType=simple\nUser=nobody\nGroup=nogroup\nUMask=0022\nExecStart=/bin/true\nRestart=on-failure\nKillMode=process\nWorkingDirectory=/\n\n\n[Install]\nWantedBy=multi-user.target\n\n"
            (Systemd.render_config cfg)
        assertEqual
            "the unit file node, as filecontents renders it"
            [ (act.extension.ref, act.extension.help, act.extension.notes)
            | Just act <- [opAct (FS.filecontents (FS.FileContents "/etc/systemd/system/pinned.service" (Systemd.render_config cfg)))]
            ]
            (pick "file-contents")
        assertEqual
            "the service node"
            [
                ( mkRef "systemd-unit" ("pinned.service" :: Text)
                , "installs a systemd-unit and up it"
                , ["run down disables pinned.service (systemctl disable --now), so /etc/systemd/system/multi-user.target.wants/pinned.service does not dangle"]
                )
            ]
            (pick "systemd-service")
    , testCase "the steps of the default down, either scope, with the file there and gone" $ do
        let sys = service "/etc/systemd/system" "a.service"
            usr = (service "/home/u/.config/systemd/user" "a.service"){Systemd.config_scope = Systemd.User, Systemd.config_install = Systemd.Install "default.target"}
        assertEqual "" [Just ["systemctl", "disable", "--now", "a.service"]] (map Systemd.disableStepArgv (Systemd.disableSteps sys True Nothing))
        assertEqual "" [Just ["systemctl", "--user", "disable", "--now", "a.service"]] (map Systemd.disableStepArgv (Systemd.disableSteps usr True Nothing))
        assertEqual
            ""
            [show (Systemd.StopIfActive Systemd.User "a.service"), show (Systemd.RemoveWantsLink "/home/u/.config/systemd/user/default.target.wants/a.service")]
            (map show (Systemd.disableSteps usr False (Just "/home/u/.config/systemd/user/a.service")))
        assertEqual "" [show (Systemd.StopIfActive Systemd.User "a.service")] (map show (Systemd.disableSteps usr False (Just "/etc/systemd/user/a.service")))
    , testCase "every authored service in a graph carries the note: two services, two notes, each on its own node" $ do
        let a = service "/etc/systemd/system" "a.service"
            b = (service "/home/u/.config/systemd/user" "b.service"){Systemd.config_scope = Systemd.User, Systemd.config_install = Systemd.Install "default.target"}
            g = op "both" (deps [Systemd.systemdService silent ignoreTrack ignoreTrack a, Systemd.systemdServiceWatchingKeyed ["/etc/b.conf"] silent ignoreTrack ignoreTrack b]) id
        assertEqual "" (sort [[Systemd.disablingNote a], [Systemd.disablingNote b]]) (sort (authoredServiceNotes g))
        assertEqual "" "run down disables b.service (systemctl disable --now), so /home/u/.config/systemd/user/default.target.wants/b.service does not dangle" (Systemd.disablingNote b)
    ]
  where
    build :: Int -> [FilePath] -> Systemd.Config -> Op
    build 0 _ = Systemd.systemdService silent ignoreTrack ignoreTrack
    build 1 w = Systemd.systemdServiceWatching w silent ignoreTrack ignoreTrack
    build 2 w = Systemd.systemdServiceWatchingKeyed w silent ignoreTrack ignoreTrack
    build _ w = Systemd.systemdServiceWatchingFresh Systemd.PlainDigest w silent ignoreTrack ignoreTrack
    genCase :: Gen (Int, Systemd.Scope, FilePath, Text, [FilePath])
    genCase = do
        builder <- elements [0, 1, 2, 3]
        scope <- elements [Systemd.System, Systemd.User]
        d <- ("/" <>) . intercalate "/" <$> listOf1 (listOf1 (elements "abcxyz-_."))
        name <- (\x -> Text.pack x <> ".service") <$> listOf1 (elements "abcxyz0123-_@")
        watched <- listOf (("/etc/" <>) <$> listOf1 (elements "abc.-"))
        pure (builder, scope, d, name, watched)

{- | The notes of every @systemd-service@ node of a graph (folded): for a
recipe's spec to pin which of its nodes carry 'Systemd.disablingNote'.
-}
authoredServiceNotes :: Op -> [[Text]]
authoredServiceNotes g =
    [act.extension.notes | act <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps g))), act.shorthand == "systemd-service"]

showProperty :: Systemd.UnitTarget -> String -> IO Text
showProperty target property = do
    (_, out, _) <- readProcessWithExitCode "systemctl" ["--user", "show", Text.unpack target, "--property=" <> property, "--value"] ""
    pure (Text.strip (Text.pack out))

-- | As in "Test.SystemdJobSpec": the user's unit directory, or a loud skip.
withUserUnits :: (FilePath -> IO ()) -> IO ()
withUserUnits act = do
    uid <- getRealUserID
    (managerCode, managerOut, _) <- askUserManager
    let manager = managerCode == ExitSuccess || Text.strip (Text.pack managerOut) `elem` ["degraded", "starting"]
    dir <- getXdgDirectory XdgConfig ("systemd" </> "user")
    present <- doesDirectoryExist dir
    case () of
        _
            | uid == 0 -> skip "running as root; this test is the user-scope one"
            | not manager -> skip "no `systemd --user` manager is answering"
            | not present -> skip (dir <> " does not exist")
            | otherwise -> act dir
  where
    skip why = hPutStrLn stderr ("SKIPPED: " <> why <> "; no unit was run by a real systemd")

{- | Two service names nothing real has, and a cleanup by those exact names
that does not trust the nodes' own @down@.
-}
withFreshServices :: FilePath -> ([Text] -> IO a) -> IO a
withFreshServices = withFreshServicesNamed ["a", "b"]

withFreshServicesNamed :: [String] -> FilePath -> ([Text] -> IO a) -> IO a
withFreshServicesNamed endings unitDir = bracket fresh cleanup
  where
    fresh = do
        now <- getPOSIXTime
        pid <- getProcessID
        let stem = "salmon-watch-fresh-test-" <> showHex (floor (now * 1000000) :: Integer) "" <> "-" <> show pid
        pure [Text.pack (stem <> "-" <> x <> ".service") | x <- endings]
    cleanup names = do
        let quiet cmd args = void (readProcessWithExitCode cmd args "")
        forM_ names $ \n -> do
            quiet "systemctl" ["--user", "disable", "--now", Text.unpack n]
            -- a dangling link is not a file to doesFileExist, so remove without asking
            forM_ [unitDir </> Text.unpack n, unitDir </> "default.target.wants" </> Text.unpack n] $ \p ->
                void (try (removeFile p) :: IO (Either IOError ()))
        quiet "systemctl" ["--user", "daemon-reload"]
        forM_ names $ \n -> quiet "systemctl" ["--user", "reset-failed", Text.unpack n]
