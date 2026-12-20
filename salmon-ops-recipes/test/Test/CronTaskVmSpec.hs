{- | A 'Cron.crontask' entry actually fires on a real machine (projectz feature
@ecc9bd66@, "Layer 3: CronTask job actually fires in a guest").

The pass is "SreBox.CronFires" (a job script, and a @cron.d@ entry running it
every minute), run on a qemu guest by @salmon-crontask-fixture@, a static
binary copied in. The guest's own cron daemon (Debian's @cron@, installed and
enabled in the tree) is what fires it. One boot:

* @run up@ exits 0 and @\/etc\/cron.d\/salmon-NAME@ holds exactly what
  'Cron.renderCronFile' renders;
* the job fires, then fires again on a later tick, each time as the user of
  the cron line, about a minute apart (no cron restart: the daemon picks the
  new file up by itself), and each time with the whole line: its @'%s'@
  argument (escaped by 'Cron.renderCronFile', feature @da2b0319@) reached
  @date@ as @%s@ and the word after it was not cut off;
* @run down@ exits 0, the file is gone, and the job does not fire across the
  next two minute boundaries.

No root needed, and its own tree: the guest boots @crontask@ ('ownRootfs',
@SALMON_TEST_VMS_ROOT\/crontask\/root@), a tree built the way the smoke one
is (@salmon-qemu-smoke-rootfs-fixture "$USER" TREE@, or rootless under
@salmon-qemu-rootless-rootfs build@; see "Test.QemuSmokeSpec"), and booted by
no other spec. The entry lands in that tree's @\/etc\/cron.d@ for real and
@run down@ takes it out: after the case the host checks the tree has no
entry left. A run that failed before its @run down@ leaves the entry behind,
so the boot first removes it in the guest ('clearLeftovers', said on stderr
when there was one). The state directory is in @\/run@, the fixture in
@\/tmp@ (both tmpfs). Opt-in with @SALMON_TEST_VMS=1@; without the tree or
the fixture the case skips loudly, naming the command that builds it.

Not covered: a 'Cron.gatedCrontask' firing. The guest has no @curl@ (and
no network to install it), and the gate runs @curl@; a gated entry there
would fail every tick with "curl: not found".

Layer 0 here: the graph's shape, the cron file and script it renders, the
spec's JSON, and properties of the cron line.
-}
module Test.CronTaskVmSpec (
    tests,
    vmTests,
    cronDReadsName,
) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, unless)
import qualified Data.Aeson as Aeson
import Data.Char (isAlphaNum, isSpace)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (doesFileExist, doesPathExist, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName, (</>))
import System.IO (hPutStrLn, stderr)
import Test.QuickCheck
import Test.Tasty (DependencyType (AllFinish), TestTree, sequentialTestGroup, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension (..), Op, deps, evalDeps, noop)
import qualified Salmon.Builtin.Nodes.CronTask as Cron
import Salmon.Op.Actions (Act (..))
import Salmon.Op.OpGraph (OpGraph (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import qualified SreBox.CronFires as CF
import qualified SreBox.GuestFixtures as GuestFixtures
import Test.CronTaskPercentSpec (cronReads)
import Test.Harness (vmRootfs, VmAccess, hasVmPrivileges, quoteForRemoteShell, scpToVm, sshToVm, vmTierOptInSkip, vmTierOptedIn, withTempDir, withVm)

tests :: TestTree
tests =
    testGroup
        "CronTask fires (Layer 0: the guest pass)"
        [ testCase "graph shape: crontask <- script <- state directory" graphShape
        , testCase "the cron file it renders" renderedCronFile
        , testCase "the job script it renders" renderedScript
        , testCase "node help, and no notes" helpAndNotes
        , testCase "cron.d reads the entry's file name" readsName
        , testProperty "the spec's JSON round-trips" propSpecJson
        , testProperty "one cron line: five fields, the user, /bin/sh, the script" propCronLine
        , testProperty "cron reads the line whole: its % is escaped" propNoBarePercent
        , testProperty "two names in one graph: no conflict, nothing shared" propTwoNames
        , testProperty "cronDReadsName: only letters, digits, - and _" propReadsName
        ]

vmTests :: TestTree
vmTests =
    sequentialTestGroup
        "CronTask fires (Layer 3, the guest's own cron daemon)"
        AllFinish
        [ testCase "a crontask entry fires every minute as its user, and stops after run down" cronFiresOnGuest
        ]

-------------------------------------------------------------------------------
-- Layer 0

spec0 :: CF.Spec
spec0 = CF.defaultSpec "salmon-cron-fires"

refsOf :: Op -> [Ref]
refsOf o = Map.keys (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o)))

graphShape :: Assertion
graphShape = do
    let dag = Dag.foldDag Dag.sameRepresentative (evalDeps (CF.cronFires spec0))
        state = mkRef "shared-directory" ("/run/salmon-cron-fires" :: FilePath)
        script = mkRef "file-contents" ("/run/salmon-cron-fires/job.sh" :: FilePath)
        entry = mkRef "crontask" ("/etc/cron.d/salmon-salmon-cron-fires" :: FilePath)
    sort (Map.keys (Dag.dagNodes dag)) @?= sort [state, script, entry]
    assertBool "no conflicts" (null (Dag.dagConflicts dag))
    Dag.dependenciesOf dag entry @?= [script]
    Dag.dependenciesOf dag script @?= [state]

renderedCronFile :: Assertion
renderedCronFile =
    Cron.renderCronFile Nothing (CF.cronTask spec0)
        @?= Text.unlines
            [ "# salmon-task: salmon-cron-fires"
            , "* * * * * root /bin/sh /run/salmon-cron-fires/job.sh '\\%s' full-line"
            ]

renderedScript :: Assertion
renderedScript =
    CF.renderScript spec0
        @?= Text.unlines
            [ "#!/bin/sh"
            , "# the job of salmon's cron-fires test"
            , "echo \"$(date +\"$1\") $(id -un) $2\" >> /run/salmon-cron-fires/fires"
            ]

helpAndNotes :: Assertion
helpAndNotes = do
    let e = theNode "crontask" (CF.cronFires spec0)
    e.help @?= "setup /bin/sh at /etc/cron.d/salmon-salmon-cron-fires"
    e.notes @?= []

theNode :: Text -> Op -> Extension
theNode short o = case [a.extension | a <- Map.elems (Dag.dagNodes dag), a.shorthand == short] of
    [e] -> e
    es -> error ("expected one " <> Text.unpack short <> " node, found " <> show (length es))
  where
    dag = Dag.foldDag Dag.sameRepresentative (evalDeps o)

{- | Whether Debian's cron reads a file of this name in @\/etc\/cron.d@: it
skips any name with a character other than a letter, a digit, @-@ or @_@
(so a @.@ in a 'Cron.name' makes an entry cron silently ignores).
-}
cronDReadsName :: FilePath -> Bool
cronDReadsName n = not (null n) && all (\c -> (isAlphaNum c && c < '\128') || c == '-' || c == '_') n

readsName :: Assertion
readsName = assertBool (Cron.cronPath (CF.cronTask spec0)) (cronDReadsName (takeFileName (Cron.cronPath (CF.cronTask spec0))))

genName :: Gen Text
genName = Text.pack <$> ((:) <$> elements ['a' .. 'z'] <*> listOf (elements ('-' : '_' : ['a' .. 'z'] <> ['0' .. '9'])))

genSpec :: Gen CF.Spec
genSpec = do
    name <- genName
    dir <- elements ["/run", "/var/lib", "/srv/salmon"]
    user <- elements ["root", "nobody", "postgres"]
    pure (CF.Spec name (dir </> Text.unpack name) user)

propSpecJson :: Property
propSpecJson = forAll genSpec $ \s -> Aeson.eitherDecode (Aeson.encode s) === Right s

cronLines :: CF.Spec -> [Text]
cronLines s = [l | l <- Text.lines (Cron.renderCronFile Nothing (CF.cronTask s)), not (Text.null l), not ("#" `Text.isPrefixOf` l)]

propCronLine :: Property
propCronLine = forAll genSpec $ \s ->
    case cronLines s of
        [l] -> Text.words l === ["*", "*", "*", "*", "*", s.specUser, "/bin/sh", Text.pack (CF.scriptPath s), "'\\%s'", "full-line"]
        ls -> counterexample (show ls) False

{- | cron turns a bare @%@ on the command part of a line into a newline and
cuts the line there: by the test's model of cron ('cronReads'), this line
is read whole, and cron hands the shell the date format as @'%s'@.
-}
propNoBarePercent :: Property
propNoBarePercent = forAll genSpec $ \s -> case cronLines s of
    [l] ->
        let (handed, stdin) = cronReads l
         in counterexample (show l) (stdin === Nothing .&&. ("'%s' full-line" `Text.isSuffixOf` handed) === True)
    ls -> counterexample (show ls) False

propTwoNames :: Property
propTwoNames = forAll ((,) <$> genName <*> genName) $ \(a, b) ->
    a /= b ==>
        let sa = CF.defaultSpec a
            sb = CF.defaultSpec b
            both = (noop "both"){predecessors = deps [CF.cronFires sa, CF.cronFires sb]}
            dag = Dag.foldDag Dag.sameRepresentative (evalDeps both)
            shared = [r | r <- refsOf (CF.cronFires sa), r `elem` refsOf (CF.cronFires sb)]
         in conjoin
                [ counterexample "conflicts" (null (Dag.dagConflicts dag))
                , Map.size (Dag.dagNodes dag) === 7 -- three each, and the root
                , shared === []
                ]

propReadsName :: Property
propReadsName = forAll genName $ \n ->
    conjoin
        [ property (cronDReadsName (takeFileName (Cron.cronPath (CF.cronTask (CF.defaultSpec n)))))
        , property (not (cronDReadsName (Text.unpack n <> ".bak")))
        , property (not (cronDReadsName ""))
        ]

-------------------------------------------------------------------------------
-- Layer 3

fixtureName :: String
fixtureName = "salmon-crontask-fixture"

-- | This spec's own tree, booted by no other spec (see the module header).
ownRootfs :: FilePath
ownRootfs = vmRootfs "crontask"

-- | Where the guest keeps the spec (a tmpfs).
guestWork :: FilePath
guestWork = "/run/salmon-crontask-test"

guestBin :: FilePath
guestBin = "/tmp/" <> fixtureName

-- | Every reason this cannot run here, each skipped loudly; else the fixture's path.
requireGuest :: (FilePath -> IO ()) -> IO ()
requireGuest act = do
    optedIn <- vmTierOptedIn
    privileged <- hasVmPrivileges
    hasQemu <- (/= Nothing) <$> findExecutable "qemu-system-x86_64"
    hasRootfs <- doesFileExist (ownRootfs <> "/etc/issue")
    hasCron <- doesFileExist (ownRootfs <> "/usr/sbin/cron")
    fixture <- GuestFixtures.lookupGuestBinary fixtureName
    root <- GuestFixtures.defaultOutputRoot
    case fixture of
        _
            | not optedIn -> skip vmTierOptInSkip
            | not privileged -> skip "needs root, or ip/qemu-system-x86_64 setcap'd (see Test.Harness.hasVmPrivileges)"
            | not hasQemu -> skip "qemu-system-x86_64 not found on PATH"
            | not hasRootfs -> skip ("no VM rootfs at " <> ownRootfs <> " (build it with salmon-qemu-smoke-rootfs-fixture \"$USER\" " <> ownRootfs <> ", as root or under salmon-qemu-rootless-rootfs build; see Test.QemuSmokeSpec)")
            | not hasCron -> skip ("no /usr/sbin/cron in " <> ownRootfs <> " (a rootfs with Debian's cron package installed and enabled)")
        Nothing ->
            skip
                ( "no container-built "
                    <> fixtureName
                    <> " under "
                    <> root
                    <> " (salmon-guest-fixtures config build --static --target "
                    <> fixtureName
                    <> " | salmon-guest-fixtures run up)"
                )
        Just path -> act path

skip :: String -> IO ()
skip msg = hPutStrLn stderr ("SKIPPED: " <> msg)

q :: String -> String
q = quoteForRemoteShell

-- | @sh -c SCRIPT@ on the guest, cut at two minutes there.
guestSh :: VmAccess -> String -> IO (ExitCode, String, String)
guestSh access s = sshToVm access ["timeout", "120", "sh", "-c", q s]

guestOk :: VmAccess -> String -> String -> IO String
guestOk access what s = do
    (code, out, err) <- guestSh access s
    unless (code == ExitSuccess) $
        assertFailure (what <> ": " <> show code <> "\nstdout: " <> out <> "\nstderr: " <> err)
    pure out

-- | Asks @cond@ on the guest every two seconds until it holds or @seconds@ have passed.
waitFor :: VmAccess -> Int -> String -> IO Bool
waitFor access seconds cond = go seconds
  where
    go n = do
        (code, _, _) <- guestSh access cond
        if code == ExitSuccess
            then pure True
            else
                if n <= 0
                    then pure False
                    else threadDelay 2000000 >> go (n - 2)

passOnGuest :: VmAccess -> String -> FilePath -> IO (ExitCode, String)
passOnGuest access verb guestSpec = do
    (code, out, err) <- guestSh access (q guestBin <> " " <> verb <> " " <> q guestSpec <> " 2>&1")
    pure (code, out <> err)

{- | The @fires@ log, one @(epoch seconds, user)@ per line; none when it is
absent. A line is three words, the last @full-line@: the whole cron line
ran, with its @%s@ handed to @date@ as written.
-}
readFires :: VmAccess -> CF.Spec -> IO [(Int, String)]
readFires access s = do
    out <- guestOk access "reading fires" ("cat " <> q (CF.firesPath s) <> " 2>/dev/null || true")
    pure [parse l | l <- lines out, not (all isSpace l)]
  where
    parse l = case words l of
        [t, u, "full-line"] | [(n, "")] <- reads t -> (n, u)
        _ -> error ("a fires line that is not \"SECONDS USER full-line\" (was the cron line cut at its %, or the % not un-escaped?): " <> show l)

firesAtLeast :: CF.Spec -> Int -> String
firesAtLeast s n = "[ \"$(cat " <> q (CF.firesPath s) <> " 2>/dev/null | wc -l)\" -ge " <> show n <> " ]"

-- | What cron said about itself, for a failure message.
cronJournal :: VmAccess -> IO String
cronJournal access = do
    (_, out, err) <- guestSh access "journalctl -u cron --no-pager -n 40; ls -la /etc/cron.d"
    pure (out <> err)

cronFiresOnGuest :: Assertion
cronFiresOnGuest = requireGuest $ \fixture -> do
    withTempDir $ \tmp -> withVm ownRootfs $ \access -> do
        let s = CF.defaultSpec "salmon-cron-fires"
            task = CF.cronTask s
            entry = Cron.cronPath task
            guestSpec = guestWork </> "spec.json"
            local = tmp </> "spec.json"
        -- the guest's cron daemon is running before anything is declared
        cronUp <- waitFor access 60 "systemctl is-active --quiet cron"
        unless cronUp $ cronJournal access >>= \j -> assertFailure ("cron is not active on the guest:\n" <> j)
        clearLeftovers access entry
        _ <- guestOk access "the work directory" ("mkdir -p " <> q guestWork)
        Aeson.encodeFile local s
        scpToVm access fixture guestBin
        scpToVm access local guestSpec

        -- run up: the entry is what renderCronFile renders
        (code1, out1) <- passOnGuest access "up" guestSpec
        assertEqual ("run up:\n" <> out1) ExitSuccess code1
        written <- guestOk access "reading the entry" ("cat " <> q entry)
        written @?= Text.unpack (Cron.renderCronFile Nothing task)

        -- it fires, then fires again on a later tick
        first <- waitFor access 150 (firesAtLeast s 1)
        unless first $ cronJournal access >>= \j -> assertFailure ("the job never fired within 150 s of run up:\n" <> j)
        second <- waitFor access 100 (firesAtLeast s 2)
        unless second $ cronJournal access >>= \j -> assertFailure ("the job fired once, not twice, within 100 s:\n" <> j)
        fires <- readFires access s
        forM_ fires $ \(_, u) -> assertEqual "the user the job ran as" (Text.unpack s.specUser) u
        case map fst fires of
            (t1 : t2 : _) ->
                assertBool ("two fires " <> show (t2 - t1) <> " s apart, not about a minute") (t2 - t1 >= 50 && t2 - t1 <= 70)
            ts -> assertFailure ("fires: " <> show ts)

        -- run down: the entry is gone and nothing fires across two minute boundaries
        (code2, out2) <- passOnGuest access "down" guestSpec
        assertEqual ("run down:\n" <> out2) ExitSuccess code2
        (gone, _, _) <- guestSh access ("test ! -e " <> q entry)
        assertEqual (entry <> " is still there after run down") ExitSuccess gone
        -- a job cron had already started when the entry went may still append
        threadDelay 5000000
        before <- length <$> readFires access s
        threadDelay 125000000
        after <- length <$> readFires access s
        assertEqual "fires after run down" before after
    let entryInTree = ownRootfs </> dropWhile (== '/') (Cron.cronPath (CF.cronTask (CF.defaultSpec "salmon-cron-fires")))
    leftInTree <- doesPathExist entryInTree
    assertBool (entryInTree <> " is still in the tree after run down") (not leftInTree)

{- | Removes the entry, in the guest: what a run that failed before its
@run down@ left in the tree. Not salmon's @down@ (that is what the case tests).
-}
clearLeftovers :: VmAccess -> FilePath -> IO ()
clearLeftovers access entry = do
    out <- guestOk access "clearing an earlier run's entry" ("if test -e " <> q entry <> "; then rm -f " <> q entry <> " && echo " <> q entry <> "; fi")
    unless (all isSpace out) $
        hPutStrLn stderr ("NOTE: removed what an earlier run left in " <> ownRootfs <> ": " <> out)
