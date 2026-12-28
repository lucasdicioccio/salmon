{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What the script of "SreBox.PostgresBackup" leaves on disk when it is run,
which its text ("Test.PostgresBackupSpec") cannot show: a dump that fails
halfway must not look like a backup, and a dump must be its owner's alone.

'tests' runs the real script under a real @bash@ and @gzip@ with a stand-in
@pg_dump@ first on that one process's @PATH@. 'sandboxTests' (Layer 2) runs
the script 'Backup.defaultBackupConfig' gives in a disposable Debian
container, against a real Postgres whose last table cannot be read.
-}
module Test.PostgresBackupRunSpec (tests, sandboxTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try)
import Control.Monad (unless, void, when)
import Data.Bits ((.&.))
import Data.Char (isDigit)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sort)
import Data.Maybe (isJust)
import qualified Data.Text as Text
import System.Directory (createDirectory, createDirectoryIfMissing, doesFileExist, listDirectory)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName, (</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import System.Posix.Signals (sigKILL, sigTERM, signalProcess, signalProcessGroup)
import System.Posix.Types (FileMode)
import System.Process (CreateProcess (..), ProcessHandle, createProcess, getPid, getProcessExitCode, proc, readCreateProcessWithExitCode, readProcessWithExitCode, waitForProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (Gen, Property, counterexample, elements, forAll, ioProperty, listOf, testProperty, withNumTests, (.&&.), (=/=), (===))

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Builtin.Nodes.Podman as Podman
import Test.Harness (podmanExecCapture, podmanExec_, requireExecutable, runUp, withContainerPorts, withTempDir, writeExecutable)

import qualified SreBox.PostgresBackup as Backup

tests :: TestTree
tests =
    testGroup
        "SreBox.PostgresBackup, the script run with a stand-in pg_dump"
        [ testCase "a dump that fails halfway leaves nothing, and is not a recent backup" failedDump
        , testCase "a failed run leaves the good dump of the same name alone" failedOverGood
        , testCase "a good dump is whole, 0600, in a folder created 0700, whatever the umask" goodDump
        , testCase "a dump still being written is not a recent backup, and has no dump's name" unfinishedDump
        , testCase "a killed run's partial dump is removed by a later run, a running one's is not" leftovers
        , testCase "a run that is asked to stop removes its partial dump" terminated
        , testCase "a failed run shows as failed beside a recent dump, until a run finishes" failureShows
        , testCase "a failed upload shows as failed, the dump being whole" failedUploadShows
        , testCase "a job that is the account to dump as runs no sudo; another one does" sudoOnlyAsSomebodyElse
        , testCase "the upload is given a whole dump, under its name" uploadSeesTheDump
        , testCase "a failed dump is not uploaded" failedIsNotUploaded
        , testCase "run up closes the dumps and the folder that were there before" closesOldDumps
        , testCase "run up closes the dumps in a folder that holds other things, not the folder" sharedFolderStaysOpen
        , testProperty "any prefix and suffix: a good run writes the one file, a failed run none" (withNumTests 40 prop_anyName)
        ]

-------------------------------------------------------------------------------
-- The stand-in world.

data World = World
    { shims :: FilePath
    , scratch :: FilePath
    , dumps :: FilePath
    }

-- | Fresh directories; the dumps' own is not created.
withWorld :: (World -> IO a) -> IO a
withWorld act = withTempDir $ \tmp -> do
    let w = World{shims = tmp </> "bin", scratch = tmp </> "scratch", dumps = tmp </> "dumps"}
    createDirectory w.shims
    createDirectory w.scratch
    act w

-- | What a scheduled run of 'config' that failed leaves.
mark :: FilePath
mark = ".salmon-failed-app_"

-- | What 'goodPgDump' writes.
goodSql :: String
goodSql = "-- PostgreSQL database dump\nCOPY t FROM stdin;\ncanary\n\\.\n-- PostgreSQL database dump complete\n"

goodPgDump, failingPgDump, waitingPgDump :: World -> IO ()
goodPgDump w = pgDump w $ "cat <<'SQL'\n" <> goodSql <> "SQL\n"
failingPgDump w = pgDump w "echo '-- PostgreSQL database dump'; echo 'COPY t FROM stdin;'; echo 'pg_dump: error: connection lost' >&2; exit 1\n"
-- | Writes half, says it did, and goes on once told to.
waitingPgDump w =
    pgDump w $
        "echo '-- PostgreSQL database dump'\ntouch '"
            <> (w.scratch </> "halfway")
            <> "'\nwhile [ ! -e '"
            <> (w.scratch </> "go on")
            <> "' ] && [ -d '"
            <> w.scratch
            <> "' ]; do sleep 0.05; done\necho 'rest'\n"

pgDump :: World -> String -> IO ()
pgDump w body = writeExecutable (w.shims </> "pg_dump") ("#!/bin/bash\n" <> body)

config :: World -> Backup.PgBackupConfig
config w =
    (Backup.defaultBackupConfig "app" Nothing)
        { Backup.pgb_dir = w.dumps
        , Backup.pgb_scriptPath = w.scratch </> "backup.sh"
        , Backup.pgb_sudoUser = Nothing
        , Backup.pgb_osUser = "root"
        }

stamped :: Text.Text -> Backup.PgBackupConfig -> Backup.PgBackupConfig
stamped stamp cfg = cfg{Backup.pgb_fixedTimestamp = Just stamp}

-- | The script under the usual umask, with the stand-ins found first, and
-- these redirections.
scriptProcess :: String -> World -> Backup.PgBackupConfig -> IO CreateProcess
scriptProcess redirections w cfg = do
    environment <- getEnvironment
    let path = w.shims <> maybe "" (":" <>) (lookup "PATH" environment)
    pure
        (proc "bash" ["-c", "umask 022; exec bash -c \"$1\"" <> redirections, "bash", Text.unpack (Backup.renderBackupScript cfg)])
            { env = Just (("PATH", path) : filter ((/= "PATH") . fst) environment)
            }

runScript :: World -> Backup.PgBackupConfig -> IO (ExitCode, String, String)
runScript w cfg = scriptProcess "" w cfg >>= \p -> readCreateProcessWithExitCode p ""

mustSucceed :: World -> Backup.PgBackupConfig -> IO ()
mustSucceed w cfg = do
    (code, out, err) <- runScript w cfg
    assertEqual (out <> err) ExitSuccess code

mustFail :: World -> Backup.PgBackupConfig -> IO ()
mustFail w cfg = do
    (code, _, _) <- runScript w cfg
    assertBool "the run reports its failure" (code /= ExitSuccess)

-- | A run in the background, in a process group of its own, killed on exit.
withRunning :: World -> Backup.PgBackupConfig -> (ProcessHandle -> IO a) -> IO a
withRunning w cfg act = bracket start stopGroup (act . fst)
  where
    start = do
        p <- scriptProcess " </dev/null >/dev/null 2>&1" w cfg
        (_, _, _, h) <- createProcess p{create_group = True}
        group <- getPid h
        pure (h, group)

    -- the group is kept from the start: once the script is reaped its handle
    -- has no pid, and what it started may still run
    stopGroup (h, group) = do
        mapM_ (\g -> void (tryIO (signalProcessGroup sigKILL g))) group
        void (waitForProcess h)
    tryIO :: IO () -> IO (Either IOException ())
    tryIO = try

entries :: FilePath -> IO [FilePath]
entries dir = sort <$> listDirectory dir

permissions :: FilePath -> IO FileMode
permissions path = (.&. 0o7777) . fileMode <$> getFileStatus path

-- | Whether any process has this among its arguments.
running :: FilePath -> IO Bool
running argument = do
    pids <- filter (all isDigit) <$> listDirectory "/proc"
    or <$> mapM holds pids
  where
    holds pid = do
        line <- try (readFile ("/proc" </> pid </> "cmdline") >>= \s -> length s `seq` pure s)
        pure (either (\(_ :: IOException) -> False) (elem argument . words . map (\c -> if c == '\0' then ' ' else c)) line)

backdate :: FilePath -> IO ()
backdate path = do
    (code, _, err) <- readProcessWithExitCode "touch" ["-d", "1 hour ago", path] ""
    assertEqual err ExitSuccess code

unzipped :: FilePath -> IO String
unzipped path = do
    (code, out, err) <- readProcessWithExitCode "gzip" ["-dc", path] ""
    assertEqual err ExitSuccess code
    pure out

eventually :: String -> IO Bool -> IO ()
eventually what cond = go (200 :: Int)
  where
    go 0 = assertFailure ("never happened: " <> what)
    go n = cond >>= \ok -> unless ok (threadDelay 50000 >> go (n - 1))

assertNoBackup :: Backup.PgBackupConfig -> IO ()
assertNoBackup cfg = do
    verdict <- Backup.checkBackupFreshness cfg
    case verdict of
        Failure _ -> pure ()
        other -> assertFailure ("the freshness check says " <> show other)

assertRecentBackup :: Backup.PgBackupConfig -> IO ()
assertRecentBackup cfg = Backup.checkBackupFreshness cfg >>= assertEqual "the freshness check" Success

-------------------------------------------------------------------------------

failedDump :: IO ()
failedDump = withWorld $ \w -> do
    failingPgDump w
    mustFail w (config w)
    entries w.dumps >>= assertEqual "what is left" [mark]
    assertNoBackup (config w)

failedOverGood :: IO ()
failedOverGood = withWorld $ \w -> do
    let cfg = stamped "20261226_031700" (config w)
    goodPgDump w
    mustSucceed w cfg
    failingPgDump w
    mustFail w cfg
    entries w.dumps >>= assertEqual "" ["app_20261226_031700.sql.gz"]
    unzipped (w.dumps </> "app_20261226_031700.sql.gz") >>= assertEqual "" goodSql

goodDump :: IO ()
goodDump = withWorld $ \w -> do
    let cfg = stamped "20261226_031700" (config w)
        file = w.dumps </> "app_20261226_031700.sql.gz"
    goodPgDump w
    mustSucceed w cfg
    entries w.dumps >>= assertEqual "" [takeFileName file]
    unzipped file >>= assertEqual "" goodSql
    permissions file >>= assertEqual "the dump's mode" 0o600
    permissions w.dumps >>= assertEqual "the folder's mode" 0o700
    assertRecentBackup cfg

unfinishedDump :: IO ()
unfinishedDump = withWorld $ \w -> do
    let cfg = stamped "20261226_031700" (config w)
    waitingPgDump w
    withRunning w cfg $ \h -> do
        eventually "the dump is halfway" (doesFileExist (w.scratch </> "halfway"))
        assertNoBackup cfg
        found <- entries w.dumps
        assertEqual "nothing is named like a dump" [] (filter (\n -> "app_" `isPrefixOf` n || ".sql.gz" `isSuffixOf` n) found)
        mapM (permissions . (w.dumps </>)) found >>= assertEqual "the partial file's mode" [0o600]
        writeFile (w.scratch </> "go on") ""
        waitForProcess h >>= assertEqual "" ExitSuccess
    entries w.dumps >>= assertEqual "" ["app_20261226_031700.sql.gz"]
    assertRecentBackup cfg

leftovers :: IO ()
leftovers = withWorld $ \w -> do
    let at stamp = stamped stamp (config w)
        halfway = eventually "the dump is halfway" (doesFileExist (w.scratch </> "halfway"))
    waitingPgDump w
    withRunning w (at "1") $ \_ -> halfway
    killed <- entries w.dumps
    assertEqual "a killed run leaves one partial file" 1 (length killed)
    assertNoBackup (at "1")
    mapM_ (backdate . (w.dumps </>)) killed
    readProcessWithExitCode "rm" [w.scratch </> "halfway"] "" >>= \(code, _, _) -> assertEqual "" ExitSuccess code
    withRunning w (at "2") $ \h -> do
        halfway
        -- as old as the leftover: only its lock tells it from one
        running <- filter (`notElem` killed) <$> entries w.dumps
        assertEqual "the running one" 1 (length running)
        mapM_ (backdate . (w.dumps </>)) running
        goodPgDump w
        mustSucceed w (at "3")
        entries w.dumps >>= assertEqual "the killed one's is gone, the running one's is not" (sort ("app_3.sql.gz" : running))
        writeFile (w.scratch </> "go on") ""
        waitForProcess h >>= assertEqual "" ExitSuccess
    entries w.dumps >>= assertEqual "" ["app_2.sql.gz", "app_3.sql.gz"]

terminated :: IO ()
terminated = withWorld $ \w -> do
    waitingPgDump w
    -- nothing of the run stays, not even the pg_dump the stopped script leaves
    let gone = eventually "no stand-in is left running" (not <$> running (w.shims </> "pg_dump"))
    flip (>>) gone $ withRunning w (config w) $ \h -> do
        eventually "the dump is halfway" (doesFileExist (w.scratch </> "halfway"))
        getPid h >>= mapM_ (signalProcess sigTERM)
        eventually "the run stops" (isJust <$> getProcessExitCode h)
        entries w.dumps >>= assertEqual "" [mark]

withUpload :: World -> Backup.PgBackupConfig
withUpload w = (stamped "20261226_031700" (config w)){Backup.pgb_gcs = Just (Backup.GcsDestination "bucket" "")}

-- | A @gcloud@ that keeps its argv and what the file it was given holds.
gcloudShim :: World -> IO ()
gcloudShim w =
    writeExecutable
        (w.shims </> "gcloud")
        ("#!/bin/bash\necho \"$@\" > '" <> (w.scratch </> "argv") <> "'\ncat \"$3\" > '" <> (w.scratch </> "uploaded.gz") <> "'\n")

uploadSeesTheDump :: IO ()
uploadSeesTheDump = withWorld $ \w -> do
    goodPgDump w
    gcloudShim w
    mustSucceed w (withUpload w)
    readFile (w.scratch </> "argv") >>= assertEqual "" ("storage cp " <> (w.dumps </> "app_20261226_031700.sql.gz") <> " gs://bucket/ --quiet\n")
    unzipped (w.scratch </> "uploaded.gz") >>= assertEqual "" goodSql

failedIsNotUploaded :: IO ()
failedIsNotUploaded = withWorld $ \w -> do
    failingPgDump w
    gcloudShim w
    mustFail w (withUpload w)
    doesFileExist (w.scratch </> "argv") >>= assertEqual "gcloud was run" False

failureShows :: IO ()
failureShows = withWorld $ \w -> do
    let cfg = config w
    goodPgDump w
    mustSucceed w cfg
    assertRecentBackup cfg
    mapM_ (backdate . (w.dumps </>)) =<< entries w.dumps
    failingPgDump w
    mustFail w cfg
    assertNoBackup cfg
    permissions (w.dumps </> mark) >>= assertEqual "the mark's mode" 0o600
    readFile (w.dumps </> mark) >>= assertEqual "the mark holds nothing" ""
    mustFail w cfg
    goodPgDump w
    mustSucceed w cfg
    assertRecentBackup cfg
    filter (== mark) <$> entries w.dumps >>= assertEqual "" []

failedUploadShows :: IO ()
failedUploadShows = withWorld $ \w -> do
    let cfg = (config w){Backup.pgb_gcs = Just (Backup.GcsDestination "bucket" "")}
    goodPgDump w
    writeExecutable (w.shims </> "gcloud") "#!/bin/bash\nexit 1\n"
    mustFail w cfg
    length . filter (".sql.gz" `isSuffixOf`) <$> entries w.dumps >>= assertEqual "the dump is there" 1
    assertNoBackup cfg

-- | @id@ and @sudo@ stand-ins: who the script thinks it is, and whether it asked.
sudoOnlyAsSomebodyElse :: IO ()
sudoOnlyAsSomebodyElse = withWorld $ \w -> do
    let cfg = (config w){Backup.pgb_sudoUser = Just "postgres", Backup.pgb_osUser = "postgres"}
        asked = w.scratch </> "asked"
        iAm who = writeExecutable (w.shims </> "id") ("#!/bin/bash\necho " <> who <> "\n")
    goodPgDump w
    writeExecutable (w.shims </> "sudo") ("#!/bin/bash\necho \"$@\" >'" <> asked <> "'\nshift 2\nexec \"$@\"\n")
    iAm "postgres"
    mustSucceed w cfg
    doesFileExist asked >>= assertEqual "sudo was run" False
    iAm "root"
    mustSucceed w cfg
    readFile asked >>= assertEqual "" "-u postgres pg_dump -d app\n"

-- | A folder and a dump as the script used to leave them.
oldDump :: World -> IO FilePath
oldDump w = do
    createDirectoryIfMissing True w.dumps
    setFileMode w.dumps 0o755
    let file = w.dumps </> "app_20261201_031700.sql.gz"
    writeFile file ""
    setFileMode file 0o644
    pure file

closesOldDumps :: IO ()
closesOldDumps = withWorld $ \w -> do
    file <- oldDump w
    runUp (Backup.backupScript (config w)) >>= assertEqual "run up" True
    permissions file >>= assertEqual "the dump's mode" 0o600
    permissions w.dumps >>= assertEqual "the folder's mode" 0o700

sharedFolderStaysOpen :: IO ()
sharedFolderStaysOpen = withWorld $ \w -> do
    file <- oldDump w
    let other = w.dumps </> "dpkg.status.0"
    writeFile other ""
    setFileMode other 0o644
    runUp (Backup.backupScript (config w)) >>= assertEqual "run up" True
    permissions file >>= assertEqual "the dump's mode" 0o600
    permissions other >>= assertEqual "somebody else's file" 0o644
    permissions w.dumps >>= assertEqual "the folder's mode" 0o755

prop_anyName :: Property
prop_anyName = forAll ((,) <$> genPart <*> genPart) $ \(prefix, suffix) -> ioProperty $ withWorld $ \w -> do
    let policy = Backup.NamingPolicy{Backup.np_prefix = Text.pack prefix, Backup.np_timestampFormat = "%Y", Backup.np_suffix = Text.pack suffix}
        cfg = stamped "7" (config w){Backup.pgb_naming = policy}
    failingPgDump w
    (failed, _, _) <- runScript w cfg
    afterFailure <- entries w.dumps
    goodPgDump w
    (succeeded, _, err) <- runScript w cfg
    afterSuccess <- entries w.dumps
    pure $
        counterexample "the failing run" (failed =/= ExitSuccess .&&. afterFailure === [])
            .&&. counterexample err (succeeded === ExitSuccess .&&. afterSuccess === [Backup.dumpNameFor policy "7"])
  where
    a =/= b = counterexample (show a) (a /= b)

-- | Characters a shell, @find@ or @mktemp@ could read as something else.
genPart :: Gen String
genPart = take 12 <$> listOf (elements "aX.~_- '\"`$*?[]\\!#&;(){}|<>é")

-------------------------------------------------------------------------------

sandboxTests :: TestTree
sandboxTests =
    testGroup
        "SreBox.PostgresBackup (Layer 2, a real Postgres in a podman sandbox)"
        [ testCase "a dump that fails halfway is no backup; the next good one restores, and is its owner's alone" realDumps
        , testCase "cron runs the default job as postgres, which has no sudo rights" (scheduledAsPostgres FreshFolder)
        , testCase "over an older salmon's folder of root's too, and a failing run shows as failed" (scheduledAsPostgres FolderOfRoots)
        ]

realDumps :: IO ()
realDumps = requireExecutable "podman" $
    withContainerPorts (Podman.Image "debian:trixie") [] $ \cid -> withTempDir $ \tmp -> do
        podmanExec_ cid ["apt-get", "update", "-qq"]
        podmanExec_ cid ["bash", "-c", "DEBIAN_FRONTEND=noninteractive apt-get install -y -qq postgresql sudo"]
        let sh_ script = podmanExec_ cid ["bash", "-c", script]
            sh script = podmanExecCapture cid ["bash", "-c", script]
            psql db sql = podmanExec_ cid ["sudo", "-u", "postgres", "psql", "-v", "ON_ERROR_STOP=1", "-d", db, "-tAc", sql]
            cfg = Backup.defaultBackupConfig "app" Nothing
            backup = podmanExecCapture cid ["bash", "-c", Text.unpack (Backup.renderBackupScript cfg)]
            -- the check reads this machine's disk: a copy, times and modes kept
            copied name = do
                let dest = tmp </> name
                (code, _, err) <- readProcessWithExitCode "podman" ["cp", cid <> ":" <> cfg.pgb_dir, dest] ""
                assertEqual err ExitSuccess code
                pure cfg{Backup.pgb_dir = dest}
            asReader command = podmanExecCapture cid ["sudo", "-u", "reader", "bash", "-c", command]

        sh_ "useradd reader && service postgresql start"
        waitFor "Postgres answers" (exitedWell <$> sh "sudo -u postgres psql -tAc 'SELECT 1'")
        podmanExec_ cid ["sudo", "-u", "postgres", "createdb", "app"]
        psql "app" "CREATE TABLE a_good AS SELECT 'canary-42' AS v"
        psql "app" "CREATE TABLE z_bad AS SELECT g FROM generate_series(1, 1000) g"
        -- the first page of the last table is garbage: pg_dump has written the
        -- schema and the first table by the time it reads it
        sh_ $
            unlines
                [ "set -e"
                , "file=$(sudo -u postgres psql -d app -tAc \"SELECT current_setting('data_directory') || '/' || pg_relation_filepath('z_bad')\")"
                , "service postgresql stop"
                , "head -c 8192 /dev/zero | tr '\\0' 'x' | dd of=\"$file\" bs=8192 count=1 conv=notrunc status=none"
                , "service postgresql start"
                ]
        waitFor "Postgres answers again" (exitedWell <$> sh "sudo -u postgres psql -d app -tAc 'SELECT 1'")

        (failedCode, _, failedErr) <- backup
        assertBool "a failed dump fails the run" (failedCode /= ExitSuccess)
        assertBool ("pg_dump failed on the last table: " <> failedErr) ("z_bad" `isInfixOf` failedErr)
        failed <- copied "failed"
        entries failed.pgb_dir >>= assertEqual "what the failed run left" [mark]
        assertNoBackup failed

        psql "app" "DROP TABLE z_bad"
        (code, out, err) <- backup
        assertEqual (out <> err) ExitSuccess code
        good <- copied "good"
        assertRecentBackup good
        names <- entries good.pgb_dir
        name <- case names of
            [n] -> pure n
            _ -> assertFailure ("one dump was expected: " <> show names)
        assertBool name ("app_" `isPrefixOf` name && ".sql.gz" `isSuffixOf` name)
        let file = cfg.pgb_dir </> name

        (_, modes, _) <- sh ("stat -c '%a %U' '" <> cfg.pgb_dir <> "' '" <> file <> "'")
        assertEqual "modes" "700 root\n600 root\n" modes
        asReader "id -un" >>= \(_, who, _) -> assertEqual "" "reader\n" who
        asReader ("cat '" <> file <> "' > /dev/null") >>= assertBool "another account reads the dump" . not . exitedWell
        asReader ("ls '" <> cfg.pgb_dir <> "'") >>= assertBool "another account lists the folder" . not . exitedWell

        podmanExec_ cid ["sudo", "-u", "postgres", "createdb", "restored"]
        sh_ ("set -o pipefail; zcat '" <> file <> "' | sudo -u postgres psql -q -v ON_ERROR_STOP=1 -d restored > /dev/null")
        (_, canary, _) <- sh "sudo -u postgres psql -d restored -tAc 'SELECT v FROM a_good'"
        assertEqual "the restored row" "canary-42\n" canary
  where
    exitedWell (code, _, _) = code == ExitSuccess
    waitFor what cond = go (60 :: Int)
      where
        go 0 = assertFailure ("never happened: " <> what)
        go n = cond >>= \ok -> unless ok (threadDelay 500000 >> go (n - 1))

-- | What is where the dumps go before salmon gets there.
data Before
    = -- | nothing
      FreshFolder
    | -- | a folder and a dump that root made
      FolderOfRoots
    deriving (Eq)

{- | The whole thing as installed: @salmon-pg-backup run up@ inside the
container, over what 'Before' says, then the
container's own cron daemon firing the job as @postgres@. The binary is the
one @cabal build salmon-pg-backup@ made (@cabal list-bin@), copied in with the
libraries it loads that are not glibc's.
-}
scheduledAsPostgres :: Before -> IO ()
scheduledAsPostgres before = requireExecutable "podman" $ requireExecutable "cabal" $ do
    (listed, out, _) <- readProcessWithExitCode "cabal" ["list-bin", "salmon-pg-backup"] ""
    case (listed, reverse (filter (not . null) (lines out))) of
        (ExitSuccess, path : _) -> do
            built <- doesFileExist path
            if built then run path else skipped
        _ -> skipped
  where
    skipped = hPutStrLn stderr "SKIPPED: salmon-pg-backup is not built (cabal build salmon-pg-backup); this Layer 2 test runs it in a container"
    dir = "/data/backups/postgresql"
    script = "/opt/salmon/postgres/backup-app.sh"
    run binary = withContainerPorts (Podman.Image "debian:trixie") [] $ \cid -> withTempDir $ \tmp -> do
        let sh_ command = podmanExec_ cid ["bash", "-c", command]
            sh command = podmanExecCapture cid ["bash", "-c", command]
            says command = sh command >>= \(_, o, e) -> pure (o <> e)
            succeeds command = do
                (code, o, e) <- sh command
                assertEqual (command <> ": " <> o <> e) ExitSuccess code
            copyIn from to = do
                (code, _, err) <- readProcessWithExitCode "podman" ["cp", from, cid <> ":" <> to] ""
                assertEqual err ExitSuccess code
            -- the check reads this machine's disk: a copy, times and modes kept
            verdict name = do
                let dest = tmp </> name
                (code, _, err) <- readProcessWithExitCode "podman" ["cp", cid <> ":" <> dir, dest] ""
                assertEqual err ExitSuccess code
                Backup.checkBackupFreshness (Backup.defaultBackupConfig "app" Nothing){Backup.pgb_dir = dest}
            waitFor what seconds command = go (seconds `div` 2 :: Int)
              where
                go 0 = do
                    said <- says ("ls -lan " <> dir <> "; echo '--- the job, run by hand as postgres:'; runuser -u postgres -- /bin/bash " <> script)
                    assertFailure ("never happened: " <> what <> "\n" <> said)
                go n =
                    sh command >>= \case
                        (ExitSuccess, _, _) -> pure ()
                        _ -> threadDelay 2000000 >> go (n - 1)
            byPostgres = "find " <> dir <> " -name 'app_*.sql.gz' -user postgres | grep -q ."
            mark = dir <> "/.salmon-failed-app_"

        sh_ "apt-get update -qq && DEBIAN_FRONTEND=noninteractive apt-get install -y -qq postgresql sudo cron >/dev/null"
        (_, ldd, _) <- readProcessWithExitCode "ldd" [binary] ""
        let glibc name = any (`isPrefixOf` name) ["libc.so", "libm.so", "ld-linux", "libpthread.so", "librt.so", "libdl.so"]
            libraries = [path | name : "=>" : path@('/' : _) : _ <- map words (lines ldd), not (glibc name)]
        sh_ "mkdir -p /opt/sx/lib"
        copyIn binary "/opt/sx/salmon-pg-backup"
        mapM_ (\path -> copyIn path ("/opt/sx/lib/" <> takeFileName path)) libraries

        sh_ "service postgresql start >/dev/null"
        waitFor "Postgres answers" 60 "sudo -u postgres psql -tAc 'SELECT 1'"
        sh_ "sudo -u postgres createdb app && sudo -u postgres psql -q -d app -c \"CREATE TABLE t AS SELECT 'canary-42' AS v\""
        when (before == FolderOfRoots) $
            sh_ ("mkdir -p " <> dir <> " && echo old | gzip > " <> dir <> "/app_20200101_000000.sql.gz && touch -d 2020-01-01 " <> dir <> "/*")
        says "sudo -l -U postgres" >>= \said -> assertBool said ("not allowed to run sudo" `isInfixOf` said)

        succeeds
            ( "set -o pipefail; export LD_LIBRARY_PATH=/opt/sx/lib; cd /opt/sx"
                <> " && ./salmon-pg-backup config --database app --action schedule --cron-user postgres --dir "
                <> dir
                <> " --hour '*' --minute '*' | ./salmon-pg-backup run up"
            )
        sh_ "service cron start >/dev/null"
        waitFor "cron's run, as postgres, leaves a dump" 180 byPostgres
        verdict "good" >>= assertEqual "the freshness check" Success
        succeeds ("zcat \"$(find " <> dir <> " -name 'app_*.sql.gz' -user postgres | head -n 1)\" | grep -q canary-42")

        when (before == FolderOfRoots) $ do
            sh_ "sudo -u postgres psql -q -c 'ALTER DATABASE app ALLOW_CONNECTIONS false'"
            waitFor "the failing run leaves its mark" 180 ("test -e " <> mark)
            verdict "failed" >>= \case
                Failure why -> assertBool (Text.unpack why) ("failed" `Text.isInfixOf` why)
                other -> assertFailure ("a failed run, and the freshness check says " <> show other)

            sh_ "sudo -u postgres psql -q -c 'ALTER DATABASE app ALLOW_CONNECTIONS true'"
            waitFor "the next good run removes the mark" 180 ("test ! -e " <> mark)
            verdict "recovered" >>= assertEqual "the freshness check" Success
            says "sudo -l -U postgres" >>= \said -> assertBool said ("not allowed to run sudo" `isInfixOf` said)
