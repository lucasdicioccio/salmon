{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "SreBox.PostgresBackup".

Two things are worth testing without a database, and they are the two things
that go wrong in practice. The first is the /script/: it is generated text
that ends up running unattended as @postgres@, so what matters is that it
parses, that values are quoted, and above all that it sets @pipefail@ — the
hand-written version of this script checks @$?@ after @pg_dump | gzip@, which
is gzip's status, so a failed dump is stored as a valid archive and reported
as a success. The second is 'interpretBackupAge', which is the whole of the
"is there actually a recent backup" verdict.
-}
module Test.PostgresBackupSpec (tests) where

import Data.Bits ((.&.))
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import qualified Data.Text as Text
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (Gen, Property, arbitrary, counterexample, elements, forAll, frequency, ioProperty, listOf, sublistOf, testProperty, withNumTests, (.&&.), (===), (==>))

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Builtin.Nodes.CronTask as Cron
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified SreBox.PostgresBackup as Backup

tests :: TestTree
tests =
    testGroup
        "SreBox.PostgresBackup"
        [ testGroup "the generated script" scriptTests
        , testGroup "interpretBackupAge" freshnessTests
        , testGroup "schedules" scheduleTests
        , testGroup "partial dumps" partialTests
        , testGroup "folderToClose" folderTests
        ]

script :: Backup.PgBackupConfig -> String
script = Text.unpack . Backup.renderBackupScript

plain :: Backup.PgBackupConfig
plain = Backup.defaultBackupConfig "newco_api" (Just "newco_api_owner")

shipped :: Backup.PgBackupConfig
shipped = plain{Backup.pgb_gcs = Just (Backup.GcsDestination "acme-backups" "newco/api")}

scriptTests :: [TestTree]
scriptTests =
    [ testCase "the whole script, for the default configuration" $
        assertEqual "" goldenScript (lines (script plain))
    , testCase "sets pipefail, so a failed pg_dump is not stored as a valid archive" $
        -- The regression this whole module exists around: `pg_dump | gzip`
        -- followed by a check of $? tests gzip, not pg_dump.
        assertBool (script plain) ("set -euo pipefail" `isInfixOf` script plain)
    , testCase "the default connects over the unix socket as postgres, where peer auth lives" $ do
        -- Naming 127.0.0.1 turns the same call into TCP, which pg_hba wants a
        -- password for -- the most common way a backup job on the database
        -- host fails.
        let s = script plain
        assertBool s ("AS_DUMP_USER=(sudo -u 'postgres')" `isInfixOf` s)
        assertBool s ("\"${AS_DUMP_USER[@]}\" pg_dump" `isInfixOf` s)
        assertBool s (not ("-h " `isInfixOf` s))
    , testCase "a job run by root keeps the plain sudo line" $ do
        let s = script plain{Backup.pgb_osUser = "root"}
        assertBool s ("\nsudo -u 'postgres' pg_dump " `isInfixOf` s)
        assertBool s (not ("AS_DUMP_USER" `isInfixOf` s))
    , testCase "a one-off dump of a fixed name renders as it did: no mark" $ do
        let s = script plain{Backup.pgb_osUser = "root", Backup.pgb_fixedTimestamp = Just "7"}
        assertBool s (not ("salmon-failed" `isInfixOf` s))
        assertBool s ("trap 'rm -f -- \"$PARTIAL\"' EXIT" `isInfixOf` s)
        assertBool s ("\ntrap - EXIT\nexec 9>&-" `isInfixOf` s)
        assertBool s ("-delete\n" `isSuffixOf` s)
    , testProperty "sudo is skipped exactly when the job is the account to dump as" $
        forAll ((,) <$> genAccount <*> genAccount) $ \(job, dumper) ->
            let s = script plain{Backup.pgb_osUser = job, Backup.pgb_sudoUser = Just dumper}
             in counterexample s $
                    ("AS_DUMP_USER" `isInfixOf` s) === (job == dumper)
                        .&&. (("sudo -u " <> Text.unpack (Backup.shellQuote dumper)) `isInfixOf` s) === True
    , testProperty "no sudo user, no sudo, whoever the job is" $
        forAll genAccount $ \job ->
            not ("sudo " `isInfixOf` script plain{Backup.pgb_osUser = job, Backup.pgb_sudoUser = Nothing})
    , testCase "a TCP server and role are passed when asked for" $ do
        let s = script plain{Backup.pgb_server = Just (Postgres.Server "db.example" 5433), Backup.pgb_sudoUser = Nothing}
        assertBool s ("-h 'db.example'" `isInfixOf` s)
        assertBool s ("-p 5433" `isInfixOf` s)
        assertBool s ("-U 'newco_api_owner'" `isInfixOf` s)
        assertBool s (not ("sudo" `isInfixOf` s))
    , testCase "prunes only this database's dumps, by the configured age" $ do
        let s = script plain
        assertBool s ("-name 'newco_api_*.sql.gz'" `isInfixOf` s)
        assertBool s ("-mtime +7 -delete" `isInfixOf` s)
    , testCase "a database name that would break out of quoting cannot" $ do
        let s = script plain{Backup.pgb_database = "db'; rm -rf / #"}
        assertBool s ("'db'\\''; rm -rf / #'" `isInfixOf` s)
    , testCase "no bucket means no upload" $
        assertBool (script plain) (not ("gcloud storage cp" `isInfixOf` script plain))
    , testCase "the upload names the bucket and prefix, and never prompts" $
        assertBool (script shipped) ("gcloud storage cp \"$BACKUP_FILE\" 'gs://acme-backups/newco/api/' --quiet" `isInfixOf` script shipped)
    , testCase "an empty prefix does not produce a doubled slash" $ do
        let s = script plain{Backup.pgb_gcs = Just (Backup.GcsDestination "acme-backups" "")}
        assertBool s ("'gs://acme-backups/'" `isInfixOf` s)
    , testCase "the upload happens before the prune" $ do
        -- Ordering is load-bearing: under `set -e` a failed upload stops the
        -- script, so a dump that never reached the bucket is still on disk.
        let s = script shipped
            Just uploadAt = substringIndex "gcloud storage cp" s
            Just pruneAt = substringIndex "-delete" s
        assertBool s (uploadAt < pruneAt)
    , testCase "credentials become environment, never arguments" $ do
        -- /proc/<pid>/cmdline is world-readable; /proc/<pid>/environ is not.
        assertBool (script plain) (not ("PGPASSFILE" `isInfixOf` script plain))
        let s = script plain{Backup.pgb_credentials = Backup.PassFile "/var/lib/postgresql/.pgpass"}
        assertBool s ("export PGPASSFILE='/var/lib/postgresql/.pgpass'" `isInfixOf` s)
        let c = script plain{Backup.pgb_credentials = Backup.ClientCertificate "/c/c.pem" "/c/k.pem" "/c/ca.pem"}
        assertBool c ("export PGSSLKEY='/c/k.pem'" `isInfixOf` c)
        assertBool c ("export PGSSLMODE=verify-ca" `isInfixOf` c)
    , testCase "a frozen timestamp is used verbatim, so another machine can name the dump" $ do
        let s = script plain{Backup.pgb_fixedTimestamp = Just "20260919_101500"}
        assertBool s ("TIMESTAMP='20260919_101500'" `isInfixOf` s)
        assertBool s (not ("date +" `isInfixOf` s))
    , testCase "rendered scripts parse as bash" $
        mapM_
            ( \cfg -> do
                (code, _, err) <- readProcessWithExitCode "bash" ["-n", "-c", script cfg] ""
                assertEqual err ExitSuccess code
            )
            [plain, shipped, plain{Backup.pgb_credentials = Backup.PassFile "/tmp/pass"}]
    ]

substringIndex :: String -> String -> Maybe Int
substringIndex needle haystack =
    case [i | (i, rest) <- zip [0 ..] (tails' haystack), needle `isPrefixOf'` rest] of
        (i : _) -> Just i
        [] -> Nothing
  where
    tails' [] = [[]]
    tails' s@(_ : rest) = s : tails' rest
    isPrefixOf' p s = take (length p) s == p

freshnessTests :: [TestTree]
freshnessTests =
    [ testCase "no dump at all is the most actionable failure there is" $
        assertBool "" (isFailure (Backup.interpretBackupAge day now Nothing))
    , testCase "a dump inside the window is satisfying" $
        assertEqual
            ""
            Success
            (Backup.interpretBackupAge day now (Just ("/b/db_1.sql.gz", addUTCTime (-3600) now)))
    , testCase "a dump exactly at the window is still satisfying" $
        assertEqual
            ""
            Success
            (Backup.interpretBackupAge day now (Just ("/b/db_1.sql.gz", addUTCTime (negate day) now)))
    , testCase "an older dump names itself and its age" $
        case Backup.interpretBackupAge day now (Just ("/b/db_1.sql.gz", addUTCTime (-3 * day) now)) of
            Failure msg -> do
                assertBool (show msg) ("/b/db_1.sql.gz" `Text.isInfixOf` msg)
                assertBool (show msg) ("72h" `Text.isInfixOf` msg)
            other -> assertBool (show other) False
    , testCase "a failed run since the newest dump is a failure, however recent the dump" $
        assertBool "" (isFailure (failedAt (-60) (Just (-3600))))
    , testCase "a failed run with no dump at all is one" $
        assertBool "" (isFailure (failedAt (-60) Nothing))
    , testCase "a dump written after the failed run answers for it" $
        assertEqual "" Success (failedAt (-3600) (Just (-60)))
    , testProperty "the mark fails the check exactly when no dump is newer, and otherwise changes nothing" $
        forAll ((,) <$> arbitrary <*> arbitrary) $ \(mark, dump) ->
            let at = fmap (\s -> addUTCTime (fromIntegral (s :: Int)) now)
                newest = (,) "/b/db_1.sql.gz" <$> at dump
                age = Backup.interpretBackupAge day now newest
                verdict = Backup.interpretFailedRun "/s.sh" (at mark) newest age
             in if maybe False (\m -> maybe True (<= m) (at dump)) (at mark)
                    then counterexample (show verdict) (isFailure verdict)
                    else verdict === age
    ]
  where
    failedAt mark dump =
        let newest = (\s -> ("/b/db_1.sql.gz", addUTCTime s now)) <$> dump
         in Backup.interpretFailedRun "/s.sh" (Just (addUTCTime mark now)) newest (Backup.interpretBackupAge day now newest)
    day = 86400
    now = UTCTime (fromGregorian 2026 9 19) (secondsToDiffTime 0)

isFailure :: CheckResult -> Bool
isFailure (Failure _) = True
isFailure _ = False

scheduleTests :: [TestTree]
scheduleTests =
    [ testCase "dailyAt puts the minute first, as crontab wants" $
        assertEqual "" ("17", "3", "*", "*", "*") (fields (Cron.dailyAt "3" "17"))
    , testCase "hourlyAt runs every hour" $
        assertEqual "" ("5", "*", "*", "*", "*") (fields (Cron.hourlyAt "5"))
    , testCase "weeklyAt pins the day of week" $
        assertEqual "" ("0", "4", "*", "*", "7") (fields (Cron.weeklyAt "7" "4" "0"))
    , testCase "the default config backs up a week's worth, daily, off the hour" $ do
        let cfg = Backup.defaultBackupConfig "db" (Just "owner")
        assertEqual "" 7 cfg.pgb_retentionDays
        assertEqual "" ("17", "3", "*", "*", "*") (fields cfg.pgb_schedule)
        -- slack over the period, so a merely late run is not a missing backup
        assertBool "" (cfg.pgb_maxAge > 86400)
        assertEqual "" Nothing cfg.pgb_server
    ]
  where
    fields :: Cron.Schedule -> (Text.Text, Text.Text, Text.Text, Text.Text, Text.Text)
    fields s = (s.minute, s.hour, s.dayOfMonth, s.month, s.dayOfWeek)

goldenScript :: [String]
goldenScript =
    [ "#!/bin/bash"
    , "set -euo pipefail"
    , ""
    , "BACKUP_DIR='/data/backups/postgresql'"
    , "DATABASE='newco_api'"
    , "TIMESTAMP=$(date +'%Y%m%d_%H%M%S')"
    , "BACKUP_FILE=\"${BACKUP_DIR}/newco_api_${TIMESTAMP}.sql.gz\""
    , ""
    , "[ -d \"$BACKUP_DIR\" ] || mkdir -p -m 0700 \"$BACKUP_DIR\""
    , "umask 077"
    , ""
    , "# A run that does not finish leaves a mark, which the freshness check reads."
    , "FAILED=\"${BACKUP_DIR}/.salmon-failed-newco_api_\""
    , "failed() {"
    , "    rm -f -- \"$FAILED\" 2>/dev/null || true"
    , "    (set -o noclobber; : >\"$FAILED\") 2>/dev/null || true"
    , "    logger -p user.err -t salmon-pg-backup -- \"backup of $DATABASE failed\" 2>/dev/null || true"
    , "}"
    , "trap failed EXIT"
    , ""
    , "# Partial dumps of runs that were killed; one whose run is going is locked."
    , "find \"$BACKUP_DIR/\" -maxdepth 1 -type f -name '.salmon-partial-newco_api_*' -mmin +1 -print0 2>/dev/null |"
    , "    while IFS= read -r -d '' old; do"
    , "        (flock -n 8 && rm -f -- \"$old\") 2>/dev/null 8<\"$old\" || true"
    , "    done || true"
    , ""
    , "# Not named like a dump until it is a whole one."
    , "PARTIAL=\"$(mktemp -u \"${BACKUP_DIR}/.salmon-partial-newco_api_XXXXXXXXXX\")\""
    , "set -o noclobber"
    , "exec 9>\"$PARTIAL\""
    , "set +o noclobber"
    , "trap 'rm -f -- \"$PARTIAL\"; failed' EXIT"
    , "flock -n 9 2>/dev/null || true"
    , "# sudo is for root's runs: the job is this account and may not use sudo."
    , "AS_DUMP_USER=(sudo -u 'postgres')"
    , "[ \"$(id -un)\" != 'postgres' ] || AS_DUMP_USER=()"
    , "\"${AS_DUMP_USER[@]}\" pg_dump -U 'newco_api_owner' -d \"$DATABASE\" | gzip >&9"
    , "sync \"$PARTIAL\""
    , "mv -fT -- \"$PARTIAL\" \"$BACKUP_FILE\""
    , "trap failed EXIT"
    , "exec 9>&-"
    , "echo \"backup completed: $BACKUP_FILE\""
    , ""
    , "find \"$BACKUP_DIR\" -name 'newco_api_*.sql.gz' -mtime +7 -delete"
    , "trap - EXIT"
    , "rm -f -- \"$FAILED\""
    ]

-------------------------------------------------------------------------------

partialTests :: [TestTree]
partialTests =
    [ testProperty "a partial dump is never taken for a dump, whatever the policy" $
        forAll ((,,) <$> genText <*> genText <*> genText) $ \(prefix, suffix, random) ->
            let policy = Backup.NamingPolicy (Text.pack prefix) "%Y" (Text.pack suffix)
                (start, end) = Backup.backupFilePattern plain{Backup.pgb_naming = policy}
                name = Text.unpack (Backup.partialDumpPrefix policy) <> random
             in counterexample name (not (start `isPrefixOf` name && end `isSuffixOf` name))
    , testProperty "nor is the mark of a failed run, which no partial dump's cleanup matches" $
        forAll ((,) <$> genText <*> genText) $ \(prefix, suffix) ->
            let policy = Backup.NamingPolicy (Text.pack prefix) "%Y" (Text.pack suffix)
                (start, end) = Backup.backupFilePattern plain{Backup.pgb_naming = policy}
                name = Backup.failedRunMark policy
             in counterexample name $
                    not (start `isPrefixOf` name && end `isSuffixOf` name)
                        && not (Text.unpack (Backup.partialDumpPrefix policy) `isPrefixOf` name)
    , testProperty "a dump always is" $
        forAll ((,,) <$> genText <*> genText <*> genText) $ \(prefix, suffix, stamp) ->
            let policy = Backup.NamingPolicy (Text.pack prefix) "%Y" (Text.pack suffix)
                (start, end) = Backup.backupFilePattern plain{Backup.pgb_naming = policy}
                name = Backup.dumpNameFor policy (Text.pack stamp)
             in counterexample name (start `isPrefixOf` name && end `isSuffixOf` name)
    , testProperty "scripts parse as bash and create nothing before the umask but the folder, whatever the names" $
        withNumTests 60 $
            forAll ((,,) <$> genText <*> genText <*> genText) $ \(prefix, suffix, db) -> ioProperty $ do
                let policy = Backup.NamingPolicy (Text.pack prefix) "%Y" (Text.pack suffix)
                    s = script plain{Backup.pgb_naming = policy, Backup.pgb_database = Text.pack db}
                (code, _, err) <- readProcessWithExitCode "bash" ["-n", "-c", s] ""
                pure $
                    counterexample (s <> err) $
                        code === ExitSuccess
                            .&&. (substringIndex "\numask 077\n" s < substringIndex "\nexec 9>" s) === True
    ]

genAccount :: Gen Text.Text
genAccount = elements ["postgres", "root", "backup", "o'brien"]

genText :: Gen String
genText = listOf (elements "abX.~_- '\"`$*?[]\\!#%&;(){}|<>é")

folderTests :: [TestTree]
folderTests =
    [ testCase "the usual one: root's, 0755, dumps of two databases, a partial one" $
        assertEqual "" True (closes usual)
    , testCase "/var/backups holds other things" $
        assertEqual "" False (closes usual{Backup.folderNames = ["app_1.sql.gz", "dpkg.status.0"]})
    , testCase "an empty /tmp is sticky" $
        assertEqual "" False (closes usual{Backup.folderMode = 0o1777, Backup.folderNames = []})
    , testCase "the job writes in it through its group" $
        assertEqual "" False (closes usual{Backup.folderMode = 0o775, Backup.folderJob = Just 105})
    , testCase "a job that is neither root nor the owner, and cannot write there anyway" $
        assertEqual "" True (closes usual{Backup.folderJob = Just 105})
    , testProperty "a closed folder is left alone, and closing one is enough" $
        forAll genFacts $ \facts -> not (closes facts{Backup.folderMode = facts.folderMode .&. 0o700})
    , testProperty "one that holds anything else, or is sticky, is never closed" $
        forAll genFacts $ \facts ->
            not (closes facts{Backup.folderNames = "notes.txt" : facts.folderNames})
                && not (closes facts{Backup.folderMode = 0o1000 + facts.folderMode .&. 0o777})
    , testProperty "closing never takes the folder from a job that could write in it" prop_jobKeepsTheFolder
    , testCase "root's folder of dumps goes to a job that is not root" $ do
        assertEqual "" True (hands usual{Backup.folderJob = Just 105})
        assertEqual "once closed too" True (hands usual{Backup.folderJob = Just 105, Backup.folderMode = 0o700})
        assertEqual "an empty one too" True (hands usual{Backup.folderJob = Just 105, Backup.folderNames = []})
    , testCase "with the mark of a failed run, still a folder of dumps" $
        assertEqual "" True (hands usual{Backup.folderJob = Just 105, Backup.folderNames = [".salmon-failed-app_"]})
    , testCase "root's own job takes nothing" $
        assertEqual "" False (hands usual)
    , testProperty "only root's, unshared folders of dumps are handed over, and only once" $
        forAll genFacts $ \facts ->
            let expected =
                    facts.folderOwner == 0
                        && maybe False (/= 0) facts.folderJob
                        && facts.folderMode .&. 0o1022 == 0
                        && "README" `notElem` facts.folderNames
             in hands facts === expected
                    .&&. maybe True (\uid -> uid == 0 || not (hands facts{Backup.folderOwner = uid})) facts.folderJob === True
    ]
  where
    closes = Backup.folderToClose (Backup.defaultNamingPolicy "app")
    hands = Backup.folderToHandOver (Backup.defaultNamingPolicy "app")
    usual = Backup.FolderFacts{Backup.folderMode = 0o755, Backup.folderOwner = 0, Backup.folderJob = Just 0, Backup.folderNames = ["app_1.sql.gz", "other_2.sql.gz", ".salmon-partial-app_x", "lost+found"]}

    prop_jobKeepsTheFolder :: Property
    prop_jobKeepsTheFolder = forAll genFacts $ \facts ->
        closes facts
            ==> counterexample (show facts)
            $ case facts.folderJob of
                Just uid | uid /= 0 && uid /= facts.folderOwner -> facts.folderMode .&. 0o022 == 0
                Nothing -> facts.folderMode .&. 0o022 == 0
                _ -> True

    genFacts :: Gen Backup.FolderFacts
    genFacts = do
        mode <- elements [0o700, 0o750, 0o755, 0o770, 0o775, 0o777, 0o2750, 0o2775, 0o1777]
        owner <- elements [0, 105, 1000]
        job <- frequency [(1, pure Nothing), (4, Just <$> elements [0, 105, 1000])]
        names <- sublistOf ["app_1.sql.gz", "other_2.sql.gz", ".salmon-partial-app_x", "~salmon-partial-.app_x", "lost+found"]
        extra <- arbitrary
        pure Backup.FolderFacts{Backup.folderMode = mode, Backup.folderOwner = owner, Backup.folderJob = job, Backup.folderNames = names <> ["README" | extra]}
