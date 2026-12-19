{-# LANGUAGE LambdaCase #-}

{- | 'Cron.crontask' refuses, when the graph is built, a task name Debian's
cron would silently ignore in @\/etc\/cron.d@ (projectz feature @ecc9bd66@,
the owner's answer of 2026-12-19). Layer 0 only.

* The rule (cron(8): letters, digits, @_@ and @-@; no dot) is checked against
  the test's own model of which file names cron reads
  ('Test.CronTaskVmSpec.cronDReadsName').
* The refusal is pure: evaluating the node, or folding a graph that holds it
  (what @run tree@ and @run dag@ do), throws 'Cron.InvalidCronTaskName',
  whose message names the bad name and the rule.
* Valid names render as before: the in-tree names, pinned byte for byte.
-}
module Test.CronTaskNameSpec (tests) where

import Control.Exception (evaluate, try)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension (..), Op, deps, evalDeps, ignoreTrack, noop)
import qualified Salmon.Builtin.Nodes.CronTask as Cron
import Salmon.Op.Actions (Act (..))
import Salmon.Op.OpGraph (OpGraph (predecessors))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Test.CronTaskVmSpec (cronDReadsName)

tests :: TestTree
tests =
    testGroup
        "CronTask names Debian's cron reads (Layer 0)"
        [ testCase "a dotted name is refused when the node is evaluated" dottedRefused
        , testCase "an empty name is refused" emptyRefused
        , testCase "gatedCrontask refuses the same names" gatedRefused
        , testCase "folding a graph that holds a refused entry throws (run tree / run dag)" foldThrows
        , testCase "the in-tree names render as before (pinned)" pinned
        , testProperty "valid names are accepted, and the node is the one crontask always built" propValidAccepted
        , testProperty "a name with any forbidden character is refused" propForbiddenRefused
        , testProperty "the rule is the test's model of what cron reads" propAgreesWithModel
        ]

task :: Text -> Cron.CronTask
task n = Cron.CronTask n "root" Cron.everyMinute "/bin/sh" ["/opt/job.sh"]

refusal :: Op -> IO (Either Cron.InvalidCronTaskName ())
refusal o = try (() <$ evaluate o)

expectRefused :: Text -> Op -> Assertion
expectRefused n o =
    refusal o >>= \case
        Left e -> do
            e.invalidCronTaskName @?= n
            let msg = show e
            assertBool ("names the bad name: " <> msg) (show n `isIn` msg)
            assertBool ("cites the rule: " <> msg) ("cron(8)" `isIn` msg && "letters, digits, underscores and hyphens" `isIn` msg)
        Right () -> assertFailure ("accepted " <> show n)
  where
    isIn a b = Text.pack a `Text.isInfixOf` Text.pack b

dottedRefused :: Assertion
dottedRefused = expectRefused "backup.daily" (Cron.crontask ignoreTrack (task "backup.daily"))

emptyRefused :: Assertion
emptyRefused = expectRefused "" (Cron.crontask ignoreTrack (task ""))

gatedRefused :: Assertion
gatedRefused = do
    let gate = Cron.Gate "http://127.0.0.1:8008/primary"
    expectRefused "a.b" (Cron.gatedCrontask ignoreTrack gate (task "a.b"))
    expectRefused "" (Cron.gatedCrontask ignoreTrack gate (task ""))
    refusal (Cron.gatedCrontask ignoreTrack gate (task "ok_name-1")) >>= (@?= Right ())

foldThrows :: Assertion
foldThrows = do
    let root = (noop "root"){predecessors = deps [Cron.crontask ignoreTrack (task "fine"), Cron.crontask ignoreTrack (task "x.dpkg-old")]}
    r <- try (evaluate (Map.size (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps root)))))
    case r of
        Left (e :: Cron.InvalidCronTaskName) -> e.invalidCronTaskName @?= "x.dpkg-old"
        Right n -> assertFailure ("folded " <> show n <> " nodes")

node :: Op -> Extension
node o = case [a.extension | a <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))), a.shorthand == "crontask"] of
    [e] -> e
    es -> error ("expected one crontask node, found " <> show (length es))

{- | The names the tree declares (PgBackRest's @pgbackrest-NAME@, Plakar's job
name, PostgresBackup's @pg-backup-DB@, DNSRegistration's @register-dns_NAME@,
CronFires' test name), each with its file, @ref@, @help@ and render.
-}
pinned :: Assertion
pinned =
    mapM_
        check
        [ (task "pgbackrest-nightly", "/etc/cron.d/salmon-pgbackrest-nightly", "# salmon-task: pgbackrest-nightly\n* * * * * root /bin/sh /opt/job.sh\n")
        , (task "nightly", "/etc/cron.d/salmon-nightly", "# salmon-task: nightly\n* * * * * root /bin/sh /opt/job.sh\n")
        , (task "pg-backup-app_db", "/etc/cron.d/salmon-pg-backup-app_db", "# salmon-task: pg-backup-app_db\n* * * * * root /bin/sh /opt/job.sh\n")
        , (task "register-dns_box1", "/etc/cron.d/salmon-register-dns_box1", "# salmon-task: register-dns_box1\n* * * * * root /bin/sh /opt/job.sh\n")
        ,
            ( Cron.CronTask "salmon-cron-fires" "postgres" (Cron.dailyAt "3" "17") "/bin/bash" ["/run/salmon-cron-fires/job.sh", "--x"]
            , "/etc/cron.d/salmon-salmon-cron-fires"
            , "# salmon-task: salmon-cron-fires\n17 3 * * * postgres /bin/bash /run/salmon-cron-fires/job.sh --x\n"
            )
        ]
  where
    check (t, path, rendered) = do
        Cron.cronPath t @?= path
        Cron.renderCronFile Nothing t @?= rendered
        let e = node (Cron.crontask ignoreTrack t)
        e.ref @?= mkRef "crontask" path
        e.help @?= "setup " <> Text.pack t.command <> " at " <> Text.pack path
        e.notes @?= []

-- | Any name made of the allowed characters, at least one of them.
genValid :: Gen Text
genValid = Text.pack <$> listOf1 (elements allowed)

allowed :: [Char]
allowed = ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "_-"

-- | A character the rule forbids: a dot, a space, a slash, a non-ASCII letter, anything.
genForbidden :: Gen Char
genForbidden = oneof [elements ".~/ \t\n+@:%*é\0", arbitrary `suchThat` (`notElem` allowed)]

propValidAccepted :: Property
propValidAccepted = forAll genValid $ \n ->
    let t = task n
        e = node (Cron.crontask ignoreTrack t)
     in conjoin
            [ Cron.cronTaskNameProblem n === Nothing
            , e.ref === mkRef "crontask" ("/etc/cron.d/salmon-" <> Text.unpack n)
            , e.help === "setup /bin/sh at /etc/cron.d/salmon-" <> n
            , Cron.renderCronFile Nothing t === "# salmon-task: " <> n <> "\n* * * * * root /bin/sh /opt/job.sh\n"
            ]

propForbiddenRefused :: Property
propForbiddenRefused =
    forAll ((,,) <$> (Text.pack <$> listOf (elements allowed)) <*> genForbidden <*> (Text.pack <$> listOf (elements allowed))) $ \(pre, c, post) ->
        let n = pre <> Text.singleton c <> post
         in counterexample (show n) $
                isJust (Cron.cronTaskNameProblem n)
                    .&&. ioProperty
                        ( do
                            r <- refusal (Cron.crontask ignoreTrack (task n))
                            pure (either (\e -> e.invalidCronTaskName === n) (const (counterexample "accepted" False)) r)
                        )

propAgreesWithModel :: Property
propAgreesWithModel = forAll (oneof [genValid, Text.pack <$> listOf1 (oneof [elements allowed, genForbidden])]) $ \n ->
    isNothing (Cron.cronTaskNameProblem n) === cronDReadsName (Cron.cronPath (task n) `dropPrefix` "/etc/cron.d/")
  where
    dropPrefix :: FilePath -> FilePath -> FilePath
    dropPrefix s p = drop (length p) s
