{-# LANGUAGE OverloadedStrings #-}

{- | Jobs that run on exactly one member of a Patroni cluster
(@specs\/pg-patroni.md@, "Nodes that must run on exactly one member"):
"Salmon.Builtin.Nodes.Patroni"'s member tags and gate URLs, and
"Salmon.Builtin.Nodes.CronTask"'s gated entry.

Layer 0: rendering (unit cases, a pin, QuickCheck properties, among them that
an ungated entry and an untagged member render what they did before), and the
rendered cron command run by @\/bin\/sh@ with @curl@ against an in-process fake
of Patroni's @\/primary@ and @\/replica@. The fake follows Patroni 4.0.7's
@api.py@ as read; the same gates against a real Patroni are in
"Test.PgBackRestSpec"'s two-member case. No cron daemon is involved.
-}
module Test.SingleMemberJobsSpec (tests) where

import Data.List (nub)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.HTTP.Types as HTTP
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.Process (proc, readCreateProcessWithExitCode)
import System.IO (hPutStrLn, stderr)
import Test.QuickCheck (Gen, elements, forAll, listOf, listOf1, (===))
import qualified Test.QuickCheck as QC
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.CronTask (CronTask (..), Gate (..), Schedule (..), crontask, dailyAt, gateCommand, gatedCrontask, renderCronFile)
import Salmon.Builtin.Nodes.Etcd (TlsFiles (..))
import Salmon.Builtin.Nodes.Patroni
import Salmon.Op.Actions (Act (..), Actions (..))
import Salmon.Op.OpGraph (OpGraph (..))
import Test.CronTaskPercentSpec (cronReads)

tests :: TestTree
tests =
    testGroup
        "single-member jobs (Patroni tags, gated CronTask)"
        [ testGroup "Patroni tags" tagCases
        , testGroup "gate URLs" urlCases
        , testGroup "gated cron entry" cronCases
        , testGroup "properties" properties
        , testGroup "the rendered command, run against a fake REST API" runCases
        ]

tagCases :: [TestTree]
tagCases =
    [ testCase "no tags renders no tags section" $
        assertBool "" (not ("tags:" `Text.isInfixOf` renderPatroni cfg))
    , testCase "the dedicated member is nofailover and carries the job's tag as a string" $ do
        let r = renderPatroni cfg{pat_tags = dedicatedMember "backup"}
        assertBool (Text.unpack r) ("\ntags:\n  nofailover: true\n  backup: \"true\"\n" `Text.isSuffixOf` r)
    , testCase "predefined booleans are rendered only when set" $ do
        let r = renderPatroni cfg{pat_tags = noTags{tag_nosync = True}}
        assertBool (Text.unpack r) ("\ntags:\n  nosync: true\n" `Text.isSuffixOf` r)
    , testCase "a custom tag cannot shadow a predefined one, and the first of two equal keys wins" $
        assertEqual
            ""
            [("backup", "a"), ("zone", "b")]
            (customTags noTags{tag_custom = [("nofailover", "false"), ("backup", "a"), ("failover_priority", "0"), ("zone", "b"), ("backup", "c")]})
    ]

urlCases :: [TestTree]
urlCases =
    [ testCase "the leader gate is /primary on the member's own address" $
        assertEqual "" "http://10.0.0.2:8008/primary" (memberGateUrl cfg OnLeader)
    , testCase "the dedicated gate asks /replica for the job's tag" $
        assertEqual "" "http://10.0.0.2:8008/replica?tag_backup=true" (memberGateUrl cfg (dedicatedGate "backup"))
    , testCase "an untagged replica gate is bare /replica" $
        assertEqual "" "http://10.0.0.2:8008/replica" (memberGateUrl cfg (ReplicaTagged []))
    , testCase "tag keys and values are percent-encoded" $
        assertEqual "" "http://10.0.0.2:8008/replica?tag_a%20b=x%26y" (memberGateUrl cfg (ReplicaTagged [("a b", "x&y")]))
    ]

cronCases :: [TestTree]
cronCases =
    [ testCase "an ungated entry renders as it always did" $
        assertEqual
            ""
            "# salmon-task: nightly\n17 3 * * * postgres /bin/bash /usr/local/bin/nightly.sh\n"
            (renderCronFile Nothing task)
    , testCase "a gated entry asks the URL first (pinned)" $
        assertEqual
            ""
            "# salmon-task: nightly\n17 3 * * * postgres curl -sf -o /dev/null 'http://10.0.0.2:8008/replica?tag_backup=true' || { rc=$?; [ \"$rc\" -eq 22 ] && exit 0; exit \"$rc\"; }; /bin/bash /usr/local/bin/nightly.sh\n"
            (renderCronFile (Just gate) task)
    , testCase "a % in the URL is escaped for cron" $
        assertBool "" ("'http://h/replica?tag_a\\%20b=1'" `Text.isInfixOf` gateCommand (Gate "http://h/replica?tag_a%20b=1"))
    , testCase "gated and ungated are the same effect site; the gate shows in notes only" $ do
        let plain = ext (crontask ignoreTrack task)
            gated = ext (gatedCrontask ignoreTrack gate task)
        assertEqual "ref" plain.ref gated.ref
        assertEqual "help" plain.help gated.help
        assertEqual "ungated notes" [] plain.notes
        assertBool (show gated.notes) (any (gate.gateUrl `Text.isInfixOf`) gated.notes)
    ]
  where
    gate = Gate (memberGateUrl cfg (dedicatedGate "backup"))

properties :: [TestTree]
properties =
    [ testProperty "an ungated entry is the formula crontask always used" $
        forAllTask $ \t ->
            renderCronFile Nothing t
                === Text.unlines
                    [ "# salmon-task: " <> t.name
                    , Text.unwords
                        [ Text.unwords [t.schedule.minute, t.schedule.hour, t.schedule.dayOfMonth, t.schedule.month, t.schedule.dayOfWeek]
                        , t.user
                        , Text.pack t.command
                        , Text.unwords t.commandArgs
                        ]
                    ]
    , testProperty "a gate only inserts its words before the command" $
        forAllTask $ \t -> forAll genUrl $ \u ->
            Text.replace (gateCommand (Gate u) <> " ") "" (renderCronFile (Just (Gate u)) t) === renderCronFile Nothing t
    , testProperty "no bare % reaches cron from a gate" $
        forAll genUrl $ \u ->
            let g = gateCommand (Gate u)
             in QC.counterexample (Text.unpack g) (all (\(a, b) -> b /= '%' || a == '\\') (Text.zip (" " <> g) g))
    , testProperty "an untagged member renders what it did before tags existed, and tags only append" $
        forAll genTags $ \t ->
            let before = renderPatroni cfg{pat_tags = noTags}
                after = renderPatroni cfg{pat_tags = t}
             in QC.counterexample (Text.unpack after) $
                    (before `Text.isPrefixOf` after)
                        QC..&&. ((after == before) === null (renderedTags t))
    , testProperty "rendered custom tags: no reserved name, no duplicate, a subsequence of the declared ones" $
        forAll genTags $ \t ->
            let ks = map fst (customTags t)
             in QC.conjoin
                    [ QC.property (all (`notElem` reservedTagNames) ks)
                    , ks === nub ks
                    , QC.property (all (`elem` t.tag_custom) (customTags t))
                    ]
    , testProperty "a replica gate's query reads back as tag_KEY=VALUE, in order" $
        forAll (listOf ((,) <$> genText <*> genText)) $ \ts ->
            let url = memberGateUrl cfg (ReplicaTagged ts)
                q = snd (Text.breakOn "?" url)
             in [ (k, fromMaybe "" v) | (k, v) <- HTTP.parseQuery (Text.encodeUtf8 q)]
                    === [(Text.encodeUtf8 ("tag_" <> k), Text.encodeUtf8 v) | (k, v) <- ts]
    , testProperty "the dedicated member's own tags open the dedicated gate (as the fake reads them)" $
        forAll (genText `QC.suchThat` (`notElem` reservedTagNames)) $ \job ->
            let ReplicaTagged asked = dedicatedGate job
             in patroniTagsMatch (renderedTagValues (dedicatedMember job)) [("tag_" <> k, v) | (k, v) <- asked] === True
    ]

runCases :: [TestTree]
runCases =
    [ testCase "open gate: the command runs" $ withCurl $ withFake $ \leader replica -> do
        (code, out) <- runLine (memberGateUrl replica (dedicatedGate "backup"))
        assertEqual "exit" ExitSuccess code
        assertEqual "out" "ran\n" out
        (code', out') <- runLine (memberGateUrl leader OnLeader)
        assertEqual "exit" ExitSuccess code'
        assertEqual "out" "ran\n" out'
    , testCase "closed gate (503): skipped, exit 0" $ withCurl $ withFake $ \leader replica -> do
        (code, out) <- runLine (memberGateUrl leader (dedicatedGate "backup"))
        assertEqual "exit" ExitSuccess code
        assertEqual "out" "" out
        (code', out') <- runLine (memberGateUrl replica OnLeader)
        assertEqual "exit" ExitSuccess code'
        assertEqual "out" "" out'
    , testCase "a replica without the tag, or with another value, is closed" $ withCurl $ withFake $ \_ replica -> do
        (_, out) <- runLine (memberGateUrl replica (dedicatedGate "vacuum"))
        assertEqual "other tag" "" out
        (_, out') <- runLine (memberGateUrl replica (ReplicaTagged [("backup", "false")]))
        assertEqual "other value" "" out'
    , testCase "exactly one member runs each gate" $ withCurl $ withFake $ \leader replica ->
        mapM_
            ( \g -> do
                outs <- mapM (\m -> snd <$> runLine (memberGateUrl m g)) [leader, replica]
                assertEqual (show g) 1 (length (filter (== "ran\n") outs))
            )
            [OnLeader, dedicatedGate "backup"]
    , testCase "nobody answering is the job's failure, not a silent skip" $ withCurl $ do
        (code, out) <- runLine (memberGateUrl cfg{pat_rest_connect_address = "127.0.0.1:1"} OnLeader)
        assertEqual "out" "" out
        case code of
            ExitFailure 7 -> pure ()
            other -> assertFailure ("expected curl's 7, got " <> show other)
    ]
  where
    -- the command part of the rendered line, un-escaped as cron does ('cronReads'), run by /bin/sh
    runLine url = do
        let file = renderCronFile (Just (Gate url)) echoTask
            line = Text.lines file !! 1
            cmd = fst (cronReads (fromMaybe (error (Text.unpack line)) (Text.stripPrefix "* * * * * nobody " line)))
        (code, out, _) <- readCreateProcessWithExitCode (proc "/bin/sh" ["-c", Text.unpack cmd]) ""
        pure (code, out)
    echoTask = CronTask "probe" "nobody" (Schedule "*" "*" "*" "*" "*") "/bin/echo" ["ran"]
    withCurl act = do
        c <- findExecutable "curl"
        maybe (hPutStrLn stderr "SKIPPED: curl not installed" >> pure ()) (const act) c

{- | Two fake members on one port each: a leader and a replica declared
@'dedicatedMember' "backup"@. Each answers @\/primary@ and @\/replica@ the way
Patroni 4.0.7's @do_GET@ does: @\/primary@ ignores tags, @\/replica@ is 503 on
the leader or with @noloadbalance@, and every @tag_K=V@ must equal the tag as
a string (booleans lowercased).
-}
withFake :: (PatroniConfig -> PatroniConfig -> IO a) -> IO a
withFake act =
    Warp.testWithApplication (pure (app True noTags)) $ \lp ->
        Warp.testWithApplication (pure (app False (dedicatedMember "backup"))) $ \rp ->
            act (local lp) (local rp)
  where
    local port = cfg{pat_rest_connect_address = "127.0.0.1:" <> Text.pack (show port)}
    app :: Bool -> MemberTags -> Wai.Application
    app leads tags req respond =
        let query = [(Text.decodeUtf8 k, Text.decodeUtf8 (fromMaybe "" v)) | (k, v) <- Wai.queryString req]
            open = case Wai.pathInfo req of
                ["primary"] -> leads
                ["replica"] -> not leads && not tags.tag_noloadbalance && patroniTagsMatch (renderedTagValues tags) query
                _ -> False
         in respond (Wai.responseLBS (if open then HTTP.status200 else HTTP.status503) [] "{}")

-- | A member's tags as Patroni holds them after loading the YAML: booleans as their lowercased @str()@.
renderedTagValues :: MemberTags -> [(Text, Text)]
renderedTagValues t =
    [(k, renderValue v) | (k, v) <- renderedTags t]
  where
    renderValue (YB b) = if b then "true" else "false"
    renderValue (YS s) = s
    renderValue _ = "?"

-- | Patroni's tag filter on @\/replica@: every @tag_@ parameter names a tag the member has, with that value.
patroniTagsMatch :: [(Text, Text)] -> [(Text, Text)] -> Bool
patroniTagsMatch tags query =
    and [lookup k tags == Just v | (qk, v) <- query, Just k <- [Text.stripPrefix "tag_" qk]]

-------------------------------------------------------------------------------

ext :: Op -> Extension
ext o = case o.node of
    Actions a -> a.extension
    Actionless -> error "no actions"

task :: CronTask
task = CronTask "nightly" "postgres" (dailyAt "3" "17") "/bin/bash" ["/usr/local/bin/nightly.sh"]

genText :: Gen Text
genText = Text.pack <$> listOf1 (elements (['a' .. 'z'] <> ['0' .. '9'] <> " _-&=%'?/é"))

genUrl :: Gen Text
genUrl = (\t -> "http://127.0.0.1:8008/replica?" <> t) <$> genText

genTask :: Gen CronTask
genTask =
    CronTask
        <$> genWord
        <*> genWord
        <*> (Schedule <$> genField <*> genField <*> genField <*> genField <*> genField)
        <*> (Text.unpack <$> genWord)
        <*> listOf genWord
  where
    genWord = Text.pack <$> listOf1 (elements (['a' .. 'z'] <> "/.-_"))
    genField = elements ["*", "0", "17", "*/5", "1-5"]

genTags :: Gen MemberTags
genTags =
    MemberTags
        <$> QC.arbitrary
        <*> QC.arbitrary
        <*> QC.arbitrary
        <*> listOf ((,) <$> elements (["backup", "zone", "vacuum"] <> reservedTagNames) <*> genText)

cfg :: PatroniConfig
cfg =
    PatroniConfig
        { pat_scope = "demo"
        , pat_namespace = "/service/"
        , pat_name = "n2"
        , pat_etcd_hosts = ["10.0.0.1:2379"]
        , pat_etcd_tls = Just (TlsFiles "/pki/ca.crt" "/pki/c.crt" "/pki/c.key")
        , pat_rest_listen = "0.0.0.0:8008"
        , pat_rest_connect_address = "10.0.0.2:8008"
        , pat_pg_version = "16"
        , pat_pg_cluster = "main"
        , pat_pg_listen = "0.0.0.0:5432"
        , pat_pg_connect_address = "10.0.0.2:5432"
        , pat_pg_hba = ["host replication repl 10.0.0.0/24 scram-sha-256"]
        , pat_bootstrap_parameters = defaultBootstrapParameters
        , pat_config_dir = "/etc/patroni"
        , pat_secrets_file = "/etc/patroni/secrets.yml"
        , pat_user = "postgres"
        , pat_binary = "/usr/bin/patroni"
        , pat_ready_timeout_seconds = 60
        , pat_archive = Nothing
        , pat_tags = noTags
        , pat_failsafe_at_bootstrap = True
        }

-- 'CronTask' has no 'Show': a counterexample is shown as its ungated file
forAllTask :: (QC.Testable prop) => (CronTask -> prop) -> QC.Property
forAllTask = QC.forAllShow genTask (Text.unpack . renderCronFile Nothing)
