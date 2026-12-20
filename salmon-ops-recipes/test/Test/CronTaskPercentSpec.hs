{- | A 'Cron.crontask' command is literal text: cron hands the shell exactly
what was declared, @%@ and backslashes included (projectz feature
@da2b0319@, the owner's rule). Layer 0 only.

cron reads a bare @%@ in the command part of a line as its end (the rest of
the line becomes the job's stdin) and un-escapes backslash-@%@ and
backslash-backslash. 'Cron.renderCronFile' puts a backslash before every
backslash and every @%@ of the command ('Cron.cronEscapeCommand'), and the
gate's quoted URL gets the same escaping ('Cron.gateCommand').

* What cron does with a line is the test's own model, 'cronReads', written
  from Debian's @cron@ 3.0pl1 @do_command.c@,
  not from the code under test, and checked against Debian's daemon.
* A command with neither character renders byte for byte as before (pinned,
  and a property against the old formula).
* Every command and every gate URL round-trips: cron hands the shell the
  text as declared, never cut.
-}
module Test.CronTaskPercentSpec (tests, cronReads) where

import Data.Text (Text)
import qualified Data.Text as Text
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension (..), Op, ignoreTrack)
import qualified Salmon.Builtin.Nodes.CronTask as Cron
import Salmon.Op.Actions (Act (..), Actions (..))
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (mkRef)

tests :: TestTree
tests =
    testGroup
        "CronTask: % and backslashes in the command (Layer 0)"
        [ testCase "commands without % or backslash render as before (pinned: the in-tree shapes)" pinnedPlain
        , testCase "a % is escaped (pinned)" pinnedPercent
        , testCase "a backslash is escaped (pinned)" pinnedBackslash
        , testCase "a backslash right before a % is escaped, and the % too (pinned)" pinnedBackslashPercent
        , testCase "a hand-escaped \\% is literal text: escaped again (pinned)" pinnedAlreadyEscaped
        , testCase "a gated entry escapes its URL and its command (pinned)" pinnedGated
        , testCase "a gate URL with a backslash before a %, and a quote (pinned)" pinnedGateBackslash
        , testCase "help, ref and notes are unchanged by the escaping" sameNode
        , testCase "the model agrees with what Debian's cron did with these lines" modelSanity
        , testProperty "a command without % or backslash renders with the old formula" propPlainOldFormula
        , testProperty "cron hands the shell the command as declared, never cut" propRoundTrip
        , testProperty "cron hands the shell the gate's quoted URL as declared, never cut" propGateRoundTrip
        , testProperty "the rendered line is the old formula with the command escaped" propLine
        ]

{- | What cron makes of the command part of a line: the text it hands
@\/bin\/sh@, and the job's stdin when a bare @%@ cut the line there (raw:
cron's further @%@-to-newline translation of it is not modelled).

Debian's @cron@ 3.0pl1-197, @do_command.c@, @child_process@ (read on
sources.debian.org): one pass; a backslash sets "escaped" and is kept; an
escaped @%@ or backslash overwrites that backslash; any other escaped
character is kept after it; a bare @%@ ends the command. 'modelSanity' pins
what Debian's daemon did with each of its lines (podman, @debian:trixie@,
@cron -f@, 2026-12-20).
-}
cronReads :: Text -> (Text, Maybe Text)
cronReads = go False [] . Text.unpack
  where
    go :: Bool -> String -> String -> (Text, Maybe Text)
    go _ acc [] = (Text.pack (reverse acc), Nothing)
    go True acc (c : cs)
        | c == '%' || c == '\\' = go False (c : drop 1 acc) cs
        | otherwise = go False (c : acc) cs
    go False acc ('\\' : cs) = go True ('\\' : acc) cs
    go False acc ('%' : cs) = (Text.pack (reverse acc), Just (Text.pack cs))
    go False acc (c : cs) = go False (c : acc) cs

task :: FilePath -> [Text] -> Cron.CronTask
task = Cron.CronTask "job" "root" (Cron.dailyAt "3" "17")

line :: Maybe Cron.Gate -> Cron.CronTask -> Text
line g t = Text.lines (Cron.renderCronFile g t) !! 1

-- | The commands of the in-tree callers (PostgresBackup, PgBackRest, Plakar,
-- DNSRegistration, CronFires before this feature): none has a @%@ or a backslash.
pinnedPlain :: Assertion
pinnedPlain = do
    Cron.renderCronFile Nothing (task "/bin/bash" ["/usr/local/bin/pg-backup-app.sh"])
        @?= "# salmon-task: job\n17 3 * * * root /bin/bash /usr/local/bin/pg-backup-app.sh\n"
    line Nothing (task "bash" ["/opt/register.sh", "/opt/token", "box1", "/opt/box1.pem"])
        @?= "17 3 * * * root bash /opt/register.sh /opt/token box1 /opt/box1.pem"
    line Nothing (task "/bin/sh" ["/run/salmon-cron-fires/job.sh"])
        @?= "17 3 * * * root /bin/sh /run/salmon-cron-fires/job.sh"

pinnedPercent :: Assertion
pinnedPercent = do
    Cron.renderCronFile Nothing (task "/bin/sh" ["-c", "'pg_dump -f /var/backups/app-$(date +%F).sql app'"])
        @?= "# salmon-task: job\n17 3 * * * root /bin/sh -c 'pg_dump -f /var/backups/app-$(date +\\%F).sql app'\n"
    line Nothing (task "/usr/bin/date" ["+%s%%"]) @?= "17 3 * * * root /usr/bin/date +\\%s\\%\\%"
    line Nothing (task "/opt/100%/run" []) @?= "17 3 * * * root /opt/100\\%/run "

pinnedBackslash :: Assertion
pinnedBackslash = do
    -- a\b: cron hands the shell a\b
    line Nothing (task "/bin/echo" ["a\\b"]) @?= "17 3 * * * root /bin/echo a\\\\b"
    -- 'echo a\\b\n': every backslash doubled
    line Nothing (task "/bin/sh" ["-c", "'echo a\\\\b\\n'"])
        @?= "17 3 * * * root /bin/sh -c 'echo a\\\\\\\\b\\\\n'"

pinnedBackslashPercent :: Assertion
pinnedBackslashPercent = do
    -- a\%b: the backslash doubled, the % escaped; cron hands the shell a\%b
    line Nothing (task "/bin/echo" ["a\\%b"]) @?= "17 3 * * * root /bin/echo a\\\\\\%b"
    -- a\\%b: two backslashes doubled, the % escaped
    line Nothing (task "/bin/echo" ["a\\\\%b"]) @?= "17 3 * * * root /bin/echo a\\\\\\\\\\%b"

pinnedAlreadyEscaped :: Assertion
pinnedAlreadyEscaped =
    -- the crontab idiom is not special: the shell gets 'date +\%F', as declared
    line Nothing (task "/bin/sh" ["-c", "'date +\\%F'"]) @?= "17 3 * * * root /bin/sh -c 'date +\\\\\\%F'"

pinnedGated :: Assertion
pinnedGated =
    line (Just (Cron.Gate "http://h/primary?x=%41")) (task "/usr/bin/date" ["+%F"])
        @?= "17 3 * * * root curl -sf -o /dev/null 'http://h/primary?x=\\%41' || { rc=$?; [ \"$rc\" -eq 22 ] && exit 0; exit \"$rc\"; }; /usr/bin/date +\\%F"

pinnedGateBackslash :: Assertion
pinnedGateBackslash = do
    -- the old plain replace rendered 'http://h/a\\%41' here, which cron cut
    Cron.gateCommand (Cron.Gate "http://h/a\\%41")
        @?= "curl -sf -o /dev/null 'http://h/a\\\\\\%41' || { rc=$?; [ \"$rc\" -eq 22 ] && exit 0; exit \"$rc\"; };"
    -- the shell's '\'' for a quote: its backslash is doubled, cron hands back '\''
    Cron.gateCommand (Cron.Gate "http://h/it's")
        @?= "curl -sf -o /dev/null 'http://h/it'\\\\''s' || { rc=$?; [ \"$rc\" -eq 22 ] && exit 0; exit \"$rc\"; };"

ext :: Op -> Extension
ext o = case o.node of
    Actions a -> a.extension
    Actionless -> error "no actions"

sameNode :: Assertion
sameNode = do
    let e = ext (Cron.crontask ignoreTrack (task "/usr/bin/date" ["+%F"]))
    e.help @?= "setup /usr/bin/date at /etc/cron.d/salmon-job"
    e.ref @?= mkRef "crontask" ("/etc/cron.d/salmon-job" :: FilePath)
    e.notes @?= []

modelSanity :: Assertion
modelSanity = do
    -- each line ran under Debian's cron 3.0pl1-197 as @printf '\%s\n' 'TEXT'@;
    -- a cut line left an unterminated quote and printed nothing
    cronReads "date +%F rest" @?= ("date +", Just "F rest")
    cronReads "a\\\\\\%b" @?= ("a\\%b", Nothing) -- printed a\%b
    cronReads "a\\\\%b" @?= ("a\\", Just "b") -- printed nothing
    cronReads "a\\b" @?= ("a\\b", Nothing) -- printed a\b
    cronReads "a\\\\b" @?= ("a\\b", Nothing) -- printed a\b
    cronReads "a\\%b" @?= ("a%b", Nothing) -- printed a%b
    cronReads "a\\\\\\\\%b" @?= ("a\\\\", Just "b") -- printed nothing

-- | Text heavy in the characters that matter: @%@, backslash, quotes, space.
genCmd :: Gen Text
genCmd = Text.pack <$> listOf (frequency [(3, elements "%\\"), (1, elements " '\"+$"), (4, elements "abFs/-.")])

genArgs :: Gen [Text]
genArgs = listOf (Text.filter (/= ' ') <$> genCmd)

propPlainOldFormula :: Property
propPlainOldFormula = forAll ((,) <$> genCmd <*> genArgs) $ \(c, as) ->
    let plain = Text.filter (`notElem` ("%\\" :: String))
        c' = plain c
        as' = map plain as
     in line Nothing (task (Text.unpack c') as')
            === Text.unwords ["17 3 * * * root", c', Text.unwords as']

propRoundTrip :: Property
propRoundTrip = forAll genCmd $ \c ->
    let r = Cron.cronEscapeCommand c in counterexample (Text.unpack r) (cronReads r === (c, Nothing))

-- | The gate's words as the shell must get them: the URL single-quoted, nothing escaped for cron.
gateForShell :: Text -> Text
gateForShell u =
    "curl -sf -o /dev/null '"
        <> Text.replace "'" "'\\''" u
        <> "' || { rc=$?; [ \"$rc\" -eq 22 ] && exit 0; exit \"$rc\"; };"

propGateRoundTrip :: Property
propGateRoundTrip = forAll genCmd $ \u ->
    let g = Cron.gateCommand (Cron.Gate u) in counterexample (Text.unpack g) (cronReads g === (gateForShell u, Nothing))

propLine :: Property
propLine = forAll ((,) <$> genCmd <*> genArgs) $ \(c, as) ->
    let c' = Text.filter (/= ' ') c <> "x" -- a command is one non-empty word
     in line Nothing (task (Text.unpack c') as)
            === "17 3 * * * root " <> Cron.cronEscapeCommand (Text.unwords [c', Text.unwords as])
