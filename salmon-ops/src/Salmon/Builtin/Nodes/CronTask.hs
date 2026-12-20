{-# LANGUAGE DeriveGeneric #-}

module Salmon.Builtin.Nodes.CronTask where

import Control.Exception (Exception (..), throw)
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.ByteString as ByteString
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import GHC.Generics (Generic)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Salmon.Builtin.Extension
import Salmon.Op.Ref
import Salmon.Op.Track
import System.Directory (removeFile)
import System.FilePath ((</>))

type Minute = Text
type Hour = Text
type DOM = Text
type Month = Text
type DOW = Text

data Schedule
    = Schedule
    { minute :: Minute
    , hour :: Hour
    , dayOfMonth :: DOM
    , month :: Month
    , dayOfWeek :: DOW
    }
    deriving (Eq, Show, Generic)

instance FromJSON Schedule
instance ToJSON Schedule

everyMinute :: Schedule
everyMinute = Schedule "*" "*" "*" "*" "*"

-- | Every hour, on the given minute.
hourlyAt :: Minute -> Schedule
hourlyAt m = Schedule m "*" "*" "*" "*"

{- | Once a day, at the given hour and minute.

Both are taken rather than defaulted because a fleet of boxes all backing up
at @0 0@ is a self-inflicted thundering herd against whatever the dumps are
copied to.
-}
dailyAt :: Hour -> Minute -> Schedule
dailyAt h m = Schedule m h "*" "*" "*"

-- | Once a week, on a given day (@0@ or @7@ is Sunday).
weeklyAt :: DOW -> Hour -> Minute -> Schedule
weeklyAt d h m = Schedule m h "*" "*" d

data CronTask
    = CronTask
    { name :: Text
    , user :: Text
    , schedule :: Schedule
    , command :: FilePath
    , commandArgs :: [Text]
    }

platformCronPath :: FilePath
platformCronPath = "/etc/cron.d"

{- | The entry @\/etc\/cron.d\/salmon-NAME@.

Refused when the graph is built (pure, before any IO: 'InvalidCronTaskName' is
thrown when the node is evaluated, so @run tree@ and @run dag@ fail too) if
Debian's cron would silently ignore the file: see 'cronTaskNameProblem'.
-}
crontask :: Track' CronTask -> CronTask -> Op
crontask t task =
    refuseInvalidName task `seq` op "crontask" (deps [run t task]) $ \actions ->
        actions
            { help = "setup " <> Text.pack task.command <> " at " <> Text.pack path
            , ref = mkRef "crontask" path
            , up = ByteString.writeFile path $ Text.encodeUtf8 (renderCronFile Nothing task)
            , down = removeFile path
            }
  where
    path = cronPath task

{- | A condition the job asks when it fires, on the machine that runs it,
before its command: run only when this URL answers 2xx.

It is what lets one schedule be declared on every member of a cluster and run
on one of them ("Salmon.Builtin.Nodes.Patroni"'s @memberGateUrl@), without
anything in the declaration naming that member.

A closed gate is told apart from a gate that could not be asked: @curl -f@
exits 22 on an HTTP error status, and only that skips the run silently (exit
0). Any other failure (nothing listening, @curl@ missing) is the job's exit
status, so cron reports it instead of every member skipping forever.
-}
newtype Gate = Gate {gateUrl :: Text}
    deriving (Eq, Show)

{- | 'crontask' with a 'Gate'. Same file and same @ref@ (one cron entry per
name, gated or not); the gate's URL is in @notes@, so adding, changing or
removing a gate is a change of representative.
-}
gatedCrontask :: Track' CronTask -> Gate -> CronTask -> Op
gatedCrontask t gate task =
    refuseInvalidName task `seq` op "crontask" (deps [run t task]) $ \actions ->
        actions
            { help = "setup " <> Text.pack task.command <> " at " <> Text.pack path
            , notes = ["runs only when " <> gate.gateUrl <> " answers 2xx"]
            , ref = mkRef "crontask" path
            , up = ByteString.writeFile path $ Text.encodeUtf8 (renderCronFile (Just gate) task)
            , down = removeFile path
            }
  where
    path = cronPath task

{- | Why Debian's cron would not read the entry for this 'name', if it would not.

Debian's cron(8) (package @cron@ 3.0pl1, section on @\/etc\/cron.d@): files
in that directory "must conform to the same naming convention as used by
run-parts(8): they must consist solely of upper- and lower-case letters,
digits, underscores, and hyphens. This means that they cannot contain any
dots." A file that does not is skipped without a word (it is how
@.dpkg-old@ files are kept from running). The letters are ASCII ones
(run-parts' @^[a-zA-Z0-9_-]+$@). The file is @salmon-NAME@, and the prefix
passes, so the rule is the name's. An empty name is refused too: cron would
read @salmon-@, but it names no task (and its @ref@ would be every empty
name's). Debian's @cron -l@ (LSB names, off by default) is not modelled.
-}
cronTaskNameProblem :: Text -> Maybe Text
cronTaskNameProblem n
    | Text.null n = Just "the name is empty"
    | otherwise = case Text.find (not . cronNameChar) n of
        Nothing -> Nothing
        Just c -> Just ("it contains " <> Text.pack (show c) <> ", and only ASCII letters, digits, '_' and '-' are allowed")

-- | A character Debian's cron accepts in an @\/etc\/cron.d@ file name.
cronNameChar :: Char -> Bool
cronNameChar c = isAsciiUpper c || isAsciiLower c || isDigit c || c == '_' || c == '-'

-- | A 'name' 'crontask' and 'gatedCrontask' refuse ('cronTaskNameProblem').
data InvalidCronTaskName = InvalidCronTaskName
    { invalidCronTaskName :: Text
    , invalidCronTaskWhy :: Text
    }
    deriving (Eq)

instance Show InvalidCronTaskName where
    show e =
        "crontask: refusing the name "
            <> show e.invalidCronTaskName
            <> " ("
            <> Text.unpack e.invalidCronTaskWhy
            <> "): Debian's cron silently ignores a file in /etc/cron.d whose name is not made solely of letters, digits, underscores and hyphens (cron(8), the run-parts(8) naming convention)"

instance Exception InvalidCronTaskName where
    displayException = show

refuseInvalidName :: CronTask -> ()
refuseInvalidName task = case cronTaskNameProblem task.name of
    Nothing -> ()
    Just why -> throw (InvalidCronTaskName task.name why)

cronPath :: CronTask -> FilePath
cronPath task = platformCronPath </> Text.unpack (mconcat ["salmon-", task.name])

{- | The @\/etc\/cron.d@ file. Without a gate, and for a command with no
backslash and no @%@, exactly what 'crontask' always wrote; the command and
its arguments, joined as before, are literal text escaped for cron
('cronEscapeCommand').
-}
renderCronFile :: Maybe Gate -> CronTask -> Text
renderCronFile gate task =
    Text.unlines
        [ "# salmon-task: " <> task.name
        , renderTask
        ]
  where
    renderTask :: Text
    renderTask =
        Text.unwords $
            [ renderSchedule task.schedule
            , task.user
            ]
                <> maybe [] (\g -> [gateCommand g]) gate
                <> [cronEscapeCommand (Text.unwords [Text.pack task.command, Text.unwords task.commandArgs])]

    renderSchedule :: Schedule -> Text
    renderSchedule sched =
        Text.unwords
            [ sched.minute
            , sched.hour
            , sched.dayOfMonth
            , sched.month
            , sched.dayOfWeek
            ]


{- | The shell words put before the command (cron runs the line with
@\/bin\/sh@). The URL is single-quoted for the shell, and that quoted text is
escaped for cron like the command ('cronEscapeCommand'): a backslash before
every backslash and every @%@, so cron hands the shell the quoted URL as
written.
-}
gateCommand :: Gate -> Text
gateCommand g =
    "curl -sf -o /dev/null "
        <> cronEscapeCommand (singleQuote g.gateUrl)
        <> " || { rc=$?; [ \"$rc\" -eq 22 ] && exit 0; exit \"$rc\"; };"
  where
    singleQuote u = "'" <> Text.replace "'" "'\\''" u <> "'"

{- | Literal shell text, written into the command part of a cron line: a
backslash before every backslash and before every @%@, nothing else changed
(the owner's rule, feature @da2b0319@).

Debian's cron (package @cron@ 3.0pl1-197, @do_command.c@, read on
sources.debian.org and checked against the daemon in a container) makes one
pass over the command part of a line before handing it to @\/bin\/sh@: a
@%@ no backslash escapes ends the command (the rest of the line becomes the
job's stdin, each further @%@ a newline); backslash-@%@ becomes @%@ and
backslash-backslash one backslash. With every backslash and every @%@
escaped, cron hands the shell exactly the text given:

* @date +%F@ renders as @date +\\%F@ and runs as written;
* one backslash renders as two and reaches the shell as one;
* the text is literal, not crontab syntax: a hand-escaped @date +\\%F@ is
  escaped again (@date +\\\\\\%F@) and the shell gets @date +\\%F@,
  backslash included;
* a text with neither character is returned unchanged.

Cron reads @%@ and backslashes nowhere else on the line.
-}
cronEscapeCommand :: Text -> Text
cronEscapeCommand = Text.concatMap esc
  where
    esc '\\' = "\\\\"
    esc '%' = "\\%"
    esc c = Text.singleton c
