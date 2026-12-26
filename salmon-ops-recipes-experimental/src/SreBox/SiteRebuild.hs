{-# LANGUAGE DeriveGeneric #-}

{- | Rebuilds a generated site on a timer, when its source has changed: run
__on the machine that serves the folder__, as the user who owns it. No root:
the timer and its job are units of the user's systemd.

The build is the caller's command. It writes the served folder itself, and
leaves it alone when it fails. This module is what stands around it, a script
('renderScript') that the timer starts and an operator can start too:

* __One at a time.__ The script holds a lock for as long as anything of the
  build runs. A tick that finds it taken does nothing; @--force@ (a run by hand)
  waits for it.
* __Only when something changed__ since the last build that succeeded: names,
  kinds and contents of what is watched, and the command itself. So a deleted
  or a renamed file counts, and a file written again with the same bytes does
  not. The contents are read only when a name, size or time moved.
* __An edit during a build__ is seen by the next tick: what is recorded is the
  source as it was before the build started.
* __The source may be brought up to date first__ ('rebuild_update'), e.g. by a
  @git fetch@ into a copy that is only for this: under the lock, before
  looking, five minutes at most. When it fails (no network), nothing is built, the
  unit fails, and the next tick tries again: it says nothing of the source, so
  it counts for no wait.
* __A failed build__ fails the unit, and each tick after it does too until a
  build succeeds, so the unit's state says it for as long as it is true. A source
  that changed is built at the next tick; the same one again only after a wait
  that doubles from one period up to six hours ('retryWait').
* __The build's output__ goes to a file of the operator's ('logPath') and not to
  the journal: it may quote the pages. The unit's own lines name neither the
  source nor a page.
* __A bare environment__: the build gets @HOME@, @USER@, a system @PATH@, @LANG@
  and @SALMON_REBUILD=1@, and nothing of what the user's manager holds (keys,
  sockets).

Left out of what is watched: @.git@ and editors' leftovers ('ignoredName'). A
symbolic link counts as where it points, not as what is there.
-}
module SreBox.SiteRebuild (
    Rebuild (..),
    Around (..),
    problems,

    -- * Pure parts
    minutes,
    defaultMinutes,
    calendar,
    ignoredName,
    retryWait,
    renderScript,
    rebuildJob,
    rebuildTimer,

    -- * Paths
    scriptPath,
    logPath,
    updateLogPath,
    goodPath,
    attemptPath,

    -- * Node
    rebuildOp,
) where

import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as Aeson
import qualified Data.Char as Char
import Data.List (isPrefixOf, isSuffixOf)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import System.FilePath (isAbsolute, normalise, splitDirectories, takeFileName, (</>))

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.Systemd.Job as Job
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

-------------------------------------------------------------------------------

data Rebuild
    = Rebuild
    { rebuild_command :: [Text]
    -- ^ builds the site and puts it in the served folder: the argv, the
    -- program's absolute path first. It exits non-zero when it failed, and
    -- has then changed nothing that is served.
    , rebuild_watch :: [FilePath]
    -- ^ the source: folders and files, e.g. the build's own script too
    , rebuild_update :: Maybe [Text]
    -- ^ what brings the watched source up to date, run before each look: an
    -- argv as 'rebuild_command'. 'Nothing' renders nothing.
    , rebuild_every_minutes :: Maybe Int
    -- ^ how often to look; 'defaultMinutes' when left out
    , rebuild_unit_dir :: FilePath
    -- ^ the user's units: @~\/.config\/systemd\/user@, spelled out
    }
    deriving (Eq, Show, Generic)

instance FromJSON Rebuild where parseJSON = Aeson.genericParseJSON options
instance ToJSON Rebuild where toJSON = Aeson.genericToJSON options

options :: Aeson.Options
options = Aeson.defaultOptions{Aeson.fieldLabelModifier = drop 8, Aeson.rejectUnknownFields = True, Aeson.omitNothingFields = True}

-- | What the rebuild belongs to.
data Around
    = Around
    { around_name :: Text
    -- ^ the units are @NAME-rebuild@
    , around_state_dir :: FilePath
    -- ^ private to the operator; holds the script, its lock, log and records
    , around_site :: FilePath
    -- ^ the served folder
    }
    deriving (Eq, Show)

defaultMinutes :: Int
defaultMinutes = 15

minutes :: Rebuild -> Int
minutes = fromMaybe defaultMinutes . rebuild_every_minutes

{- | systemd's calendar expression for "every so many minutes". A calendar and
not an interval, because only a calendar timer makes up for a run missed while
the machine was off or asleep. So only what divides an hour, or whole hours that
divide a day: others would leave one shorter gap.
-}
calendar :: Int -> Maybe Text
calendar n
    | n <= 0 = Nothing
    | n < 60 && 60 `mod` n == 0 = Just ("*-*-* *:00/" <> number n <> ":00")
    | n == 1440 = Just "*-*-* 00:00:00"
    | hours > 0 && n `mod` 60 == 0 && 24 `mod` hours == 0 = Just ("*-*-* 00/" <> number hours <> ":00:00")
    | otherwise = Nothing
  where
    hours = n `div` 60

-- | What never counts as a change: @.git@, and what editors leave behind.
ignoredName :: String -> Bool
ignoredName n =
    n == ".git" || ".#" `isPrefixOf` n || "~" `isSuffixOf` n || swap
  where
    swap = case reverse n of
        (_ : 'w' : 's' : '.' : _ : _) -> "." `isPrefixOf` n
        _ -> False

-- | What is wrong with a declaration; empty when it can be applied.
problems :: Around -> Rebuild -> [Text]
problems a r =
    mconcat
        [ ["the rebuild has nothing to watch" | null r.rebuild_watch]
        , ["a watched path is not absolute" | any (not . isAbsolute) r.rebuild_watch]
        , ["a watched path has a name that is ignored (.git, an editor's leftover)" | any (ignoredName . takeFileName) r.rebuild_watch]
        , ["a watched path and " <> what <> " are inside one another: each build would call for another" | (what, p) <- own, any (overlap p) r.rebuild_watch]
        , ["the rebuild's unit directory must be absolute, without a space" | not (isAbsolute r.rebuild_unit_dir) || any Char.isSpace r.rebuild_unit_dir]
        , ["a NUL or a line break in the rebuild's command or paths" | any (Text.any (`elem` ("\0\n\r" :: String))) (r.rebuild_command <> concat r.rebuild_update <> map Text.pack r.rebuild_watch)]
        , ["every_minutes must divide an hour, or be whole hours that divide a day" | Nothing <- [calendar (minutes r)]]
        , ["the rebuild has no command" | null r.rebuild_command]
        , ["the rebuild's program is not an absolute path" | (p : _) <- [r.rebuild_command], not ("/" `Text.isPrefixOf` p)]
        , ["the update's program is not an absolute path" | Just argv <- [r.rebuild_update], not ("/" `Text.isPrefixOf` Text.concat (take 1 argv))]
        , Job.jobProblems (rebuildJob a r)
        ]
  where
    own = [("the served folder" :: Text, a.around_site), ("the state directory", a.around_state_dir)]
    overlap p q = parts p `isPrefixOf` parts q || parts q `isPrefixOf` parts p
    -- normalise keeps a trailing slash on the last component
    parts = map (filter (/= '/')) . splitDirectories . normalise

-------------------------------------------------------------------------------

scriptPath, logPath, updateLogPath, goodPath, attemptPath :: Around -> FilePath
scriptPath a = a.around_state_dir </> "rebuild"
-- | the last build's output
logPath a = a.around_state_dir </> "rebuild.log"
-- | the last update's output
updateLogPath a = a.around_state_dir </> "rebuild-update.log"
-- | what the source was at the last build that succeeded
goodPath a = a.around_state_dir </> "rebuild.good"
-- | the build that failed or was cut short: the source, how many times, when
attemptPath a = a.around_state_dir </> "rebuild.failed"

{- | How long, in seconds, a source whose build failed so many times in a row is
left alone, with this period in minutes. The script computes the same.
-}
retryWait :: Int -> Int -> Int
retryWait period failures = max base (min (6 * 3600) (base * 2 ^ min 12 (max 0 (failures - 1))))
  where
    base = period * 60

number :: Int -> Text
number = Text.pack . show

{- | The script. Everything the declaration says is a quoted word of an
assignment at its top; what follows is the same for every site.
-}
renderScript :: Around -> Rebuild -> Text
renderScript a r =
    Text.unlines $
        [ "#!/bin/bash"
        , "# written by salmon (SreBox.SiteRebuild); edits are overwritten"
        , "#   rebuild          build if the source changed since the last good build"
        , "#   rebuild --force  build now, after a build that is running"
        , "state=" <> quoted (Text.pack a.around_state_dir)
        , "site=" <> quoted (Text.pack a.around_site)
        , "watch=(" <> Text.unwords (map (quoted . Text.pack) r.rebuild_watch) <> ")"
        , "command=(" <> Text.unwords (map quoted r.rebuild_command) <> ")"
        , "period=" <> number (minutes r * 60)
        ]
            <> locked
            <> maybe [] updating r.rebuild_update
            <> building
  where
    quoted t = "'" <> Text.replace "'" "'\\''" t <> "'"

    updating argv =
        [ "update=(" <> Text.unwords (map quoted argv) <> ")"
        , "status=0"
        , "timeout -k 10 300 " <> bare <> " \\"
        , "    \"${update[@]}\" < /dev/null > rebuild-update.log 2>&1 || status=$?"
        , "if [ \"$status\" != 0 ]; then"
        , "    [ \"$status\" != 124 ] || status='124, five minutes'"
        , "    echo \"the source could not be brought up to date (exit $status): nothing built, the served pages are unchanged; its output: $state/rebuild-update.log\" >&2"
        , "    exit 1"
        , "fi"
        , ""
        ]

-- | A command after it gets these variables and no other.
bare :: Text
bare = "env -i -C / HOME=\"$HOME\" USER=\"$(id -un)\" PATH=\"$PATH\" LANG=C.UTF-8 SALMON_REBUILD=1"

locked :: [Text]
locked =
    [ ""
    , "set -euo pipefail"
    , "umask 077"
    , "export PATH=/usr/local/bin:/usr/bin:/bin LC_ALL=C"
    , "force="
    , "case \"${1:-}\" in"
    , "    '') ;;"
    , "    --force) force=1 ;;"
    , "    *) echo 'usage: rebuild [--force]' >&2; exit 2 ;;"
    , "esac"
    , "cd \"$state\""
    , ""
    , "# the build inherits the lock: it lasts as long as anything of the build"
    , "exec 9>>rebuild.lock"
    , "if ! flock -n 9; then"
    , "    [ -n \"$force\" ] || { echo 'a build is running: nothing done'; exit 0; }"
    , "    echo 'waiting for the build that is running'"
    , "    flock 9"
    , "fi"
    , ""
    ]

building :: [Text]
building =
    [ "found() {"
    , "    local top=$1"
    , "    shift"
    , "    find -H \"$top\" -name .git -prune -o \\( -name '.*.sw?' -o -name '.#*' -o -name '*~' \\) -o \"$@\""
    , "}"
    , "declared() { printf '%s\\0' \"${command[@]}\" '' \"${watch[@]}\" ''; }"
    , "# cheap: a write, a rename or a restored time all move ctime"
    , "looks() {"
    , "    local top"
    , "    declared"
    , "    for top in \"${watch[@]}\"; do"
    , "        found \"$top\" -printf '%P\\0%y\\0%l\\0%s\\0%T@\\0%C@\\0' || return 1"
    , "    done"
    , "}"
    , "contents() {"
    , "    local top"
    , "    declared"
    , "    for top in \"${watch[@]}\"; do"
    , "        found \"$top\" -printf '%y %P -> %l\\0' | sort -z || return 1"
    , "        found \"$top\" -type f -print0 | sort -z | xargs -0 -r sha256sum -z -- || return 1"
    , "    done"
    , "}"
    , "# sets current, or fails: a path is missing, or went while it was read"
    , "look() {"
    , "    local now seen_looks='' seen_contents=''"
    , "    now=$(looks | sha256sum | cut -c1-64) || return 1"
    , "    [ ! -f rebuild.seen ] || read -r seen_looks seen_contents < rebuild.seen || true"
    , "    if [ \"$now\" = \"$seen_looks\" ] && [ \"${#seen_contents}\" = 64 ]; then"
    , "        current=$seen_contents"
    , "        return 0"
    , "    fi"
    , "    current=$(contents | sha256sum | cut -c1-64) || return 1"
    , "    keep rebuild.seen \"$now $current\" || true"
    , "}"
    , "keep() { printf '%s\\n' \"$2\" > \"$1.new\" && mv -f \"$1.new\" \"$1\"; }"
    , ""
    , "current="
    , "for try in 1 2 3; do"
    , "    if look 2>/dev/null; then break; fi"
    , "    current="
    , "    [ \"$try\" = 3 ] || sleep 1"
    , "done"
    , "if [ -z \"$current\" ]; then"
    , "    echo 'the source cannot be read (a watched path is missing?): nothing built, the served pages are unchanged' >&2"
    , "    exit 1"
    , "fi"
    , ""
    , "good=$(cat rebuild.good 2>/dev/null || true)"
    , "failed='' failures=0 at=0"
    , "if [ -f rebuild.failed ]; then read -r failed failures at < rebuild.failed || true; fi"
    , "case \"$failures$at\" in ''|*[!0-9]*) failed='' failures=0 at=0 ;; esac"
    , "[ \"$failed\" = \"$current\" ] || failures=0"
    , ""
    , "if [ -z \"$force\" ]; then"
    , "    if [ \"$current\" = \"$good\" ] && [ -s \"$site/index.html\" ]; then"
    , "        rm -f rebuild.failed"
    , "        echo 'the source has not changed since the last good build: nothing to do'"
    , "        exit 0"
    , "    fi"
    , "    if [ \"$failures\" -gt 0 ]; then"
    , "        doublings=$((failures - 1))"
    , "        [ \"$doublings\" -le 12 ] || doublings=12"
    , "        wait=$((period << doublings))"
    , "        [ \"$wait\" -le 21600 ] || wait=21600"
    , "        [ \"$wait\" -ge \"$period\" ] || wait=$period"
    , "        now=$(date +%s)"
    , "        if [ \"$now\" -ge \"$at\" ] && [ \"$now\" -lt $((at + wait)) ]; then"
    , "            echo \"the last build failed ($failures in a row) and the source has not changed since: next try in $(((at + wait - now + 59) / 60)) min; its output: $state/rebuild.log\" >&2"
    , "            exit 1"
    , "        fi"
    , "    fi"
    , "fi"
    , ""
    , "# counted before it starts: a build that is killed is a failed one"
    , "failures=$((failures + 1))"
    , "keep rebuild.failed \"$current $failures $(date +%s)\""
    , "echo 'building'"
    , "started=$SECONDS"
    , "status=0"
    , bare <> " \\"
    , "    \"${command[@]}\" < /dev/null > rebuild.log 2>&1 || status=$?"
    , "[ -z \"$force\" ] || cat rebuild.log"
    , "why=\"exit $status\""
    , "if [ \"$status\" = 0 ] && [ ! -s \"$site/index.html\" ]; then"
    , "    status=1 why='the served folder has no index.html'"
    , "fi"
    , "if [ \"$status\" != 0 ]; then"
    , "    keep rebuild.failed \"$current $failures $(date +%s)\""
    , "    echo \"the build failed ($why); its output: $state/rebuild.log\" >&2"
    , "    exit 1"
    , "fi"
    , "# the source as it was before the build: an edit since is another build"
    , "keep rebuild.good \"$current\""
    , "rm -f rebuild.failed"
    , "echo \"built in $((SECONDS - started)) s\""
    ]

{- | The job: low priority, and an hour at most, so that a build that hangs does
not keep the lock for ever.
-}
rebuildJob :: Around -> Rebuild -> Job.Job
rebuildJob a r =
    (Job.job (a.around_name <> "-rebuild") ["/bin/bash", Text.pack (scriptPath a)])
        { Job.jobScope = Systemd.User
        , Job.jobUnitDir = r.rebuild_unit_dir
        , Job.jobDescription = "rebuilds the site of " <> a.around_name <> " when its source has changed (salmon)"
        , Job.jobTimeout = Just 3600
        , Job.jobLowPriority = True
        }

rebuildTimer :: Around -> Rebuild -> Job.Timer
rebuildTimer a r =
    (Job.jobTimer (rebuildJob a r) [Job.OnCalendar (fromMaybe "" (calendar (minutes r)))])
        { Job.timerPersistent = True
        }

{- | The timer, on its job, on the script. The first argument writes a file in
the state directory, which is the caller's node. @run down@ stops a build under
way and removes the two units and the script; the records and the log stay, so
that an @up@ after it does not build for nothing.
-}
rebuildOp :: (FilePath -> Text -> Op) -> Reporter Systemd.Report -> Around -> Rebuild -> Op
rebuildOp place r a b =
    Job.timerUnit r ignoreTrack (Track (const job)) (rebuildTimer a b)
  where
    job = Job.jobService r ignoreTrack (Track (const script)) (rebuildJob a b)
    script = place (scriptPath a) (renderScript a b)
