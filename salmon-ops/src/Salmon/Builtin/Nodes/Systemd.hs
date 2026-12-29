module Salmon.Builtin.Nodes.Systemd where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar)
import Control.Exception (Exception, IOException, finally, throwIO, try)
import Control.Monad (forM_, unless, void, when)
import qualified Crypto.Hash.SHA256 as SHA256
import Crypto.Random (getRandomBytes)
import Data.Bits ((.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as C8
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as TextError
import Data.Time (defaultTimeLocale, parseTimeM)
import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime, utcTimeToPOSIXSeconds)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import System.Directory (createDirectoryIfMissing, doesFileExist, getSymbolicLinkTarget, removeFile, renameFile)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose)
import System.IO.Error (isAlreadyExistsError)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (FileStatus, createLink, fileMode, fileSize, getFileStatus, setFileMode, statusChangeTimeHiRes)
import System.Posix.IO (createFile, fdToHandle)
import System.Posix.Types (FileMode)
import System.Posix.User (getEffectiveUserID)
import System.Process (CmdSpec (..), CreateProcess (cmdspec, env))
import System.Process.ByteString (readCreateProcessWithExitCode)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), withBinary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Filesystem
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.PassHint (PassHint (..), withPassHint)
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

import System.Process.ListLike (CreateProcess, proc)

-------------------------------------------------------------------------------
data Report
    = CallSystemCtl !SystemCtlCall !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------

systemdService ::
    Reporter Report ->
    Track' (Binary "systemctl") ->
    Track' Config ->
    Config ->
    Op
systemdService = systemdServiceWatching []

{- | 'systemdService', told which files the service /reads/ at start.

Without this, a service whose config file changed is not restarted, and
nothing about that is visible: 'checkService' asks after the __unit__ file,
and a config file the unit merely points at (a @pgbouncer.ini@, a
@postgrest.conf@) leaves no trace in anything systemd knows. The unit is
active, enabled and loaded as written, so the node is skipped and the
running process keeps serving the old configuration -- silently, and
indefinitely.

The fix reuses the mechanism that already works rather than adding a second
one: the watched files' contents are hashed into a comment at the end of the
unit file. A changed config therefore changes the unit file, which is
exactly what @NeedDaemonReload@ is for, and the ordinary path (reload,
enable, restart) takes it from there. Nothing new to check, and a node with
no watched files renders byte-identically to before.

Two things to know. The hash is computed by the encoder, so this node uses
the @IO Text@ 'EncodeFileContents' instance and inherits its hazard: it is
read once by the check and once by @up@, and a file that changes between
those two reads simply gets picked up on the next pass. And the reaction to
a changed config is a __restart__, which for a connection-holding service
(pgbouncer) drops its clients -- the gentler @PAUSE@\/@RELOAD@\/@RESUME@
belongs to whatever node is orchestrating the change, see
@specs\/pg-switchover.md@.
-}
systemdServiceWatching ::
    [FilePath] ->
    Reporter Report ->
    Track' (Binary "systemctl") ->
    Track' Config ->
    Config ->
    Op
systemdServiceWatching = systemdServiceWatchingWith PlainDigest

{- | 'systemdServiceWatching', with the watched files' digest keyed: the
trailing comment is @# salmon-watches: hmac-sha256:BASE64@, an HMAC-SHA256
under a key only the owner of the unit directory can read
('unitWatchKeyNode', @\<config_unit_dir\>\/.salmon-watch.key@), instead of a
plain SHA-256 of the files.

Why it exists: a unit file is world-readable (so is @systemctl cat@), and the
files a service watches are often the ones holding its secrets (a pgbouncer
userlist, a patroni secrets file). A plain hash of them there lets any local
user check guesses at a low-entropy secret offline. The keyed line detects
the same changes and says nothing without the key. It is the mechanism
"Salmon.Builtin.Nodes.Podman.Quadlet" uses for its env files, with the same
key format and rules: made once, @0600@, never replaced, never removed by
@down@ (a new key is a new line, so a restart, for every watching unit in
the directory).

It is a separate entry point rather than a change to
'systemdServiceWatching' because moving an existing declaration from the
plain line to the keyed one rewrites its unit file, and so __restarts the
service once__. A caller opts in knowing that. With nothing watched it is
'systemdService' exactly, and no key is read or made.
-}
systemdServiceWatchingKeyed ::
    [FilePath] ->
    Reporter Report ->
    Track' (Binary "systemctl") ->
    Track' Config ->
    Config ->
    Op
systemdServiceWatchingKeyed = systemdServiceWatchingWith KeyedDigest

{- | How the watched files' contents show in an authored unit file.
'PlainDigest' is what 'systemdServiceWatching' has always written,
'KeyedDigest' is 'systemdServiceWatchingKeyed''s.
-}
data WatchDigest
    = -- | @# salmon-watches: BASE64@, a SHA-256 of 'watchedFrames'
      PlainDigest
    | -- | @# salmon-watches: hmac-sha256:BASE64@, under the unit directory's key
      KeyedDigest
    deriving (Eq, Show)

systemdServiceWatchingWith ::
    WatchDigest ->
    [FilePath] ->
    Reporter Report ->
    Track' (Binary "systemctl") ->
    Track' Config ->
    Config ->
    Op
systemdServiceWatchingWith digest watched r systemctl t cfg =
    authoredService (unitFileNodeWith digest watched cfg) (checkService cfg) r systemctl t cfg

{- | 'systemdServiceWatchingWith' (the digest chosen the same way), without
its two ways of missing a change. Opt-in: no existing declaration uses it
until its caller is moved, one caller at a time, each with its own decision
(projectz feature 29f32ee1, the owner's option b).

What 'systemdServiceWatching' misses:

* __A sibling's @daemon-reload@.__ 'checkService' learns that the unit file
  changed from @NeedDaemonReload@, and that is cleared for every unit by the
  first service node of a pass to run @daemon-reload@. Two services whose
  unit files both changed in one pass: the first is restarted, the second is
  then skipped and keeps running the old configuration (seen in the tunnel
  edge's Layer 2 run: microdns restarted, nginx skipped).
* __One pass of lag.__ The unit file node and the service's 'Track'' are
  siblings, so the watch line can be computed before the 'Track'' rewrites
  the watched files: the change reaches the unit file, and so the service, on
  the next pass.

This variant's unit file node stands on the 'Track'' (an edge, so the
watched files are written before the line is computed, whatever the
driver), and its check ('checkServiceFresh') also asks whether the unit
file's ctime is after the start of the unit's current activation, which no
other unit's reload can clear. The unit file is rewritten only when its
bytes change ('Salmon.Builtin.Nodes.Filesystem.filecontents' compares them),
so its ctime moves when the rendered unit (watch line included) does.

Renders what 'systemdServiceWatchingWith' renders: the same nodes, refs,
@help@, @notes@ and unit file bytes. Moving a caller here changes no
representative and so restarts nothing by itself; the first check after the
move restarts a unit only when its unit file is newer than its start, that
is when it runs a configuration older than its file. The graph gains one
edge: the unit file node has the 'Track'''s node as a predecessor, so a
'Track'' that stands on the unit file itself would be a cycle.

Needs @systemctl show --timestamp=@ (systemd 248 or later); an older
@systemctl@ refuses it, the check is then 'Unknown', and @run up@ applies
the node on every pass.
-}
systemdServiceWatchingFresh ::
    WatchDigest ->
    [FilePath] ->
    Reporter Report ->
    Track' (Binary "systemctl") ->
    Track' Config ->
    Config ->
    Op
systemdServiceWatchingFresh digest watched r systemctl t cfg =
    authoredService (unitFileNodeStanding digest watched [run t cfg] cfg) (checkServiceFresh cfg) r systemctl t cfg

{- | 'systemdServiceWatchingWith' with the first miss of
'systemdServiceWatchingFresh' left as it is and the second one gone: the unit
file node stands on the 'Track'', so the digest in it is of the files this pass
wrote. Without that edge the first @run up@ digests what was there before
(nothing, or a package's own file), and a second identical one writes the unit
again and restarts the service.

For the declarations that were on 'systemdServiceWatchingWith': the same nodes,
refs, @help@, @notes@ and bytes, the same check ('checkService', so no systemd
version is asked for), one edge more. As there, a 'Track'' that stands on the
unit file itself would be a cycle.
-}
systemdServiceWatchingAfter ::
    WatchDigest ->
    [FilePath] ->
    Reporter Report ->
    Track' (Binary "systemctl") ->
    Track' Config ->
    Config ->
    Op
systemdServiceWatchingAfter digest watched r systemctl t cfg =
    authoredService (unitFileNodeStanding digest watched [run t cfg] cfg) (checkService cfg) r systemctl t cfg

{- | 'systemdService' for a unit that must be restarted when one of these
files changes, with nothing about their contents written anywhere: the unit
file is what 'systemdService' writes, and the check compares the files'
ctimes, and the unit file's, with the start of the unit's current activation
('checkServiceReading').

For a file whose digest has no place in a world-readable unit file, and for
one that is long to read (a binary). One node restarts the unit, so however
many of the files a pass wrote, that is one restart. As for
'systemdServiceWatchingFresh', the unit file node stands on the 'Track'';
the service does too, so declare the nodes that write the files there.

The files are not in the node's @notes@; name them there if they matter to
a reader. Anything that touches an inode counts as a change; a file that is
missing does not. Needs systemd 248 or later.
-}
systemdServiceReading ::
    [FilePath] ->
    Reporter Report ->
    Track' (Binary "systemctl") ->
    Track' Config ->
    Config ->
    Op
systemdServiceReading files r systemctl t cfg =
    authoredService (unitFileNodeStanding PlainDigest [] [run t cfg] cfg) (checkServiceReading files cfg) r systemctl t cfg

{- | The service node of an authored unit, given its unit file node and its
check: what 'systemdServiceWatchingWith' and 'systemdServiceWatchingFresh'
share.

Its @down@ is 'downDisabling''s (projectz feature 1760ba6f, the owner's
option A): @systemctl disable --now@ while the unit file is there, and once
it is gone a stop only when the unit is active and the removal of the
@WantedBy=@ link only when it points at exactly this unit file. So a second
@run down@ succeeds, and no @.wants@ link is left dangling. The node carries
one note saying so ('disablingNote'). A caller that wants the old @down@
(a plain @systemctl stop@, and no note) applies 'stoppingOnDown'.
-}
authoredService ::
    Op ->
    IO CheckResult ->
    Reporter Report ->
    Track' (Binary "systemctl") ->
    Track' Config ->
    Config ->
    Op
authoredService unitFile checking r systemctl t cfg =
    withCommand (DaemonReload cfg.config_scope) $ \reload ->
        withCommand (EnableOffline cfg.config_scope cfg.config_target) $ \enable ->
            withCommand (ResetFailed cfg.config_scope cfg.config_target) $ \resetFailed ->
                withCommand (Up cfg.config_scope cfg.config_target) $ \up ->
                    withCommand (Stop cfg.config_scope cfg.config_target) $ \stop ->
                        withCommand (Disable cfg.config_scope cfg.config_target) $ \disable ->
                            op "systemd-service" (deps [unitFile, run t cfg]) $ \actions ->
                                actions
                                    { help = "installs a systemd-unit and up it"
                                    , notes = [disablingNote cfg]
                                    , ref = mkRef "systemd-unit" cfg.config_target
                                    , check = checking
                                    , -- restart; reset-failed and a second restart only when
                                      -- systemd refused the first for the unit's start limit
                                      -- (projectz feature 39d86f48, see 'restartPastStartLimit')
                                      up = do
                                        loadingUnit cfg.config_scope (unitHeld cfg.config_scope cfg.config_target (unitFilePath cfg)) reload
                                        enablingUnit cfg.config_scope cfg.config_target (wantsLinkPath cfg) (unitFilePath cfg) enable reload
                                        restartPastStartLimit cfg.config_scope cfg.config_target resetFailed up
                                        forgetOutdated cfg.config_scope cfg.config_target
                                    , down = downDisablingUsing disable stop cfg
                                    , dynamics = withPassHint (Uses (unitFilesOf cfg.config_scope)) actions.dynamics
                                    }
  where
    r' cmd = contramap (CallSystemCtl cmd) r
    withCommand cmd f =
        let
            g :: (Reporter Binary.Report -> IO ()) -> Op
            g callbin = f (callbin (r' cmd))
         in
            withBinary systemctl callSystemctl cmd g

{- | @restart@; when systemd refused that restart for the unit's start limit,
@resetFailed@ and @restart@ once more (projectz feature 39d86f48, the
owner's answer on #414: only after a refused restart, so systemd's count is
left alone in the common case).

A unit that crashed often enough for systemd to stop restarting it
(@StartLimitBurst=@ starts within @StartLimitIntervalSec=@) has @restart@
refused as well, whatever was fixed since, until the interval passes.
@systemctl@ cannot say so: systemd 259 keeps the unit's first failure in
@Result=@ (@exit-code@, not @start-limit-hit@) and @systemctl restart@ prints
"the control process exited with error code"; only the journal names the
limit. So the refusal is recognised by its shape, read from @systemctl show@
just before and just after the failed restart ('refusedAtStartLimit'): the
unit's asserts were evaluated again and passed (@AssertTimestampMonotonic@
moved, @AssertResult=yes@), yet the unit never left the inactive state
(@InactiveExitTimestampMonotonic@ did not move). systemd tests the start
limit right after the asserts and before it starts anything.

Any other failure (the process failed, a dependency failed, @systemctl@
could not be asked) is rethrown as it was, and @reset-failed@ is not run.
A refusal of the same shape for another reason (a resource failure before
the fork) gets one more restart, which fails the same way and is thrown.
-}
restartPastStartLimit :: Scope -> UnitTarget -> IO () -> IO () -> IO ()
restartPastStartLimit scope target resetFailed restart = do
    before <- startMarks scope target
    first <- try restart :: IO (Either Binary.CommandFailed ())
    case first of
        Right () -> pure ()
        Left e -> do
            after <- startMarks scope target
            if refusedAtStartLimit before after
                then resetFailed >> restart
                else throwIO e

{- | 'restartPastStartLimit' for a node whose declaration has no
@reset-failed@ of its own: the restart paths other than an authored
service's ('restartService', 'restartServiceWatching', the quadlet
container's restart, "Salmon.Builtin.Nodes.Systemd.Job"'s timer restart and
job starts, the tunnel edge's restart guard; projectz feature 1bec4981).
The action is a @restart@ or a @start@: systemd refuses both the same way at
the start limit, with the same shape.

The @reset-failed@ is run untracked ('Binary.untrackedExec'), so the declared
graph has no occurrence of the @systemctl@ binary's node more than it had,
and reported through the node's reporter as a 'CallSystemCtl' like its other
calls. As for an authored service: the common path makes the same calls as
before, @reset-failed@ runs only after a refusal of the start limit's shape,
and then the action runs once more and its failure is thrown (bounded: one
reset, one retry).
-}
pastStartLimit :: Reporter Report -> Scope -> UnitTarget -> IO () -> IO ()
pastStartLimit r scope target action =
    restartPastStartLimit scope target resetFailed action
  where
    call = ResetFailed scope target
    resetFailed = Binary.untrackedExec callSystemctl call "" (contramap (CallSystemCtl call) r)

-------------------------------------------------------------------------------
-- one reload for all

{- | The name under which a scope's unit files are prepared and used
("Salmon.Op.Gather"): a pass writes all of them before it starts a service.
-}
unitFilesOf :: Scope -> Text
unitFilesOf System = "systemd units"
unitFilesOf User = "systemd user units"

{- | Has systemd read this unit as it is written, before it is started? Asks
first (the action given), and runs the reload only when the answer is no.

A @daemon-reload@ reads every unit of the machine, so the first service of a
pass to need one does it for the others, whose files the pass wrote before
("Salmon.Op.Gather"). Nothing is remembered between the two: each unit is
asked about on its own, so a file written since, a reload that failed, a pass
that was cut short or a node applied alone get the reload they need.

One reload at a time in this process, and the question is asked again once it
is this node's turn: systemd does them one after the other anyway, and drops
callers when there are hundreds.
-}
loadingUnit :: Scope -> IO Bool -> IO () -> IO ()
loadingUnit scope held reload = do
    already <- held
    unless already $
        modifyMVar_ (reloading scope) $ \lastGood -> do
            now <- held
            if now then pure lastGood else numbered scope reload

{- | The reload after a unit file was removed: there is no unit left to ask
about, so it is skipped only when another one began after this was called and
went well. The callers are concurrent ones (@run serve@); @run down@ removes
one file after the other, and reloads for each.
-}
reloadingAfterRemoval :: Scope -> IO () -> IO ()
reloadingAfterRemoval scope reload = do
    begun <- readIORef (reloadsBegun scope)
    modifyMVar_ (reloading scope) $ \lastGood ->
        if lastGood > begun
            then pure lastGood
            else numbered scope reload

-- | A reload, and its number.
numbered :: Scope -> IO () -> IO Int
numbered scope reload = do
    mine <- atomicModifyIORef' (reloadsBegun scope) (\n -> (n + 1, n + 1))
    reload
    pure mine

{- | Held around a reload. Its content is the number of the last one that
went well, of those 'reloadsBegun' counts.
-}
reloading :: Scope -> MVar Int
reloading System = reloadingSystem
reloading User = reloadingUser

reloadsBegun :: Scope -> IORef Int
reloadsBegun System = reloadsBegunSystem
reloadsBegun User = reloadsBegunUser

reloadingSystem, reloadingUser :: MVar Int
reloadingSystem = unsafePerformIO (newMVar 0)
{-# NOINLINE reloadingSystem #-}
reloadingUser = unsafePerformIO (newMVar 0)
{-# NOINLINE reloadingUser #-}

reloadsBegunSystem, reloadsBegunUser :: IORef Int
reloadsBegunSystem = unsafePerformIO (newIORef 0)
{-# NOINLINE reloadsBegunSystem #-}
reloadsBegunUser = unsafePerformIO (newIORef 0)
{-# NOINLINE reloadsBegunUser #-}

{- | Does systemd hold the unit of this file, as the file now is? 'False' for
a unit it took from another place (a package's, under the same name), and
whenever it cannot say.
-}
unitHeld :: Scope -> UnitTarget -> FilePath -> IO Bool
unitHeld scope target path = maybe False (interpretHeld path) <$> showUnit scope target ["LoadState", "NeedDaemonReload", "FragmentPath"]

interpretHeld :: FilePath -> [Text] -> Bool
interpretHeld path ls = interpretLoaded ls == Success && shownProperty ls "FragmentPath" == Just (Text.pack path)

{- | Enables a unit without a reload: nothing when the link of its @WantedBy=@
is there and leads to the unit file.

@systemctl enable@ ends with a @daemon-reload@ of its own, one a unit, and
with @--no-reload@ the manager answers @NeedDaemonReload=yes@ for /every/ unit
until the next one (seen on 259), so every service would be restarted by the
next pass. Offline, @systemctl@ makes the link itself and the manager is not
told. What it would learn from a reload is only that the target now wants the unit, which
matters when the target is next started (a boot, which reads everything). A
systemd that goes on saying the unit is not enabled (before 250 it remembers
what it said) is reloaded all the same, or the next pass would find the node
not in place.
-}
enablingUnit :: Scope -> UnitTarget -> FilePath -> FilePath -> IO () -> IO () -> IO ()
enablingUnit scope target linkPath path enable reload = do
    link <- try (getSymbolicLinkTarget linkPath) :: IO (Either IOException FilePath)
    unless (link == Right path) $ do
        enable
        loadingUnit scope saysEnabled reload
  where
    saysEnabled = maybe False ((`elem` map Just installedStates) . (`shownProperty` "UnitFileState")) <$> showUnit scope target ["UnitFileState"]

-- | @systemctl show@ for these properties, or 'Nothing' when it failed.
showUnit :: Scope -> UnitTarget -> [String] -> IO (Maybe [Text])
showUnit scope target properties = do
    (code, out, _err) <-
        readCreateProcessWithExitCode
            (proc "systemctl" (scopeArgs scope <> ["show", Text.unpack target] <> ["--property=" <> p | p <- properties]))
            ""
    pure $ case code of
        ExitSuccess -> Just (Text.lines (Text.decodeUtf8With TextError.lenientDecode out))
        ExitFailure _ -> Nothing

shownProperty :: [Text] -> Text -> Maybe Text
shownProperty ls name =
    case [Text.strip (Text.drop 1 v) | l <- ls, let (k, v) = Text.breakOn "=" l, k == name] of
        (x : _) | not (Text.null x) -> Just x
        _ -> Nothing

{- | A unit file's node: prepared before the services of its scope start, and
(for a unit a 'checkInstalled' node keeps running, named) noting, before new
bytes are written, that what runs now was started from the old ones.

systemd's own @NeedDaemonReload@ says so only until anybody reloads it: a
sibling's start, a package's installation, @systemctl enable@. With all the
files written before the first start that is the ordinary case, not the odd
one, and the service would be skipped with its old definition running.
-}
writingUnit :: Scope -> Maybe UnitTarget -> Extension -> Extension
writingUnit scope running ext =
    ext
        { up = do
            forM_ running $ \target -> do
                same <- ext.check
                unless (same == Success) (noteOutdated scope target)
            ext.up
        , down = ext.down >> forM_ running (forgetOutdated scope)
        , dynamics = withPassHint (Prepares (unitFilesOf scope)) ext.dynamics
        }

{- | Where the notes are: one small file a unit, holding the invocation that
runs an older definition than the unit file. In a directory a boot empties
(after one, every unit was started from the files as they are), and true only
of that invocation: started by anybody since, the unit is up to date and the
note says nothing.
-}
outdatedDir :: Scope -> IO FilePath
outdatedDir scope = do
    uid <- getEffectiveUserID
    home <- maybe ("/run/user/" <> show uid) id <$> lookupEnv "XDG_RUNTIME_DIR"
    pure $ case scope of
        System
            | uid == 0 -> "/run/salmon/outdated-units"
            | otherwise -> home </> "salmon" </> "outdated-system-units"
        User -> home </> "salmon" </> "outdated-units"

-- | Note that the unit's current invocation, if it has one, is outdated.
noteOutdated :: Scope -> UnitTarget -> IO ()
noteOutdated scope target = do
    asked <- try (showUnit scope target ["ActiveState", "InvocationID"]) :: IO (Either IOException (Maybe [Text]))
    case asked of
        Right (Just ls)
            | Just invocation <- runningInvocation ls -> do
                dir <- outdatedDir scope
                createDirectoryIfMissing True dir
                let path = dir </> Text.unpack target
                ByteString.writeFile (path <> ".new") (Text.encodeUtf8 invocation)
                renameFile (path <> ".new") path
        -- no systemctl, or no systemd behind it: nothing runs
        _ -> pure ()

-- | The invocation of a unit that is not at rest.
runningInvocation :: [Text] -> Maybe Text
runningInvocation ls = case shownProperty ls "ActiveState" of
    Just st | st `notElem` ["inactive", "failed"] -> shownProperty ls "InvocationID"
    _ -> Nothing

-- | The invocation noted as outdated, if there is a note.
outdatedInvocation :: Scope -> UnitTarget -> IO (Maybe Text)
outdatedInvocation scope target = do
    dir <- outdatedDir scope
    noted <- try (ByteString.readFile (dir </> Text.unpack target)) :: IO (Either IOException ByteString.ByteString)
    pure (either (const Nothing) (Just . Text.strip . Text.decodeUtf8With TextError.lenientDecode) noted)

-- | Once the unit was started from the file as it is.
forgetOutdated :: Scope -> UnitTarget -> IO ()
forgetOutdated scope target = do
    dir <- outdatedDir scope
    void (try (removeFile (dir </> Text.unpack target)) :: IO (Either IOException ()))

{- | 'checkUnit' for a unit whose file salmon writes ('writingUnit'): also a
'Failure' when the unit has not been started since its file changed.
-}
checkInstalled :: Scope -> UnitTarget -> IO CheckResult
checkInstalled scope target = do
    noted <- outdatedInvocation scope target
    shown <- showUnit scope target ["ActiveState", "UnitFileState", "NeedDaemonReload", "InvocationID"]
    pure (maybe Unknown (interpretShowNoted noted) shown)

-- | 'interpretShow', given the invocation noted as outdated.
interpretShowNoted :: Maybe Text -> [Text] -> CheckResult
interpretShowNoted noted ls = case interpretShow ls of
    Success
        | Just invocation <- noted
        , shownProperty ls "InvocationID" == Just invocation ->
            Failure "the unit file has changed since the unit was started"
    other -> other

-------------------------------------------------------------------------------

{- | What 'refusedAtStartLimit' compares: @systemctl show@'s
@AssertResult@, @AssertTimestampMonotonic@ and
@InactiveExitTimestampMonotonic@ for the unit, or 'Nothing' when
@systemctl show@ failed.
-}
startMarks :: Scope -> UnitTarget -> IO (Maybe [Text])
startMarks scope target = do
    (code, out, _err) <-
        readCreateProcessWithExitCode
            ( proc
                "systemctl"
                ( scopeArgs scope
                    <> [ "show"
                       , Text.unpack target
                       , "--property=AssertResult"
                       , "--property=AssertTimestampMonotonic"
                       , "--property=InactiveExitTimestampMonotonic"
                       ]
                )
            )
            ""
    pure $ case code of
        ExitSuccess -> Just (Text.lines (Text.decodeUtf8With TextError.lenientDecode out))
        ExitFailure _ -> Nothing

{- | Whether a failed restart, between the two readings of 'startMarks', was
refused after the unit's asserts passed and before the unit left the
inactive state: the shape of a start-limit refusal (see
'restartPastStartLimit'). Pure; anything unreadable is 'False'.
-}
refusedAtStartLimit :: Maybe [Text] -> Maybe [Text] -> Bool
refusedAtStartLimit (Just before) (Just after) =
    case (number before "AssertTimestampMonotonic", number after "AssertTimestampMonotonic", number before "InactiveExitTimestampMonotonic", number after "InactiveExitTimestampMonotonic") of
        (Just asserted0, Just asserted1, Just exited0, Just exited1) ->
            property after "AssertResult" == Just "yes" && asserted1 > asserted0 && exited1 == exited0
        _ -> False
  where
    property :: [Text] -> Text -> Maybe Text
    property ls name =
        case [Text.strip (Text.drop 1 v) | l <- ls, let (k, v) = Text.breakOn "=" l, k == name] of
            (x : _) | not (Text.null x) -> Just x
            _ -> Nothing
    number :: [Text] -> Text -> Maybe Integer
    number ls name = case reads . Text.unpack <$> property ls name of
        Just [(n, "")] -> Just n
        _ -> Nothing
refusedAtStartLimit _ _ = False

{- | The unit file of a 'systemdServiceWatching': 'filecontents' at
@config_unit_dir/config_target@, standing on a 'unitDirectory' rather than on
'Salmon.Builtin.Nodes.Filesystem.dir'. The file node itself is what
'filecontents' renders (same 'ref', @help@ and @notes@); only its
predecessor differs.

The directory is shared by every unit on the machine and
'Salmon.Builtin.Nodes.Filesystem.dir''s @down@ refuses a non-empty directory
on purpose, so with that node under it a @run down@ of one service among
several removed the unit file and then reported the directory @Failed@,
which also blocks the teardown of anything declared under the directory.
-}
unitFileNode :: [FilePath] -> Config -> Op
unitFileNode = unitFileNodeWith PlainDigest

{- | 'unitFileNode' with the digest chosen. A 'KeyedDigest' file that watches
something also stands on the directory's key ('unitWatchKeyNode'); with
nothing watched the two digests give the same node.
-}
unitFileNodeWith :: WatchDigest -> [FilePath] -> Config -> Op
unitFileNodeWith digest watched = unitFileNodeStanding digest watched []

{- | 'unitFileNodeWith', standing on the given nodes as well (after the
directory and the key). 'systemdServiceWatchingFresh' puts the service's
'Track'' there, so the watched files are written before the watch line is
computed.
-}
unitFileNodeStanding :: WatchDigest -> [FilePath] -> [Op] -> Config -> Op
unitFileNodeStanding digest watched extra cfg =
    file{node = fmap (writingUnit cfg.config_scope (Just cfg.config_target)) file.node, predecessors = deps (unitDirectory unitDir : keyNode <> extra)}
  where
    file :: Op
    file
        | null watched = filecontents $ FileContents unitPath (render_config cfg)
        | otherwise = case digest of
            PlainDigest -> filecontents $ FileContents unitPath (withWatchedFingerprint watched (render_config cfg))
            KeyedDigest -> filecontents $ FileContents unitPath (withKeyedWatchFingerprint (watchKeyFile unitDir) watched (render_config cfg))
    keyNode :: [Op]
    keyNode
        | KeyedDigest <- digest, not (null watched) = [unitWatchKeyNode unitDir]
        | otherwise = []
    unitDir :: FilePath
    unitDir = takeDirectory unitPath
    unitPath :: FilePath
    unitPath = cfg.config_unit_dir </> Text.unpack cfg.config_target

{- | The directory unit files go in, shared by every unit on the machine:
created if missing, left alone by @down@.
'Salmon.Builtin.Nodes.Filesystem.dir' would refuse to go down while anything
else is in it, which for this directory is always. One node per directory
(@"systemd-unit-dir"@, keyed on the path), shared by authored services
('unitFileNode') and jobs ("Salmon.Builtin.Nodes.Systemd.Job").
-}
unitDirectory :: FilePath -> Op
unitDirectory path =
    op "systemd-unit-dir" nodeps $ \actions ->
        actions
            { help = "ensures " <> Text.pack path <> " exists"
            , notes = ["shared by every unit in it: down leaves it"]
            , ref = mkRef "systemd-unit-dir" path
            , up = createDirectoryIfMissing True path
            }

{- | The unit text, with a comment carrying a hash of the watched files'
contents. A file that does not exist hashes as empty, so it appearing later
is itself a change.
-}
withWatchedFingerprint :: [FilePath] -> Text -> IO Text
withWatchedFingerprint paths unitText = do
    parts <- watchedFrames paths
    let digest = SHA256.finalize (SHA256.updates SHA256.init parts)
    pure (unitText <> "# salmon-watches: " <> Text.decodeUtf8 (Base64.encode digest) <> "\n")

{- | What 'withWatchedFingerprint' hashes: each file as its path, its length
and its bytes, in the order given, a missing file being an empty one. Exposed
for a caller that digests the same thing another way
("Salmon.Builtin.Nodes.Podman.Quadlet" keys it).
-}
watchedFrames :: [FilePath] -> IO [ByteString.ByteString]
watchedFrames paths = concat <$> traverse framed paths
  where
    framed :: FilePath -> IO [ByteString.ByteString]
    framed path = do
        exists <- doesFileExist path
        bytes <- if exists then ByteString.readFile path else pure ByteString.empty
        pure [C8.pack (path <> ":" <> show (ByteString.length bytes) <> ":"), bytes]

{- | The unit text with the keyed line ('keyedWatchLine') under the key at
the given path. Throws 'WatchKeyUnusable' when the key cannot be read: there
is no fallback to a plain hash, which is the thing the key is there to avoid.
-}
withKeyedWatchFingerprint :: FilePath -> [FilePath] -> Text -> IO Text
withKeyedWatchFingerprint keyPath paths unitText = do
    key <- readWatchKeyAt keyPath
    frames <- watchedFrames paths
    pure (unitText <> keyedWatchLine key frames)

{- | The trailing comment: @# salmon-watches: hmac-sha256:BASE64@, the
HMAC-SHA256 under the key of what 'watchedFrames' read. Pure, and the whole
of what the watched files leave in the file.
-}
keyedWatchLine :: ByteString.ByteString -> [ByteString.ByteString] -> Text
keyedWatchLine key frames =
    "# salmon-watches: hmac-sha256:" <> Text.decodeUtf8 (Base64.encode (SHA256.hmac key (ByteString.concat frames))) <> "\n"

{- | Where a directory's watch key is: beside the units, so it has the
directory's owner and lifetime. systemd and the quadlet generator load only
names with a unit suffix they know, and leave this one alone.
-}
watchKeyFile :: FilePath -> FilePath
watchKeyFile dir = dir </> ".salmon-watch.key"

-- | The key is missing, unreadable or empty: its path, and which.
data WatchKeyUnusable = WatchKeyUnusable !FilePath !Text
    deriving (Show)

instance Exception WatchKeyUnusable

-- | The key at a path, stripped; 'WatchKeyUnusable' when there is none.
readWatchKeyAt :: FilePath -> IO ByteString.ByteString
readWatchKeyAt path = do
    read_ <- try (ByteString.readFile path) :: IO (Either IOException ByteString.ByteString)
    case read_ of
        Left _ -> throwIO (WatchKeyUnusable path "the key of the watched files' digest cannot be read")
        Right bytes
            | ByteString.null (C8.strip bytes) -> throwIO (WatchKeyUnusable path "the key of the watched files' digest is empty")
            | otherwise -> pure (C8.strip bytes)

{- | Makes the key at a path if there is none, and makes it owner-only
whatever it was.

A key that exists is never replaced: a new key is a new digest, and so a
restart, for everything watching under it. It is written to a temporary file
created @0600@ and put in place with @link(2)@, which refuses an existing
name, so of two processes making it at once one wins and both read the
winner's.
-}
ensureWatchKeyAt :: FilePath -> IO ()
ensureWatchKeyAt path = do
    present <- doesFileExist path
    unless present $ do
        secret <- getRandomBytes 32 :: IO ByteString.ByteString
        suffix <- getRandomBytes 6 :: IO ByteString.ByteString
        let tmp = path <> ".tmp-" <> concatMap hex (ByteString.unpack suffix)
        ( do
                h <- fdToHandle =<< createFile tmp 0o600
                ByteString.hPut h (Base64.encode secret <> "\n") `finally` hClose h
                placed <- try (createLink tmp path)
                case placed of
                    Right () -> pure ()
                    Left e
                        | isAlreadyExistsError e -> pure ()
                        | otherwise -> throwIO e
            )
            `finally` removeFile tmp
    setFileMode path 0o600
  where
    hex w = [digits !! fromIntegral (w `div` 16), digits !! fromIntegral (w `mod` 16)]
    digits = "0123456789abcdef" :: String

{- | The verdict on a key file's mode and size, 'Nothing' for no file. A key
others can read is a 'Failure' ('ensureWatchKeyAt' then closes it; it does
not make a new one, see there).
-}
interpretWatchKey :: FilePath -> Maybe (FileMode, Integer) -> CheckResult
interpretWatchKey path Nothing = Failure ("no key at " <> Text.pack path)
interpretWatchKey path (Just (mode, size))
    | size <= 0 = Failure ("the key at " <> Text.pack path <> " is empty")
    | mode .&. 0o077 /= 0 = Failure ("the key at " <> Text.pack path <> " is readable by others than its owner")
    | otherwise = Success

-- | 'interpretWatchKey' of what is at the path now.
checkWatchKeyAt :: FilePath -> IO CheckResult
checkWatchKeyAt path = do
    present <- doesFileExist path
    if present
        then do
            st <- getFileStatus path
            pure (interpretWatchKey path (Just (fileMode st, fromIntegral (fileSize st))))
        else pure (interpretWatchKey path Nothing)

{- | The watch key of a unit directory (@"systemd-unit-watch-key"@, keyed on
the key's path): one node for every 'systemdServiceWatchingKeyed' unit there
that watches a file. It stands on the directory and, like it, is never
removed.
-}
unitWatchKeyNode :: FilePath -> Op
unitWatchKeyNode dir =
    op "systemd-unit-watch-key" (deps [unitDirectory dir]) $ \actions ->
        actions
            { help = "ensures " <> Text.pack path <> " exists, readable by its owner alone"
            , notes = ["keys the digest of the files the units watch, shared by every unit there: down leaves it"]
            , ref = mkRef "systemd-unit-watch-key" path
            , check = checkWatchKeyAt path
            , up = ensureWatchKeyAt path
            }
  where
    path = watchKeyFile dir

{- | Does this unit already exist, loaded as written, enabled and running?

The first @check@ on a long-running effect salmon does __not__ own, which is
the largest category of node in this repository and the one supervision was
built for. Without it, @systemdService@ takes the default answer,
'Salmon.Actions.UpDown.Immaterial' — and that verdict is a claim, made on
the node author's behalf, that there is nothing here worth asking about. For
a unit that can be stopped, crash, or be disabled behind salmon's back it is
simply false: the node would be brought up once by the declaring pass and
then parked, with nothing left in the system able to notice it had died.
Writing this check is what turns @systemdService@ from a node that is
applied into a node that is /supervised/.

Three properties, one @systemctl show@ (which exits 0 even for a unit it has
never heard of, so there is no error path to distinguish from an answer):

* __@ActiveState@__ is the effect itself. @active@ is
  'Salmon.Actions.UpDown.Success' and @inactive@\/@failed@ are
  'Salmon.Actions.UpDown.Failure'. The transitional states —
  @activating@, @deactivating@, @reloading@ — are
  'Salmon.Actions.UpDown.Unknown', which is exactly what that verdict is
  for: a service that is part-way through starting has not gone away, and
  restarting it on the strength of a half-finished transition is how a slow
  starter becomes a restart loop. @Unknown@ makes the supervisor wait and
  look again, which is the right answer and the only one available.
* __@UnitFileState@__ catches somebody having @systemctl disable@d the unit
  underneath us. The service is still running, so @ActiveState@ alone would
  say everything is fine, right up until the next reboot.
* __@NeedDaemonReload@__ is what makes a /changed/ unit file take effect.
  This node's own dependency rewrites the file before this check ever runs,
  so comparing the bytes on disk against what we would write can only ever
  say "they match"; systemd's own record of "the file changed since I loaded
  it" is the only thing that still remembers. Without it, editing a unit
  would rewrite the file and never restart the service.

= This changes what @run up@ does, deliberately

A @systemdService@ whose unit is already installed, enabled, loaded and
running is now __skipped__ rather than reloaded-enabled-restarted on every
@run up@. That is the point of giving a node a @check@ — and it is a real
behaviour change for existing callers, so it is worth being explicit: if you
were relying on @run up@ to bounce a service whose unit file did not change,
that no longer happens. Change the file (any change) and @NeedDaemonReload@
makes it happen again.
-}
checkService :: Config -> IO CheckResult
checkService cfg = checkInstalled cfg.config_scope cfg.config_target

{- | 'checkService', and also: is the unit file newer than the start of the
unit's current activation? The check of 'systemdServiceWatchingFresh'.

@NeedDaemonReload@ alone is cleared by any unit's @daemon-reload@, so a unit
whose file changed in the same pass as another's was read as up to date. The
file's ctime against @InactiveExitTimestamp@ (at microseconds, under
@TZ=UTC@) is the unit's own: only a start of this unit moves the timestamp
past it. One @systemctl show@ and one @stat@, judged by 'interpretShowFresh'.
-}
checkServiceFresh :: Config -> IO CheckResult
checkServiceFresh = checkServiceReading []

{- | 'checkServiceFresh', for these files as for the unit file: a change to
any of them after the unit started is a 'Failure' naming it.
-}
checkServiceReading :: [FilePath] -> Config -> IO CheckResult
checkServiceReading files cfg = do
    environment <- getEnvironment
    let utc = ("TZ", "UTC") : ("LC_ALL", "C") : [kv | kv@(k, _) <- environment, k /= "TZ", k /= "LC_ALL"]
    (code, out, _err) <-
        readCreateProcessWithExitCode
            ( ( proc
                    "systemctl"
                    ( scopeArgs cfg.config_scope
                        <> [ "show"
                           , Text.unpack cfg.config_target
                           , "--timestamp=us+utc"
                           , "--property=ActiveState"
                           , "--property=UnitFileState"
                           , "--property=NeedDaemonReload"
                           , "--property=InactiveExitTimestamp"
                           ]
                    )
              )
                { env = Just utc
                }
            )
            ""
    case code of
        ExitFailure _ -> pure Unknown
        ExitSuccess -> do
            let shown = Text.lines (Text.decodeUtf8With TextError.lenientDecode out)
            unitFile <- watchedChangeTimes [cfg.config_unit_dir </> Text.unpack cfg.config_target]
            changes <- watchedChangeTimes files
            pure $ case interpretShowFresh shown unitFile of
                Success -> interpretShowReading shown changes
                other -> other

{- | 'interpretShow', and when that says 'Success', a 'Failure' if the unit
file (its path and ctime; absent when there is no file) changed strictly
after @InactiveExitTimestamp@. An active unit whose start cannot be read is
'Unknown'. Pure.
-}
interpretShowFresh :: [Text] -> [(FilePath, POSIXTime)] -> CheckResult
interpretShowFresh = interpretShowSince "the unit file changed since the unit started: "

-- | 'interpretShowFresh' for files the unit reads.
interpretShowReading :: [Text] -> [(FilePath, POSIXTime)] -> CheckResult
interpretShowReading = interpretShowSince "changed since the unit started: "

interpretShowSince :: Text -> [Text] -> [(FilePath, POSIXTime)] -> CheckResult
interpretShowSince what ls changes = case interpretShow ls of
    Success -> case unitStarted ls of
        Nothing -> Unknown
        Just started -> case [path | (path, ctime) <- changes, ctime > started] of
            [] -> Success
            changed -> Failure (what <> Text.intercalate ", " (map Text.pack changed))
    other -> other

-- | @InactiveExitTimestamp@ among the lines of a @systemctl show@ under @TZ=UTC@.
unitStarted :: [Text] -> Maybe POSIXTime
unitStarted ls =
    case [Text.strip (Text.drop 1 v) | l <- ls, let (k, v) = Text.breakOn "=" l, k == "InactiveExitTimestamp"] of
        (x : _) | not (Text.null x) -> parseShowTimestamp x
        _ -> Nothing

{- | 'checkService' for any unit, with the caller's own reading of what
@systemctl show@ printed: the one @systemctl show@ and its "we could not ask"
answer, shared with nodes whose unit is not one 'Config' describes (a quadlet's
generated service, see "Salmon.Builtin.Nodes.Podman.Quadlet").
-}
checkUnit :: ([Text] -> CheckResult) -> Scope -> UnitTarget -> IO CheckResult
checkUnit interpret scope target = do
    (code, out, _err) <-
        readCreateProcessWithExitCode
            ( proc
                "systemctl"
                ( scopeArgs scope
                    <> [ "show"
                       , Text.unpack target
                       , "--property=ActiveState"
                       , "--property=UnitFileState"
                       , "--property=NeedDaemonReload"
                       ]
                )
            )
            ""
    pure $ case code of
        ExitSuccess -> interpret (Text.lines (Text.decodeUtf8With TextError.lenientDecode out))
        ExitFailure _ ->
            -- not "the unit is down": we could not ask. Saying 'Failure'
            -- here would have a supervisor restart every unit on a box
            -- whose systemd is not answering.
            Unknown

{- | The verdict 'checkService' draws from @systemctl show@'s output, split
out because it is the whole of the decision and the only part worth testing
without a systemd to hand.

A property that is missing entirely is treated as absent rather than assumed:
@systemctl show@ omits @UnitFileState@ for a unit it has never heard of, and
"never heard of" is a 'Salmon.Actions.UpDown.Failure' by way of
@ActiveState=inactive@ rather than by way of a special case.
-}
interpretShow :: [Text] -> CheckResult
interpretShow = interpretShowAccepting installedStates

-- | The @UnitFileState@s of a unit this module installed and enabled.
installedStates :: [Text]
installedStates = ["enabled", "enabled-runtime", "static", "indirect"]

{- | 'interpretShow' with the acceptable @UnitFileState@s as an argument: a
unit written by a generator is @generated@, can never be @enabled@, and is
exactly as installed as it will ever be.
-}
interpretShowAccepting :: [Text] -> [Text] -> CheckResult
interpretShowAccepting accepted ls
    | property "NeedDaemonReload" == Just "yes" =
        Failure "the unit file on disk has changed since systemd loaded it"
    | otherwise = case property "ActiveState" of
        Just "active" -> case property "UnitFileState" of
            Just st
                | st `elem` accepted -> Success
                | otherwise -> Failure ("the unit is running but " <> st)
            -- running, and systemd has no install state for it at all: not
            -- a thing this node can author, so not a thing to complain
            -- about either.
            Nothing -> Success
        Just "activating" -> Unknown
        Just "deactivating" -> Unknown
        Just "reloading" -> Unknown
        Just other -> Failure ("the unit is " <> other)
        Nothing -> Failure "systemctl said nothing about the unit's state"
  where
    property :: Text -> Maybe Text
    property name =
        case [Text.drop 1 v | l <- ls, let (k, v) = Text.breakOn "=" l, k == name, not (Text.null v)] of
            (x : _) -> Just (Text.strip x)
            [] -> Nothing

{- | Restarts a pre-existing systemd service (e.g. one shipped by a Debian
package, such as nginx) — unlike 'systemdService', this does not author a
unit file of its own.

A unit at its start limit (it crashed often enough for systemd to stop
restarting it) has the restart refused; @up@ then runs @reset-failed@ and
restarts once more ('pastStartLimit', projectz feature 1bec4981).
-}
restartService :: Reporter Report -> Track' (Binary "systemctl") -> UnitTarget -> Op
restartService = restartServiceIn System

{- | 'restartService' in either scope. The 'System' one is 'restartService'
(same @ref@, @help@ and no @notes@); a 'User' one is its own effect site,
@mkRef "systemd-restart-user" target@, so the same unit name in both scopes
is two nodes.
-}
restartServiceIn :: Scope -> Reporter Report -> Track' (Binary "systemctl") -> UnitTarget -> Op
restartServiceIn scope r systemctl target =
    withCommand (Up scope target) $ \restart ->
        op "systemd-restart-service" nodeps $ \actions ->
            actions
                { help = "restarts " <> target
                , ref = case scope of
                    System -> mkRef "systemd-restart" target
                    User -> mkRef "systemd-restart-user" target
                , up = pastStartLimit r scope target restart
                }
  where
    r' cmd = contramap (CallSystemCtl cmd) r
    withCommand cmd f =
        let
            g :: (Reporter Binary.Report -> IO ()) -> Op
            g callbin = f (callbin (r' cmd))
         in
            withBinary systemctl callSystemctl cmd g

{- | A unit salmon did not write (one a package installs and owns), and the
files it reads at start.
-}
data WatchedUnit
    = WatchedUnit
    { watched_scope :: Scope
    , watched_target :: UnitTarget
    , watched_files :: [FilePath]
    -- ^ public: they go into the node's @notes@ and failure text, their
    -- contents never do
    }
    deriving (Eq, Show)

{- | Restarts a unit salmon does not author when, and only when, a file it
reads changed after it started: 'restartService' with a check.

'restartService' restarts on every pass, and 'systemdServiceWatching' writes
the unit whose file it watches, so neither fits a unit a package owns
(@google-cloud-ops-agent@ and its @config.yaml@, nginx and a site file).

The check ('checkRestartWatching') compares the time the running unit left
@inactive@ (@InactiveExitTimestamp@, the start of its current activation, so
before any @ExecStartPre=@) with each watched file's /ctime/: a file whose
inode changed in or after that second was perhaps not read, and the unit is
restarted. Nothing is recorded, so there is no state to lose and no digest of
the files (often secret) anywhere. ctime rather than mtime because a package
or @cp -p@ puts an old mtime on new content, and ctime cannot be set back.

Things to know:

* Second precision (what @systemctl show@ prints everywhere). A write in the
  second the unit started counts as after it, and @up@ waits for the second
  after the newest watched change before restarting, so a change is one
  restart, not two.
* Anything that touches the inode counts: a @chmod@, a @touch@, a package
  rewriting the same bytes. That is one restart more, the safe direction.
* A watched file that is missing is not a change (nothing says when it
  went); a file the unit writes itself must not be watched (every pass would
  restart it).
* A unit that is not running is a 'Failure' too: @restart@ starts it.
  Transitional states are 'Unknown'.
* It asks nothing about the unit file or @NeedDaemonReload@: the unit is the
  package's, and so is reloading it. @down@ does nothing.
* The files' contents are not in @notes@: they are read by @check@, never at
  graph build. A changed file shows through the check, so declare the nodes
  that write the files in the 'Track'' to have them written first.
-}
restartServiceWatching :: Reporter Report -> Track' (Binary "systemctl") -> Track' WatchedUnit -> WatchedUnit -> Op
restartServiceWatching r systemctl t wu =
    withBinary systemctl callSystemctl (Up wu.watched_scope wu.watched_target) $ \restart ->
        op "systemd-restart-watching" (deps [run t wu]) $ \actions ->
            actions
                { help = "restarts " <> wu.watched_target <> " when a file it reads changed after it started"
                , notes =
                    ("scope: " <> Text.pack (show wu.watched_scope))
                        : ["watches " <> Text.pack path | path <- wu.watched_files]
                , ref = mkRef "systemd-restart-watching" (scopeKey wu.watched_scope, wu.watched_target)
                , check = checkRestartWatching wu
                , -- a refusal for the start limit: reset-failed, restart once more
                  -- (projectz feature 1bec4981, 'pastStartLimit')
                  up = waitPastChanges wu.watched_files >> pastStartLimit r wu.watched_scope wu.watched_target (restart (contramap (CallSystemCtl (Up wu.watched_scope wu.watched_target)) r))
                }
  where
    scopeKey :: Scope -> Text
    scopeKey System = "system"
    scopeKey User = "user"

{- | One @systemctl show@ (with @TZ=UTC@, so the timestamps are read without
knowing the machine's zone) and a @stat@ of each watched file, judged by
'interpretRestartWatch'. @systemctl@ failing is 'Unknown'.
-}
checkRestartWatching :: WatchedUnit -> IO CheckResult
checkRestartWatching wu = do
    environment <- getEnvironment
    let utc = ("TZ", "UTC") : ("LC_ALL", "C") : [kv | kv@(k, _) <- environment, k /= "TZ", k /= "LC_ALL"]
    (code, out, _err) <-
        readCreateProcessWithExitCode
            ( ( proc
                    "systemctl"
                    ( scopeArgs wu.watched_scope
                        <> ["show", Text.unpack wu.watched_target, "--property=ActiveState", "--property=InactiveExitTimestamp"]
                    )
              )
                { env = Just utc
                }
            )
            ""
    case code of
        ExitFailure _ -> pure Unknown
        ExitSuccess -> do
            changes <- watchedChangeTimes wu.watched_files
            pure (interpretRestartWatch (Text.lines (Text.decodeUtf8With TextError.lenientDecode out)) changes)

-- | Each watched file that exists, with its ctime.
watchedChangeTimes :: [FilePath] -> IO [(FilePath, POSIXTime)]
watchedChangeTimes paths = concat <$> traverse one paths
  where
    one :: FilePath -> IO [(FilePath, POSIXTime)]
    one path = do
        st <- try (getFileStatus path) :: IO (Either IOException FileStatus)
        pure $ case st of
            Left _ -> []
            Right s -> [(path, statusChangeTimeHiRes s)]

{- | The verdict on @systemctl show@'s @ActiveState@ and
@InactiveExitTimestamp@ and the watched files' ctimes, pure. A file changed
in or after the second the unit's activation began is a 'Failure' naming it;
an @active@ unit whose start cannot be read is 'Unknown'.
-}
interpretRestartWatch :: [Text] -> [(FilePath, POSIXTime)] -> CheckResult
interpretRestartWatch ls changes = case property "ActiveState" of
    Just "active" -> case parseShowTimestamp =<< property "InactiveExitTimestamp" of
        Nothing -> Unknown
        Just started -> case [path | (path, ctime) <- changes, wholeSeconds ctime >= wholeSeconds started] of
            [] -> Success
            changed -> Failure ("changed since the unit started: " <> Text.intercalate ", " (map Text.pack changed))
    Just "activating" -> Unknown
    Just "deactivating" -> Unknown
    Just "reloading" -> Unknown
    Just other -> Failure ("the unit is " <> other)
    Nothing -> Failure "systemctl said nothing about the unit's state"
  where
    property :: Text -> Maybe Text
    property name =
        case [Text.drop 1 v | l <- ls, let (k, v) = Text.breakOn "=" l, k == name, not (Text.null v)] of
            (x : _) | not (Text.null (Text.strip x)) -> Just (Text.strip x)
            _ -> Nothing

wholeSeconds :: POSIXTime -> Integer
wholeSeconds = floor

{- | A timestamp as @systemctl show@ prints it under @TZ=UTC@:
@Mon 2026-11-02 12:32:37 UTC@, with or without microseconds, or
@\@1793622757@ (@--timestamp=unix@). Another zone is 'Nothing'.
-}
parseShowTimestamp :: Text -> Maybe POSIXTime
parseShowTimestamp t
    | Just secs <- Text.stripPrefix "@" t
    , [(n, "")] <- reads (Text.unpack secs) =
        Just (fromInteger n)
    | Just local <- Text.stripSuffix " UTC" t =
        utcTimeToPOSIXSeconds <$> parseTimeM False defaultTimeLocale "%a %Y-%m-%d %H:%M:%S%Q" (Text.unpack local)
    | otherwise = Nothing

{- | Waits, at most two seconds, until the clock is past the second of the
newest watched change, so the restart that follows begins in a later second
than every change it picks up and the next check sees it satisfied.
-}
waitPastChanges :: [FilePath] -> IO ()
waitPastChanges paths = do
    changes <- watchedChangeTimes paths
    now <- getPOSIXTime
    case map (wholeSeconds . snd) changes of
        [] -> pure ()
        cs -> do
            let target = fromInteger (maximum cs + 1) :: POSIXTime
                wait = min 2 (target - now)
            unless (wait <= 0) $ threadDelay (ceiling (wait * 1000000) + 10000)

{- | A system-wide unit (@systemctl@ against @\/etc\/systemd\/system@, the
original and still-default behavior) vs. a per-user one (@systemctl --user@
against a caller-resolved @~\/.config\/systemd\/user@, see 'Config's
@config_unit_dir@) — the latter needs no root at all, which is what
"Salmon.Builtin.Nodes.Qemu" uses for its VM units so the whole Layer-3 test
tier (see @specs/qemu-test-vms.md@) doesn't need it either. Systemd itself
rejects @User=@\/@Group=@ directives in a user-manager unit (a user session
can't switch users), so 'render_service' omits them for 'User' scope.
-}
data Scope = System | User
    deriving (Eq, Show)

scopeArgs :: Scope -> [String]
scopeArgs System = []
scopeArgs User = ["--user"]

data SystemCtlCall
    = DaemonReload Scope
    | Enable Scope UnitTarget
    | -- | 'Enable' by @systemctl@ alone, the manager not told (see 'enablingUnit')
      EnableOffline Scope UnitTarget
    | Up Scope UnitTarget
    | Stop Scope UnitTarget
    | -- | @start@: for a @Type=oneshot@ unit, returns when the command has
      -- exited and fails if it did; a unit already running is joined, where
      -- 'Up' (@restart@) would kill it first
      StartUnit Scope UnitTarget
    | -- | @start --no-block@: the start is queued and the call returns
      -- without waiting for the unit, so it says nothing about how a
      -- @Type=oneshot@ unit's command went. A unit already starting or
      -- queued is left as it is.
      StartUnitNoBlock Scope UnitTarget
    | -- | @reset-failed@: forgets the unit's failed state and its start-limit
      -- count. A unit that crashed often enough for systemd to stop
      -- restarting it (the start limit: @StartLimitBurst=@ starts within
      -- @StartLimitIntervalSec=@) has 'Up' refused as well ("Start request
      -- repeated too quickly"), whatever was fixed since, until the interval
      -- passes; the authored service's @up@ runs this, and 'Up' once more,
      -- only when 'Up' was refused that way ('restartPastStartLimit').
      -- Exits 0 for a loaded unit in any state, non-zero for one systemd has
      -- not loaded.
      ResetFailed Scope UnitTarget
    | -- | @disable --now@: stops the unit and removes what 'Enable' linked
      Disable Scope UnitTarget
    | -- | @mask --now@: stops the unit and points it at @\/dev\/null@
      Mask Scope UnitTarget
    | Unmask Scope UnitTarget
    | -- | @kill --kill-whom=main --signal=SIG@: the signal to the unit's main
      -- process only, not to the rest of its control group (a @KillMode=process@
      -- unit's children, Patroni's Postgres for one, are left alone). Fails when
      -- the unit has no main process.
      SignalMain Scope UnitTarget Text
    deriving (Show)

callSystemctl :: Command "systemctl" SystemCtlCall
callSystemctl = Command go
  where
    go (DaemonReload sc) = proc "systemctl" (scopeArgs sc <> ["daemon-reload"])
    go (Enable sc u) = proc "systemctl" (scopeArgs sc <> ["enable", Text.unpack u])
    -- through env: a variable set for sudo would not reach systemctl
    go (EnableOffline sc u) = proc "env" (["SYSTEMD_OFFLINE=1", "systemctl"] <> scopeArgs sc <> ["enable", Text.unpack u])
    go (Up sc u) = proc "systemctl" (scopeArgs sc <> ["restart", Text.unpack u])
    go (Stop sc u) = proc "systemctl" (scopeArgs sc <> ["stop", Text.unpack u])
    go (StartUnit sc u) = proc "systemctl" (scopeArgs sc <> ["start", Text.unpack u])
    go (StartUnitNoBlock sc u) = proc "systemctl" (scopeArgs sc <> ["start", "--no-block", Text.unpack u])
    go (ResetFailed sc u) = proc "systemctl" (scopeArgs sc <> ["reset-failed", Text.unpack u])
    go (Disable sc u) = proc "systemctl" (scopeArgs sc <> ["disable", "--now", Text.unpack u])
    go (Mask sc u) = proc "systemctl" (scopeArgs sc <> ["mask", "--now", Text.unpack u])
    go (Unmask sc u) = proc "systemctl" (scopeArgs sc <> ["unmask", Text.unpack u])
    go (SignalMain sc u sig) = proc "systemctl" (scopeArgs sc <> ["kill", "--kill-whom=main", "--signal=" <> Text.unpack sig, Text.unpack u])

{- | A unit that must never run, masked rather than merely disabled: a
disabled unit can still be started by anything that @Wants=@ it (Debian's
@postgresql.service@ pulls in every @postgresql\@V-C@), a masked one cannot.

@up@ is @systemctl mask --now@, so a unit that is running when the mask lands
is stopped; one that is not (a Postgres cluster started by Patroni is not
owned by any unit) is untouched. @down@ unmasks and does not start anything.
The @check@ reads @systemctl is-enabled@ ('interpretIsEnabled').
-}
maskedUnit :: Reporter Report -> Track' (Binary "systemctl") -> Scope -> UnitTarget -> Op
maskedUnit r systemctl scope target =
    withCommand (Mask scope target) $ \mask ->
        withCommand (Unmask scope target) $ \unmask ->
            op "systemd-masked-unit" nodeps $ \actions ->
                actions
                    { help = "masks " <> target <> " so that nothing can start it"
                    , ref = mkRef "systemd-masked" target
                    , check = checkMasked scope target
                    , up = mask
                    , down = unmask
                    }
  where
    r' cmd = contramap (CallSystemCtl cmd) r
    withCommand cmd f =
        let
            g :: (Reporter Binary.Report -> IO ()) -> Op
            g callbin = f (callbin (r' cmd))
         in
            withBinary systemctl callSystemctl cmd g

checkMasked :: Scope -> UnitTarget -> IO CheckResult
checkMasked scope target = do
    -- @is-enabled@ exits non-zero for most states, so the exit code carries
    -- nothing; only the word it prints does.
    (_code, out, _err) <-
        readCreateProcessWithExitCode
            (proc "systemctl" (scopeArgs scope <> ["is-enabled", Text.unpack target]))
            ""
    pure (interpretIsEnabled (Text.decodeUtf8With TextError.lenientDecode out))

{- | The verdict on @systemctl is-enabled@'s output, pure. Only @masked@ is
satisfied: @masked-runtime@ (a mask under @\/run@) does not survive a reboot,
and a unit that is merely @disabled@ is the case this node exists to refuse.
-}
interpretIsEnabled :: Text -> CheckResult
interpretIsEnabled out = case Text.strip (Text.takeWhile (/= '\n') (Text.strip out)) of
    "masked" -> Success
    "" -> Unknown
    other -> Failure ("not masked: " <> Text.take 60 other)

{- | The @down@ every authored service has by default ('authoredService'),
put back on the node with this config's 'Ref' (@systemd-unit@, the target)
anywhere in the graph: for a caller that applied 'stoppingOnDown' to a graph
and wants it undone for one unit. On an authored service that has it already
it changes nothing (the note is added only when missing).

Before projectz feature 1760ba6f this was an opt-in (feature c4633739,
applied to the tunnel edge's serve unit only); it is now the default.

The service node of 'systemdService' and its variants @enable@s on @up@; the
unit file node under it removes the unit file on @down@. With a plain
@systemctl stop@ as the service's @down@, the @WantedBy=@ link
(@UNIT_DIR\/TARGET.wants\/UNIT@) was left pointing at nothing, and a second
@run down@ failed (@systemctl stop@ of a unit systemd no longer knows exits
non-zero). The @down@ ('disableSteps', then 'runDisableStep'):

* the unit file is there: @systemctl disable --now UNIT@ (stops the unit
  and removes its links), before the unit file node's own @down@ removes the
  file (a node goes down before its predecessors);
* the unit file is gone (a second @run down@, or one from before this
  existed): @systemctl stop@ only when @is-active@ says it runs
  ('stopIfActive'), and the @WantedBy=@ link is removed when it is a
  symbolic link to exactly this unit file's path (what @systemctl enable@
  writes). A link pointing anywhere else is left.

So a second @run down@ succeeds and does nothing, and an earlier one's
dangling link is cleaned by the next.
-}
disablingOnDown :: Config -> Op -> Op
disablingOnDown cfg = fmap (fmap amend)
  where
    target = mkRef "systemd-unit" cfg.config_target
    note = disablingNote cfg
    amend :: Extension -> Extension
    amend ext
        | ext.ref == target = ext{down = downDisabling cfg, notes = ext.notes <> [note | note `notElem` ext.notes]}
        | otherwise = ext

{- | The opt-out of the default @down@ of an authored service, for the node
with this config's 'Ref' anywhere in the graph: its @down@ is a plain
@systemctl [--user] stop UNIT@ again (reported through the reporter as
before) and 'disablingNote' is taken off its notes, so the node renders what
it rendered before projectz feature 1760ba6f. What that brings back: the
@WantedBy=@ link is left dangling once the unit file node removes the file,
and a second @run down@ fails on the unit systemd no longer knows.
-}
stoppingOnDown :: Reporter Report -> Config -> Op -> Op
stoppingOnDown r cfg = fmap (fmap amend)
  where
    target = mkRef "systemd-unit" cfg.config_target
    call = Stop cfg.config_scope cfg.config_target
    amend :: Extension -> Extension
    amend ext
        | ext.ref == target =
            ext
                { down = Binary.untrackedExec callSystemctl call "" (contramap (CallSystemCtl call) r)
                , notes = filter (/= disablingNote cfg) ext.notes
                }
        | otherwise = ext

-- | The note every authored service carries ('authoredService', 'disablingOnDown'): paths and the unit's name only.
disablingNote :: Config -> Text
disablingNote cfg =
    "run down disables " <> cfg.config_target <> " (systemctl disable --now), so " <> Text.pack (wantsLinkPath cfg) <> " does not dangle"

-- | Where @systemctl enable@ links the unit: @UNIT_DIR\/WANTEDBY.wants\/UNIT@.
wantsLinkPath :: Config -> FilePath
wantsLinkPath cfg = cfg.config_unit_dir </> Text.unpack (cfg.config_install.install_wantedBy <> ".wants") </> Text.unpack cfg.config_target

-- | @UNIT_DIR\/UNIT@.
unitFilePath :: Config -> FilePath
unitFilePath cfg = cfg.config_unit_dir </> Text.unpack cfg.config_target

-- | One step of 'disablingOnDown''s @down@.
data DisableStep
    = -- | a @systemctl@ call that must succeed
      DisableCall SystemCtlCall
    | -- | @systemctl stop@ when @systemctl is-active@ says the unit runs
      StopIfActive Scope UnitTarget
    | -- | remove this symbolic link
      RemoveWantsLink FilePath
    deriving (Show)

{- | 'disablingOnDown''s @down@, pure: whether the unit file exists, and the
target of the @WantedBy=@ link when it is a symbolic link.
-}
disableSteps :: Config -> Bool -> Maybe FilePath -> [DisableStep]
disableSteps cfg unitPresent linkTarget
    | unitPresent = [DisableCall (Disable cfg.config_scope cfg.config_target)]
    | otherwise =
        StopIfActive cfg.config_scope cfg.config_target
            : [RemoveWantsLink (wantsLinkPath cfg) | linkTarget == Just (unitFilePath cfg)]

-- | The argv of a 'DisableStep''s @systemctl@ call, if it makes one unconditionally.
disableStepArgv :: DisableStep -> Maybe [String]
disableStepArgv (DisableCall call) = Just (argvOf call)
  where
    argvOf call = case cmdspec (callSystemctl.prepare call) of
        RawCommand bin args -> bin : args
        ShellCommand s -> [s]
disableStepArgv _ = Nothing

-- | 'disablingOnDown''s @down@, its @systemctl@ calls unreported.
downDisabling :: Config -> IO ()
downDisabling cfg = do
    steps <- currentDisableSteps cfg
    mapM_ runDisableStep steps

{- | 'downDisabling' with the two calls it may make given as actions (the
service node's own @disable --now@ and @stop@, so they are reported like its
other calls): what 'authoredService' uses.
-}
downDisablingUsing :: IO () -> IO () -> Config -> IO ()
downDisablingUsing disable stop cfg = do
    steps <- currentDisableSteps cfg
    mapM_ run1 steps
  where
    run1 (DisableCall _) = disable
    run1 (StopIfActive scope unit) = isActive scope unit >>= \active -> when active stop
    run1 step@(RemoveWantsLink _) = runDisableStep step

-- | 'disableSteps' for what is on disk now.
currentDisableSteps :: Config -> IO [DisableStep]
currentDisableSteps cfg = do
    present <- doesFileExist (unitFilePath cfg)
    link <- try (getSymbolicLinkTarget (wantsLinkPath cfg)) :: IO (Either IOException FilePath)
    pure (disableSteps cfg present (either (const Nothing) Just link))

runDisableStep :: DisableStep -> IO ()
runDisableStep (DisableCall call) = void (Binary.execDetached (callSystemctl.prepare call))
runDisableStep (StopIfActive scope unit) = stopIfActive scope unit
runDisableStep (RemoveWantsLink path) = removeFile path

{- | @systemctl [--user] is-active UNIT@ says the unit runs: @active@, or one
of the transitional states @activating@, @reloading@, @deactivating@. Its
exit code carries nothing (it is non-zero for an unknown unit as for a
stopped one); only the word it prints does.
-}
isActive :: Scope -> UnitTarget -> IO Bool
isActive scope unit = do
    (_, out, _) <- readCreateProcessWithExitCode (proc "systemctl" (scopeArgs scope <> ["is-active", Text.unpack unit])) ""
    pure (Text.strip (Text.decodeUtf8With TextError.lenientDecode out) `elem` ["active", "activating", "reloading", "deactivating"])

{- | @systemctl [--user] stop UNIT@ when 'isActive' says it runs; throws
('Binary.CommandFailed') when that stop fails. A @stop@ of a unit systemd
does not know (its file removed and reloaded) exits non-zero, which this
never runs.
-}
stopIfActive :: Scope -> UnitTarget -> IO ()
stopIfActive scope unit = do
    active <- isActive scope unit
    when active $ void (Binary.execDetached (callSystemctl.prepare (Stop scope unit)))

-------------------------------------------------------------------------------

data Config
    = Config
    { config_scope :: Scope
    , config_unit_dir :: FilePath
    -- ^ @\/etc\/systemd\/system@ for 'System' scope; a caller-resolved
    -- @~\/.config\/systemd\/user@ for 'User' scope (this module has no
    -- opinion on how @~@ is found — same "resolve before constructing"
    -- rule as 'Salmon.Builtin.Nodes.Qemu.resolveKernelInitrd').
    , config_target :: UnitTarget
    , config_unit :: Unit
    , config_service :: Service
    , config_install :: Install
    }

render_config :: Config -> Text
render_config c =
    Text.unlines
        [ render_unit c.config_unit
        , ""
        , render_service c.config_scope c.config_service
        , ""
        , render_install c.config_install
        ]

type UnitTarget = Text

data Unit
    = Unit
    { unit_description :: Text
    , unit_after :: UnitTarget
    }

render_unit :: Unit -> Text
render_unit u =
    Text.unlines
        [ "[Unit]"
        , "Description=" <> u.unit_description
        , "After=" <> u.unit_after
        ]

data ServiceType
    = Simple

type User = Text
type Group = Text
type UMask = Text

data Start
    = Start
    { start_path :: FilePath
    , start_args :: [Text]
    }

-- | The @Restart=@ directive salmon writes into a unit file, for systemd
-- itself to act on. Not to be confused with 'Salmon.Op.Supervision.Restart',
-- salmon's own restart decision about a node — the two used to share a name
-- ((R8) in @specs/per-node-state-machines-remaining.md@) until a systemd
-- node with a 'Salmon.Op.Supervision.Supervision' needed both in scope.
data RestartDirective
    = OnFailure

data KillMode
    = Process

data Service
    = Service
    { service_type :: ServiceType
    , service_user :: User
    , service_group :: Group
    , service_umask :: UMask
    , service_execStart :: Start
    , service_restart :: RestartDirective
    , service_killmode :: KillMode
    , service_working_dir :: FilePath
    , service_hardening :: Hardening
    -- ^ systemd's sandboxing directives; 'noHardening' renders none, so
    -- every existing declaration renders what it did before the field.
    }

render_service :: Scope -> Service -> Text
render_service scope s =
    Text.unlines $
        mconcat
            [ ["[Service]", "Type=" <> render_type s.service_type]
            , case scope of
                System -> ["User=" <> s.service_user, "Group=" <> s.service_group]
                User -> []
            ,
                [ "UMask=" <> s.service_umask
                , "ExecStart=" <> render_start s.service_execStart
                , "Restart=" <> render_restart s.service_restart
                , "KillMode=" <> render_killmode s.service_killmode
                , "WorkingDirectory=" <> Text.pack s.service_working_dir
                ]
            , render_hardening s.service_hardening
            ]
  where
    render_type :: ServiceType -> Text
    render_type Simple = "simple"

    -- | Quotes an arg that contains whitespace, per systemd's own
    -- @ExecStart=@ word-splitting rules (docs: @systemd.service(5)@ §
    -- "Command lines"): unlike @Text.unwords@ alone, a bare multi-word
    -- string here (e.g. a kernel @-append@ value) would otherwise be split
    -- back into several separate argv entries by systemd's parser when the
    -- unit file is loaded — this bit "Salmon.Builtin.Nodes.Qemu" for
    -- exactly that reason (hand-validated 2026-08-20, see
    -- @specs/qemu-test-vms-progress.md@).
    render_start :: Start -> Text
    render_start s = Text.unwords (Text.pack s.start_path : map quoteArg s.start_args)

    render_restart :: RestartDirective -> Text
    render_restart OnFailure = "on-failure"

    render_killmode :: KillMode -> Text
    render_killmode Process = "process"

{- | How far systemd confines a service's view of the filesystem
(@ProtectSystem=@, @systemd.exec(5)@). 'ProtectReadOnly' is systemd's @yes@
(@\/usr@ and the boot loader directories read-only), 'ProtectFull' adds
@\/etc@, 'ProtectStrict' makes the whole tree read-only but for the API
file systems and 'harden_read_write_paths'.
-}
data ProtectSystemLevel
    = ProtectReadOnly
    | ProtectFull
    | ProtectStrict
    deriving (Eq, Ord, Show, Enum, Bounded)

render_protect_system :: ProtectSystemLevel -> Text
render_protect_system ProtectReadOnly = "yes"
render_protect_system ProtectFull = "full"
render_protect_system ProtectStrict = "strict"

{- | systemd's own sandboxing for one service: Tier A of
@specs/service-sandboxing.md@, plus the network namespace a service joins
(@specs/netns-traffic-pinning.md@ §3). Each field is one @[Service]@ directive of
@systemd.exec(5)@, and 'render_service' writes a directive __only when its
field differs from 'noHardening'__, so a service declared with
'noHardening' renders the bytes it rendered before this type existed (a
changed unit file restarts the running service). Opt in per recipe with a
record update of 'noHardening'.

The directives are rendered in both scopes. In a 'User' unit systemd
implements the file-system ones (@ProtectSystem=@, @ProtectHome=@,
@PrivateTmp=@, @ReadWritePaths=@) with a user namespace, and refuses or
ignores some others for lack of privilege (a user manager cannot shrink a
capability bounding set it does not hold: the start fails); salmon renders
what it is told. Where unprivileged user namespaces are denied (Ubuntu's
@kernel.apparmor_restrict_unprivileged_userns=1@) a user unit's file-system
directives are skipped and the service runs unconfined, so a user-scope run
proves nothing about them.

Paths in 'harden_read_write_paths' are written one directive each, quoted as
'quoteArg' does when they hold whitespace. Capability and address family
names are written as given (@CAP_NET_BIND_SERVICE@, @AF_UNIX@); nothing
checks them.
-}
data Hardening
    = Hardening
    { harden_protect_system :: Maybe ProtectSystemLevel
    -- ^ @ProtectSystem=@; 'Nothing' writes nothing (systemd's default, @no@).
    , harden_protect_home :: Bool
    -- ^ @ProtectHome=yes@ when set.
    , harden_private_tmp :: Bool
    -- ^ @PrivateTmp=yes@ when set.
    , harden_no_new_privileges :: Bool
    -- ^ @NoNewPrivileges=yes@ when set.
    , harden_read_write_paths :: [FilePath]
    -- ^ One @ReadWritePaths=@ line per path; the exceptions to
    -- @ProtectSystem=strict@. Empty writes nothing.
    , harden_capability_bounding_set :: Maybe [Text]
    -- ^ @CapabilityBoundingSet=@. 'Nothing' writes nothing (the service
    -- keeps systemd's default, every capability); @'Just' []@ writes the
    -- empty assignment, which drops them all; @'Just' caps@ keeps exactly
    -- those. (The spec's sketch had a bare list with empty meaning "drop
    -- all", which cannot also be the default that writes nothing.)
    , harden_restrict_address_families :: [Text]
    -- ^ @RestrictAddressFamilies=@ with these families, space-separated.
    -- Empty writes nothing (no restriction).
    , harden_protect_hostname :: Bool
    -- ^ @ProtectHostname=yes@ when set (a UTS namespace).
    , harden_private_ipc :: Bool
    -- ^ @PrivateIPC=yes@ when set (systemd >= 248; an IPC namespace).
    , harden_private_network :: Bool
    -- ^ @PrivateNetwork=yes@ when set: the service sees a loopback
    -- interface only. See the spec's "network-namespace tradeoff" before
    -- setting it on anything that talks to a peer.
    , harden_network_namespace_path :: Maybe FilePath
    -- ^ @NetworkNamespacePath=@: the service joins the network namespace
    -- that file names (a persistent @ip netns@ one is
    -- @\/run\/netns\/NAME@, see @NetNamespace.netnsPath@), so its only
    -- interfaces are the ones placed there
    -- (@specs/netns-traffic-pinning.md@ §3). 'Nothing' writes nothing (the
    -- host's namespace). Written as given but for @%@, doubled so systemd
    -- does not expand it as a specifier; never quoted (systemd would keep
    -- the quotes). The path must be absolute: systemd __ignores__ a
    -- relative one with a warning and starts the service in the host's
    -- namespace. The namespace must exist when the service starts: make
    -- the op that creates it a dependency of the service's node. With it
    -- set, systemd ignores 'harden_private_network'.
    , harden_bind_read_only_paths :: [BindPath]
    -- ^ One @BindReadOnlyPaths=@ line per entry: a read-only bind mount of
    -- a host path into the service's mount namespace, e.g. a network
    -- namespace's @\/etc\/netns\/NAME\/resolv.conf@ over @\/etc\/resolv.conf@
    -- (systemd's @NetworkNamespacePath=@ does not do that bind the way
    -- @ip netns exec@ does). Empty writes nothing. Rendered by
    -- 'render_bind_path'. The source must exist when the service starts
    -- (systemd fails the start otherwise): make the op that writes it a
    -- dependency of the service's node.
    }
    deriving (Eq, Show)

{- | One read-only bind mount: @bind_source@ (a path in the host's tree)
mounted at @bind_destination@ in the service's view, or at the same path when
'Nothing'. Both must be absolute paths.
-}
data BindPath = BindPath
    { bind_source :: FilePath
    , bind_destination :: Maybe FilePath
    }
    deriving (Eq, Show)

{- | A 'BindPath' as systemd reads @BindReadOnlyPaths=@ (@SOURCE[:DEST]@).
In each part @%@ is doubled (systemd expands specifiers there) and @:@ is
written @\\:@: quotes do not protect it, systemd splits the parts on @:@
inside quotes too. A part holding whitespace, a quote, a backslash, @$@ or a
backtick is double-quoted, a backslash written @\\\\@ and a double quote
@\"'\"'\"@ (out of the double quotes, a single-quoted one, back in):
systemd refuses the usual @\\\"@ in this directive. Each form was accepted by
@systemd-analyze verify@ (systemd 259); see the module notes.
-}
render_bind_path :: BindPath -> Text
render_bind_path b = word b.bind_source <> maybe "" ((":" <>) . word) b.bind_destination
  where
    word :: FilePath -> Text
    word p
        | quoted = "\"" <> Text.concatMap inQuotes t <> "\""
        | otherwise = Text.replace ":" "\\:" t
      where
        t = Text.replace "%" "%%" (Text.pack p)
        quoted = Text.any (`elem` (" \t\"'$`\\" :: String)) t
    inQuotes :: Char -> Text
    inQuotes '\\' = "\\\\"
    inQuotes ':' = "\\:"
    inQuotes '"' = "\"'\"'\""
    inQuotes c = Text.singleton c

{- | Every field off or empty: 'render_service' writes no hardening
directive at all, which is what every service rendered before 'Hardening'
existed. Every existing declaration uses it.
-}
noHardening :: Hardening
noHardening =
    Hardening
        { harden_protect_system = Nothing
        , harden_protect_home = False
        , harden_private_tmp = False
        , harden_no_new_privileges = False
        , harden_read_write_paths = []
        , harden_capability_bounding_set = Nothing
        , harden_restrict_address_families = []
        , harden_protect_hostname = False
        , harden_private_ipc = False
        , harden_private_network = False
        , harden_network_namespace_path = Nothing
        , harden_bind_read_only_paths = []
        }

{- | The @[Service]@ lines a 'Hardening' adds, in a fixed order, one per
field that differs from 'noHardening' (one per path for
'harden_read_write_paths' and 'harden_bind_read_only_paths'). @'render_hardening' 'noHardening' == []@.
-}
render_hardening :: Hardening -> [Text]
render_hardening h =
    mconcat
        [ ["ProtectSystem=" <> render_protect_system lvl | Just lvl <- [h.harden_protect_system]]
        , flag "ProtectHome" h.harden_protect_home
        , flag "PrivateTmp" h.harden_private_tmp
        , flag "NoNewPrivileges" h.harden_no_new_privileges
        , ["ReadWritePaths=" <> quoteArg (Text.pack p) | p <- h.harden_read_write_paths]
        , ["BindReadOnlyPaths=" <> render_bind_path b | b <- h.harden_bind_read_only_paths]
        , ["CapabilityBoundingSet=" <> Text.unwords caps | Just caps <- [h.harden_capability_bounding_set]]
        , ["RestrictAddressFamilies=" <> Text.unwords fams | let fams = h.harden_restrict_address_families, not (null fams)]
        , flag "ProtectHostname" h.harden_protect_hostname
        , flag "PrivateIPC" h.harden_private_ipc
        , flag "PrivateNetwork" h.harden_private_network
        , ["NetworkNamespacePath=" <> Text.replace "%" "%%" (Text.pack p) | Just p <- [h.harden_network_namespace_path]]
        ]
  where
    flag :: Text -> Bool -> [Text]
    flag name on = [name <> "=yes" | on]

{- | One word of a command line as systemd splits it: quoted when it holds
whitespace or a character the splitter reads, left alone otherwise. It does
not touch @$@ or @%@, which systemd expands inside quotes too; see
'literalArg' for a word that must arrive as written.
-}
quoteArg :: Text -> Text
quoteArg a
    | Text.any (`elem` (" \t\"'$`\\" :: String)) a =
        "\"" <> Text.replace "\"" "\\\"" (Text.replace "\\" "\\\\" a) <> "\""
    | otherwise = a

{- | 'quoteArg' for a word the process must receive exactly as declared:
@$@ is written @$$@ and @%@ is written @%%@, the two characters systemd
substitutes in a command line (environment variables and unit specifiers)
whatever the quoting. Without it a @sh -c@ script naming @$HOME@ is handed
to the shell with systemd's idea of @HOME@ already spliced in, or nothing
at all for a variable only the script sets. An empty word is kept as one.
-}
literalArg :: Text -> Text
literalArg a
    -- an empty word is a word, and a bare @;@ would end the command
    | Text.null a = "\"\""
    | a == ";" = "\";\""
    | otherwise = quoteArg (Text.replace "%" "%%" (Text.replace "$" "$$" a))

{- | Is this unit known to systemd as its file is now written, whether or not
it is running? The question for a unit nothing starts at install time: a
@Type=oneshot@ job a timer triggers.

@LoadState=loaded@ and @NeedDaemonReload=no@. A unit file systemd has not
been told about reads @loaded@ already when it sits in a directory systemd
searches (@show@ loads it on demand), and @not-found@ when it is made by a
generator that has not run since; @bad-setting@ and @error@ are a file
systemd refuses, which a reload does not cure.
-}
checkLoaded :: Scope -> UnitTarget -> IO CheckResult
checkLoaded scope target = do
    (code, out, _err) <-
        readCreateProcessWithExitCode
            ( proc
                "systemctl"
                (scopeArgs scope <> ["show", Text.unpack target, "--property=LoadState", "--property=NeedDaemonReload"])
            )
            ""
    pure $ case code of
        ExitSuccess -> interpretLoaded (Text.lines (Text.decodeUtf8With TextError.lenientDecode out))
        ExitFailure _ -> Unknown

-- | The verdict 'checkLoaded' draws from @systemctl show@'s output, pure.
interpretLoaded :: [Text] -> CheckResult
interpretLoaded ls
    | property "NeedDaemonReload" == Just "yes" =
        Failure "the unit file on disk has changed since systemd loaded it"
    | otherwise = case property "LoadState" of
        Just "loaded" -> Success
        Just "not-found" -> Failure "systemd does not know the unit"
        Just other -> Failure ("the unit is " <> other)
        Nothing -> Failure "systemctl said nothing about the unit's load state"
  where
    property :: Text -> Maybe Text
    property name =
        case [Text.drop 1 v | l <- ls, let (k, v) = Text.breakOn "=" l, k == name, not (Text.null v)] of
            (x : _) -> Just (Text.strip x)
            [] -> Nothing

data Install
    = Install
    { install_wantedBy :: UnitTarget
    }

render_install :: Install -> Text
render_install i =
    Text.unlines
        [ "[Install]"
        , "WantedBy=" <> i.install_wantedBy
        ]
