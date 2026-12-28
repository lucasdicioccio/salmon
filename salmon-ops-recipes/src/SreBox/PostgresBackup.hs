{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Periodic @pg_dump@ backups: the script, the schedule that runs it, and a
node that notices when no recent dump exists.

The shape is the one everybody writes by hand -- dump, compress, ship, prune
-- expressed so that the three questions salmon can answer about it are
answerable: is the job installed, is the script the one we meant, and __is
there actually a recent backup__. The last is the one a hand-rolled cron
entry never answers: a job that has been failing silently for three weeks
looks exactly like one that has been working, right up until a restore.

= The bug in the obvious version

The canonical script says:

> pg_dump … | gzip > "$BACKUP_FILE"
> if [ $? -eq 0 ]; then echo "Backup completed"; else echo "Backup failed!" >&2; exit 1; fi

@$?@ there is __gzip's__ exit status, not @pg_dump@'s. A dump that fails
half-way -- lost connection, permission denied on one table, disk full on the
server -- still leaves a perfectly valid gzip file and still reports success,
because @gzip@ compressed whatever it was given and exited @0@. The generated
script sets @pipefail@, which is what makes the failure of any stage of the
pipeline the failure of the whole thing.

That alone still leaves the half-written file, and everything that looks for a
dump goes by its name and date. So the script writes under a name no reader
matches ('partialDumpPrefix') and renames it to the dump's name once
@pg_dump@ and @gzip@ have both succeeded: __a file named like a dump is a
whole dump__. A failed run removes its partial file; one that was killed
leaves it, and a later run removes it, unless a run still going holds its
lock. Half dumps an older script left under a dump's name cannot be told from
good ones, and age out by date.

= Who can read a dump

A dump is the whole database, so only the account that takes it may read it:
the script creates files @0600@, the folder is created @0700@ for
'pgb_osUser', and 'privateDumps' closes the dumps, and mostly the folder,
that were there before. A reader under another account has to become that
account or root; @salmon-pg-backup@'s fetch does, with @sudo@.

= The job's account

The script runs under two accounts: 'pgb_osUser' when the schedule fires, and
salmon's own, usually root, when @up@ takes a dump. With the defaults the job
is @postgres@ and 'pgb_sudoUser' is @postgres@ too: @sudo -u postgres@ is for
root, and @postgres@ may not use sudo at all. So when both name one account
the script asks who it is and uses sudo only as somebody else. @postgres@ is
given no sudo rights.

The folder of the dumps has to take the job's files. One that salmon made is
the job's; one that root made before (an older salmon did) and that holds
nothing but dumps is handed over by 'jobFolder' ('folderToHandOver').

= A run that fails

cron throws a job's exit status away, and on a machine without a mail system
its output too. So a run that does not finish leaves an empty file in the
folder ('failedRunMark') and a line in the system log
(@salmon-pg-backup@); the next run that finishes removes the file.
'checkBackupFreshness' reports a mark newer than the newest dump as a
failure, however recent that dump is. A run killed outright (@kill -9@, power
cut) or one that cannot write in the folder leaves no mark, and shows when
the newest dump grows too old.

= Retention is local only

'pgb_retentionDays' prunes the /local/ directory. When 'pgb_gcs' is set the
copies in the bucket are not pruned by this recipe at all: object lifecycle
is a property of the bucket, and expressing it here would mean this node
silently deleting objects a bucket policy says to keep. Set a lifecycle rule
on the bucket instead.
-}
module SreBox.PostgresBackup (
    Report (..),
    GcsDestination (..),
    Credentials (..),
    credentialEnvironment,
    NamingPolicy (..),
    defaultNamingPolicy,
    dumpNameGlob,
    dumpNameFor,
    partialDumpPrefix,
    failedRunMark,
    PgBackupConfig (..),
    defaultBackupConfig,

    -- * The recipe
    postgresBackup,
    scheduledBackup,
    scheduledBackupTask,
    backupScript,
    backupDirectory,
    jobFolder,
    privateDumps,
    recentBackup,
    namedBackup,

    -- * The script
    renderBackupScript,
    backupFilePattern,
    shellQuote,
    shellExpand,

    -- * Freshness
    checkBackupFreshness,
    interpretBackupAge,
    interpretFailedRun,

    -- * Permissions
    FolderFacts (..),
    folderToClose,
    folderToHandOver,
    tooOpen,
    closeToOthers,
) where

import Control.Exception (IOException, SomeException, bracket, try)
import Control.Monad (forM, unless)
import Data.Aeson (FromJSON, ToJSON)
import Data.Bits ((.&.), (.|.))
import GHC.Generics (Generic)
import Data.List (isPrefixOf, isSuffixOf)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import System.Directory (doesDirectoryExist, getModificationTime, listDirectory)
import System.FilePath (normalise, takeDirectory, (</>))
import qualified System.Posix.Files as Posix
import qualified System.Posix.IO as PosixIO
import qualified System.Posix.Types as Posix
import qualified System.Posix.User as PosixUser

import Salmon.Actions.UpDown (CheckResult (..), skipIfFileExists)
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Bash as Bash
import Salmon.Builtin.Nodes.Binary (Binary, withBinary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.CronTask as Cron
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------

data Report
    = RunBackup !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------

-- | A bucket (and optional prefix) each dump is copied to after it is written.
data GcsDestination = GcsDestination
    { gcs_bucket :: Text
    -- ^ bare bucket name, no @gs:\/\/@
    , gcs_prefix :: Text
    -- ^ may be empty; no leading or trailing slash
    }
    deriving (Eq, Show, Generic)

instance FromJSON GcsDestination
instance ToJSON GcsDestination

{- | How @pg_dump@ is told who it is, without ever putting a credential on a
command line.

Every one of these renders to __environment variables only__. That is the
whole point of the type: @\/proc\/\<pid\>\/cmdline@ is world-readable for as
long as the process lives, so a connection string on @pg_dump@'s argv is a
password any user on the box can read by running @ps@ at the right moment.
@\/proc\/\<pid\>\/environ@ is readable only by the process's own owner.

The four mechanisms, in rough order of how much they leave lying around:

* 'PeerAuth' -- nothing at all. The job runs as an OS user the cluster
  trusts over the local socket, which is what a backup job on the database
  host should normally use.
* 'ClientCertificate' -- a key on disk and no password anywhere, the client
  side of "SreBox.PostgresTls".
* 'ServiceFile' -- a libpq service file naming a connection, credentials
  included. The connection string never becomes an argument.
* 'PassFile' -- a @.pgpass@.

None of them is /created/ by this recipe: how a credential reaches the
machine is the caller's business, same rule as everywhere else here.
-}
data Credentials
    = -- | the OS user is the authentication
      PeerAuth
    | -- | @PGPASSFILE@
      PassFile FilePath
    | -- | @PGSERVICEFILE@ and @PGSERVICE@
      ServiceFile FilePath Text
    | -- | @PGSSLCERT@, @PGSSLKEY@, @PGSSLROOTCERT@ (with @PGSSLMODE=verify-ca@)
      ClientCertificate FilePath FilePath FilePath
    deriving (Eq, Show, Generic)

instance FromJSON Credentials
instance ToJSON Credentials

-- | The @export@ lines a 'Credentials' turns into.
credentialEnvironment :: Credentials -> [Text]
credentialEnvironment PeerAuth = []
credentialEnvironment (PassFile path) =
    ["export PGPASSFILE=" <> shellQuote (Text.pack path)]
credentialEnvironment (ServiceFile path service) =
    [ "export PGSERVICEFILE=" <> shellQuote (Text.pack path)
    , "export PGSERVICE=" <> shellQuote service
    ]
credentialEnvironment (ClientCertificate cert key ca) =
    [ "export PGSSLMODE=verify-ca"
    , "export PGSSLCERT=" <> shellQuote (Text.pack cert)
    , "export PGSSLKEY=" <> shellQuote (Text.pack key)
    , "export PGSSLROOTCERT=" <> shellQuote (Text.pack ca)
    ]

{- | What a dump is called.

Worth being a policy rather than a constant for two reasons that pull in
opposite directions. Operators want dumps that sort and are recognisable
from a listing months later. And anything that has to /fetch/ a dump has to be able
to predict its name -- which is why 'dumpNameFor' takes the timestamp as an
argument rather than reading the clock: a controller driving a backup on
another machine freezes the timestamp when it builds the directive, so both
ends name the same file. Letting each side call @date@ is the obvious
version and it loses the file whenever the two land either side of a second.
-}
data NamingPolicy = NamingPolicy
    { np_prefix :: Text
    , np_timestampFormat :: Text
    -- ^ a @date(1)@ format string, without the leading @+@
    , np_suffix :: Text
    }
    deriving (Eq, Show, Generic)

instance FromJSON NamingPolicy
instance ToJSON NamingPolicy

-- | @\<database\>_%Y%m%d_%H%M%S.sql.gz@, flat.
defaultNamingPolicy :: Postgres.DatabaseName -> NamingPolicy
defaultNamingPolicy db =
    NamingPolicy
        { np_prefix = db
        , np_timestampFormat = "%Y%m%d_%H%M%S"
        , np_suffix = ".sql.gz"
        }

{- | The shell glob matching every dump this policy produces, used by the
retention @find@ and by the freshness check so the two cannot drift.
-}
dumpNameGlob :: NamingPolicy -> Text
dumpNameGlob policy = policy.np_prefix <> "_*" <> policy.np_suffix

{- | The name of the dump taken at a given (already formatted) timestamp,
relative to the backup directory.
-}
dumpNameFor :: NamingPolicy -> Text -> FilePath
dumpNameFor policy stamp =
    Text.unpack (policy.np_prefix <> "_" <> stamp <> policy.np_suffix)

{- | What the name of a dump still being written starts with; random
characters follow. No name that starts so is one of the policy's dumps
('dumpNameGlob', 'backupFilePattern'), whatever its prefix and suffix: the
first characters differ.
-}
partialDumpPrefix :: NamingPolicy -> Text
partialDumpPrefix policy = notADump policy partialMarkers <> policy.np_prefix <> "_"

{- | The name of the file a run that did not finish leaves in the folder. Like
'partialDumpPrefix', no name of one of the policy's dumps.
-}
failedRunMark :: NamingPolicy -> FilePath
failedRunMark policy = Text.unpack (notADump policy failedMarkers <> policy.np_prefix <> "_")

-- | The one of the two whose first character the policy's dumps cannot have.
notADump :: NamingPolicy -> (Text, Text) -> Text
notADump policy (dot, tilde)
    | "." `Text.isPrefixOf` policy.np_prefix = tilde
    | otherwise = dot

-- | The two ways 'partialDumpPrefix' starts.
partialMarkers :: (Text, Text)
partialMarkers = (".salmon-partial-", "~salmon-partial-")

-- | The two ways 'failedRunMark' starts.
failedMarkers :: (Text, Text)
failedMarkers = (".salmon-failed-", "~salmon-failed-")

data PgBackupConfig = PgBackupConfig
    { pgb_database :: Postgres.DatabaseName
    , pgb_role :: Maybe Postgres.RoleName
    -- ^ 'Nothing' lets libpq default the role to the OS user, which is what
    -- peer authentication over the local socket wants.
    , pgb_server :: Maybe Postgres.Server
    -- ^ 'Nothing' connects over the __unix socket__ rather than TCP. That is
    -- not a detail: @peer@ authentication only exists on the socket, so a
    -- backup job on the database host that names @127.0.0.1@ is asking for a
    -- password it does not have.
    , pgb_sudoUser :: Maybe Text
    -- ^ run @pg_dump@ as this OS user (@sudo -u@). With 'PeerAuth' this /is/
    -- the authentication; the cluster believes whoever the kernel says is on
    -- the other end of the socket. A run that already is this account, which
    -- is 'pgb_osUser''s case when both name it, uses no sudo.
    , pgb_dir :: FilePath
    -- ^ where dumps are written
    , pgb_scriptPath :: FilePath
    , pgb_osUser :: Text
    -- ^ the account cron runs the job as, and whose credentials @pg_dump@ uses
    , pgb_credentials :: Credentials
    , pgb_naming :: NamingPolicy
    , pgb_fixedTimestamp :: Maybe Text
    -- ^ when set, the script writes exactly this dump rather than one named
    -- for the moment it runs -- which is what lets a controller on another
    -- machine know the path to fetch. Pointless (and wrong) for a scheduled
    -- job, which would overwrite the same file forever.
    , pgb_retentionDays :: Int
    , pgb_schedule :: Cron.Schedule
    , pgb_gcs :: Maybe GcsDestination
    , pgb_maxAge :: NominalDiffTime
    -- ^ how old the newest dump may be before 'recentBackup' calls it stale.
    -- Give this slack over 'pgb_schedule': equal values make every check that
    -- lands just before the next run report a failure.
    }
    deriving (Eq, Show, Generic)

-- | Serialisable so a whole backup configuration can travel as a directive to
-- the machine that will run it -- see @salmon-pg-backup@.
instance FromJSON PgBackupConfig
instance ToJSON PgBackupConfig

{- | Daily at 03:17, keeping a week, with a freshness window of 26 hours.

The odd minute is deliberate (see 'Cron.dailyAt'), and the window is the
period plus two hours rather than exactly a day, so a run that is merely late
is not reported as a missing backup.
-}
defaultBackupConfig :: Postgres.DatabaseName -> Maybe Postgres.RoleName -> PgBackupConfig
defaultBackupConfig db role =
    PgBackupConfig
        { pgb_database = db
        , pgb_role = role
        , pgb_server = Nothing
        , pgb_sudoUser = Just "postgres"
        , pgb_dir = "/data/backups/postgresql"
        , pgb_scriptPath = "/opt/salmon/postgres/backup-" <> Text.unpack db <> ".sh"
        , pgb_osUser = "postgres"
        , pgb_credentials = PeerAuth
        , pgb_naming = defaultNamingPolicy db
        , pgb_fixedTimestamp = Nothing
        , pgb_retentionDays = 7
        , pgb_schedule = Cron.dailyAt "3" "17"
        , pgb_gcs = Nothing
        , pgb_maxAge = 26 * 3600
        }

-------------------------------------------------------------------------------

{- | The whole thing: the script, the cron entry that runs it, and a node
asserting a recent dump exists.

Bringing this up therefore /takes a backup immediately/ if there is not
already a recent one — which is what you want the first time (waiting until
03:17 to discover the credentials are wrong is not a plan) and costs nothing
on later passes, since the freshness check skips the node.
-}
postgresBackup ::
    Reporter Report ->
    Track' (Binary "bash") ->
    PgBackupConfig ->
    Op
postgresBackup r bash cfg =
    op "pg-backup" (deps [scheduledBackup cfg, recentBackup r bash cfg]) $ \actions ->
        actions
            { help = Text.unwords ["backs up", cfg.pgb_database, "to", Text.pack cfg.pgb_dir]
            , ref = mkRef "pg-backup" (cfg.pgb_database, cfg.pgb_dir)
            }

-- | The script and the crontab entry, without taking a backup now.
scheduledBackup :: PgBackupConfig -> Op
scheduledBackup cfg =
    Cron.crontask (Track $ const scriptOp) (scheduledBackupTask cfg)
  where
    scriptOp :: Op
    scriptOp = backupScript cfg

{- | The cron entry 'scheduledBackup' declares: @\/etc\/cron.d\/salmon-pg-backup-DATABASE@.
'Cron.crontask' refuses a database name Debian's cron would not read
('Cron.cronTaskNameProblem'); @salmon-pg-backup config@ asks the same first.
-}
scheduledBackupTask :: PgBackupConfig -> Cron.CronTask
scheduledBackupTask cfg =
    Cron.CronTask
        { Cron.name = "pg-backup-" <> cfg.pgb_database
        , Cron.user = cfg.pgb_osUser
        , Cron.schedule = cfg.pgb_schedule
        , Cron.command = "/bin/bash"
        , Cron.commandArgs = [Text.pack cfg.pgb_scriptPath]
        }

-- | The generated script, and the directory it writes into, closed to others.
backupScript :: PgBackupConfig -> Op
backupScript cfg =
    FS.filecontents (FS.FileContents cfg.pgb_scriptPath (renderBackupScript cfg))
        `inject` privateDumps cfg

{- | The folder of the dumps: 'FS.dir', except that a missing one is created
@0700@ and, when salmon runs as root, owned by 'pgb_osUser' (if there is such
an account), so that the scheduled job can write in it. One that exists is
left as it is here; closing it is 'privateDumps''s business.

When the script is declared in the same folder this is 'FS.dir' itself, the
node the script file already stands on.
-}
backupDirectory :: PgBackupConfig -> Op
backupDirectory cfg
    | normalise (takeDirectory cfg.pgb_scriptPath) == normalise cfg.pgb_dir = plain
    | otherwise =
        amendNode
            ( \ext ->
                ext
                    { notes = ext.notes <> ["created for " <> cfg.pgb_osUser <> " alone (0700); an existing one is left as it is"]
                    , up = createBackupDirectory cfg
                    }
            )
            plain
  where
    plain = FS.dir (FS.Directory cfg.pgb_dir)

createBackupDirectory :: PgBackupConfig -> IO ()
createBackupDirectory cfg = do
    present <- doesDirectoryExist cfg.pgb_dir
    unless present $ do
        euid <- PosixUser.getEffectiveUserID
        job <- jobAccount cfg
        let owner
                | euid == 0, Just uid <- job, uid /= 0 = Just cfg.pgb_osUser
                | otherwise = Nothing
        FS.createDirWith (FS.Ownership owner Nothing (Just 0o700)) cfg.pgb_dir

-- | The uid of 'pgb_osUser', when there is such an account here.
jobAccount :: PgBackupConfig -> IO (Maybe Posix.UserID)
jobAccount cfg =
    either (const Nothing) (Just . PosixUser.userID)
        <$> tryIO (PosixUser.getUserEntryForName (Text.unpack cfg.pgb_osUser))

{- | Nobody but their owner reads the dumps that are there: the ones a script
from before this rule wrote with the process's umask, usually @0644@. The
folder is closed too, when 'folderToClose' says that costs nobody else
anything.

Only what salmon may change is looked at (as root, everything; otherwise its
own files), and owners are never changed. A mode that cannot be set (a
filesystem that refuses) does not stop the backup that stands on this node;
@check@ goes on reporting it.
-}
privateDumps :: PgBackupConfig -> Op
privateDumps cfg =
    op "pg-backup-private" (deps [folder]) $ \actions ->
        actions
            { help = Text.unwords ["keeps the dumps in", Text.pack cfg.pgb_dir, "to the account that takes them"]
            , notes =
                [ "removes the access of group and others from dumps already there"
                , "and from their folder, when it holds nothing but dumps"
                ]
            , ref = mkRef "pg-backup-private" (backupFilePattern cfg, cfg.pgb_dir)
            , check = do
                open <- tooOpen cfg
                pure $ case open of
                    [] -> Success
                    (path : _) -> Failure ("others can open " <> Text.pack path)
            , up = closeToOthers cfg
            , down = pure ()
            }
  where
    -- a job run by root writes anywhere
    folder
        | cfg.pgb_osUser == "root" = backupDirectory cfg
        | otherwise = jobFolder cfg

{- | A folder of dumps that root made, given to the account of the job, which
could otherwise write no dump in it: 'folderToHandOver' says which. Only root
can, so salmon run by anybody else leaves it alone, and a symbolic link is
never followed. The dumps in it keep their owner; a folder's owner can prune
them.
-}
jobFolder :: PgBackupConfig -> Op
jobFolder cfg =
    op "pg-backup-job-folder" (deps [backupDirectory cfg]) $ \actions ->
        actions
            { help = Text.unwords ["lets", cfg.pgb_osUser, "write the dumps in", Text.pack cfg.pgb_dir]
            , notes = ["a folder of root's that holds nothing but dumps is given to " <> cfg.pgb_osUser]
            , ref = mkRef "pg-backup-job-folder" (cfg.pgb_dir, cfg.pgb_osUser)
            , check = do
                found <- withHandOver cfg (\_ _ _ -> pure ())
                pure $ case found of
                    Nothing -> Success
                    Just () -> Failure (cfg.pgb_osUser <> " cannot write in " <> Text.pack cfg.pgb_dir)
            , up = () <$ withHandOver cfg handOver
            , down = pure ()
            }
  where
    handOver fd uid gid = do
        Posix.setFdOwnerAndGroup fd uid gid
        st <- Posix.getFdStatus fd
        Posix.setFdMode fd ((Posix.fileMode st .&. 0o7777) .|. 0o700)

{- | Runs the action on the open folder when salmon is root and the folder is
one to hand over; 'Nothing' otherwise.
-}
withHandOver :: PgBackupConfig -> (Posix.Fd -> Posix.UserID -> Posix.GroupID -> IO a) -> IO (Maybe a)
withHandOver cfg act = do
    euid <- PosixUser.getEffectiveUserID
    job <- tryIO (PosixUser.getUserEntryForName (Text.unpack cfg.pgb_osUser))
    isFolder <- either (const False) Posix.isDirectory <$> tryIO (Posix.getSymbolicLinkStatus cfg.pgb_dir)
    case job of
        Right entry | euid == 0, isFolder -> do
            let flags = PosixIO.defaultFileFlags{PosixIO.directory = True, PosixIO.nofollow = True, PosixIO.cloexec = True}
            bracket (PosixIO.openFd cfg.pgb_dir PosixIO.ReadOnly flags) PosixIO.closeFd $ \fd -> do
                st <- Posix.getFdStatus fd
                names <- listDirectory cfg.pgb_dir
                let facts =
                        FolderFacts
                            { folderMode = Posix.fileMode st .&. 0o7777
                            , folderOwner = Posix.fileOwner st
                            , folderJob = Just (PosixUser.userID entry)
                            , folderNames = names
                            }
                if folderToHandOver cfg.pgb_naming facts
                    then Just <$> act fd (PosixUser.userID entry) (PosixUser.userGroupID entry)
                    else pure Nothing
        _ -> pure Nothing

{- | "There is a dump newer than 'pgb_maxAge'", with @up@ being "take one".

The node that makes this recipe worth more than a crontab line: its @check@
is a statement about the /backups/, not about the job, so under @run serve@
it is the thing that notices three weeks of silent failure. Under a one-shot
@run up@ it takes a dump only when one is missing.
-}
recentBackup :: Reporter Report -> Track' (Binary "bash") -> PgBackupConfig -> Op
recentBackup r bash cfg =
    withBinary bash Bash.bashrun (Bash.BashCommand cfg.pgb_scriptPath) $ \runScript ->
        op "pg-backup-recent" (deps [backupScript cfg]) $ \actions ->
            actions
                { help = Text.unwords ["ensures a recent backup of", cfg.pgb_database]
                , notes = ["up takes a backup; check reports on the newest one on disk"]
                , ref = mkRef "pg-backup-recent" (cfg.pgb_database, cfg.pgb_dir)
                , check = checkBackupFreshness cfg
                , up = runScript (contramap RunBackup r)
                , -- Deleting backups is not what tearing a backup job down
                  -- means, and doing it here would make `run down` the most
                  -- destructive command in the system.
                  down = pure ()
                }

-------------------------------------------------------------------------------

{- | The dump filenames this recipe writes and reads: @\<database\>_@ … @.sql.gz@.

Shared by the script (which creates them), the retention @find@ (which
deletes them) and 'checkBackupFreshness' (which ages them) so the three
cannot drift apart.
-}
backupFilePattern :: PgBackupConfig -> (String, String)
backupFilePattern cfg =
    (Text.unpack (cfg.pgb_naming.np_prefix <> "_"), Text.unpack cfg.pgb_naming.np_suffix)

-- | Ages the newest dump in 'pgb_dir', and looks for a run that failed since.
checkBackupFreshness :: PgBackupConfig -> IO CheckResult
checkBackupFreshness cfg = do
    now <- getCurrentTime
    newest <- newestBackup cfg
    failed <- either (const Nothing) Just <$> tryIO (getModificationTime (cfg.pgb_dir </> failedRunMark cfg.pgb_naming))
    pure $ interpretFailedRun cfg.pgb_scriptPath failed newest (interpretBackupAge cfg.pgb_maxAge now newest)

{- | What a mark of a failed run makes of the age's verdict: a failure unless
a dump was written after the mark.
-}
interpretFailedRun :: FilePath -> Maybe UTCTime -> Maybe (FilePath, UTCTime) -> CheckResult -> CheckResult
interpretFailedRun script (Just failed) newest _
    | maybe True ((<= failed) . snd) newest =
        Failure $ "the last run of " <> Text.pack script <> " failed; running it says why"
interpretFailedRun _ _ _ age = age

{- | The verdict, split out from the filesystem so it is testable.

A directory with no dump at all is a 'Failure' rather than an
'Salmon.Actions.UpDown.Unknown': "we have never managed to back this up" is
the most actionable thing this check ever says, and the least worth being
tentative about.
-}
interpretBackupAge :: NominalDiffTime -> UTCTime -> Maybe (FilePath, UTCTime) -> CheckResult
interpretBackupAge _maxAge _now Nothing = Failure "no backup found"
interpretBackupAge maxAge now (Just (path, modified))
    | age <= maxAge = Success
    | otherwise =
        Failure $
            Text.pack path
                <> " is the newest backup and is "
                <> Text.pack (show (round (age / 3600) :: Int))
                <> "h old"
  where
    age = diffUTCTime now modified

{- | The most recently modified dump, or 'Nothing'.

An unreadable directory reads as "no backup", which is the same verdict and
the same call to action: whatever is wrong, there is nothing here to restore
from.
-}
newestBackup :: PgBackupConfig -> IO (Maybe (FilePath, UTCTime))
newestBackup cfg = do
    present <- doesDirectoryExist cfg.pgb_dir
    if not present
        then pure Nothing
        else do
            entries <- either (const []) id <$> tryIO (listDirectory cfg.pgb_dir)
            let (prefix, suffix) = backupFilePattern cfg
                dumps = [cfg.pgb_dir </> e | e <- entries, prefix `isPrefixOf` e, suffix `isSuffixOf` e]
            stamped <- traverse stamp dumps
            pure $ case [x | Just x <- stamped] of
                [] -> Nothing
                xs -> Just (maximumOn snd xs)
  where
    stamp path = either (const Nothing) (Just . (,) path) <$> tryIO (getModificationTime path)

    maximumOn f = foldr1 (\a b -> if f a >= f b then a else b)

-------------------------------------------------------------------------------

-- | What 'folderToClose' decides on.
data FolderFacts = FolderFacts
    { folderMode :: Posix.FileMode
    -- ^ permission bits, set-id and sticky included
    , folderOwner :: Posix.UserID
    , folderJob :: Maybe Posix.UserID
    -- ^ the account the scheduled job runs as, if it exists
    , folderNames :: [FilePath]
    }
    deriving (Eq, Show)

{- | Whether a folder that exists loses the access of group and others. It
does unless that could take something away from someone else:

* it holds something other than dumps (named with this policy's suffix,
  whichever database they are of) and partial files: @\/var\/backups@, a home
  directory. A filesystem's @lost+found@ does not count;
* it is sticky, so shared by design (@\/tmp@);
* the scheduled job may be writing in it through its group or as anybody: it
  is neither root nor the owner, and they can write.

The dumps in a folder left open are closed all the same; what stays visible
is their names.
-}
folderToClose :: NamingPolicy -> FolderFacts -> Bool
folderToClose policy facts =
    facts.folderMode .&. 0o077 /= 0
        && facts.folderMode .&. 0o1000 == 0
        && all (ofBackups policy) facts.folderNames
        && (facts.folderJob `elem` [Just 0, Just facts.folderOwner] || facts.folderMode .&. 0o022 == 0)

{- | Whether a folder is given to the account of the job: root's, the job is
another account, nothing in it but what 'folderToClose' counts as dumps and
their companions (an empty one too), not sticky, and writable by its owner
alone, so that nobody was let in on purpose.
-}
folderToHandOver :: NamingPolicy -> FolderFacts -> Bool
folderToHandOver policy facts =
    facts.folderOwner == 0
        && maybe False (/= 0) facts.folderJob
        && facts.folderMode .&. 0o1022 == 0
        && all (ofBackups policy) facts.folderNames

-- | A name this recipe (or a filesystem) puts in a folder of dumps.
ofBackups :: NamingPolicy -> FilePath -> Bool
ofBackups policy name = name == "lost+found" || isCompanion || isDump
  where
    isCompanion =
        any
            ((`isPrefixOf` name) . Text.unpack)
            [fst partialMarkers, snd partialMarkers, fst failedMarkers, snd failedMarkers]
    isDump = '_' `elem` name && Text.unpack policy.np_suffix `isSuffixOf` name

{- | The dumps in 'pgb_dir' (then the folder itself) others have access to and
salmon may close. A dump with more than one hard link is left out: its other
names may be anybody's.
-}
tooOpen :: PgBackupConfig -> IO [FilePath]
tooOpen cfg = do
    euid <- PosixUser.getEffectiveUserID
    names <- either (const []) id <$> tryIO (listDirectory cfg.pgb_dir)
    job <- jobAccount cfg
    let (prefix, suffix) = backupFilePattern cfg
        mayChange st = euid == 0 || Posix.fileOwner st == euid
        looseDump st =
            Posix.isRegularFile st
                && Posix.linkCount st == 1
                && mayChange st
                && Posix.fileMode st .&. 0o077 /= 0
        looseFolder st =
            mayChange st
                && folderToClose
                    cfg.pgb_naming
                    FolderFacts
                        { folderMode = Posix.fileMode st .&. 0o7777
                        , folderOwner = Posix.fileOwner st
                        , folderJob = job
                        , folderNames = names
                        }
        holds predicate path = either (const False) predicate <$> tryIO (Posix.getSymbolicLinkStatus path)
    dumps <- forM [cfg.pgb_dir </> n | n <- names, prefix `isPrefixOf` n, suffix `isSuffixOf` n] $ \path -> do
        loose <- holds looseDump path
        pure [path | loose]
    folder <- either (const False) looseFolder <$> tryIO (Posix.getFileStatus cfg.pgb_dir)
    pure (concat dumps <> [cfg.pgb_dir | folder])

{- | Removes the access of group and others from what 'tooOpen' lists. Each
file is opened without following a link and changed through its descriptor,
after its kind and link count are read again, since a folder may belong to an
account that is not salmon's.
-}
closeToOthers :: PgBackupConfig -> IO ()
closeToOthers cfg = tooOpen cfg >>= mapM_ close
  where
    close path = do
        _ <- try (closeOne path) :: IO (Either IOException ())
        pure ()
    closeOne path
        | path == cfg.pgb_dir =
            withFd path flags{PosixIO.directory = True} $ \fd st ->
                Posix.setFdMode fd (Posix.fileMode st .&. 0o700)
        | otherwise =
            withFd path flags{PosixIO.nofollow = True, PosixIO.nonBlock = True} $ \fd st ->
                unless (not (Posix.isRegularFile st) || Posix.linkCount st /= 1) $
                    Posix.setFdMode fd (Posix.fileMode st .&. 0o700)
    flags = PosixIO.defaultFileFlags{PosixIO.cloexec = True}
    withFd path how act =
        bracket (PosixIO.openFd path PosixIO.ReadOnly how) PosixIO.closeFd $ \fd ->
            Posix.getFdStatus fd >>= act fd

tryIO :: IO a -> IO (Either SomeException a)
tryIO = try

-------------------------------------------------------------------------------

{- | The backup script.

Everything it needs is interpolated at graph-declaration time, so the file on
disk is fully explicit -- readable by an operator who has never heard of
salmon, and diffable when the config changes (which is also what lets
'FS.filecontents' notice a hand-edit and put it back).
-}
renderBackupScript :: PgBackupConfig -> Text
renderBackupScript cfg =
    Text.unlines $
        [ "#!/bin/bash"
        , -- pipefail is the whole point: without it `pg_dump | gzip` reports
          -- gzip's success and a failed dump is stored as a valid archive.
          "set -euo pipefail"
        , ""
        , "BACKUP_DIR=" <> shellQuote (Text.pack cfg.pgb_dir)
        , "DATABASE=" <> shellQuote cfg.pgb_database
        , timestampLine
        , "BACKUP_FILE=\"${BACKUP_DIR}/" <> shellExpand (cfg.pgb_naming.np_prefix <> "_") <> "${TIMESTAMP}" <> shellExpand cfg.pgb_naming.np_suffix <> "\""
        , ""
        , "[ -d \"$BACKUP_DIR\" ] || mkdir -p -m 0700 \"$BACKUP_DIR\""
        , "umask 077"
        ]
            <> credentialLines
            <> markLines
            <> [ ""
               , "# Partial dumps of runs that were killed; one whose run is going is locked."
               , "find \"$BACKUP_DIR/\" -maxdepth 1 -type f -name " <> shellQuote (globEscape partial <> "*") <> " -mmin +1 -print0 2>/dev/null |"
               , "    while IFS= read -r -d '' old; do"
               , "        (flock -n 8 && rm -f -- \"$old\") 2>/dev/null 8<\"$old\" || true"
               , "    done || true"
               , ""
               , "# Not named like a dump until it is a whole one."
               , "PARTIAL=\"$(mktemp -u \"${BACKUP_DIR}/" <> shellExpand partial <> "XXXXXXXXXX\")\""
               , -- noclobber opens with O_EXCL, so never through a link put
                 -- there by whoever owns the folder
                 "set -o noclobber"
               , "exec 9>\"$PARTIAL\""
               , "set +o noclobber"
               , "trap " <> (if scheduled then "'rm -f -- \"$PARTIAL\"; failed'" else "'rm -f -- \"$PARTIAL\"'") <> " EXIT"
               , "flock -n 9 2>/dev/null || true"
               ]
            <> dumpLines
            <> [ -- on disk before it has the name, or a power cut could leave
                 -- an empty file that is named like a dump
                 "sync \"$PARTIAL\""
               , "mv -fT -- \"$PARTIAL\" \"$BACKUP_FILE\""
               , if scheduled then "trap failed EXIT" else "trap - EXIT"
               , "exec 9>&-"
               , "echo \"backup completed: $BACKUP_FILE\""
               ]
            <> uploadLines
            <> [ ""
               , -- pruning last, and only if everything above succeeded:
                 -- under `set -e` a failed upload stops the script here, so a
                 -- dump that never reached the bucket is not also deleted
                 -- locally.
                 "find \"$BACKUP_DIR\" -name "
                    <> shellQuote (dumpNameGlob cfg.pgb_naming)
                    <> " -mtime +"
                    <> Text.pack (show cfg.pgb_retentionDays)
                    <> " -delete"
               ]
            <> doneLines
  where
    -- A driven backup freezes the timestamp in the directive so the machine
    -- that will fetch the dump knows its name; a scheduled one must not, or
    -- every run would overwrite one file forever.
    timestampLine = case cfg.pgb_fixedTimestamp of
        Just stamp -> "TIMESTAMP=" <> shellQuote stamp
        Nothing -> "TIMESTAMP=$(date +" <> shellQuote cfg.pgb_naming.np_timestampFormat <> ")"

    credentialLines = credentialEnvironment cfg.pgb_credentials

    -- A driven backup's caller sees its exit status; nobody sees cron's.
    scheduled = isNothing cfg.pgb_fixedTimestamp

    markLines
        | not scheduled = []
        | otherwise =
            [ ""
            , "# A run that does not finish leaves a mark, which the freshness check reads."
            , "FAILED=\"${BACKUP_DIR}/" <> shellExpand (Text.pack (failedRunMark cfg.pgb_naming)) <> "\""
            , "failed() {"
            , "    rm -f -- \"$FAILED\" 2>/dev/null || true"
            , "    (set -o noclobber; : >\"$FAILED\") 2>/dev/null || true"
            , "    logger -p user.err -t salmon-pg-backup -- \"backup of $DATABASE failed\" 2>/dev/null || true"
            , "}"
            , "trap failed EXIT"
            ]

    doneLines
        | not scheduled = []
        | otherwise = ["trap - EXIT", "rm -f -- \"$FAILED\""]

    partial = partialDumpPrefix cfg.pgb_naming

    -- `sudo -u postgres` and no -h is what peer authentication looks like;
    -- naming a host turns the same call into a TCP connection that pg_hba
    -- will want a password for. A job that is that account already must not
    -- go through sudo, which it may not use.
    dumpLines = case cfg.pgb_sudoUser of
        Nothing -> [dumpLine ""]
        Just u
            | u == cfg.pgb_osUser ->
                [ "# sudo is for root's runs: the job is this account and may not use sudo."
                , "AS_DUMP_USER=(sudo -u " <> shellQuote u <> ")"
                , "[ \"$(id -un)\" != " <> shellQuote u <> " ] || AS_DUMP_USER=()"
                , dumpLine "\"${AS_DUMP_USER[@]}\" "
                ]
            | otherwise -> [dumpLine ("sudo -u " <> shellQuote u <> " ")]

    dumpLine as =
        Text.concat
            [ as
            , "pg_dump"
            , maybe "" (\srv -> " -h " <> shellQuote srv.serverHost <> " -p " <> Text.pack (show srv.serverPort)) cfg.pgb_server
            , maybe "" (\u -> " -U " <> shellQuote u) cfg.pgb_role
            , " -d \"$DATABASE\" | gzip >&9"
            ]

    uploadLines = case cfg.pgb_gcs of
        Nothing -> []
        Just dest ->
            [ ""
            , -- --quiet: a timer's run has nobody to answer a prompt, so
              -- gcloud must not ask one (it would read end-of-file).
              "gcloud storage cp \"$BACKUP_FILE\" " <> shellQuote (destination dest) <> " --quiet"
            ]

    destination :: GcsDestination -> Text
    destination dest
        | Text.null dest.gcs_prefix = "gs://" <> dest.gcs_bucket <> "/"
        | otherwise = "gs://" <> dest.gcs_bucket <> "/" <> dest.gcs_prefix <> "/"

{- | POSIX single-quoting, the same rule as
"Salmon.Builtin.Nodes.Gcp.LoadBalancing".@shellQuote@: every value
interpolated into the script goes through it, because database and role names
come from a caller and end up inside a @bash -c@ context.
-}
shellQuote :: Text -> Text
shellQuote t = "'" <> Text.replace "'" "'\\''" t <> "'"

-- | Escapes what @find -name@ would read as a pattern.
globEscape :: Text -> Text
globEscape = Text.concatMap (\c -> if c `elem` ("\\*?[]" :: String) then Text.pack ['\\', c] else Text.singleton c)

{- | Escapes a literal for use /inside/ a double-quoted string, where
'shellQuote' cannot be used because the surrounding quotes have to stay open
for a @${…}@ expansion next to it.

Backslash first, or the escapes added by the later passes get escaped again.
-}
shellExpand :: Text -> Text
shellExpand =
    Text.replace "\"" "\\\""
        . Text.replace "`" "\\`"
        . Text.replace "$" "\\$"
        . Text.replace "\\" "\\\\"

-------------------------------------------------------------------------------

{- | "The dump named by this timestamp exists", with @up@ being "produce it".

The one-shot counterpart to 'recentBackup', and the node a /driven/ backup
needs. Where 'recentBackup' asks a question about the state of the backup
directory ("is anything in here recent enough"), this one asks about a
single named file — which is the only question whose answer another machine
can act on, because the dump it is about to fetch has to be a path it can
name before the dump exists.

Requires 'pgb_fixedTimestamp' to be set to the same stamp, or the script
will name its output after the moment it runs and this check will never be
satisfied by it.
-}
namedBackup :: Reporter Report -> Track' (Binary "bash") -> PgBackupConfig -> Text -> Op
namedBackup r bash cfg stamp =
    withBinary bash Bash.bashrun (Bash.BashCommand cfg.pgb_scriptPath) $ \runScript ->
        op "pg-backup-named" (deps [backupScript cfg]) $ \actions ->
            actions
                { help = Text.unwords ["takes the backup", Text.pack path]
                , ref = mkRef "pg-backup-named" path
                , check = skipIfFileExists path
                , up = runScript (contramap RunBackup r)
                , down = pure ()
                }
  where
    path = cfg.pgb_dir </> dumpNameFor cfg.pgb_naming stamp
