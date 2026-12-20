{- | The root filesystems of the Layer 3 Postgres specs, as one graph per
tree, so each tree is one command (@salmon-qemu-pg-rootfs-fixture@), with or
without root.

Until this existed these trees were hand-typed @sudo@ steps (a
@debootstrap@, the 9p initramfs fix in a chroot, a @postgresql-client@
install, @port = 5432@ forced in @postgresql.conf@, then @rsync@ copies; see
@specs\/qemu-test-vms-progress.md@ §2). Each is now the shape of
@salmon-qemu-smoke-rootfs-fixture@ and @salmon-patroni-rootfs@:

  * 'Debootstrap.rootTree' with the flavour's packages ('guestPackages');
  * 'Debootstrap.ensureVm9pBoot';
  * 'Debootstrap.hostname': the tree's own name ('treeHostname', @pg-primary@
    for @...\/pg-primary\/root@), not the build host's, which debootstrap copies;
  * for the flavours with a server, 'defaultCluster' (a rootless build's
    postinst cannot make it; see there), then 'pinPostgresPort': the default cluster's
    @port@ set to @5432@. Load-bearing, not tidiness: the cluster is created
    by @postgresql-17@'s postinst inside the build, which shares the build
    host's network, and @pg_createcluster@ takes the first port it can
    @bind@. On a host that already listens on @5432@ (this one does) the
    guest's cluster would come up on @5433@ and every spec that dials
    @5432@ would fail far from the cause;
  * the @etc\/ssh@ subtree handed to whoever runs the tests (the harness
    writes a per-boot CA and an sshd drop-in there from the host).

Three flavours cover the six tree names the specs look for ('servedTrees'):
the guests have no route out past boot, so whatever a spec runs in a guest
must be in its tree.
-}
module SreBox.PostgresVmRootfs (
    Flavour (..),
    flavours,
    flavourName,
    parseFlavour,
    guestPackages,
    servedTrees,
    treeHostname,
    postgresVmRootfs,
    pinPostgresPort,
    defaultCluster,
    defaultClusterScript,
    pinnedPort,
    pinPortLines,
    activePorts,
    clusterConfigs,
) where

import Control.Monad (filterM, forM_, unless, void)
import Data.Char (isDigit, isSpace)
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.Process (proc)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Debian.Debootstrap as Debootstrap
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (Package (..), packagesKept)
import qualified Salmon.Builtin.Nodes.User as User
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (reportPrint)

-- | Which kind of Postgres guest a tree is.
data Flavour
    = -- | a server: @pg-primary@, @pg-standby@, @pg-template@
      PostgresGuest
    | -- | a server plus @rsync@: @pg-backup@ ("Test.PgBackupSpec")
      BackupGuest
    | -- | pgbouncer and a client, no server: @pg-bouncer@ ("Test.PgPairDemoSpec")
      BouncerGuest
    deriving (Show, Eq, Enum, Bounded)

flavours :: [Flavour]
flavours = [minBound .. maxBound]

-- | The word the fixture takes.
flavourName :: Flavour -> String
flavourName PostgresGuest = "postgres"
flavourName BackupGuest = "pg-backup"
flavourName BouncerGuest = "pg-bouncer"

parseFlavour :: String -> Maybe Flavour
parseFlavour s = find ((== s) . flavourName) flavours

{- | What each guest carries.

@postgresql-client@ is spelled out: the @postgresql@ meta-package pulls in
@postgresql-client-17@ but not the @postgresql-client@ meta-package the
hand-made trees had installed afterwards. @openssl@ is for
"Test.MigratorTemplateSpec", whose migrator graph runs it in the guest.
-}
guestPackages :: Flavour -> Debootstrap.Includes
guestPackages PostgresGuest =
    Debootstrap.vmEssentials <> map Package ["postgresql", "postgresql-client", "sudo", "openssl"]
guestPackages BackupGuest = guestPackages PostgresGuest <> [Package "rsync"]
guestPackages BouncerGuest = Debootstrap.vmEssentials <> map Package ["pgbouncer", "postgresql-client"]

{- | The names under @SALMON_TEST_VMS_ROOT@ (or @\/var\/lib\/salmon-test-vms@)
each flavour is built at. One tree per name: a 9p tree must never back two
guests that are up at the same time, so the specs never share one.
-}
servedTrees :: Flavour -> [String]
servedTrees PostgresGuest = ["pg-primary", "pg-standby", "pg-template"]
servedTrees BackupGuest = ["pg-backup"]
servedTrees BouncerGuest = ["pg-bouncer"]

{- | The guest's hostname: the tree's directory name under the specs' base
(@BASE\/NAME\/root@, 'Debootstrap.hostnameForTree'), else the flavour's word.
-}
treeHostname :: Flavour -> FilePath -> Text
treeHostname flavour = Debootstrap.hostnameForTree (Text.pack (flavourName flavour))

{- | The tree at @rootfs@, bootable over 9p, named, its cluster on 5432,
@etc\/ssh@ handed to @owner@. 'packagesKept': the build host's packages the
graph installs (for @chown@) stay on a @run down@.
-}
postgresVmRootfs :: Flavour -> User.Owner -> FilePath -> Op
postgresVmRootfs flavour owner rootfs =
    packagesKept $ handOver `inject` configured
  where
    tree = Debootstrap.RootTree Debootstrap.Stable rootfs (guestPackages flavour)
    built = Debootstrap.rootTree reportPrint debootstrapTrack tree
    bootable = Debootstrap.ensureVm9pBoot reportPrint bashTrack tree `inject` built
    named = Debootstrap.hostname rootfs (treeHostname flavour rootfs) `inject` bootable
    configured = case flavour of
        BouncerGuest -> named
        _ -> pinPostgresPort rootfs `inject` (defaultCluster rootfs `inject` named)
    handOver = User.chown reportPrint Debian.chown True owner (rootfs </> "etc/ssh")

bashTrack :: Track' (Binary.Binary "bash")
bashTrack = ignoreTrack

debootstrapTrack :: Track' (Binary.Binary "debootstrap")
debootstrapTrack = ignoreTrack

{- | The default cluster (@VERSION\/main@), made in a chroot when the
package's postinst did not make one.

The postinst makes it, as root and (since the owner's answer on PR #440)
rootless too, and this node then skips. It was added when a rootless build
left every server tree with no cluster: debootstrap cannot @mknod@ in a user
namespace and leaves @dev\/null@ a root-only regular file, so the
postinst's @initdb@ (run as @postgres@) failed on @\/dev\/null@ and the
package configured anyway. That is now fixed for every rootless build, in
'Salmon.Builtin.Nodes.Debian.RootlessTree.deviceBindScript' (the host's
devices bound into the tree before the builder runs); this node stays as
the repair of a tree that came out without a cluster all the same, and
relies on the tree's @\/dev\/null@ working (a root build's @mknod@, or that
bind). It runs 'defaultClusterScript', with debootstrap's own @LANG=C@ so
the cluster is the one the postinst makes.

'Success' once the tree has a cluster configuration ('clusterConfigs').
-}
defaultCluster :: FilePath -> Op
defaultCluster rootfs =
    op "postgres-vm-default-cluster" nodeps $ \actions ->
        actions
            { help = Text.pack ("makes the default cluster of the test tree " <> rootfs <> " if the package did not")
            , notes = ["the postinst makes the cluster; this repairs a tree whose postinst could not (no working /dev/null)"]
            , ref = mkRef "postgres-vm-default-cluster" rootfs
            , check = do
                confs <- clusterConfigs rootfs
                pure (if null confs then Failure "no cluster configuration in the tree" else Success)
            , up = void (Binary.execDetached (proc "bash" ["-c", defaultClusterScript rootfs]))
            }

{- | Runs @pg_createcluster -u postgres VERSION main@ in a chroot for the one
server version the tree has; refuses a tree with none or several. Binds
nothing: the devices are the rootless build's ('defaultCluster').
-}
defaultClusterScript :: FilePath -> String
defaultClusterScript rootfs =
    unlines
        [ "set -e"
        , "root=" <> Debootstrap.shellQuote rootfs
        , "set -- \"$root\"/usr/lib/postgresql/*/bin/initdb"
        , "if [ \"$#\" -ne 1 ] || [ ! -x \"$1\" ]; then echo \"expected one postgres server in $root, found: $*\" >&2; exit 1; fi"
        , "version=$(basename \"$(dirname \"$(dirname \"$1\")\")\")"
        , "chroot \"$root\" env -i PATH=/usr/sbin:/usr/bin:/sbin:/bin LANG=C pg_createcluster -u postgres \"$version\" main"
        ]

-- | The port every Postgres VM spec dials.
pinnedPort :: Int
pinnedPort = 5432

{- | Sets @port = 5432@ in every cluster configuration of the tree
(@etc\/postgresql\/VERSION\/CLUSTER\/postgresql.conf@).

'Success' once there is at least one and every one has an active @port@ line
saying 5432; 'up' rewrites the active lines ('pinPortLines') and fails when
the tree has no cluster at all (the package's postinst did not make one, and
nothing here should invent it).
-}
pinPostgresPort :: FilePath -> Op
pinPostgresPort rootfs =
    op "postgres-vm-port" nodeps $ \actions ->
        actions
            { help = Text.pack ("sets port = " <> show pinnedPort <> " in the clusters of the test tree " <> rootfs)
            , notes = ["the build shares the host's network, so the package's postinst may have picked another port"]
            , ref = mkRef "postgres-vm-port" rootfs
            , check = do
                confs <- clusterConfigs rootfs
                if null confs
                    then pure (Failure "no cluster configuration in the tree")
                    else do
                        ports <- mapM (fmap activePorts . Text.readFile) confs
                        pure $
                            if all (== [pinnedPort]) ports
                                then Success
                                else Failure ("cluster ports: " <> Text.pack (show (zip confs ports)))
            , up = do
                confs <- clusterConfigs rootfs
                if null confs
                    then fail ("no etc/postgresql/*/*/postgresql.conf under " <> rootfs <> ": the postgresql package made no cluster")
                    else forM_ confs $ \conf -> do
                        body <- Text.readFile conf
                        let body' = Text.unlines (pinPortLines pinnedPort (Text.lines body))
                        -- written in place: keeps the file's owner and mode
                        unless (body' == body) $ Text.writeFile conf body'
            }

-- | @etc\/postgresql\/*\/*\/postgresql.conf@ under the tree, those that exist.
clusterConfigs :: FilePath -> IO [FilePath]
clusterConfigs rootfs = do
    let base = rootfs </> "etc/postgresql"
    there <- doesDirectoryExist base
    if not there
        then pure []
        else do
            versions <- subdirs base
            clusters <- concat <$> mapM subdirs versions
            filterM doesFileExist (map (</> "postgresql.conf") clusters)
  where
    subdirs d = do
        names <- listDirectory d
        filterM doesDirectoryExist (map (d </>) names)

{- | Replaces every active @port@ setting with @port = N@; commented lines and
every other line are left as they are. A file with no active @port@ line
gets one appended (the server's default is 5432 too, but the check then has
a line to read).
-}
pinPortLines :: Int -> [Text] -> [Text]
pinPortLines n ls
    | any isPortLine ls = map (\l -> if isPortLine l then pinned else l) ls
    | otherwise = ls <> [pinned]
  where
    pinned = Text.pack ("port = " <> show n)

-- | The values of the active @port@ lines, in order.
activePorts :: Text -> [Int]
activePorts body = [p | l <- Text.lines body, isPortLine l, Just p <- [portOf l]]
  where
    portOf l =
        let v = Text.takeWhile isDigit (Text.stripStart (Text.drop 1 (Text.dropWhile (/= '=') l)))
         in if Text.null v then Nothing else Just (read (Text.unpack v))

-- | @port = …@ or @port=…@, not commented, leading blanks allowed; not @port_something@.
isPortLine :: Text -> Bool
isPortLine l =
    case Text.stripPrefix "port" (Text.stripStart l) of
        Just rest -> "=" `Text.isPrefixOf` Text.dropWhile isSpace rest
        Nothing -> False
