{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The root filesystems of the three-VM Patroni harness
(@specs\/pg-patroni.md@, "Disaster scenarios").

The guests have no network past boot, so every package a scenario needs is
baked in here: @postgresql@, @patroni@, @etcd-server@ and @haproxy@ on all
three machines (a scenario decides which member runs which), plus
@python3-etcd@ (Debian's @patroni@ does not depend on it, and without it
Patroni has no etcd implementation at all) and @pgbackrest@ for the archive
scenarios, and @pgbouncer@, @rsync@ and @nginx@ for the control-plane scenario
("Test.PatroniControlPlaneVmsSpec": @salmon-control-plane@ copies itself
over with rsync, puts PgBouncer in front and nginx on its load balancer). It is the
same shape as @salmon-toy-qemu-pg-ha prereqs@ -- 'Debootstrap.rootTree' plus
'Debootstrap.ensureVm9pBoot' -- and is the only part that needs root:

> t=$(cabal list-bin salmon-patroni-rootfs)
> sudo $t config prereqs | sudo $t run up

Without root, one tree at a time under @salmon-qemu-rootless-rootfs@
(@--guest N@ builds only @patroni-N@; @--owner@ names who owns @\/etc\/ssh@,
since root of a user namespace has no @SUDO_USER@):

> R=$HOME/salmon-test-vms; mkdir -p $R/patroni-1
> $(cabal list-bin salmon-qemu-rootless-rootfs) build $R/patroni-1/root -- \
>     sh -c "$t config prereqs --root $R --guest 1 --owner $USER | $t run up"

and the same for 2 and 3, then run the specs with @SALMON_TEST_VMS_ROOT=$R@.

The rootfses land where "Test.PatroniVms" looks for them
(@\/var\/lib\/salmon-test-vms\/patroni-{1,2,3}\/root@). The test harness
writes each guest's SSH trust into its rootfs at boot, so the only other
thing provisioned here is that each guest's @\/etc\/ssh@ belongs to whoever
runs the tests.
-}
module PatroniRootfs (main) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Options.Applicative (auto, command, execParser, fullDesc, header, helper, info, long, many, optional, option, progDesc, strOption, subparser, value, (<**>))
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Posix.User (getEffectiveUserName)

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Debian.Package (packagesKeptTrack)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Debian.Debootstrap as Debootstrap
import Salmon.Builtin.Nodes.Debian.Package (Package (..))
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)

main :: IO ()
main = do
    let desc =
            fullDesc
                <> progDesc "Root filesystems for the three-VM Patroni test harness"
                <> header "salmon-patroni-rootfs"
    cmd <- execParser (info parseRecord desc)
    CLI.execCommandOrSeed reportPrint configure program cmd

-- | The root, the guests to build (none: all three), and who owns @\/etc\/ssh@ (none: 'unprivilegedUser').
data Seed = SeedPrereqs FilePath [Int] (Maybe Text)

instance ParseRecord Seed where
    parseRecord = combo <**> helper
      where
        combo =
            subparser $
                command "prereqs" (info (SeedPrereqs <$> rootOpt <*> many guestOpt <*> optional ownerOpt) (progDesc "the three root filesystems -- needs root, or root of a user namespace"))
        rootOpt = strOption (long "root" <> Opt.help "where the guests' root filesystems live" <> value defaultRoot)
        guestOpt = option auto (long "guest" <> Opt.help "build only patroni-N (repeatable; default all three)")
        ownerOpt = strOption (long "owner" <> Opt.help "who runs the tests and so owns each guest's /etc/ssh (default: SUDO_USER, else the current user if not root)")

data Spec = Prereqs
    { specRoot :: FilePath
    , specOwner :: Text
    -- ^ who runs the tests afterwards, and so must own each guest's @\/etc\/ssh@
    , specGuests :: Maybe [Int]
    -- ^ which of 'guests' to build; absent: all of them
    }
    deriving (Generic)

instance FromJSON Spec
instance ToJSON Spec

-- | Where "Test.PatroniVms" expects to find them.
defaultRoot :: FilePath
defaultRoot = "/var/lib/salmon-test-vms"

-- | One rootfs per guest. Named by number, not role: which member leads is Patroni's business.
guests :: [Int]
guests = [1, 2, 3]

rootfsOf :: FilePath -> Int -> FilePath
rootfsOf root n = root </> ("patroni-" <> show n) </> "root"

-- | What every guest carries; the guests cannot install anything after boot.
patroniPackages :: Debootstrap.Includes
patroniPackages =
    Debootstrap.vmEssentials
        <> map Package ["postgresql", "sudo", "patroni", "python3-etcd", "pgbackrest", "etcd-server", "etcd-client", "haproxy", "pgbouncer", "rsync", "nginx"]

configure :: Configure IO Seed Spec
configure = Configure $ \(SeedPrereqs root only owner) -> do
    case filter (`notElem` guests) only of
        [] -> pure ()
        bad -> fail ("no such guest: " <> show bad <> " (the harness has " <> show guests <> ")")
    o <- maybe unprivilegedUser pure owner
    pure (Prereqs root o (if null only then Nothing else Just only))

-- | The user who typed @sudo@, since real root has nobody to hand the rootfs to.
unprivilegedUser :: IO Text
unprivilegedUser = do
    sudoUser <- lookupEnv "SUDO_USER"
    case sudoUser of
        Just u | not (null u) -> pure (Text.pack u)
        _ -> do
            me <- getEffectiveUserName
            if me == "root"
                then fail "run `prereqs` with sudo, or pass --owner USER (or SUDO_USER): somebody unprivileged has to own /etc/ssh afterwards"
                else pure (Text.pack me)

program :: Track' Spec
program = packagesKeptTrack $ Track $ \(Prereqs root owner only) ->
    op "patroni-prereqs" (deps (map (rootfsFor root owner) (maybe guests (\ns -> filter (`elem` ns) guests) only))) $ \actions ->
        actions
            { help = "root filesystems for the Patroni harness's guests"
            , notes = ["owned afterwards by " <> owner]
            , ref = mkRef "patroni-prereqs" root
            }

rootfsFor :: FilePath -> Text -> Int -> Op
rootfsFor root owner n =
    handOver `inject` (named `inject` bootable)
  where
    tree = Debootstrap.RootTree Debootstrap.Stable (rootfsOf root n) patroniPackages
    bootable =
        Debootstrap.ensureVm9pBoot reportPrint bashTrack tree
            `inject` Debootstrap.rootTree reportPrint debootstrapTrack tree
    handOver = FS.ownedFile (FS.FileOwnership (rootfsOf root n </> "etc/ssh") (Just owner) Nothing 0o755)
    -- patroni-N, not the build host's name (debootstrap copies its /etc/hostname)
    named = Debootstrap.hostname (rootfsOf root n) (Text.pack ("patroni-" <> show n))

bashTrack :: Track' (Binary.Binary "bash")
bashTrack = ignoreTrack

debootstrapTrack :: Track' (Binary.Binary "debootstrap")
debootstrapTrack = ignoreTrack
