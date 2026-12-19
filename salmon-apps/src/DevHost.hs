{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What a development host needs to run this repository's test layers,
installed by one root-run binary.

The test suite skips loudly whatever it cannot run, so a host missing a tool
passes with holes in it. This is the list of those tools, read off the code
rather than remembered, and the one-time privileged steps that let the
qemu tier run unprivileged afterwards:

* __Layer 3, qemu VMs__ ("Test.Harness"'s @withVm@\/@withVmAt@,
  "Test.PostgresVms", "Test.QemuSmokeSpec", "Test.DebootstrapSpec", the
  WireGuard mesh VM spec): @qemu-system-x86@ (@qemu-system-x86_64@, the
  @Qemu.setup@ unit), @debootstrap@ and @debian-archive-keyring@ (every
  rootfs is a 'Debootstrap.Stable', i.e. Debian, tree; on an Ubuntu host
  debootstrap verifies Debian's Release file only with that keyring),
  @libcap2-bin@ (@capsh@ runs every @ip@ of "Salmon.Builtin.Nodes.LinuxBridge";
  @getcap@ is what @hasVmPrivileges@ asks), @iproute2@ (@ip@), and
  @openssh-client@ (@ssh@\/@scp@\/@ssh-keygen@: @sshToVm@, @scpToVm@,
  @ensureVmSshAccess@).
* __The one-time grants__ @hasVmPrivileges@ looks for, as
  @salmon-qemu-host-setup-fixture@ makes them: @cap_net_admin@ on @capsh@
  and @cap_dac_override,cap_chown,cap_fowner@ on @qemu-system-x86_64@.
  Note what the first one means: /any/ local user can then raise
  @CAP_NET_ADMIN@ through @capsh@. That is the tier's documented design
  (@specs\/qemu-test-vms-progress.md@ §0.2), on a single-user dev host.
* __The smoke rootfs__ "Test.QemuSmokeSpec" boots, built by the same three
  nodes as @salmon-qemu-smoke-rootfs-fixture@ (so the same refs), unless
  @--without-rootfs@. Only that one: the Postgres and WireGuard guests also
  run a fixture binary built on the host, which is the glibc question below.
* __Layer 2__ and the host tools tests shell out to: rootless @podman@ with
  @uidmap@ and @passt@ (its default rootless network; both only
  /recommended/ by Ubuntu's podman), @bubblewrap@, @openssl@,
  @postgresql-client@ (@psql@), @curl@, @rsync@, @systemd@
  (@systemd-analyze@, @systemctl@) and @nodejs@ (@node@, the UI checks).

Not installed, on purpose: @plakar@ (one test wants it; no Debian or Ubuntu
package), and @qemu-utils@\/@ovmf@\/@cloud-image-utils@\/@genisoimage@:
nothing in the code uses them, since guests boot @-kernel@\/@-initrd@ over a
9p root with no disk image and no cloud-init.

Not addressed here: __guest fixtures and glibc__. A fixture binary built on
this host links against its glibc (2.43 on Ubuntu 26.04) and does not load
on a Debian stable guest (2.41). @salmon-guest-fixtures@ ("GuestFixtures")
builds them in a Debian container instead; @resources\/module-notes.md@
("DevHost") has the options and what was chosen.

Every package node is a 'Package.deb' with its @dpkg-query@ check, so a
second @run up@ installs nothing; the grants have their @getcap@ check and
the rootfs nodes theirs. The whole graph is under 'Package.packagesKept':
@run down@ removes no package (they are the machine's, and were often there
before), it only takes the two grants back.

> t=$(cabal list-bin salmon-dev-host)
> $t config prereqs > dev-host.json     # unprivileged: names the user to hand etc/ssh to
> $t run tree < dev-host.json           # unprivileged: what it will do
> sudo $t run up < dev-host.json
-}
module DevHost (
    main,
    Seed (..),
    Spec (..),
    Purpose (..),
    configure,
    program,
    defaultSpec,
    hostPackages,
    capshPath,
    qemuPath,
    capshCapabilities,
    qemuCapabilities,
    smokeRootfsOf,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Options.Applicative (command, execParser, fullDesc, header, helper, info, long, metavar, optional, progDesc, strOption, subparser, switch, value, (<**>))
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Posix.User (getEffectiveUserName)

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Capabilities as Capabilities
import qualified Salmon.Builtin.Nodes.Debian.Debootstrap as Debootstrap
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (Package (..), deb, packagesKept)
import qualified Salmon.Builtin.Nodes.User as User
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (reportPrint)

main :: IO ()
main = do
    let desc =
            fullDesc
                <> progDesc "Installs what this repository's test layers need on a development host (run up as root)"
                <> header "salmon-dev-host"
    cmd <- execParser (info parseRecord desc)
    CLI.execCommandOrSeed reportPrint configure program cmd

-------------------------------------------------------------------------------

data Seed = SeedPrereqs
    { seedRoot :: FilePath
    , seedUser :: Maybe Text
    , seedWithoutRootfs :: Bool
    }

instance ParseRecord Seed where
    parseRecord = combo <**> helper
      where
        combo =
            subparser $
                command "prereqs" (info prereqs (progDesc "packages, capability grants and the smoke rootfs -- run up needs root"))
        prereqs =
            SeedPrereqs
                <$> strOption (long "root" <> metavar "DIR" <> Opt.help "where the test guests' root filesystems live" <> value defaultRoot)
                <*> optional (strOption (long "user" <> metavar "USER" <> Opt.help "who runs the tests (default: SUDO_USER, else whoever runs config)"))
                <*> switch (long "without-rootfs" <> Opt.help "do not debootstrap the smoke rootfs (a few hundred MB from deb.debian.org)")

data Spec = Prereqs
    { specUser :: Text
    -- ^ who runs the tests afterwards, and so must own the smoke guest's @\/etc\/ssh@
    , specRoot :: FilePath
    , specSmokeRootfs :: Bool
    }
    deriving (Eq, Show, Generic)

instance FromJSON Spec
instance ToJSON Spec

-- | Where "Test.Harness" and "Test.PostgresVms" look for rootfses.
defaultRoot :: FilePath
defaultRoot = "/var/lib/salmon-test-vms"

defaultSpec :: Text -> Spec
defaultSpec user = Prereqs{specUser = user, specRoot = defaultRoot, specSmokeRootfs = True}

-- | Where "Test.QemuSmokeSpec" boots from.
smokeRootfsOf :: FilePath -> FilePath
smokeRootfsOf root = root </> "smoke" </> "root"

configure :: Configure IO Seed Spec
configure = Configure $ \seed -> do
    user <- maybe unprivilegedUser pure seed.seedUser
    pure Prereqs{specUser = user, specRoot = seed.seedRoot, specSmokeRootfs = not seed.seedWithoutRootfs}

-- | The user who typed @sudo@, since real root has nobody to hand anything to.
unprivilegedUser :: IO Text
unprivilegedUser = do
    sudoUser <- lookupEnv "SUDO_USER"
    case sudoUser of
        Just u | not (null u) -> pure (Text.pack u)
        _ -> do
            me <- getEffectiveUserName
            if me == "root"
                then fail "run `config` as the user who runs the tests, or pass --user"
                else pure (Text.pack me)

-------------------------------------------------------------------------------

-- | Which part of the suite a package is for.
data Purpose
    = -- | qemu guests: "Test.Harness"'s Layer 3 and its specs
      Layer3
    | -- | rootless containers and the host tools tests shell out to
      Layer2
    deriving (Eq, Ord, Show, Enum, Bounded)

{- | Every package, with what in the code wants it. The 'Text' is the reason,
carried on the group node's @notes@ (which @run serve@'s @\/dag@ and UI show;
@run tree@ prints only each node's @help@).
-}
hostPackages :: Purpose -> [(Package, Text)]
hostPackages Layer3 =
    [ (Package "qemu-system-x86", "qemu-system-x86_64: Qemu.setup, Test.Harness.withVmAt, requirePgVmPrereqs")
    , (Package "debootstrap", "Debootstrap.rootTree: the guests' rootfses, Test.DebootstrapSpec")
    , (Package "debian-archive-keyring", "debootstrap of Debian `stable` (Debootstrap.Stable) checks the Release file with it")
    , (Package "libcap2-bin", "capsh (LinuxBridge.ipLinkCommand), getcap (Test.Harness.hasVmPrivileges), setcap")
    , (Package "iproute2", "ip: LinuxBridge bridge and tap devices")
    , (Package "openssh-client", "ssh, scp, ssh-keygen: sshToVm, scpToVm, ensureVmSshAccess")
    ]
hostPackages Layer2 =
    [ (Package "podman", "podmanTrack/withContainer, and /usr/libexec/podman/quadlet (Test.QuadletSpec)")
    , (Package "uidmap", "newuidmap/newgidmap for rootless podman (only recommended by podman)")
    , (Package "passt", "pasta, rootless podman's default network (only recommended by podman)")
    , (Package "bubblewrap", "bwrap: Test.BwrapSpec")
    , (Package "openssl", "openssl: the TLS and certificate specs")
    , (Package "postgresql-client", "psql: Test.PostgresUserSpec, Test.PostgresRemoteSpec")
    , (Package "curl", "curl: the HTTP specs")
    , (Package "rsync", "rsync: Test.RsyncSpec")
    , (Package "systemd", "systemctl, systemd-analyze: Test.SystemdJobSpec, Test.QuadletSpec")
    , (Package "nodejs", "node: Test.UiTailTemplateSpec, Test.BuiltinCardsSpec")
    ]

{- | Where the two granted binaries are, on a merged-/usr Debian or Ubuntu.
Fixed rather than looked up: @qemu-system-x86_64@ does not exist yet when
@config@ runs, and @setcap@ needs the real file, not a symlink (both are
real files at these paths).
-}
capshPath, qemuPath :: FilePath
capshPath = "/usr/sbin/capsh"
qemuPath = "/usr/bin/qemu-system-x86_64"

-- | As @salmon-qemu-host-setup-fixture@ grants them; see "Test.Harness"'s @hasVmPrivileges@.
capshCapabilities, qemuCapabilities :: [Capabilities.Capability]
capshCapabilities = ["cap_net_admin"]
qemuCapabilities = ["cap_dac_override", "cap_chown", "cap_fowner"]

-------------------------------------------------------------------------------

program :: Track' Spec
program = Track $ \spec ->
    packagesKept $
        op "dev-host" (deps ([layer Layer3, layer Layer2, grants] <> [smokeRootfs spec | spec.specSmokeRootfs])) $ \actions ->
            actions
                { help = "what this repository's test layers need on a development host"
                , notes =
                    [ "tests run as " <> spec.specUser
                    , "run down removes no package; it takes the capability grants back"
                    ]
                , ref = mkRef "dev-host" spec.specRoot
                }

layer :: Purpose -> Op
layer purpose =
    op "dev-host-packages" (deps [deb pkg | (pkg, _) <- hostPackages purpose]) $ \actions ->
        actions
            { help = case purpose of
                Layer3 -> "packages for Layer 3 (qemu guests)"
                Layer2 -> "packages for Layer 2 (rootless podman) and the host tools tests run"
            , notes = [pkg.pkgName <> ": " <> why | (pkg, why) <- hostPackages purpose]
            , ref = mkRef "dev-host-packages" (Text.pack (show purpose))
            }

grants :: Op
grants =
    op "dev-host-grants" (deps [capsh, qemu]) $ \actions ->
        actions
            { help = "capabilities that let the qemu tier run without root (any local user can then raise cap_net_admin through capsh)"
            , notes =
                [ "any local user can raise cap_net_admin through " <> Text.pack capshPath <> " afterwards"
                , "an upgrade of qemu-system-x86 or libcap2-bin drops a grant; run up again to restore it"
                ]
            , ref = mkRef "dev-host-grants" ()
            }
  where
    capsh = Capabilities.grantCapabilities reportPrint Debian.setcap capshPath capshCapabilities `inject` deb (Package "libcap2-bin")
    qemu = Capabilities.grantCapabilities reportPrint Debian.setcap qemuPath qemuCapabilities `inject` deb (Package "qemu-system-x86")

-- | 'Debootstrap.smokeGuestPackages' over 9p, @etc\/ssh@ handed over: @salmon-qemu-smoke-rootfs-fixture@'s graph.
smokeRootfs :: Spec -> Op
smokeRootfs spec =
    handOver `inject` bootable
  where
    rootfs = smokeRootfsOf spec.specRoot
    owner = User.Owner (User.User spec.specUser) (User.Group spec.specUser)
    tree = Debootstrap.RootTree Debootstrap.Stable rootfs Debootstrap.smokeGuestPackages
    bootable =
        Debootstrap.ensureVm9pBoot reportPrint bashTrack tree
            `inject` (Debootstrap.rootTree reportPrint Debian.debootstrap tree `inject` deb (Package "debian-archive-keyring"))
    handOver = User.chown reportPrint Debian.chown True owner (rootfs </> "etc/ssh")

bashTrack :: Track' (Binary.Binary "bash")
bashTrack = ignoreTrack
