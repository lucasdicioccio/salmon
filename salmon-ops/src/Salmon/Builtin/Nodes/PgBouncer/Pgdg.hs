{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

{- | PgBouncer from PGDG's apt repository ("Salmon.Builtin.Nodes.Debian.Pgdg"),
for a machine whose distribution's PgBouncer is older than a configuration
needs: Debian bookworm ships 1.18 and Ubuntu 24.04 1.22, below
'PgBouncer.loadBalanceHostsMinVersion' (1.24.0); PGDG had 1.26.2 for both on
2026-12-20.

Opt-in: 'Salmon.Builtin.Nodes.Debian.OS.pgbouncer' (the distribution's
package) is unchanged, and nothing renders differently for a caller that
keeps it.

'pgbouncerVia' is an installer, i.e. what 'PgBouncer.setupUnit' and
'PgBouncer.versionAtLeast' take as @Track' (Binary "pgbouncer")@: one node
after the repository, whose @check@ is the installed version (no
@\/usr\/sbin\/pgbouncer@, or one older than wanted, is 'Failure') and whose
@up@ is

> apt-get install -y -q -o Dpkg::Options::=--force-confdef -o Dpkg::Options::=--force-confold pgbouncer

with @DEBIAN_FRONTEND=noninteractive@ and stdin detached. The same command
installs on a fresh machine and upgrades a machine where the distribution's
older PgBouncer is installed (which a 'Salmon.Builtin.Nodes.Debian.Package.deb'
node calls done, so it is not one). A candidate still below the wanted
version leaves it to 'PgBouncer.versionAtLeast' to refuse; this node does
not throw for it.

__Why not 'Salmon.Builtin.Nodes.Debian.Package.deb', and why
@--force-confold@.__ The package ships @\/etc\/pgbouncer\/pgbouncer.ini@ as
a conffile. Since feature @2ade0f8d@ 'PgBouncer.setupUnit' writes the ini
only after this node ('PgBouncer.configFilesAfter'), so a fresh install no
longer finds salmon's file there; it did before (observed on
@debian:bookworm@ with PGDG's 1.26.2: dpkg asked, read the detached stdin and
failed with "end of file on stdin at conffile prompt"). An /upgrade/ over a
file salmon wrote still asks (a machine running the distribution's older
PgBouncer under salmon's ini), hence the flag. @--force-confold@ keeps the
file on disk, i.e. salmon's, which is the one the unit runs on.

The upgrade replaces the binary under a running service; Debian's package
scripts restart @pgbouncer.service@, which is the unit 'PgBouncer.setupUnit'
writes (same name). @down@ does nothing: the package stays installed, as
under 'Salmon.Builtin.Nodes.Debian.Package.packagesKept' (the node is not a
'Salmon.Builtin.Nodes.Debian.Package.deb', so @batchPackages@ leaves it
alone too).
-}
module Salmon.Builtin.Nodes.PgBouncer.Pgdg (
    pgbouncerVia,
    pgbouncerFromPgdg,
    pgdgPgbouncerRepository,
    installArgs,
) where

import qualified Data.List.NonEmpty as NEList
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Environment (getEnvironment)
import System.Directory (doesFileExist)
import System.Process (CreateProcess (..), proc)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Debian.AptRepository (AptRepository (..))
import Salmon.Builtin.Nodes.Debian.Pgdg (pgdgOnly, pgdgSource)
import qualified Salmon.Builtin.Nodes.PgBouncer as PgBouncer
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..), run)
import Salmon.Reporter (silent)

-- | PGDG as @salmon-pgdg@, taking only @pgbouncer@ from it.
pgdgPgbouncerRepository :: AptRepository
pgdgPgbouncerRepository = pgdgOnly ("pgbouncer" NEList.:| [])

{- | PgBouncer from 'pgdgPgbouncerRepository', upgraded until it is
'PgBouncer.loadBalanceHostsMinVersion' or later.
-}
pgbouncerFromPgdg :: Track' (Binary "pgbouncer")
pgbouncerFromPgdg = pgbouncerVia pgdgPgbouncerRepository PgBouncer.loadBalanceHostsMinVersion

{- | PgBouncer from this repository (which must let @pgbouncer@ through its
pin), upgraded when the installed one is older than the given version.
-}
pgbouncerVia :: AptRepository -> (Int, Int, Int) -> Track' (Binary "pgbouncer")
pgbouncerVia repo wanted = Track $ \_ ->
    op "pgbouncer-from-repository" (deps [run (pgdgSource repo) ()]) $ \actions ->
        actions
            { help = "PgBouncer " <> showVersion wanted <> " or later from " <> repo.repoName
            , notes = ["repository: " <> repo.repoUris]
            , ref = mkRef "pgbouncer-from-repository" (repo.repoName, showVersion wanted)
            , check = either Failure (const Success) <$> installedAtLeast
            , up = do
                baseEnv <- getEnvironment
                Binary.untrackedExec (installCommand baseEnv) () "" silent
            , down = pure ()
            }
  where
    installedAtLeast :: IO (Either Text ())
    installedAtLeast = do
        present <- doesFileExist pgbouncerPath
        if not present
            then pure (Left ("not installed: " <> Text.pack pgbouncerPath))
            else do
                out <- Text.decodeUtf8Lenient <$> Binary.execDetached (proc pgbouncerPath ["--version"])
                pure $ case PgBouncer.parsePgBouncerVersion out of
                    Just v | v >= wanted -> Right ()
                    Just v -> Left ("PgBouncer " <> showVersion v <> " is installed")
                    Nothing -> Left ("pgbouncer --version did not say a version: " <> Text.strip (Text.takeWhile (/= '\n') out))

    showVersion (a, b, c) = Text.intercalate "." (map (Text.pack . show) [a, b, c])

pgbouncerPath :: FilePath
pgbouncerPath = "/usr/sbin/pgbouncer"

-- | The argv 'pgbouncerVia' runs (exposed for tests).
installArgs :: [String]
installArgs =
    [ "install", "-y", "-q"
    , "-o", "Dpkg::Options::=--force-confdef"
    , "-o", "Dpkg::Options::=--force-confold"
    , "pgbouncer"
    ]

installCommand :: [(String, String)] -> Binary.Command "apt-get" ()
installCommand baseEnv =
    Binary.Command $ \() -> (proc "apt-get" installArgs){env = Just (("DEBIAN_FRONTEND", "noninteractive") : baseEnv)}
