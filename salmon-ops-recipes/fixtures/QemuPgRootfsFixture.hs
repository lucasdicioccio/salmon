{- | The Postgres trees of the Layer 3 qemu tier, one command each
("SreBox.PostgresVmRootfs" is the graph).

> salmon-qemu-pg-rootfs-fixture FLAVOUR USER TREE

@FLAVOUR@ is @postgres@ (for @pg-primary@, @pg-standby@, @pg-template@),
@pg-backup@ or @pg-bouncer@; @USER@ is who runs the tests and so owns the
tree's @etc\/ssh@; @TREE@ is @BASE\/NAME\/root@, where @BASE@ is
@\/var\/lib\/salmon-test-vms@ or the specs' @SALMON_TEST_VMS_ROOT@.

As root:

> sudo $(cabal list-bin salmon-qemu-pg-rootfs-fixture) postgres "$USER" /var/lib/salmon-test-vms/pg-primary/root

Without root, under @salmon-qemu-rootless-rootfs@ (root of a user namespace,
then one boot that maps the owners back):

> R=$HOME/salmon-test-vms; mkdir -p $R/pg-primary
> $(cabal list-bin salmon-qemu-rootless-rootfs) build $R/pg-primary/root -- \
>     $(cabal list-bin salmon-qemu-pg-rootfs-fixture) postgres "$USER" $R/pg-primary/root

Idempotent: a tree that is there is not debootstrapped again (say so on
stderr); the port and the @etc\/ssh@ owner are set again if they drifted.
-}
module Main (main) where

import Control.Monad (unless, when)
import Control.Monad.Identity (runIdentity)
import Data.List (intercalate)
import qualified Data.Text as Text
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (die, exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

import Salmon.Actions.UpDown (upTree)
-- the fields in scope, for upTree's HasField "ref"
import Salmon.Builtin.Extension (Extension (..))
import qualified Salmon.Builtin.Nodes.User as User
import Salmon.Reporter (reportPrint)
import qualified SreBox.PostgresVmRootfs as Rootfs

main :: IO ()
main = do
    args <- getArgs
    case args of
        [flavour, user, rootfs] | Just f <- Rootfs.parseFlavour flavour -> build f user rootfs
        _ -> die usage
  where
    build flavour user rootfs = do
        existing <- doesFileExist (rootfs </> "etc/issue")
        when existing $
            hPutStrLn stderr $
                "note: a tree already exists at "
                    <> rootfs
                    <> " and is not debootstrapped again; move it aside first to rebuild it from nothing"
        let owner = User.Owner (User.User (Text.pack user)) (User.Group (Text.pack user))
        ok <- upTree reportPrint (pure . runIdentity) (Rootfs.postgresVmRootfs flavour owner rootfs)
        unless ok exitFailure
    usage =
        unlines $
            "usage: salmon-qemu-pg-rootfs-fixture FLAVOUR UNPRIVILEGED-USER ROOTFS-PATH"
                : [ "  " <> Rootfs.flavourName f <> ": for " <> intercalate ", " (Rootfs.servedTrees f)
                  | f <- Rootfs.flavours
                  ]
