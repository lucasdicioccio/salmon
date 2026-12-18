-- todo:
-- --cabal-file configuration
-- --optimization and profile modes
module Salmon.Builtin.Nodes.Cabal where

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), Invoker, invokerRef, withInvoker)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Filesystem
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

import Data.Text (Text)
import qualified Data.Text as Text
import GHC.TypeLits (Symbol)

import System.FilePath (takeDirectory, (</>))
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (CreateProcess, cwd, proc)

-------------------------------------------------------------------------------
data Report
    = CabalBuild !Cabal !Binary.Report
    | CabalInstall !Cabal !Binary.Report
    | CabalTest !Cabal !Binary.Report
    | CabalSDist !Cabal !Binary.Report
    | CabalUpload !CandidateStatus !FilePath !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------
data Cabal = Cabal {cabalDir :: FilePath, cabalTarget :: Text}
    deriving (Eq, Ord, Show)

type CabalFlags = [Flag]

data Flag
    = AllowNewer

data CabalRun
    = Build CabalFlags Cabal
    | Test Cabal
    | Install CabalFlags Cabal FilePath
    | SDist Cabal FilePath
    | Upload CandidateStatus FilePath

data CandidateStatus
    = Candidate
    | Public
    deriving (Show, Ord, Eq)

build :: Reporter Report -> Invoker "cabal" -> CabalFlags -> Cabal -> Op
build r cabal flags c =
    withInvoker cabal cabalRun (Build flags c) $ \up ->
        op "cabal-build" nodeps $ \actions ->
            actions
                { help = "cabal builds a target"
                , ref = invokerRef cabal "cabal-build" (show c)
                , up = up r'
                }
  where
    r' = contramap (CabalBuild c) r

install :: Reporter Report -> Invoker "cabal" -> CabalFlags -> Cabal -> FilePath -> Op
install = installWith noOwnership

{- | 'install' whose install directory is declared with the given
'Ownership' ('ownedOutputDir'), for an invoker running as another identity
(pass 'Binary.invokerOwnership' of it), which could not write a directory
root made. 'noOwnership' is 'install' exactly: the plain 'dir' it always
declared, same @ref@, @help@, @notes@ and argv.

Opt-in on purpose: handing an install directory to the build account lets
that account replace what is in it, and something like @\/opt\/builds\/bin@
is then executed by root. What is already in the install directory is
re-owned to the account too ('ownedOutputDir'): pass an ownership only for a
directory that holds this account's outputs.
-}
installWith :: Ownership -> Reporter Report -> Invoker "cabal" -> CabalFlags -> Cabal -> FilePath -> Op
installWith ownership r cabal flags c installdir =
    withInvoker cabal cabalRun (Install flags c installdir) $ \up ->
        op "cabal-install" previous $ \actions ->
            actions
                { help = "cabal builds a target"
                , ref = invokerRef cabal "cabal-install" (show c)
                , up = up r'
                }
  where
    r' = contramap (CabalInstall c) r
    previous = deps [ownedOutputDir ownership (Directory installdir)]

test :: Reporter Report -> Invoker "cabal" -> CabalFlags -> Cabal -> FilePath -> Op
test r cabal flags c installdir =
    withInvoker cabal cabalRun (Test c) $ \up ->
        op "cabal-test" previous $ \actions ->
            actions
                { help = "cabal tests a target"
                , ref = invokerRef cabal "cabal-test" (show c)
                , up = up r'
                }
  where
    r' = contramap (CabalTest c) r
    previous = deps [dir (Directory installdir)]

sdist :: Reporter Report -> Invoker "cabal" -> Cabal -> FilePath -> Op
sdist = sdistWith noOwnership

{- | 'sdist' whose output directory is declared with the given 'Ownership'
('ownedOutputDir'), as 'installWith'. 'noOwnership' is 'sdist' exactly.
-}
sdistWith :: Ownership -> Reporter Report -> Invoker "cabal" -> Cabal -> FilePath -> Op
sdistWith ownership r cabal c dirpath =
    withInvoker cabal cabalRun (SDist c dirpath) $ \up ->
        op "cabal-sdist" (deps [enclosingdir]) $ \actions ->
            actions
                { help = "cabal sdist a package"
                , ref = invokerRef cabal "cabal-sdist" (dirpath, c.cabalTarget)
                , up = up r'
                }
  where
    r' = contramap (CabalSDist c) r
    enclosingdir :: Op
    enclosingdir = ownedOutputDir ownership (Directory dirpath)

upload :: Reporter Report -> Invoker "cabal" -> Track' FilePath -> FilePath -> Op
upload r cabal mkTarfile path =
    withInvoker cabal cabalRun (Upload Candidate path) $ \up ->
        op "cabal-upload" (deps [run mkTarfile path]) $ \actions ->
            actions
                { help = "cabal uploads a package"
                , ref = invokerRef cabal "cabal-upload" path
                , up = up r'
                }
  where
    r' = contramap (CabalUpload Candidate path) r

publish :: Reporter Report -> Invoker "cabal" -> Track' FilePath -> FilePath -> Op
publish r cabal mkTarfile path =
    withInvoker cabal cabalRun (Upload Public path) $ \up ->
        op "cabal-publishes" (deps [run mkTarfile path]) $ \actions ->
            actions
                { help = "cabal publishes a package"
                , ref = invokerRef cabal "cabal-publish" path
                , up = up r'
                }
  where
    r' = contramap (CabalUpload Public path) r

cabalRun :: Command "cabal" CabalRun
cabalRun = Command $ go
  where
    go (Build flags c) = (proc "cabal" (["build", Text.unpack c.cabalTarget] <> (extraArgs flags))){cwd = Just c.cabalDir}
    go (Test c) = (proc "cabal" ["test", Text.unpack c.cabalTarget]){cwd = Just c.cabalDir}
    go (Install flags c dir) = (proc "cabal" (["install", "--install-method=copy", "--overwrite-policy=always", "--installdir=" <> dir, Text.unpack c.cabalTarget] <> (extraArgs flags))){cwd = Just c.cabalDir}
    go (SDist c path) = (proc "cabal" ["sdist", "--output-directory=" <> path, Text.unpack c.cabalTarget]){cwd = Just c.cabalDir}
    go (Upload Candidate path) = (proc "cabal" ["upload", path])
    go (Upload Public path) = (proc "cabal" ["upload", "--publish", path])

    extraArgs :: CabalFlags -> [String]
    extraArgs xs = fmap extraArg xs

    extraArg :: Flag -> String
    extraArg AllowNewer = "--allow-newer"

data Instructions (s :: Symbol)
    = Instructions
    { installed_name :: Text
    , instructions_invoker :: Invoker "cabal"
    , instructions_cabal :: Cabal
    , instructions_cabal_flags :: CabalFlags
    , instructions_installdir :: FilePath
    , instructions_installdir_ownership :: Ownership
    -- ^ how 'installed' declares 'instructions_installdir' ('installWith'):
    -- 'noOwnership' (what 'instructions' sets) is the plain 'install', same
    -- @ref@, @help@ and @notes@ as before this field existed.
    }

{- | 'Instructions' with 'noOwnership': what an 'Instructions' always was.
Set 'instructions_installdir_ownership' (e.g. to 'Binary.invokerOwnership'
of the invoker) to have the install directory handed to the account.
-}
instructions :: Text -> Invoker "cabal" -> Cabal -> CabalFlags -> FilePath -> Instructions s
instructions name invoker c flags installdir =
    Instructions
        { installed_name = name
        , instructions_invoker = invoker
        , instructions_cabal = c
        , instructions_cabal_flags = flags
        , instructions_installdir = installdir
        , instructions_installdir_ownership = noOwnership
        }

data Installed (s :: Symbol)
    = Installed
    { installation_path :: FilePath
    }

installed :: Reporter Report -> Instructions a -> Tracked' (Installed a)
installed r instr =
    Tracked (Track $ const op) obj
  where
    op =
        installWith
            instr.instructions_installdir_ownership
            r
            instr.instructions_invoker
            instr.instructions_cabal_flags
            instr.instructions_cabal
            instr.instructions_installdir
    installPath = instr.instructions_installdir </> Text.unpack instr.installed_name
    obj = Installed installPath
