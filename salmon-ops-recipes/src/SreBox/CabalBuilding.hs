module SreBox.CabalBuilding where

import Data.Text (Text)
import qualified Data.Text as Text
import System.FilePath (takeFileName, (</>))

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Debian.Package (packagesKept, packagesKeptTracked)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Cabal as Cabal
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import qualified Salmon.Builtin.Nodes.Debian.Package as Debian
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Git as Git
import qualified Salmon.Builtin.Nodes.Rsync as Rsync
import qualified Salmon.Builtin.Nodes.Upx as Upx
import Salmon.Builtin.Nodes.RunAs (EnvPolicy, RunAs (..), absoluteCwd, cleanEnv, inheritCwd, inheritEnv)
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------
data Report
    = Upload !FilePath !Rsync.Report
    | Packing !Text !Upx.Report
    | CallCabal !CabalTarget !Cabal.Report
    | CallGit !CabalTarget !Git.Report
    deriving (Show)

isBuildSuccess :: Report -> Bool
isBuildSuccess r = case r of
    (CallCabal _ (Cabal.CabalBuild _ cmd)) ->
        Binary.isCommandSuccessful cmd
    (CallCabal _ (Cabal.CabalInstall _ cmd)) ->
        Binary.isCommandSuccessful cmd
    otherwise -> False

isReleaseSuccess :: Report -> Bool
isReleaseSuccess r = case r of
    (CallCabal _ (Cabal.CabalUpload Cabal.Public _ cmd)) ->
        Binary.isCommandSuccessful cmd
    otherwise -> False

-------------------------------------------------------------------------------

cabalBinUpload :: Reporter Report -> Tracked' FilePath -> Rsync.Remote -> Tracked' FilePath
cabalBinUpload r mkbin remote = packagesKeptTracked $
    mkbin `bindTracked` go
  where
    go localpath =
        Tracked (Track $ const $ upload localpath) (remotePath localpath)
    upload local = Rsync.sendFile (r' local) Debian.rsync (FS.PreExisting local) remote distpath
    r' local = contramap (Upload local) r
    distpath = "tmp/"
    remotePath local = distpath </> takeFileName local

microDNS :: Reporter Report -> BinaryDir -> Tracked' FilePath
microDNS r bindir = packagesKeptTracked $
    cabalRepoBuild
        r
        "microdns"
        bindir
        realNoop
        "microdns"
        "microdns"
        (Git.Remote "https://github.com/lucasdicioccio/microdns.git")
        "main"
        ""
        []

kitchenSink :: Reporter Report -> BinaryDir -> Tracked' FilePath
kitchenSink r bindir = packagesKeptTracked $
    cabalRepoBuild
        r
        "kitchensink"
        bindir
        realNoop
        "exe:kitchen-sink"
        "kitchen-sink"
        (Git.Remote "https://github.com/kitchensink-tech/kitchensink.git")
        "main"
        "hs"
        []

kitchenSink_dev :: Reporter Report -> Tracked' FilePath
kitchenSink_dev r = packagesKeptTracked $
    cabalRepoBuild
        r
        "kitchensink-dev"
        optBuildsBindir
        realNoop
        "exe:kitchen-sink"
        "kitchen-sink"
        (Git.Remote "/home/lucasdicioccio/code/opensource/kitchen-sink")
        "main"
        "hs"
        []

postgrest :: Reporter Report -> Tracked' FilePath
postgrest r = packagesKeptTracked $
    cabalRepoBuild
        r
        "postgrest"
        optBuildsBindir
        (Debian.deb $ Debian.Package "libpq-dev")
        "exe:postgrest"
        "postgrest"
        (Git.Remote "https://github.com/PostgREST/postgrest.git")
        "main"
        ""
        []

type CloneDir = Text
type CloneBase = FilePath -- the directory clones are made in
type BinaryDir = FilePath
type SDistDir = FilePath
type CabalTarget = Text
type SDistTarget = Text
type CabalBinaryName = Text -- may vary from target when exe: or lib:  are prepended
type SubDir = FilePath -- subdir where we can cabal build

optBuildsBindir :: BinaryDir
optBuildsBindir = "/opt/builds/bin"

-- builds a binary in a cabal repository
cabalRepoBuild ::
    Reporter Report ->
    CloneDir ->
    BinaryDir ->
    Op ->
    CabalTarget ->
    CabalBinaryName ->
    Git.Remote ->
    Git.BranchName ->
    SubDir ->
    Cabal.CabalFlags ->
    Tracked' FilePath
cabalRepoBuild r dirname bindir sysdeps target binname remote branch subdir flags = packagesKeptTracked $
    Tracked (Track $ const $ op `inject` sysdeps) binpath
  where
    op = FS.withFile (Git.repofile mkrepo repo subdir) $ \repopath -> upxpack `inject` localInstall repopath

    localInstall repopath = Cabal.install (contramap (CallCabal target) r) cabal flags (Cabal.Cabal repopath target) bindir
    binpath = bindir </> Text.unpack binname
    repo = Git.Repo "./git-repos/" dirname remote (Git.Branch branch)
    git = Binary.asSelf Debian.git
    cabal = Binary.asSelf (Track $ \_ -> noop "preinstalled")
    mkrepo = Track $ Git.repo (contramap (CallGit target) r) git
    upxpack = Upx.pack (contramap (Packing binname) r) Debian.upx binpath

-- builds a library in a cabal repository
cabalRepoOnlyBuild ::
    Reporter Report ->
    CloneDir ->
    BinaryDir ->
    Op ->
    CabalTarget ->
    Git.Remote ->
    Git.BranchName ->
    SubDir ->
    Cabal.CabalFlags ->
    Op
cabalRepoOnlyBuild r = cabalRepoOnlyBuildWith inheritEnv r RunAsSelf ignoreTrack "./git-repos/"

{- | 'cabalRepoOnlyBuild' with the clone and the build both run as the given
identity (say @'runAsUser' ('User' "builder")@), whose provisioning (the
account, the wrapper) is the 'Track'' 'RunAs', in a clean environment:
@'cleanEnv' [\"PATH\"]@, so the commands get salmon's @PATH@ and the
account's @HOME@, @USER@ and @LOGNAME@, and nothing else of salmon's
environment (a @CABAL_DIR@ naming root's store, @GIT_*@, @SSH_AUTH_SOCK@).
It is 'cabalRepoOnlyBuildWith' of that policy; pick another policy there
(say @'inheritEnv'@, what this did before the policy existed, or a
'cleanEnv' keeping @SSH_AUTH_SOCK@ for an ssh remote).

The policy applies to 'RunAsSelf' too: @cabalRepoOnlyBuildAs r RunAsSelf@
is 'cabalRepoOnlyBuild' in a clean environment, with the policy in the
clone's and the build's notes ('Binary.envPolicyNote'), no longer the same
graph.

The clone is made in 'CloneBase' (@\<base\>\/\<dirname\>@);
'cabalRepoOnlyBuild' passes @.\/git-repos\/@. Under another identity it must
be absolute ("Salmon.Builtin.Nodes.Git.relativeCloneDir" refuses a relative
one at @up@, nothing runs): the clone directory is created owned by that
account ("Salmon.Builtin.Nodes.Git.cloneDirs"), and the clone and
@cabal build@ run as that account under an 'absoluteCwd' 'CloneBase'
policy ("Salmon.Builtin.Nodes.RunAs.Cwd"; both nodes note
@working directory: \<base\>@): the clone starts in 'CloneBase', the build
in the clone, never in salmon's own working directory. What is still the
caller's: the account must be able to enter 'CloneBase' (a failure that
comes from it not being able to is reported as
"Salmon.Builtin.Nodes.RunAs.Cwd".'CwdUnreachable'), its @HOME@ must hold a
writable cabal store, and 'BinaryDir' is unused here (nothing is
installed).
-}
cabalRepoOnlyBuildAs ::
    Reporter Report ->
    RunAs ->
    Track' RunAs ->
    CloneBase ->
    CloneDir ->
    BinaryDir ->
    Op ->
    CabalTarget ->
    Git.Remote ->
    Git.BranchName ->
    SubDir ->
    Cabal.CabalFlags ->
    Op
cabalRepoOnlyBuildAs = cabalRepoOnlyBuildWith (cleanEnv ["PATH"])

{- | 'cabalRepoOnlyBuildAs' under any environment policy, for both the clone
and the build ("Salmon.Builtin.Nodes.RunAs.Env"). @'cabalRepoOnlyBuildWith'
'inheritEnv' r 'RunAsSelf' 'ignoreTrack' ".\/git-repos\/"@ is
'cabalRepoOnlyBuild'. The working-directory policy does not depend on the
environment policy: 'absoluteCwd' 'CloneBase' under another identity,
'inheritCwd' for 'RunAsSelf'.
-}
cabalRepoOnlyBuildWith ::
    EnvPolicy ->
    Reporter Report ->
    RunAs ->
    Track' RunAs ->
    CloneBase ->
    CloneDir ->
    BinaryDir ->
    Op ->
    CabalTarget ->
    Git.Remote ->
    Git.BranchName ->
    SubDir ->
    Cabal.CabalFlags ->
    Op
cabalRepoOnlyBuildWith pol r runAs provision base dirname _bindir sysdeps target remote branch subdir flags = packagesKept $
    op `inject` sysdeps
  where
    op = FS.withFile (Git.repofile mkrepo repo subdir) $ \repopath ->
        Cabal.build (contramap (CallCabal target) r) cabal flags (Cabal.Cabal repopath target)
    repo = Git.Repo base dirname remote (Git.Branch branch)
    git = Binary.InvokerWith Debian.git runAs provision pol cwd
    cabal = Binary.InvokerWith (Track $ \_ -> noop "preinstalled") runAs provision pol cwd
    cwd = case runAs of
        RunAsSelf -> inheritCwd
        _ -> absoluteCwd base
    mkrepo = Track $ Git.repo (contramap (CallGit target) r) git

type VersionString = Text

-- publishes a package on Hackage
publishHackage ::
    Reporter Report ->
    CloneDir ->
    SDistDir ->
    SDistTarget ->
    CabalTarget ->
    VersionString ->
    Git.Remote ->
    Git.BranchName ->
    SubDir ->
    Op
publishHackage r dirname sdistdir sdisttarget target version remote branch subdir = packagesKept $
    uploadOp
  where
    tgzOp = FS.withFile (Git.repofile mkrepo repo subdir) $ \repopath ->
        Cabal.sdist r' cabal (Cabal.Cabal repopath target) sdistdir
    r' = contramap (CallCabal target) r
    uploadOp = Cabal.upload r' cabal (Track $ const tgzOp) tgzpath
    repo = Git.Repo "./git-repos/" dirname remote (Git.Branch branch)
    git = Binary.asSelf Debian.git
    cabal = Binary.asSelf (Track $ \_ -> noop "preinstalled")
    mkrepo = Track $ Git.repo (contramap (CallGit target) r) git
    tgzpath = sdistdir </> tgzname
    tgzname = Text.unpack $ mconcat [sdisttarget, "-", version, ".tar.gz"]
