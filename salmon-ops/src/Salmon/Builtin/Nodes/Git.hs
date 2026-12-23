module Salmon.Builtin.Nodes.Git where

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), Invoker (..), invokerRef, withInvoker)
import Salmon.Builtin.Nodes.RunAs.Core (Mechanism (..), RunAs (..), describeRunAs)
import Salmon.Builtin.Nodes.RunAs.Cwd (CwdPolicy (..))
import Salmon.Builtin.Nodes.User.Identity (Group (..), User (..))
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Filesystem
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

import Control.Exception (Exception, throwIO)
import Control.Monad (void)
import qualified Data.ByteString.Char8 as ByteString
import Data.Text (Text)
import qualified Data.Text as Text

import System.Directory (doesDirectoryExist)
import System.FilePath (isAbsolute, makeRelative, (</>))
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (CreateProcess (..), proc)

-------------------------------------------------------------------------------
data Report
    = CloneRepo !Repo !Binary.Report
    | PullRepo !Repo !Binary.Report
    | AddFileChanges !Repo !([FilePath]) !Binary.Report
    | ApplyTag !TagName !Repo !Binary.Report
    | SkippedApplyingTag !String !TagName !Repo
    | ApplyCommit !Headline !Repo !Binary.Report
    | PushRepo !Repo !Remote !Binary.Report
    | DefineRemote !Repo !RemoteName !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------
newtype Remote = Remote {getRemote :: Text}
    deriving (Eq, Ord, Show)

type BranchName = Text

newtype Branch = Branch {getBranch :: BranchName}
    deriving (Eq, Ord, Show)

data Repo = Repo {repoClonedir :: FilePath, repoLocalName :: Text, repoRemote :: Remote, repoBranch :: Branch}
    deriving (Eq, Ord, Show)

clonedir :: Repo -> FilePath
clonedir r = r.repoClonedir </> Text.unpack r.repoLocalName

{- | @git clone@ fails outright if its destination already exists and is
non-empty — unlike the rest of the tree's builtins, it has no "set" verb of
its own to lean on. So a plain @clone >> pull@ 'up' is only idempotent on
the very first run: every run afterwards re-attempts the clone into an
already-populated directory and fails, despite the "force sync" this node's
help text promises. Skipping the clone once a @.git@ subdir is already
there — and always still pulling — is what actually delivers that.
-}
cloneThenPull :: FilePath -> IO () -> IO () -> IO ()
cloneThenPull path doClone doPull = do
    alreadyCloned <- doesDirectoryExist (path </> ".git")
    if alreadyCloned then pure () else doClone
    doPull

{- | The directories a clone stands on: the enclosing directory ('dir', as
always), and, when the invoker is another identity, the clone directory
itself, created owned by that account ('ownedOutputDir'), since @git clone@
run as an account that cannot write the enclosing directory could not
create it. Only the clone directory is given away, never the enclosing one,
which may be shared (or be something like @\/opt@). It waits for the
invoker's 'invoker_identity', which may create the account. For 'RunAsSelf' this is
exactly the one directory a 'repo' always declared.

An existing clone with entries of another owner (a clone moved from self to
an account) is re-owned to the account, never following a symlink out of
it: see 'ownedOutputDir'.
-}
cloneDirs :: Invoker "git" -> Repo -> [Op]
cloneDirs git repository =
    case git.invoker_runAs of
        RunAsSelf -> [enclosingdir]
        RunAsUser m u -> [ownedOutputDir (runAsOwnership m u) (Directory (clonedir repository)) `inject` enclosingdir `inject` run git.invoker_identity (RunAsUser m u)]
  where
    enclosingdir :: Op
    enclosingdir = dir (Directory repository.repoClonedir)

-- | 'Binary.runAsOwnership' of an account.
runAsOwnership :: Mechanism -> User -> Ownership
runAsOwnership m u = Binary.runAsOwnership (RunAsUser m u)

{- | Why a clone directory is refused under this invoker, if it is: a
relative 'repoClonedir' is accepted only under the plain self invoker
('RunAsSelf' and 'InheritCwd'), where it means what it always meant (under
salmon's own working directory, for the @git@ child and for the in-process
nodes alike). Under another identity it asks the account to enter salmon's
working directory; under an 'AbsoluteCwd' policy the @git@ child would
resolve it under the policy's directory while 'cloneDirs' and the
@.git@ check resolve it under salmon's. Pure; 'repo' and 'repoFull' throw it
at @up@, before any process starts.
-}
relativeCloneDir :: Invoker "git" -> Repo -> Maybe RelativeCloneDir
relativeCloneDir git repository
    | isAbsolute repository.repoClonedir = Nothing
    | git.invoker_runAs == RunAsSelf && git.invoker_cwd == InheritCwd = Nothing
    | otherwise = Just (RelativeCloneDir repository.repoClonedir git.invoker_runAs git.invoker_cwd)

-- | A relative clone directory under an invoker where it is ambiguous; see 'relativeCloneDir'.
data RelativeCloneDir = RelativeCloneDir FilePath RunAs CwdPolicy
    deriving (Eq)

instance Show RelativeCloneDir where
    show (RelativeCloneDir d r pol) =
        mconcat
            [ "refusing to clone into the relative directory "
            , show d
            , case r of
                RunAsSelf -> ""
                _ -> " as " <> Text.unpack (describeRunAs r)
            , case pol of
                InheritCwd -> ""
                AbsoluteCwd base -> " with working directory " <> base
            , ", nothing ran: salmon resolves it against its own working directory"
            , case (r, pol) of
                (_, AbsoluteCwd base) -> ", git would resolve it under " <> base
                _ -> ", which the account may not be able to enter"
            , "; give the repository an absolute clone directory"
            ]

instance Exception RelativeCloneDir

refuseRelativeCloneDir :: Invoker "git" -> Repo -> IO ()
refuseRelativeCloneDir git repository = maybe (pure ()) throwIO (relativeCloneDir git repository)

-- | Clones a repository.
repo :: Reporter Report -> Invoker "git" -> Repo -> Op
repo r git repository =
    withInvoker git gitDLcommand (Clone Shallow remote branch (clonedir repository)) $ \clone ->
        withInvoker git gitDLcommand (Pull remote branch (clonedir repository)) $ \pull ->
            op "git-repo" (deps (cloneDirs git repository)) $ \actions ->
                actions
                    { help = "clones and force sync a repo"
                    , ref = invokerRef git "repo" (clonedir repository)
                    , up = refuseRelativeCloneDir git repository >> cloneThenPull (clonedir repository) (clone r1') (pull r2')
                    }
  where
    r1' = contramap (CloneRepo repository) r
    r2' = contramap (PullRepo repository) r
    remote :: Remote
    remote = repository.repoRemote

    branch :: Branch
    branch = repository.repoBranch

repoFull :: Reporter Report -> Invoker "git" -> Repo -> Op
repoFull r git repository =
    withInvoker git gitDLcommand (Clone Full remote branch (clonedir repository)) $ \clone ->
        withInvoker git gitDLcommand (Pull remote branch (clonedir repository)) $ \pull ->
            op "git-repo" (deps (cloneDirs git repository)) $ \actions ->
                actions
                    { help = "clones and force sync a repo"
                    , ref = invokerRef git "repo" (clonedir repository)
                    , up = refuseRelativeCloneDir git repository >> cloneThenPull (clonedir repository) (clone r1') (pull r2')
                    }
  where
    r1' = contramap (CloneRepo repository) r
    r2' = contramap (PullRepo repository) r
    remote :: Remote
    remote = repository.repoRemote

    branch :: Branch
    branch = repository.repoBranch

data CloneDepth
    = Shallow
    | Full

data GitDownloadCommand
    = Clone CloneDepth Remote Branch FilePath
    | Pull Remote Branch FilePath

gitDLcommand :: Command "git" GitDownloadCommand
gitDLcommand = Command $ \cmd -> case cmd of
    (Clone Shallow repo branch localdir) ->
        proc
            "git"
            [ "clone"
            , "--recurse-submodules"
            , "-b"
            , Text.unpack branch.getBranch
            , "--depth"
            , "1"
            , Text.unpack repo.getRemote
            , localdir
            ]
    (Clone Full repo branch localdir) ->
        proc
            "git"
            [ "clone"
            , "--recurse-submodules"
            , "-b"
            , Text.unpack branch.getBranch
            , Text.unpack repo.getRemote
            , localdir
            ]
    (Pull repo branch dir) ->
        ( proc
            "git"
            [ "pull"
            , Text.unpack repo.getRemote
            , Text.unpack branch.getBranch
            ]
        )
            { cwd = Just dir
            }

-------------------------------------------------------------------------------

addfiles ::
    Reporter Report ->
    Invoker "git" ->
    Track' Repo ->
    Repo ->
    [File "change"] ->
    Op
addfiles _ _ _ _ [] = noop "git-add-nothing"
addfiles r git mkrepo repository files =
    withInvoker git gitModCommand (AddFiles repodir paths) $ \up ->
        op "git-add" (deps filechanges) $ \actions ->
            actions
                { help = Text.unwords ["add", Text.pack (show (length files)), "in repo", repository.repoLocalName]
                , notes = fmap Text.pack paths
                , ref = invokerRef git "git-add" (repodir, paths)
                , up = up (contramap (AddFileChanges repository paths) r)
                }
  where
    filechanges :: [Op]
    filechanges = fmap (\x -> fileOp x `inject` run mkrepo repository) files
    paths :: [FilePath]
    paths = fmap (\x -> makeRelative repodir (getFilePath x)) files
    repodir :: FilePath
    repodir = clonedir repository

commit ::
    Reporter Report ->
    Invoker "git" ->
    Track' Repo ->
    Track' Author ->
    Repo ->
    Author ->
    CommitMessage ->
    Op ->
    Op
commit r git mkrepo mkauthor repository author msg modrepo =
    withInvoker git gitModCommand (Commit (clonedir repository) author msg) $ \up ->
        op "git-commit" (deps [run mkauthor author, repochange]) $ \actions ->
            actions
                { help = Text.unwords ["commits", headline.getHeadline, "on repo", repository.repoLocalName]
                , ref = invokerRef git "commit" (headline.getHeadline, repository.repoLocalName)
                , up = up (contramap (ApplyCommit headline repository) r)
                }
  where
    headline :: Headline
    headline = msg.commitHeadline

    repochange :: Op
    repochange = modrepo `inject` run mkrepo repository

tag ::
    Reporter Report ->
    Invoker "git" ->
    Track' Repo ->
    Repo ->
    TagName ->
    Maybe Message ->
    Op
tag r git mkrepo repository name msg =
    withInvoker git gitModCommand (VerifyClean (clonedir repository)) $ \checkClean ->
        withInvoker git gitModCommand (Tag (clonedir repository) name msg) $ \f ->
            op "git-tag" (deps [run mkrepo repository]) $ \actions ->
                actions
                    { help = Text.unwords ["apply git tag", name.getTagName, "on repo", repository.repoLocalName]
                    , ref = invokerRef git "tag" (name.getTagName, repository.repoLocalName)
                    , up = do
                        checkClean (reportBoth r' (applyTagOnCleanRepository (f r')))
                    }
  where
    r' = contramap (ApplyTag name repository) r

    reportSkip txt = runReporter r (SkippedApplyingTag (ByteString.unpack txt) name repository)

    applyTagOnCleanRepository :: IO () -> Reporter Binary.Report
    applyTagOnCleanRepository applyTag = ReporterM go
      where
        go br = case br of
            Binary.Requested _ brr -> go brr
            Binary.CommandSuccess out _ ->
                if ByteString.null out
                    then applyTag
                    else reportSkip out
            Binary.CommandStopped _ _ _ err ->
                reportSkip err
            otherwise -> pure ()

remote ::
    Reporter Report ->
    Invoker "git" ->
    Track' Repo ->
    Repo ->
    RemoteName ->
    Remote ->
    Op
remote r git mkrepo repository name remote =
    withInvoker git gitModCommand (AddRemote (clonedir repository) name remote) $ \up ->
        op "git-add-remote" (deps [run mkrepo repository]) $ \actions ->
            actions
                { help = Text.unwords ["add remote", name.getRemoteName, "on repo", repository.repoLocalName]
                , ref = invokerRef git "remote" (name.getRemoteName, repository.repoLocalName)
                , up = up (contramap (DefineRemote repository name) r)
                }

newtype Headline = Headline {getHeadline :: Text}
    deriving (Eq, Ord, Show)

type Message = Text

data CommitMessage
    = CommitMessage
    { commitHeadline :: !Headline
    , commitBody :: !Message
    }
    deriving (Eq, Ord, Show)

commitMessage :: CommitMessage -> Text
commitMessage (CommitMessage h b) = Text.unlines [h.getHeadline, b]

newtype TagName = TagName {getTagName :: Text}
    deriving (Eq, Ord, Show)

newtype RemoteName = RemoteName {getRemoteName :: Text}
    deriving (Eq, Ord, Show)

newtype Author = Author {getAuthor :: Text}
    deriving (Eq, Ord, Show)

data GitModifyCommand
    = AddFiles FilePath [FilePath]
    | Commit FilePath Author CommitMessage
    | Tag FilePath TagName (Maybe Message)
    | AddRemote FilePath RemoteName Remote
    | VerifyClean FilePath

gitModCommand :: Command "git" GitModifyCommand
gitModCommand = Command $ \cmd -> case cmd of
    (AddFiles dir paths) ->
        ( proc
            "git"
            ("add" : paths)
        )
            { cwd = Just dir
            }
    (AddRemote dir name spec) ->
        ( proc
            "git"
            [ "remote"
            , "add"
            , Text.unpack name.getRemoteName
            , Text.unpack spec.getRemote
            ]
        )
            { cwd = Just dir
            }
    (Commit dir author msg) ->
        ( proc
            "git"
            [ "commit"
            , "--author"
            , Text.unpack author.getAuthor
            , "-a"
            , "-m"
            , Text.unpack (commitMessage msg)
            ]
        )
            { cwd = Just dir
            }
    (Tag dir name Nothing) ->
        ( proc
            "git"
            [ "tag"
            , "-f"
            , Text.unpack name.getTagName
            ]
        )
            { cwd = Just dir
            }
    (Tag dir name (Just msg)) ->
        ( proc
            "git"
            [ "tag"
            , "-f"
            , Text.unpack name.getTagName
            , "-m"
            , Text.unpack msg
            ]
        )
            { cwd = Just dir
            }
    (VerifyClean dir) ->
        ( proc
            "git"
            [ "status"
            , "--untracked-files=no"
            , "--porcelain"
            ]
        )
            { cwd = Just dir
            }

-------------------------------------------------------------------------------

push ::
    Reporter Report ->
    Invoker "git" ->
    Track' Repo ->
    -- | the local branch to push is taken from this repo
    Repo ->
    -- | the remote to push to
    Remote ->
    -- | name given to the remote we push to (e.g., "origin")
    RemoteName ->
    Op ->
    Op
push r git mkrepo repository remoteSpec remotename modrepo =
    withInvoker git gitULCommand (Push (clonedir repository) remoteSpec branch) $ \up ->
        op "git-push" (deps [referenceRemote, repochange]) $ \actions ->
            actions
                { help = Text.unwords ["pushes", branch.getBranch, "of repo", repository.repoLocalName, "to", remoteSpec.getRemote]
                , ref = invokerRef git "push" (repository.repoLocalName, remoteSpec.getRemote, branch.getBranch)
                , up = up (contramap (PushRepo repository remoteSpec) r)
                }
  where
    repochange :: Op
    repochange = modrepo `inject` run mkrepo repository
    branch :: Branch
    branch = repository.repoBranch
    referenceRemote = remote r git mkrepo repository remotename remoteSpec

data GitULCommand
    = Push FilePath Remote Branch

gitULCommand :: Command "git" GitULCommand
gitULCommand = Command $ \cmd -> case cmd of
    (Push dir remote branch) ->
        ( proc
            "git"
            [ "push"
            , "-f"
            , "--tags"
            , Text.unpack remote.getRemote
            , Text.unpack branch.getBranch
            ]
        )
            { cwd = Just dir
            }

-------------------------------------------------------------------------------

-- | Provides a file from an existing repository.
repofile :: Track' Repo -> Repo -> FilePath -> File a
repofile t r sub =
    let
        path = clonedir r </> sub
     in
        Generated mkPath path
  where
    mkPath :: Track' FilePath
    mkPath = Track $ \_ -> run t r

-- | Provides a Directory from an existing repository.
repodir :: Track' Repo -> Repo -> FilePath -> Tracked' Directory
repodir t r sub =
    let
        path = clonedir r </> sub
     in
        Tracked mkPath (Directory path)
  where
    mkPath :: Track' a
    mkPath = Track $ \_ -> run t r
