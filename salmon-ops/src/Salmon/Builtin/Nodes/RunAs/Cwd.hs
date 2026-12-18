{- | The working directory a command run through an
'Salmon.Builtin.Nodes.Binary.Invoker' starts in, and why it failed when the
target account could not enter it.

Why: a command without a @cwd@ starts in salmon's own working directory,
and a relative @cwd@ or a relative path in argv is resolved against it.
Under another identity that directory must be enterable by the account (a
salmon started from @\/root@ hands @builder@ a working directory it cannot
search), and the place a relative path names depends on where salmon was
started.

* 'inheritCwd', the default: nothing is rendered or checked; the
  'CreateProcess' is the one the command made. What every command does.
* 'absoluteCwd' @base@ (opt-in): a command with no @cwd@ starts in @base@, a
  relative @cwd@ is taken under @base@, an absolute one is kept
  ('applyCwdPolicy'). The rewrite is pure and done when the command is
  rendered, so every report names the directory the command started in. It
  applies to 'RunAsSelf' too. A relative @base@ is refused when the command
  would start ('checkCwdPolicy'), before anything runs. The node gets a
  @working directory: \<base\>@ note ('describeCwdPolicy'); the policy is
  not part of the node's 'Salmon.Op.Ref.Ref'. A relative path in /argv/ is
  still the command's business: it is resolved by the command against the
  directory it starts in, so under this policy it is under @base@ and no
  longer where salmon's own in-process nodes (a 'Salmon.Builtin.Nodes.Filesystem.dir')
  would look for it. Give such paths absolute.

Whatever the policy, a command that fails under another identity is checked
for the commonest cause of all ('diagnoseCwd'): its working directory, or one
of the directories above it, cannot be searched by the account. That is
'CwdUnreachable', naming the directory, its owner and its mode; anything
else stays the command's own failure. The check runs only after a failure,
so it never refuses a command that would have worked.
-}
module Salmon.Builtin.Nodes.RunAs.Cwd (
    CwdPolicy (..),
    inheritCwd,
    absoluteCwd,
    isInheritCwd,
    applyCwdPolicy,
    describeCwdPolicy,
    CwdPolicyFailed (..),
    checkCwdPolicy,

    -- * Whether the target account can enter a directory
    Principal (..),
    DirEntry (..),
    ancestors,
    searchable,
    firstUnsearchable,
    principalOf,
    CwdUnreachable (..),
    diagnoseCwd,
) where

import Salmon.Builtin.Nodes.RunAs.Core (Mechanism (..), RunAs (..), describeRunAs)
import Salmon.Builtin.Nodes.User.Identity (Group (..), User (..))

import Control.Exception (Exception, IOException, SomeException, throwIO, try)
import Data.Bits ((.&.))
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as Text
import Numeric (showOct)
import System.Directory (getCurrentDirectory, makeAbsolute)
import System.FilePath (isAbsolute, joinPath, normalise, splitDirectories, (</>))
import System.Posix.Files (fileGroup, fileMode, fileOwner, getFileStatus)
import qualified System.Posix.User as Posix
import System.Posix.Types (FileMode, GroupID, UserID)
import System.Process (CreateProcess (..))

-------------------------------------------------------------------------------

-- | Where a command run through an invoker starts.
data CwdPolicy
    = {- | The command's own @cwd@, or salmon's working directory when it
      has none. Nothing is rendered, checked or noted.
      -}
      InheritCwd
    | {- | Under this directory, which must be absolute: no @cwd@ becomes it,
      a relative @cwd@ is taken under it.
      -}
      AbsoluteCwd !FilePath
    deriving (Eq, Ord, Show)

-- | The default: what every command does.
inheritCwd :: CwdPolicy
inheritCwd = InheritCwd

-- | Commands start under this directory (see 'AbsoluteCwd').
absoluteCwd :: FilePath -> CwdPolicy
absoluteCwd = AbsoluteCwd

isInheritCwd :: CwdPolicy -> Bool
isInheritCwd InheritCwd = True
isInheritCwd _ = False

{- | The 'CreateProcess' with the policy's @cwd@. Only 'cwd' changes, and
for 'InheritCwd' nothing does.
-}
applyCwdPolicy :: CwdPolicy -> CreateProcess -> CreateProcess
applyCwdPolicy InheritCwd p = p
applyCwdPolicy (AbsoluteCwd base) p = p{cwd = Just (maybe base (base </>) p.cwd)}

{- | The note a node under this policy carries (a path, never anything
else); 'Nothing' for 'InheritCwd'.
-}
describeCwdPolicy :: CwdPolicy -> Maybe Text
describeCwdPolicy InheritCwd = Nothing
describeCwdPolicy (AbsoluteCwd base) = Just ("working directory: " <> Text.pack base)

-- | A policy that cannot be applied; thrown before the command starts.
newtype CwdPolicyFailed
    = -- | 'AbsoluteCwd' was given a relative directory.
      CwdBaseNotAbsolute FilePath
    deriving (Eq)

instance Show CwdPolicyFailed where
    show (CwdBaseNotAbsolute b) =
        "working-directory policy refused, the command did not run: " <> show b <> " is not an absolute directory (it would be resolved against salmon's own working directory)"

instance Exception CwdPolicyFailed

-- | Throws 'CwdPolicyFailed' for a policy that cannot be applied; nothing for 'InheritCwd'.
checkCwdPolicy :: CwdPolicy -> IO ()
checkCwdPolicy InheritCwd = pure ()
checkCwdPolicy (AbsoluteCwd base)
    | isAbsolute base = pure ()
    | otherwise = throwIO (CwdBaseNotAbsolute base)

-------------------------------------------------------------------------------

-- | Who would search a directory: a user id and every group id it has.
data Principal = Principal
    { principal_uid :: !UserID
    , principal_gids :: ![GroupID]
    }
    deriving (Eq, Show)

-- | A directory as 'searchable' sees it.
data DirEntry = DirEntry
    { dir_path :: !FilePath
    , dir_owner :: !UserID
    , dir_group :: !GroupID
    , dir_mode :: !FileMode
    }
    deriving (Eq, Show)

{- | Every directory a path is looked up through, from @\/@ to the path
itself: @"\/a\/b"@ is @["\/", "\/a", "\/a\/b"]@. For an absolute path.
-}
ancestors :: FilePath -> [FilePath]
ancestors p = fmap joinPath (drop 1 (scanl (\acc c -> acc <> [c]) [] (splitDirectories (normalise p))))

{- | Whether the principal may search (enter) the directory, by its mode
bits as the kernel reads them without ACLs: root always may; the owner
class alone decides for the owner, the group class alone for a member of
the group, the other class for everyone else.
-}
searchable :: Principal -> DirEntry -> Bool
searchable p d
    | p.principal_uid == 0 = True
    | p.principal_uid == d.dir_owner = bit 0o100
    | d.dir_group `elem` p.principal_gids = bit 0o010
    | otherwise = bit 0o001
  where
    bit b = d.dir_mode .&. b /= 0

-- | The first directory, from the root down, that the principal may not search.
firstUnsearchable :: Principal -> [DirEntry] -> Maybe DirEntry
firstUnsearchable p ds = case filter (not . searchable p) ds of
    (d : _) -> Just d
    [] -> Nothing

{- | The user and group ids the target account runs with, from the account
database: its primary group (for 'ViaSetpriv', the given group as well) and
every group listing it as a member. 'Nothing' for 'RunAsSelf' or when the
account or the group cannot be looked up.
-}
principalOf :: RunAs -> IO (Maybe Principal)
principalOf RunAsSelf = pure Nothing
principalOf (RunAsUser m u) = do
    found <- try $ do
        e <- Posix.getUserEntryForName name
        regid <- case m of
            ViaSetpriv g -> pure . Posix.groupID <$> Posix.getGroupEntryForName (Text.unpack g.groupName)
            _ -> pure []
        -- the group database may not be enumerable (some NSS backends): then only the groups above
        groups <- either (\(_ :: IOException) -> []) id <$> try Posix.getAllGroupEntries
        let members = [Posix.groupID g | g <- groups, name `elem` Posix.groupMembers g]
        pure (Principal (Posix.userID e) (nub (regid <> [Posix.userGroupID e] <> members)))
    pure $ case found of
        Right p -> Just p
        Left (_ :: IOException) -> Nothing
  where
    name = Text.unpack u.userName

{- | A command run under another identity failed, and the account cannot
search its working directory or one above it. The command's own failure is
kept ('cwdUnreachable_cause') and shown after.
-}
data CwdUnreachable = CwdUnreachable
    { cwdUnreachable_runAs :: RunAs
    , cwdUnreachable_cwd :: FilePath
    -- ^ The directory the command started in, absolute.
    , cwdUnreachable_blocking :: DirEntry
    -- ^ The first directory on its path the account may not search.
    , cwdUnreachable_cause :: SomeException
    }

instance Show CwdUnreachable where
    show e =
        mconcat
            [ "the command failed running as "
            , Text.unpack (describeRunAs e.cwdUnreachable_runAs)
            , ", which cannot enter its working directory "
            , e.cwdUnreachable_cwd
            , ": "
            , d.dir_path
            , " is owned by uid "
            , show d.dir_owner
            , ", gid "
            , show d.dir_group
            , ", mode "
            , showOct (d.dir_mode .&. 0o7777) ""
            , " (the account needs search permission on every directory of the path; give the node an absolute working directory it can enter, see Salmon.Builtin.Nodes.RunAs.Cwd). The command's own failure: "
            , show e.cwdUnreachable_cause
            ]
      where
        d = e.cwdUnreachable_blocking

instance Exception CwdUnreachable

{- | After a command run under the 'RunAs' failed with the given exception:
'CwdUnreachable' when the account cannot search the directory the command
started in (its @cwd@, else salmon's own, made absolute against salmon's) or
one above it, by mode bits ('searchable'); 'Nothing' for 'RunAsSelf', when
the account cannot be looked up, when a directory cannot be stat'ed, or when
every directory is searchable. ACLs and capabilities are not read, so a
directory an ACL opens is reported, but only for a command that failed.
-}
diagnoseCwd :: RunAs -> CreateProcess -> SomeException -> IO (Maybe CwdUnreachable)
diagnoseCwd RunAsSelf _ _ = pure Nothing
diagnoseCwd r p cause = do
    found <- try $ do
        dirpath <- makeAbsolute =<< maybe getCurrentDirectory pure p.cwd
        mprincipal <- principalOf r
        case mprincipal of
            Nothing -> pure Nothing
            Just principal -> do
                entries <- traverse entry (ancestors dirpath)
                pure (fmap (\d -> CwdUnreachable r dirpath d cause) (firstUnsearchable principal entries))
    pure $ case found of
        Right x -> x
        Left (_ :: IOException) -> Nothing
  where
    entry path = do
        st <- getFileStatus path
        pure (DirEntry path (fileOwner st) (fileGroup st) (fileMode st))
