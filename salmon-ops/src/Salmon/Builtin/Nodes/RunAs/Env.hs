{- | The environment a command run through an
'Salmon.Builtin.Nodes.Binary.Invoker' sees: salmon's own, left to the
wrapper ('inheritEnv', the default and what every command does), or one
salmon computes and hands the wrapper to pass through unchanged
('cleanEnv', 'explicitEnv').

Why: a command run as another account inherits salmon's environment, and
some of it names salmon's own files. A @CABAL_DIR@ pointing into root's home
makes @cabal build@ as @builder@ fail; @runuser@ resets @HOME@ but keeps the
rest. A policy says which variables the command gets.

What a non-inherit policy does, for every 'Mechanism' and for 'RunAsSelf':

* The environment is computed when the command is started ('envAtSpawn'),
  from salmon's environment at that moment (or the one the command's own
  'CreateProcess' set): only the allowed names ('cleanEnv') or all of it
  ('explicitEnv'), then the target account's @HOME@, @USER@ and @LOGNAME@
  (looked up in the account database) unless 'keepingCallerIdentity', then
  the unset names removed, then the set names set, then the names set from
  files ('settingEnvFromFiles') set ('resolveEnv').
* It is passed as the process environment, never in argv. The wrapper is
  told to keep it ('envWrapper'): @runuser -m@ (without it @runuser@ resets
  @HOME@, @USER@ and @LOGNAME@ itself), @setpriv@ as it is (it never touches
  the environment), and @sudo --preserve-env=\<names\>@ (@--preserve-env@
  alone when every inherited name is kept), names only.
* @sudo@ is best effort: its policy decides. Without a sudoers rule letting
  the caller keep those variables (@SETENV@, or @env_keep@) it refuses to
  start the command ('Salmon.Builtin.Nodes.Binary.WrapperFailed'), and it
  may still drop or reset some (@env_delete@, @secure_path@, @HOME@ under
  @always_set_home@).
* The wrapper program itself is found on salmon's @PATH@ (the process
  library searches the caller's), but the command is found on the @PATH@ of
  the computed environment: keep @PATH@ in a 'cleanEnv' allow-list unless
  the command is named by its full path.

Values never leave the process environment: not argv, not a report (the
'CreateProcess' a 'Salmon.Builtin.Nodes.Binary.Report' or
'Salmon.Builtin.Nodes.Binary.CommandFailed' carries is the one rendered
before the environment was put in), not a node's notes ('describeEnvPolicy'
names variables, never their values), not 'Show'. A value given to
'explicitEnv' is part of the declaration, so it is public in the sense
that the code holding it is; it must not be a secret.

A secret value goes in an 'EnvFromFile' ('settingEnvFromFiles'): a
variable name and a path, the file read by salmon's own process each time
the command starts ('envAtSpawn'), never at graph build. Its content (with
one trailing newline dropped) is the value, byte for byte. The name and
the path are public (notes, 'Show'); the content, and anything computed
from it, is not in argv, notes, a report or a failure. A file that is
missing or unreadable, or whose content holds a NUL, fails the command
before anything starts ('EnvFileUnreadable', 'EnvFileInvalidValue', naming
the variable and the path, never the content): the @up@ (or @check@) that
was starting it fails, as a command exiting non-zero would. A changed
content is not seen by @serve@ as a changed node (nothing of it is in the
notes); the next command started reads the new one.
-}
module Salmon.Builtin.Nodes.RunAs.Env (
    EnvPolicy (..),
    EnvSpec (..),
    EnvBase (..),
    EnvFromFile (..),
    inheritEnv,
    cleanEnv,
    explicitEnv,
    settingEnv,
    unsettingEnv,
    settingEnvFromFiles,
    keepingCallerIdentity,
    isInheritEnv,
    AccountVars (..),
    resolveEnv,
    identityNames,
    invalidNames,
    envWrapper,
    applyRunAsEnv,
    describeEnvPolicy,
    EnvPolicyFailed (..),
    envAtSpawn,
    readEnvFile,
) where

import Salmon.Builtin.Nodes.RunAs.Core (Mechanism (..), RunAs (..), wrapCmdSpec, wrapper)
import Salmon.Builtin.Nodes.User.Identity (Group (..), User (..))

import Control.Exception (Exception, IOException, throwIO, try)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import qualified GHC.Foreign as GHC
import GHC.IO.Encoding (getFileSystemEncoding)
import System.IO.Error (ioeGetErrorString)
import Data.List (intercalate, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import System.Environment (getEnvironment)
import System.Posix.User (getEffectiveUserID, getUserEntryForID, getUserEntryForName)
import qualified System.Posix.User as Posix
import System.Process (CreateProcess (..))

-------------------------------------------------------------------------------

-- | What environment a command run through an invoker gets.
data EnvPolicy
    = {- | Whatever the wrapper makes of salmon's own environment: what
      every command does without a policy. @runuser@ sets @HOME@, @USER@
      and @LOGNAME@ to the account's and keeps the rest, @setpriv@ keeps
      all of it, @sudo@ resets it to its policy's. Nothing is rendered or
      computed: argv, the 'CreateProcess' and the node are as they were.
      -}
      InheritEnv
    | -- | An environment salmon computes and the wrapper keeps as it is.
      ControlledEnv !EnvSpec
    deriving (Eq, Ord)

-- | A computed environment; see 'resolveEnv' for the order things apply in.
data EnvSpec = EnvSpec
    { envSpec_base :: !EnvBase
    -- ^ What is taken from salmon's environment.
    , envSpec_targetIdentity :: !Bool
    {- ^ Whether @HOME@, @USER@ and @LOGNAME@ are the target account's
    (for 'RunAsSelf', salmon's own account's), from the account database.
    -}
    , envSpec_unset :: ![String]
    -- ^ Removed, whatever the base or the identity put there.
    , envSpec_set :: ![(String, String)]
    -- ^ Set after the unset names. Not secrets (see the module header).
    , envSpec_fromFile :: ![EnvFromFile]
    {- ^ Set last, so they win, each to the content of its file, read when
    the command starts. For secrets.
    -}
    }
    deriving (Eq, Ord)

{- | A variable whose value is the content of a file, read by salmon's
process when the command starts (never at graph build), with one trailing
newline (@\\n@ or @\\r\\n@) dropped. The name and the path are public; the
content is not shown anywhere.
-}
data EnvFromFile = EnvFromFile
    { envFromFile_name :: !String
    , envFromFile_path :: !FilePath
    }
    deriving (Eq, Ord, Show)

-- | What a computed environment starts from.
data EnvBase
    = -- | All of salmon's environment.
      FromCaller
    | -- | Only these names of it (an allow-list; a name salmon lacks is skipped).
      OnlyFromCaller ![String]
    deriving (Eq, Ord, Show)

-- | Names only: a value is shown as @\<value\>@.
instance Show EnvSpec where
    showsPrec d s =
        showParen (d > 10) $
            showString "EnvSpec {envSpec_base = "
                . shows s.envSpec_base
                . showString ", envSpec_targetIdentity = "
                . shows s.envSpec_targetIdentity
                . showString ", envSpec_unset = "
                . shows s.envSpec_unset
                . showString ", envSpec_set = "
                . shows [(k, "<value>" :: String) | (k, _) <- s.envSpec_set]
                . showString ", envSpec_fromFile = "
                . shows s.envSpec_fromFile
                . showString "}"

instance Show EnvPolicy where
    showsPrec _ InheritEnv = showString "InheritEnv"
    showsPrec d (ControlledEnv s) = showParen (d > 10) (showString "ControlledEnv " . showsPrec 11 s)

-- | The default: 'InheritEnv'.
inheritEnv :: EnvPolicy
inheritEnv = InheritEnv

{- | Only these names of salmon's environment, plus the target account's
@HOME@, @USER@ and @LOGNAME@. Keep @PATH@ in the list unless the command is
named by its full path (see the module header).
-}
cleanEnv :: [String] -> EnvPolicy
cleanEnv allow = ControlledEnv (EnvSpec (OnlyFromCaller allow) True [] [] [])

{- | All of salmon's environment, these names set, these removed, plus the
target account's @HOME@, @USER@ and @LOGNAME@.
-}
explicitEnv :: [(String, String)] -> [String] -> EnvPolicy
explicitEnv set unset = ControlledEnv (EnvSpec FromCaller True unset set [])

{- | Sets these names on top of a policy ('InheritEnv' becomes 'explicitEnv'
of them). Later names win over earlier ones.
-}
settingEnv :: [(String, String)] -> EnvPolicy -> EnvPolicy
settingEnv kvs InheritEnv = explicitEnv kvs []
settingEnv kvs (ControlledEnv s) = ControlledEnv s{envSpec_set = s.envSpec_set <> kvs}

{- | Sets these names, each to the content of its file read when the command
starts, on top of a policy ('InheritEnv' becomes 'explicitEnv' with only
these). They win over every other entry; a later one wins over an earlier
one of the same name. The way to hand a command a secret in its
environment.
-}
settingEnvFromFiles :: [EnvFromFile] -> EnvPolicy -> EnvPolicy
settingEnvFromFiles fs InheritEnv = settingEnvFromFiles fs (explicitEnv [] [])
settingEnvFromFiles fs (ControlledEnv s) = ControlledEnv s{envSpec_fromFile = s.envSpec_fromFile <> fs}

-- | Removes these names on top of a policy ('InheritEnv' becomes 'explicitEnv' of them).
unsettingEnv :: [String] -> EnvPolicy -> EnvPolicy
unsettingEnv ns InheritEnv = explicitEnv [] ns
unsettingEnv ns (ControlledEnv s) = ControlledEnv s{envSpec_unset = s.envSpec_unset <> ns}

{- | @HOME@, @USER@ and @LOGNAME@ left as the base has them (salmon's), not
the target account's. No effect on 'InheritEnv', where the wrapper decides.
-}
keepingCallerIdentity :: EnvPolicy -> EnvPolicy
keepingCallerIdentity InheritEnv = InheritEnv
keepingCallerIdentity (ControlledEnv s) = ControlledEnv s{envSpec_targetIdentity = False}

isInheritEnv :: EnvPolicy -> Bool
isInheritEnv InheritEnv = True
isInheritEnv _ = False

-------------------------------------------------------------------------------

-- | What the account database says of the target account.
data AccountVars = AccountVars
    { account_name :: !String
    , account_home :: !FilePath
    }
    deriving (Eq, Show)

-- | The names 'envSpec_targetIdentity' sets.
identityNames :: [String]
identityNames = ["HOME", "LOGNAME", "USER"]

{- | The environment a 'EnvSpec' makes of salmon's, in this order: the base
(all of it, or the allowed names), the account's identity variables when
asked for and known, the unset names removed, the set names set, then the
'envSpec_fromFile' names set to the values given here (what 'envAtSpawn'
read, one per entry in order; an entry without a value is skipped), a
later one winning. One entry per name, sorted by name. Pure and total.
-}
resolveEnv :: EnvSpec -> Maybe AccountVars -> [String] -> [(String, String)] -> [(String, String)]
resolveEnv spec acct fileValues caller =
    Map.toList (fromFiles (sets (unsets (identity base))))
  where
    -- the first entry of a name is the one a process's getenv sees
    callerMap = Map.fromListWith (\_new old -> old) caller
    base = case spec.envSpec_base of
        FromCaller -> callerMap
        OnlyFromCaller ns -> Map.restrictKeys callerMap (Map.keysSet (Map.fromList [(n, ()) | n <- ns]))
    identity m = case (spec.envSpec_targetIdentity, acct) of
        (True, Just a) -> Map.union (Map.fromList [("HOME", a.account_home), ("USER", a.account_name), ("LOGNAME", a.account_name)]) m
        _ -> m
    unsets m = foldr Map.delete m spec.envSpec_unset
    sets m = foldl (\acc (k, v) -> Map.insert k v acc) m spec.envSpec_set
    fromFiles m = foldl (\acc (f, v) -> Map.insert f.envFromFile_name v acc) m (zip spec.envSpec_fromFile fileValues)

{- | Names a process environment cannot carry, or that the @sudo@ rendering
cannot list: empty, or holding @=@, @,@ or a NUL. Checked at spawn time;
names are not secret, so they may be reported.
-}
invalidNames :: EnvSpec -> [String]
invalidNames s = nub (filter bad names)
  where
    names = baseNames <> s.envSpec_unset <> fmap fst s.envSpec_set <> fmap (.envFromFile_name) s.envSpec_fromFile
    baseNames = case s.envSpec_base of
        FromCaller -> []
        OnlyFromCaller ns -> ns
    bad n = null n || any (`elem` ("=,\0" :: String)) n

-------------------------------------------------------------------------------

{- | The wrapper under a policy: 'wrapper' for 'InheritEnv' (so nothing
changes), otherwise the wrapper told to keep the environment it is given;
'Nothing' for 'RunAsSelf'. Names only, never values.
-}
envWrapper :: RunAs -> EnvPolicy -> Maybe (FilePath, [String])
envWrapper r InheritEnv = wrapper r
envWrapper RunAsSelf _ = Nothing
envWrapper (RunAsUser m u) (ControlledEnv s) =
    Just $ case m of
        ViaSudo -> ("sudo", ["-n", preserve, "-u", name, "--"])
        ViaRunuser -> ("runuser", ["-m", "-u", name, "--"])
        ViaSetpriv g -> ("setpriv", ["--reuid", name, "--regid", Text.unpack g.groupName, "--init-groups", "--"])
  where
    name = Text.unpack u.userName
    preserve = case s.envSpec_base of
        FromCaller -> "--preserve-env"
        OnlyFromCaller ns -> "--preserve-env=" <> intercalate "," (preservedNames s ns)

-- | Every name the computed environment may hold, for @sudo --preserve-env=@.
preservedNames :: EnvSpec -> [String] -> [String]
preservedNames s ns =
    let setNames = fmap fst s.envSpec_set <> fmap (.envFromFile_name) s.envSpec_fromFile
        kept = ns <> (if s.envSpec_targetIdentity then identityNames else []) <> setNames
     in nub (sort (filter (\n -> n `notElem` s.envSpec_unset || n `elem` setNames) kept))

{- | 'Salmon.Builtin.Nodes.RunAs.applyRunAs' under a policy: only 'cmdspec'
changes, by 'envWrapper'. @'applyRunAsEnv' r 'InheritEnv'@ is
@'Salmon.Builtin.Nodes.RunAs.applyRunAs' r@.
-}
applyRunAsEnv :: RunAs -> EnvPolicy -> CreateProcess -> CreateProcess
applyRunAsEnv r pol p = maybe p (\w -> p{cmdspec = wrapCmdSpec w p.cmdspec}) (envWrapper r pol)

{- | A public description for a node's notes, names only: @Nothing@ for
'InheritEnv'; otherwise, for instance, @environment: clean, keeping LANG,
PATH; HOME, USER, LOGNAME of the target; unsetting CABAL_DIR; setting
CABAL_CONFIG; setting PGPASSWORD from \/run\/secrets\/pg@ (a file's path,
never its content).
-}
describeEnvPolicy :: EnvPolicy -> Maybe Text
describeEnvPolicy InheritEnv = Nothing
describeEnvPolicy (ControlledEnv s) =
    Just . Text.pack . intercalate "; " $
        [ "environment: " <> case s.envSpec_base of
            FromCaller -> "salmon's"
            OnlyFromCaller [] -> "clean"
            OnlyFromCaller ns -> "clean, keeping " <> list ns
        ]
            <> ["HOME, USER, LOGNAME of the target" | s.envSpec_targetIdentity]
            <> ["unsetting " <> list s.envSpec_unset | not (null s.envSpec_unset)]
            <> ["setting " <> list (fmap fst s.envSpec_set) | not (null s.envSpec_set)]
            <> ["setting " <> f.envFromFile_name <> " from " <> f.envFromFile_path | f <- nub s.envSpec_fromFile]
  where
    list = intercalate ", " . nub . sort

-------------------------------------------------------------------------------

{- | Thrown when a command's environment cannot be computed, before anything
is started. Its 'Show' names variables and accounts, never a value.
-}
data EnvPolicyFailed
    = -- | Names a process environment cannot carry (see 'invalidNames').
      EnvInvalidNames ![String]
    | -- | A value holding a NUL, which no process environment can carry; its name.
      EnvInvalidValue !String
    | -- | The target account's identity variables were asked for and it has no entry.
      EnvNoAccount !Text
    | {- | An 'EnvFromFile' whose file could not be read: the variable, the
      path, and the error's kind (as @does not exist@, @permission denied@).
      -}
      EnvFileUnreadable !String !FilePath !String
    | -- | An 'EnvFromFile' whose content holds a NUL: the variable and the path.
      EnvFileInvalidValue !String !FilePath

instance Show EnvPolicyFailed where
    show e =
        "environment policy failed, the command did not run: " <> case e of
            EnvInvalidNames ns -> "invalid variable names " <> show ns
            EnvInvalidValue n -> "the value set for " <> n <> " holds a NUL byte"
            EnvNoAccount a -> "no account database entry for " <> Text.unpack a <> ", whose HOME was asked for"
            EnvFileUnreadable n path why -> "cannot read the file " <> path <> " for " <> n <> ": " <> why
            EnvFileInvalidValue n path -> "the file " <> path <> " for " <> n <> " holds a NUL byte"

instance Exception EnvPolicyFailed

{- | The 'CreateProcess' as it is started: unchanged for 'InheritEnv';
otherwise with 'env' set to 'resolveEnv' of salmon's environment (or of the
'env' the command already set), read now. Only the process that is started
gets this one: whatever reports the command keeps the 'CreateProcess' from
before, which holds no value of it.
-}
envAtSpawn :: RunAs -> EnvPolicy -> CreateProcess -> IO CreateProcess
envAtSpawn _ InheritEnv p = pure p
envAtSpawn r (ControlledEnv s) p = do
    case invalidNames s of
        [] -> pure ()
        ns -> throwIO (EnvInvalidNames ns)
    case [k | (k, v) <- s.envSpec_set, '\0' `elem` v] of
        (k : _) -> throwIO (EnvInvalidValue k)
        [] -> pure ()
    fileValues <- traverse readEnvFile s.envSpec_fromFile
    caller <- maybe getEnvironment pure p.env
    acct <- if s.envSpec_targetIdentity then Just <$> lookupAccount r else pure Nothing
    pure p{env = Just (resolveEnv s acct fileValues caller)}

{- | The value of an 'EnvFromFile': its file's bytes, one trailing @\\n@ (or
@\\r\\n@) dropped, decoded as the process library will encode them back
(the file-system encoding, which round-trips any byte), so the child gets
exactly those bytes. Throws 'EnvFileUnreadable' or 'EnvFileInvalidValue',
naming the variable and the path, never the content.
-}
readEnvFile :: EnvFromFile -> IO String
readEnvFile f = do
    got <- try (ByteString.readFile f.envFromFile_path)
    case got of
        Left (e :: IOException) -> throwIO (EnvFileUnreadable f.envFromFile_name f.envFromFile_path (ioeGetErrorString e))
        Right bytes -> do
            let value = dropNewline bytes
            if Char8.elem '\0' value
                then throwIO (EnvFileInvalidValue f.envFromFile_name f.envFromFile_path)
                else do
                    enc <- getFileSystemEncoding
                    ByteString.useAsCStringLen value (GHC.peekCStringLen enc)
  where
    dropNewline b
        | Just b' <- Char8.stripSuffix "\r\n" b = b'
        | Just b' <- Char8.stripSuffix "\n" b = b'
        | otherwise = b

lookupAccount :: RunAs -> IO AccountVars
lookupAccount r = do
    found <- try $ case r of
        RunAsSelf -> getEffectiveUserID >>= getUserEntryForID
        RunAsUser _ u -> getUserEntryForName (Text.unpack u.userName)
    case found of
        Right e -> pure (AccountVars (Posix.userName e) (Posix.homeDirectory e))
        Left (_ :: IOException) -> throwIO (EnvNoAccount (case r of RunAsSelf -> "salmon's own user"; RunAsUser _ u -> u.userName))
