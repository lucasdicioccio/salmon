{- | The core of "Salmon.Builtin.Nodes.RunAs": the types and the pure
rewrite, with nothing that names "Salmon.Builtin.Nodes.Binary", so that
"Salmon.Builtin.Nodes.Binary" can carry a 'RunAs' on its
'Salmon.Builtin.Nodes.Binary.Invoker'. Import "Salmon.Builtin.Nodes.RunAs",
which re-exports all of this; the module header there says what the rewrite
does.
-}
module Salmon.Builtin.Nodes.RunAs.Core (
    RunAs (..),
    Mechanism (..),
    defaultMechanism,
    runAsUser,
    applyRunAs,
    RunAsProcess (..),
    runAsProcess,
    wrapper,
    wrapCmdSpec,
    describeRunAs,
) where

import Salmon.Builtin.Nodes.User.Identity (Group (..), User (..))

import Data.Hashable (Hashable (..))
import Data.Text (Text)
import qualified Data.Text as Text
import System.Process (CmdSpec (..), CreateProcess (..))

-------------------------------------------------------------------------------

-- | Whose identity a command runs under.
data RunAs
    = {- | The salmon process's own identity: the command is left exactly as
      it was rendered. What every command does today.
      -}
      RunAsSelf
    | -- | Another account, switched to by the given 'Mechanism'.
      RunAsUser !Mechanism !User
    deriving (Show, Eq, Ord)

{- | How the switch is made. Which one is right depends on what the salmon
process already is and on what the box has configured, so it is a value,
not a string in some node's @prepare@.
-}
data Mechanism
    = {- | @sudo -n -u \<user\> -- …@. Works from a caller that is not root,
      but needs a sudoers rule allowing it without a password: @-n@ makes a
      rule that would prompt fail at once instead (a node's standard input
      is never a terminal, see 'Salmon.Builtin.Nodes.Binary.detachedStdin').
      @sudo@ resets the environment by default.
      -}
      ViaSudo
    | {- | @runuser -u \<user\> -- …@. Needs the caller to be root already,
      but no sudoers configuration, and it cannot prompt. The default
      ('defaultMechanism').
      -}
      ViaRunuser
    | {- | @setpriv --reuid \<user\> --regid \<group\> --init-groups -- …@: no
      PAM session at all. @setpriv@ has no way to say "that account's
      primary group", and a group left unset stays the caller's (root's), so
      the group is part of the mechanism. The environment is left as it is
      (@HOME@ and @USER@ included).
      -}
      ViaSetpriv !Group
    deriving (Show, Eq, Ord)

{- | The 'Mechanism' of a deployment that does not choose one: 'ViaRunuser',
since salmon's premise is a process that starts as root (owner's decision,
2026-09-26: one deployment-wide default that a caller may override).
-}
defaultMechanism :: Mechanism
defaultMechanism = ViaRunuser

-- | Run as this account, by the 'defaultMechanism'.
runAsUser :: User -> RunAs
runAsUser = RunAsUser defaultMechanism

{- | By hand, through the account and group names, so that a node taking a
'RunAs' can put it in its 'Salmon.Op.Ref.mkRef' key: two declarations of one
command under two identities are two effect sites, not one.
-}
instance Hashable Mechanism where
    hashWithSalt s m = case m of
        ViaSudo -> s `hashWithSalt` (0 :: Int)
        ViaRunuser -> s `hashWithSalt` (1 :: Int)
        ViaSetpriv g -> s `hashWithSalt` (2 :: Int) `hashWithSalt` g.groupName

instance Hashable RunAs where
    hashWithSalt s r = case r of
        RunAsSelf -> s `hashWithSalt` (0 :: Int)
        RunAsUser m u -> s `hashWithSalt` (1 :: Int) `hashWithSalt` m `hashWithSalt` u.userName

-------------------------------------------------------------------------------

{- | The wrapper program and its own arguments, ending with @--@; 'Nothing'
for 'RunAsSelf'. What follows the @--@ is the command, verbatim.
-}
wrapper :: RunAs -> Maybe (FilePath, [String])
wrapper RunAsSelf = Nothing
wrapper (RunAsUser mechanism u) =
    Just $ case mechanism of
        ViaSudo -> ("sudo", ["-n", "-u", name, "--"])
        ViaRunuser -> ("runuser", ["-u", name, "--"])
        ViaSetpriv g -> ("setpriv", ["--reuid", name, "--regid", Text.unpack g.groupName, "--init-groups", "--"])
  where
    name = Text.unpack u.userName

{- | A command rewritten to run under a 'RunAs', with what it was before the
rewrite. A report of the rewritten 'CreateProcess' names the wrapper first;
the original is what the node author wrote, and what a reader looks for.
-}
data RunAsProcess = RunAsProcess
    { runAsProcess_runAs :: !RunAs
    , runAsProcess_original :: !CmdSpec
    , runAsProcess_process :: !CreateProcess
    }
    deriving (Show)

-- | 'applyRunAs', keeping the original 'CmdSpec' beside the result.
runAsProcess :: RunAs -> CreateProcess -> RunAsProcess
runAsProcess r p =
    RunAsProcess
        { runAsProcess_runAs = r
        , runAsProcess_original = p.cmdspec
        , runAsProcess_process = maybe p (\w -> p{cmdspec = wrapCmdSpec w p.cmdspec}) (wrapper r)
        }

{- | A command behind a wrapper (its program and its own options, ending
with @--@): a 'RawCommand' verbatim after them, a 'ShellCommand' as
@\/bin\/sh -c \<string\>@ with the string as one argument.
-}
wrapCmdSpec :: (FilePath, [String]) -> CmdSpec -> CmdSpec
wrapCmdSpec (prog, opts) spec = case spec of
    RawCommand path args -> RawCommand prog (opts <> (path : args))
    ShellCommand str -> RawCommand prog (opts <> ["/bin/sh", "-c", str])

{- | Rewrites a rendered command to run under a 'RunAs'. Pure, total, and
'RunAsSelf' is the identity; see the module header for what it does to
each kind of command.
-}
applyRunAs :: RunAs -> CreateProcess -> CreateProcess
applyRunAs r = (.runAsProcess_process) . runAsProcess r

-- | A short public description: @self@, or @postgres via runuser@.
describeRunAs :: RunAs -> Text
describeRunAs RunAsSelf = "self"
describeRunAs (RunAsUser m u) = u.userName <> " via " <> mech
  where
    mech = case m of
        ViaSudo -> "sudo"
        ViaRunuser -> "runuser"
        ViaSetpriv g -> "setpriv (group " <> g.groupName <> ")"
