{- | Whose identity a command runs under, and the pure rewrite of a rendered
command that switches to it.

This is step 1 of L1 in @specs/multi-user-privilege-separation.md@: the
types and the rendering, nothing more. No node uses it yet and nothing that
exists renders differently; the carrier that also makes the wrapper and the
target account graph predecessors (@Invoker@, @withInvoker@) is a later step
built on this one.

It lives here rather than in "Salmon.Builtin.Nodes.Binary" because it names
'User' and 'Group', and "Salmon.Builtin.Nodes.User" already imports
"Salmon.Builtin.Nodes.Binary".

What the rewrite does, for every 'Mechanism':

* It touches 'cmdspec' and nothing else. @cwd@, @env@, the three standard
  streams and every flag are left as the caller made them. Their /meaning/
  can still change under a wrapper (@sudo@ resets the environment, a @cwd@
  root can enter may be closed to the target account): no @cwd@\/@env@
  policy is part of 'RunAs' (owner's decision, 2026-09-26), so a node that
  sets either and switches identity must make them hold for the target
  account itself.
* The wrapper's own options always end with a @--@, so a command (or a
  first argument) starting with @-@ is never read as an option of the
  wrapper.
* A 'RawCommand' keeps its program and arguments verbatim after the @--@. A
  relative program name is then looked up by the wrapper, on the @PATH@ the
  wrapper uses (@sudo@'s @secure_path@, for one), not on this process's.
* A 'ShellCommand' is not refused: it becomes the wrapper running
  @\/bin\/sh -c \<string\>@, which is exactly what "System.Process" runs for
  a 'ShellCommand' on POSIX. The string is passed as one argument, never
  re-quoted or spliced into another string, so the rewrite adds no quoting
  hazard; but the /whole/ string, every command in it and every expansion,
  then runs as the target account.
-}
module Salmon.Builtin.Nodes.RunAs (
    RunAs (..),
    Mechanism (..),
    defaultMechanism,
    runAsUser,
    applyRunAs,
    RunAsProcess (..),
    runAsProcess,
    wrapper,
    describeRunAs,
    commandAs,
    commandIOAs,
) where

import Salmon.Builtin.Nodes.Binary (Command (..), CommandIO (..))
import Salmon.Builtin.Nodes.User (Group (..), User (..))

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
        , runAsProcess_process = maybe p (\w -> p{cmdspec = wrap w p.cmdspec}) (wrapper r)
        }
  where
    wrap (prog, opts) spec = case spec of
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

-------------------------------------------------------------------------------

-- | A 'Command' whose every rendering runs under the 'RunAs'.
commandAs :: RunAs -> Command x arg -> Command x arg
commandAs r (Command prep) = Command (applyRunAs r . prep)

{- | A 'CommandIO' whose every rendering runs under the 'RunAs', so the two
ways of rendering a command do not diverge. The effects that make the
'CreateProcess' are run as before; only its result is rewritten.
-}
commandIOAs :: RunAs -> CommandIO x arg ioarg -> CommandIO x arg ioarg
commandIOAs r (CommandIO prep) = CommandIO (\a io -> applyRunAs r <$> prep a io)
