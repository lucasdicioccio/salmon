{- | Whose identity a command runs under, and the pure rewrite of a rendered
command that switches to it.

This is L1 of @specs/multi-user-privilege-separation.md@: the types and
the rendering (step 1), and the carrier that also makes the wrapper and the
target account graph predecessors, 'Invoker' with 'asSelf' and 'withInvoker'
(step 2), which lives in "Salmon.Builtin.Nodes.Binary" (every
'Salmon.Builtin.Nodes.Binary.withBinary' is a 'withInvoker' of 'asSelf') and
is re-exported here.

The types and the rewrite are in "Salmon.Builtin.Nodes.RunAs.Core", which
"Salmon.Builtin.Nodes.Binary" imports; 'User' and 'Group' are in
"Salmon.Builtin.Nodes.User.Identity", since "Salmon.Builtin.Nodes.User"
imports "Salmon.Builtin.Nodes.Binary".

What the rewrite does, for every 'Mechanism':

* It touches 'cmdspec' and nothing else. @cwd@, @env@, the three standard
  streams and every flag are left as the caller made them. Their /meaning/
  can still change under a wrapper (@sudo@ resets the environment, a @cwd@
  root can enter may be closed to the target account): no @cwd@\/@env@
  policy is part of 'RunAs' (owner's decision, 2026-09-26), so a node that
  sets either and switches identity must make them hold for the target
  account itself. An 'Invoker' may carry an environment policy
  ('invoker_env', "Salmon.Builtin.Nodes.RunAs.Env": 'cleanEnv',
  'explicitEnv'); the default, 'inheritEnv', is this rewrite unchanged. It
  may also carry a working-directory policy ('invoker_cwd',
  "Salmon.Builtin.Nodes.RunAs.Cwd": 'absoluteCwd'); the default,
  'inheritCwd', leaves @cwd@ as it is.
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

    -- * Invoking a binary under an identity
    Invoker (..),
    asSelf,
    withEnvPolicy,
    envPolicyNote,
    withCwdPolicy,
    cwdPolicyNote,

    -- * The working directory of an invoked command
    CwdPolicy (..),
    inheritCwd,
    absoluteCwd,
    isInheritCwd,
    applyCwdPolicy,
    describeCwdPolicy,
    CwdPolicyFailed (..),
    checkCwdPolicy,
    Principal (..),
    DirEntry (..),
    ancestors,
    searchable,
    firstUnsearchable,
    principalOf,
    CwdUnreachable (..),
    diagnoseCwd,

    -- * The environment of an invoked command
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
    invokerRef,
    invokerOwnership,
    runAsOwnership,
    withInvoker,
    withInvokerStdin,
    withInvokerStdinTapped,
    withInvokerStdinAtUp,
    withInvokerArgAtUp,
    withInvokerIO,
    runsAsNote,

    -- * When the identity switch itself fails
    WrapperFailed (..),
    WrapperFailure (..),
    wrapperRefused,
) where

import Salmon.Builtin.Nodes.Binary (
    Command (..),
    CommandIO (..),
    Invoker (..),
    asSelf,
    envPolicyNote,
    withEnvPolicy,
    cwdPolicyNote,
    withCwdPolicy,
    invokerRef,
    invokerOwnership,
    runAsOwnership,
    withInvoker,
    withInvokerArgAtUp,
    withInvokerIO,
    withInvokerStdin,
    withInvokerStdinAtUp,
    withInvokerStdinTapped,
    runsAsNote,
    WrapperFailed (..),
    WrapperFailure (..),
    wrapperRefused,
 )
import Salmon.Builtin.Nodes.RunAs.Core
import Salmon.Builtin.Nodes.RunAs.Cwd
import Salmon.Builtin.Nodes.RunAs.Env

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
