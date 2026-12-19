{-# LANGUAGE PatternSynonyms #-}

module Salmon.Builtin.Nodes.Binary (
    Binary,
    justInstall,
    Command (..),
    withBinary,

    -- * Whose identity a command runs under
    Invoker (.., Invoker),
    asSelf,
    withEnvPolicy,
    envPolicyNote,
    withCwdPolicy,
    cwdPolicyNote,
    invokerRef,
    invokerOwnership,
    runAsOwnership,
    withInvoker,
    withInvokerStdin,
    withInvokerStdinTapped,
    withInvokerStdinAtUp,
    withInvokerArgAtUp,
    withInvokerIO,
    untrackedInvokerExec,
    untrackedInvokerOutput,
    runsAsNote,
    guardWrapper,
    WrapperFailed (..),
    WrapperFailure (..),
    wrapperRefused,
    guardWrapper,
    withBinaryStdin,
    withBinaryStdinAtUp,
    withBinaryArgAtUp,
    untrackedExec,
    untrackedExecOutput,

    -- * Where a command's output goes
    Sink (..),
    Routing (..),
    captured,
    streamed,
    streamedKeeping,
    discarded,
    appendedTo,
    defaultTailBytes,
    withBinaryWith,
    withBinaryStdinWith,
    LineTap,
    plainLines,
    withBinaryStdinTapped,
    untrackedExecWith,
    untrackedExecSpawning,
    runRouted,
    tailOf,
    CommandIO (..),
    withBinaryIO,
    untrackedExecIO,
    detachedStdin,
    execDetached,
    Report (..),
    pattern CommandSuccess,
    isCommandSuccessful,
    CommandFailed (..),
    CommandFailedSimple (..),
    checkExitCode,
) where

import Salmon.Builtin.Extension
import Salmon.Builtin.NodeLog (Channel (..))
import qualified Salmon.Builtin.NodeLog as NodeLog
import Salmon.Builtin.Nodes.Filesystem
import Salmon.Builtin.Nodes.RunAs.Core (Mechanism (..), RunAs (..), applyRunAs, describeRunAs, wrapper)
import Salmon.Builtin.Nodes.RunAs.Cwd (CwdPolicy, applyCwdPolicy, checkCwdPolicy, describeCwdPolicy, diagnoseCwd, inheritCwd)
import Salmon.Builtin.Nodes.RunAs.Env (EnvPolicy, applyRunAsEnv, describeEnvPolicy, envAtSpawn, inheritEnv)
import Salmon.Builtin.Nodes.User.Identity (Group (..), User (..))
import Salmon.Op.Actions (Act (..))
import Salmon.Op.OpGraph
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

import Control.Concurrent.Async (concurrently)
import Control.Exception (Exception, Handler (..), IOException, catches, onException, throwIO, toException, try)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.Hashable (Hashable)
import Data.Sequence (Seq, ViewL (..), (|>))
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import GHC.IO.Exception (ExitCode (..))
import GHC.TypeLits (Symbol)
import System.Directory (findExecutable)

import GHC.IO.Handle (Handle)
import System.IO (IOMode (..), hClose, hIsEOF, openFile)
import qualified System.IO as IO
import System.Process (ProcessHandle, StdStream (..), createProcess, waitForProcess, withCreateProcess)
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (CreateProcess (..), proc)

-------------------------------------------------------------------------------

data Report
    = CommandStart !CreateProcess
    | CommandStopped !CreateProcess !ExitCode !ByteString !ByteString
    | Requested !(Maybe Act') !Report
    | -- | One line a command wrote while running, under a 'Stream' sink
      -- (see 'Routing'); never emitted by a command whose output is
      -- 'captured', which is every command that does not ask otherwise.
      CommandOutput !CreateProcess !Channel !ByteString
    deriving (Show)

pattern CommandSuccess out err <-
    CommandStopped _ ExitSuccess out err

isCommandSuccessful :: Report -> Bool
isCommandSuccessful r = case r of
    (CommandStart _) -> False
    (CommandStopped _ ExitSuccess _ _) -> True
    (CommandStopped _ _ _ _) -> False
    (CommandOutput _ _ _) -> False
    (Requested _ child) -> isCommandSuccessful child

-------------------------------------------------------------------------------

{- | A proxy type to pass binaries around.

This proxy cannot be constructed directly.
-}
data Binary (wellKnownName :: Symbol) = Binary

justInstall :: Track' (Binary sym) -> Op
justInstall t = run t Binary

-- | A command declares using a command.
data Command (wellKnownName :: Symbol) arg
    = Command
    { prepare :: arg -> CreateProcess
    }

{- | Captures the property that, to use a binary one needs to inherit the
dependencies from the binary provider.

It is 'withInvoker' of 'asSelf': the command runs as the salmon process
itself, exactly as rendered, and depends on the binary and nothing else.
-}
withBinary :: Track' (Binary x) -> Command x arg -> arg -> ((Reporter Report -> IO ()) -> Op) -> Op
withBinary t = withInvoker (asSelf t)

-- | 'withInvokerStdin' of 'asSelf'.
withBinaryStdin :: Track' (Binary x) -> Command x arg -> arg -> ByteString -> ((Reporter Report -> IO ()) -> Op) -> Op
withBinaryStdin t = withInvokerStdin (asSelf t)

-------------------------------------------------------------------------------

{- | Everything needed to invoke a binary: where the binary comes from, whose
identity it runs under, and how that identity is provisioned (L1 of
@specs/multi-user-privilege-separation.md@). 'asSelf' is what every
'withBinary' is; "Salmon.Builtin.Nodes.RunAs" has the rest of the
vocabulary and re-exports this.

A node whose identity is chosen by its caller (it takes an 'Invoker' rather
than building one) must put 'invoker_runAs' in its 'mkRef' key: two
declarations of one command under two identities are two effect sites, and
with one key the fold would keep only one of them. 'RunAs' is 'Hashable'
for that. 'withInvoker' does not do it: the node, not the invoker, owns its
'ref'.

@'Invoker' binary runAs identity@ (a pattern) is the invoker with the
default environment policy, 'inheritEnv', and the default working-directory
policy, 'inheritCwd'; 'InvokerWith' names all five fields, and
'withEnvPolicy' and 'withCwdPolicy' change the policies of one. Matching
'Invoker' ignores the policies: rebuild with 'InvokerWith' to keep them.
-}
data Invoker (x :: Symbol)
    = InvokerWith
    { invoker_binary :: Track' (Binary x)
    -- ^ The binary, as for 'withBinary'.
    , invoker_runAs :: RunAs
    -- ^ Whose identity the command runs under; 'applyRunAs' renders it.
    , invoker_identity :: Track' RunAs
    {- ^ Provisions what switching to 'invoker_runAs' needs (the wrapper
    binary, the target account), made a predecessor of the node.
    'ignoreTrack' when both exist already. Never run for 'RunAsSelf', which
    switches nothing and so needs nothing.
    -}
    , invoker_env :: EnvPolicy
    {- ^ What environment the command gets ("Salmon.Builtin.Nodes.RunAs.Env").
    'inheritEnv' (the default) renders and computes nothing; any other
    policy applies to 'RunAsSelf' too, and is described by name in the
    node's notes ('envPolicyNote'), never by value. Not part of
    'invokerRef': the same command under two policies is one effect site.
    -}
    , invoker_cwd :: CwdPolicy
    {- ^ Where the command starts ("Salmon.Builtin.Nodes.RunAs.Cwd").
    'inheritCwd' (the default) renders, checks and notes nothing;
    'absoluteCwd' applies to 'RunAsSelf' too and is named in the node's
    notes ('cwdPolicyNote'). Not part of 'invokerRef', like 'invoker_env'.
    -}
    }

-- | The invoker with the default policies, 'inheritEnv' and 'inheritCwd'.
pattern Invoker :: Track' (Binary x) -> RunAs -> Track' RunAs -> Invoker x
pattern Invoker b r i <- InvokerWith b r i _ _
    where
        Invoker b r i = InvokerWith b r i inheritEnv inheritCwd

{-# COMPLETE Invoker #-}

-- | The same invoker under another environment policy.
withEnvPolicy :: EnvPolicy -> Invoker x -> Invoker x
withEnvPolicy pol inv = inv{invoker_env = pol}

-- | The same invoker under another working-directory policy.
withCwdPolicy :: CwdPolicy -> Invoker x -> Invoker x
withCwdPolicy pol inv = inv{invoker_cwd = pol}

{- | The identity invoker: the binary, no identity switch, nothing more to
provision. @'withInvoker' ('asSelf' t)@ is @'withBinary' t@: same rendered
command, same dependencies, same node.
-}
asSelf :: Track' (Binary x) -> Invoker x
asSelf t = Invoker t RunAsSelf ignoreTrack

{- | The 'Ref' of a node that takes an 'Invoker' (the node-author convention
"a node taking an 'Invoker' puts its 'RunAs' in its 'mkRef' key"):
@'mkRef' kind key@ for 'RunAsSelf', which is exactly the 'Ref' a node
converted from 'withBinary' always had, and @'mkRef' kind (key,
'invoker_runAs')@ for any other identity, so that one command declared under
two identities is two effect sites. Adding 'RunAsSelf' to the key would
change every existing node's 'Ref' ('mkRef' hashes the whole key), which is
why self keeps the bare key.
-}
invokerRef :: (Hashable key) => Invoker x -> Text -> key -> Ref
invokerRef inv kind key = case inv.invoker_runAs of
    RunAsSelf -> mkRef kind key
    r -> mkRef kind (key, r)

{- | The owner (and, for 'ViaSetpriv', the group) of a directory made for
an identity to write into; the mode is left to @mkdir@ and the umask.
'noOwnership' for 'RunAsSelf', so a node given this for self declares the
plain 'dir' it always did ('dirWith' and 'ownedOutputDir' of 'noOwnership').
-}
runAsOwnership :: RunAs -> Ownership
runAsOwnership r = case r of
    RunAsSelf -> noOwnership
    RunAsUser m (User u) ->
        Ownership
            { ownershipUser = Just u
            , ownershipGroup = case m of
                ViaSetpriv (Group g) -> Just g
                _ -> Nothing
            , ownershipMode = Nothing
            }

-- | 'runAsOwnership' of the invoker's identity: what to give an output
-- directory the invoker's command writes into ("Salmon.Builtin.Nodes.Cabal"'s
-- @installWith@, @sdistWith@, "Salmon.Builtin.Nodes.Spago"'s @bundleAppWith@).
invokerOwnership :: Invoker x -> Ownership
invokerOwnership inv = runAsOwnership inv.invoker_runAs

{- | 'tracking' the invoker's binary, then, unless it is 'RunAsSelf', adding
'runsAsNote' to the node and making its identity's provisioning a
predecessor too. 'RunAsSelf' adds no predecessor at all (not even an empty
one) and no note, so that 'asSelf' leaves the graph and the node exactly as
'withBinary' always made them. An environment policy other than
'inheritEnv' adds 'envPolicyNote' (after the identity's), and a
working-directory policy other than 'inheritCwd' adds 'cwdPolicyNote'
(last), for self too; the defaults add nothing, and with nothing to add the
node is not 'amendNode'd at all.
-}
trackingInvoker :: Invoker x -> (a -> (b, Binary x)) -> a -> (b -> Op) -> Op
trackingInvoker inv mk arg use =
    case inv.invoker_runAs of
        RunAsSelf -> noted
        r -> noted `inject` run inv.invoker_identity r
  where
    used = tracking inv.invoker_binary mk arg use
    amendments =
        [runsAsNote inv.invoker_runAs | inv.invoker_runAs /= RunAsSelf]
            <> [envPolicyNote inv.invoker_env | Just _ <- [describeEnvPolicy inv.invoker_env]]
            <> [cwdPolicyNote inv.invoker_cwd | Just _ <- [describeCwdPolicy inv.invoker_cwd]]
    noted = case amendments of
        [] -> used
        fs -> amendNode (foldl (flip (.)) id fs) used

{- | Appends 'describeCwdPolicy' (@working directory: \<base\>@) to the
node's 'notes', once; nothing for 'inheritCwd'. So that @serve@ sees a node
whose working directory changed as a changed representative.
-}
cwdPolicyNote :: CwdPolicy -> Extension -> Extension
cwdPolicyNote pol e = case describeCwdPolicy pol of
    Nothing -> e
    Just note
        | note `elem` e.notes -> e
        | otherwise -> e{notes = e.notes <> [note]}

{- | Appends 'describeEnvPolicy' (@environment: clean, keeping PATH; …@,
names only) to the node's 'notes', once; nothing for 'inheritEnv'. Like
'runsAsNote', it is what lets @serve@ see a node whose policy changed as a
changed representative. A changed /value/ of an 'explicitEnv' variable is
not seen: values are never in notes.
-}
envPolicyNote :: EnvPolicy -> Extension -> Extension
envPolicyNote pol e = case describeEnvPolicy pol of
    Nothing -> e
    Just note
        | note `elem` e.notes -> e
        | otherwise -> e{notes = e.notes <> [note]}

{- | Appends @runs as \<identity\>@ ('describeRunAs': @postgres via
runuser@) to the node's 'notes'; nothing for 'RunAsSelf'. 'withInvoker'
does this to the node its consumer returns, so that @serve@, which compares
'notes' and not closures, sees a node moved to another identity as a
changed representative (owner's decision, 2026-12-17). Only the
consumer's own node is amended ('amendNode'): its dependencies are not, and
an 'Actionless' result has nowhere to carry the note.

Appended once: a node running two commands under one invoker (nested
'withInvoker's, as @Git.repo@'s clone and pull) is amended by each, and
carries the note once.
-}
runsAsNote :: RunAs -> Extension -> Extension
runsAsNote RunAsSelf e = e
runsAsNote r e
    | note `elem` e.notes = e
    | otherwise = e{notes = e.notes <> [note]}
  where
    note = "runs as " <> describeRunAs r

{- | The command as the invoker runs it: every rendering through 'applyRunAs'
(under the environment policy, 'applyRunAsEnv', which is 'applyRunAs' for
'inheritEnv').
-}
invokedCommand :: Invoker x -> Command x arg -> Command x arg
invokedCommand inv cmd = Command (applyCwdPolicy inv.invoker_cwd . applyRunAsEnv inv.invoker_runAs inv.invoker_env . prepare cmd)

{- | Runs one command of the invoker: refuses a working-directory policy
that cannot be applied ('checkCwdPolicy') before anything starts, then
'guardWrapper'. For 'asSelf' this is the action itself.
-}
guardInvoker :: Invoker x -> IO a -> IO a
guardInvoker inv act = checkCwdPolicy inv.invoker_cwd >> guardWrapper inv.invoker_runAs act

-- | What the invoker does to the 'CreateProcess' as it is started: 'envAtSpawn'.
invokerSpawn :: Invoker x -> CreateProcess -> IO CreateProcess
invokerSpawn inv = envAtSpawn inv.invoker_runAs inv.invoker_env

{- | Runs a command as the invoker runs it, for a node that spells out its
own dependencies and notes instead of using 'withInvoker' (say, because its
stdin is read at @up@): the identity switch and working directory
('invokedCommand'), the environment policy at spawn time ('envAtSpawn'),
output 'captured', and 'guardInvoker' ('checkCwdPolicy', then
'guardWrapper'). The node must add the notes itself ('runsAsNote', then
'envPolicyNote' of 'invoker_env', then 'cwdPolicyNote' of 'invoker_cwd') and
the identity's provisioning as a predecessor. Under 'inheritEnv' and
'inheritCwd' it is
@'guardWrapper' r ('untrackedExec' ('Salmon.Builtin.Nodes.RunAs.commandAs' r cmd) arg stdin)@.
-}
untrackedInvokerExec :: Invoker x -> Command x a -> a -> ByteString -> Reporter Report -> IO ()
untrackedInvokerExec inv cmd arg stdin =
    guardInvoker inv . untrackedExecSpawning (invokerSpawn inv) captured (invokedCommand inv cmd) arg stdin

{- | Runs one command of the invoker for what it prints, for a @check@ that
reads a command's output (a @psql -c@ query, say): the identity switch and
working directory ('invokedCommand'), the environment policy at spawn time,
the given bytes on a stdin pipe (never this process's own), and
'guardInvoker' ('checkCwdPolicy', then a missing wrapper thrown as
'WrapperFailed'). Nothing is reported, and the exit code and both outputs
are the caller's to read: a non-zero exit is not thrown, a wrapper's refusal
included ('wrapperRefused' tells one). Under 'asSelf' it is
'readCreateProcessWithExitCode' of the rendered command.
-}
untrackedInvokerOutput :: Invoker x -> Command x a -> a -> ByteString -> IO (ExitCode, ByteString, ByteString)
untrackedInvokerOutput inv cmd arg stdin =
    guardInvoker inv $ do
        started <- invokerSpawn inv (prepare (invokedCommand inv cmd) arg)
        readCreateProcessWithExitCode started stdin

{- | 'withBinary' under an 'Invoker': the command is rewritten by
'applyRunAs' before it is closed over (so its 'CommandStart',
'CommandStopped' and 'CommandFailed' name the wrapper, which is what ran),
and the invoker's identity provisioning is a predecessor beside the binary.
Output is 'captured', stdin is the given bytes (here none) on a pipe, never
this process's own.

For any identity but 'RunAsSelf', the node the consumer returns also gets
'runsAsNote', and a wrapper that is missing or refuses to switch is thrown
as 'WrapperFailed' rather than 'CommandFailed' (see 'wrapperRefused').

The wrapper adds the account name (and for 'ViaSetpriv' the group name) to
argv and nothing else: an invoker never carries secret bytes, and whatever
the command itself puts in argv is as public as it always was.
-}
withInvoker :: Invoker x -> Command x arg -> arg -> ((Reporter Report -> IO ()) -> Op) -> Op
withInvoker inv cmd arg consumeIO =
    withInvokerStdinTapped captured plainLines inv cmd arg "" consumeIO

-- | 'withBinaryStdin' under an 'Invoker'; see 'withInvoker'.
withInvokerStdin :: Invoker x -> Command x arg -> arg -> ByteString -> ((Reporter Report -> IO ()) -> Op) -> Op
withInvokerStdin = withInvokerStdinTapped captured plainLines

-- | 'withBinary' with a say in where the command's output goes; see 'Routing'.
withBinaryWith :: Routing -> Track' (Binary x) -> Command x arg -> arg -> ((Reporter Report -> IO ()) -> Op) -> Op
withBinaryWith routing t cmd arg consumeIO =
    withBinaryStdinWith routing t cmd arg "" consumeIO

{- | 'withBinaryStdin' with a say in where the command's output goes.

Under a 'Stream' sink, each line the command writes is a
"Salmon.Builtin.NodeLog" line about the node the command is run by (the
enclosed 'Op'), emitted while the command is still running: that is what a
one-shot @run up@ prints, what @--json@ reports and what @run serve@ puts on
@\/events@. Those lines are /not/ also handed to the caller's 'Reporter', which
still gets 'CommandStart' and a 'CommandStopped' carrying the tail that was
kept: one line has one destination, and a recipe's reporter that prints
would otherwise print every line a second time.
-}
withBinaryStdinWith :: Routing -> Track' (Binary x) -> Command x arg -> arg -> ByteString -> ((Reporter Report -> IO ()) -> Op) -> Op
withBinaryStdinWith routing = withBinaryStdinTapped routing plainLines

{- | What becomes of one line a streamed command wrote, before it is said
about the node: the channel it was read on and its text, to the lines to say
(none to drop it, several to split it). Pure on purpose: it runs on the two
threads reading the command's streams.

It exists for a command whose output is another program's report stream
rather than prose -- a salmon run on another machine with @--json@, see
"Salmon.Builtin.Nodes.Self" -- where the line as written is not what a reader
of this node's log wants. It decides what is /said/ and nothing else: the
tail kept for 'CommandStopped' and 'CommandFailed' is the command's own
output, untouched.
-}
type LineTap = Channel -> Text -> [(Channel, Text)]

-- | Every line said as it was written, on the channel it was written to.
plainLines :: LineTap
plainLines channel line = [(channel, line)]

{- | 'withBinaryStdinWith' with a 'LineTap' between the command's streamed
lines and the node's log. Without a 'Stream' sink in the 'Routing' there are
no lines and the tap is never called.
-}
withBinaryStdinTapped :: Routing -> LineTap -> Track' (Binary x) -> Command x arg -> arg -> ByteString -> ((Reporter Report -> IO ()) -> Op) -> Op
withBinaryStdinTapped routing tap t = withInvokerStdinTapped routing tap (asSelf t)

{- | 'withBinaryStdinTapped' under an 'Invoker'; see 'withInvoker'. Every
@withBinary*@ and @withInvoker*@ running a 'Command' whose argument and
stdin are known at graph build is this one.
-}
withInvokerStdinTapped :: Routing -> LineTap -> Invoker x -> Command x arg -> arg -> ByteString -> ((Reporter Report -> IO ()) -> Op) -> Op
withInvokerStdinTapped routing tap inv cmd0 arg stdin consumeIO =
    -- we use laziness here so that the Ref we add as Referral is the Ref from the enclosed Op (which has a circular dep itself)
    let cmd = invokedCommand inv cmd0
        mk a = (guardInvoker inv . untrackedExecSpawning (invokerSpawn inv) routing cmd a stdin, Binary)
        -- wrap consumer by capturing the reporter being passed around
        fconsume :: (Reporter Report -> IO ()) -> Op
        fconsume f =
            let
                g :: Reporter Report -> IO ()
                g r = f (nodeLogTap tap (opAct ret) (contramap (Requested (opAct ret)) r))
             in
                consumeIO g
        ret = trackingInvoker inv mk arg fconsume
     in ret

{- | 'withBinaryStdin' for a command whose stdin can only be made at @up@
time: the enclosed 'Op' is handed a runner taking the bytes, and the
dependency on the binary is the same as 'withBinaryStdin''s. For bytes that
need fresh randomness on each application (a salted verifier, see
"Salmon.Builtin.Nodes.Postgres"), which a value fixed at graph build cannot
carry. Output is 'captured'.
-}
withBinaryStdinAtUp :: Track' (Binary x) -> Command x arg -> arg -> ((ByteString -> Reporter Report -> IO ()) -> Op) -> Op
withBinaryStdinAtUp t = withInvokerStdinAtUp (asSelf t)

-- | 'withBinaryStdinAtUp' under an 'Invoker'; see 'withInvoker'.
withInvokerStdinAtUp :: Invoker x -> Command x arg -> arg -> ((ByteString -> Reporter Report -> IO ()) -> Op) -> Op
withInvokerStdinAtUp inv cmd0 arg consumeIO =
    let cmd = invokedCommand inv cmd0
        mk a = (\stdin -> guardInvoker inv . untrackedExecSpawning (invokerSpawn inv) captured cmd a stdin, Binary)
        fconsume :: (ByteString -> Reporter Report -> IO ()) -> Op
        fconsume f =
            consumeIO (\stdin r -> f stdin (nodeLogTap plainLines (opAct ret) (contramap (Requested (opAct ret)) r)))
        ret = trackingInvoker inv mk arg fconsume
     in ret

{- | 'withBinary' for a command whose argument can only be made at @up@
time: the enclosed 'Op' is handed a runner taking the argument, and the
dependency on the binary is the same as 'withBinary''s. For a path chosen
when the node is applied (a fresh temporary file the command writes into,
see "Salmon.Builtin.Nodes.Podman".@pushImageId@), which a value fixed at
graph build cannot carry. Output is 'captured', stdin is empty.
-}
withBinaryArgAtUp :: Track' (Binary x) -> Command x arg -> ((arg -> Reporter Report -> IO ()) -> Op) -> Op
withBinaryArgAtUp t = withInvokerArgAtUp (asSelf t)

-- | 'withBinaryArgAtUp' under an 'Invoker'; see 'withInvoker'.
withInvokerArgAtUp :: Invoker x -> Command x arg -> ((arg -> Reporter Report -> IO ()) -> Op) -> Op
withInvokerArgAtUp inv cmd0 consumeIO =
    let cmd = invokedCommand inv cmd0
        mk () = (\a -> guardInvoker inv . untrackedExecSpawning (invokerSpawn inv) captured cmd a "", Binary)
        fconsume f =
            consumeIO (\a r -> f a (nodeLogTap plainLines (opAct ret) (contramap (Requested (opAct ret)) r)))
        ret = trackingInvoker inv mk () fconsume
     in ret

{- | Sends the lines of a streamed command to "Salmon.Builtin.NodeLog" under
the node's 'Ref' and everything else to the given reporter. With no node to
name, everything goes to the reporter.
-}
nodeLogTap :: LineTap -> Maybe Act' -> Reporter Report -> Reporter Report
nodeLogTap tap mact r = ReporterM $ \rep ->
    case (mact, rep) of
        (Just act, CommandOutput _ channel line) ->
            mapM_
                (\(c, l) -> NodeLog.emit (NodeLog.Line act.extension.ref c l))
                (tap channel (decodeLine line))
        _ -> runReporter r rep

decodeLine :: ByteString -> Text
decodeLine = Text.dropWhileEnd (== '\r') . Text.decodeUtf8With Text.lenientDecode

{- | Runs the command and, unlike a naive shell-out, does not swallow a
non-zero exit: after reporting 'CommandStopped' (so the failure is still
visible in the 'Report' stream either way), it throws 'CommandFailed'. This
is what lets "Salmon.Actions.UpDown".'Salmon.Actions.UpDown.upTree' actually
notice a failing command instead of blindly running every dependent as if it
had succeeded.
-}
untrackedExec :: Command x a -> a -> ByteString -> (Reporter Report -> IO ())
untrackedExec = untrackedExecWith captured

{- | 'untrackedExec' with a say in where the command's output goes. A
'Stream'ed line is reported as 'CommandOutput' when it is read; what
'CommandStopped' and 'CommandFailed' carry is what the 'Routing' kept.
-}
untrackedExecWith :: Routing -> Command x a -> a -> ByteString -> (Reporter Report -> IO ())
untrackedExecWith = untrackedExecSpawning pure

{- | 'untrackedExecWith' with a last change to the 'CreateProcess' that is
started, made after it is rendered and before 'CommandStart'. Every report
and 'CommandFailed' carries the rendered one: what the change adds (an
invoker's computed environment, see "Salmon.Builtin.Nodes.RunAs.Env") is
never in report text. With 'pure' it is 'untrackedExecWith'.
-}
untrackedExecSpawning :: (CreateProcess -> IO CreateProcess) -> Routing -> Command x a -> a -> ByteString -> (Reporter Report -> IO ())
untrackedExecSpawning atSpawn routing binary arg dat = \r -> do
    let p = prepare binary arg
    started <- atSpawn p
    runReporter r (CommandStart p)
    (code, out, err) <- runRouted routing (\channel line -> runReporter r (CommandOutput p channel line)) started dat
    runReporter r (CommandStopped p code out err)
    case code of
        ExitSuccess -> pure ()
        ExitFailure n -> throwIO (CommandFailed p n out err)

{- | 'untrackedExec' for a caller that wants the command's standard output
back — a @git rev-parse@, a @dig +short@ — under the same rule about exit
codes: non-zero throws 'CommandFailed', so what is handed back is always
the output of a command that succeeded.
-}
untrackedExecOutput :: Command x a -> a -> ByteString -> Reporter Report -> IO ByteString
untrackedExecOutput binary arg dat r = do
    let p = prepare binary arg
    runReporter r (CommandStart p)
    (code, out, err) <- readCreateProcessWithExitCode p dat
    runReporter r (CommandStopped p code out err)
    case code of
        ExitSuccess -> pure out
        ExitFailure n -> throwIO (CommandFailed p n out err)

-------------------------------------------------------------------------------

{- | Where one of a command's two output streams goes.

The choice is the node author's, per command, and there is no global switch,
because the right answer depends on what the command prints: a build wants
to be followed while it runs, and a CLI that prints a token, or a @psql@
that echoes the statement it failed on, must never be.
-}
data Sink
    = {- | Held in memory, whole, until the command exits, and handed to the
      final report. What every command did before there was a choice, and
      still the default.
      -}
      Capture
    | {- | Reported line by line as the command writes it, /and/ kept for the
      final report — but only the last so many bytes of it (see 'tailOf'),
      so that a build printing megabytes does not sit in memory until it
      ends. Not for a command whose output can hold a secret: a streamed
      line is public the moment it is read.
      -}
      Stream !Int
    | -- | Sent to @\/dev\/null@. The final report carries nothing for it.
      Discard
    | {- | Appended to this file, which is created if missing. The final
      report carries nothing for it; the file is the caller's to name,
      rotate and protect.
      -}
      AppendTo !FilePath
    deriving (Eq, Ord, Show)

-- | A 'Sink' for each of the two streams.
data Routing = Routing
    { stdoutTo :: !Sink
    , stderrTo :: !Sink
    }
    deriving (Eq, Ord, Show)

-- | Both streams 'Capture'd: the default, and what 'withBinary' and 'untrackedExec' do.
captured :: Routing
captured = Routing Capture Capture

-- | Both streams 'Stream'ed, keeping 'defaultTailBytes' of each.
streamed :: Routing
streamed = streamedKeeping defaultTailBytes

-- | Both streams 'Stream'ed, keeping this many bytes of each for the final report.
streamedKeeping :: Int -> Routing
streamedKeeping n = Routing (Stream n) (Stream n)

-- | Both streams 'Discard'ed.
discarded :: Routing
discarded = Routing Discard Discard

-- | Both streams appended to one file, in the order the command wrote them.
appendedTo :: FilePath -> Routing
appendedTo path = Routing (AppendTo path) (AppendTo path)

-- | 64 KiB: what 'streamed' keeps of each stream.
defaultTailBytes :: Int
defaultTailBytes = 64 * 1024

{- | Run a process with its output routed, feeding it @dat@ on standard
input, and hand back its exit code with what each 'Sink' kept. The callback
is called once per line of a 'Stream'ed stream, from the thread reading that
stream, as the line is read; the two streams are read concurrently, so it
may be called from two threads at once.

'captured' is exactly @readCreateProcessWithExitCode@, as before. Anything
else is run here: both pipes are drained /while/ the process runs (a process
that fills a pipe nobody reads blocks forever), a process that does not read
its standard input is not an error, and an exception — the node's thread
being cancelled — terminates the process on the way out
('withCreateProcess'). As with the captured form, whatever the caller's
'CreateProcess' said about its three standard streams is overridden.
-}
runRouted :: Routing -> (Channel -> ByteString -> IO ()) -> CreateProcess -> ByteString -> IO (ExitCode, ByteString, ByteString)
runRouted routing onLine p dat
    | routing == captured = readCreateProcessWithExitCode p dat
    | otherwise =
        withStreams routing $ \outStream errStream ->
            withCreateProcess p{std_in = CreatePipe, std_out = outStream, std_err = errStream} $ \mIn mOut mErr ph -> do
                (out, (err, ())) <-
                    concurrently
                        (drain routing.stdoutTo Stdout mOut)
                        (concurrently (drain routing.stderrTo Stderr mErr) (feed mIn))
                code <- waitForProcess ph
                pure (code, out, err)
  where
    -- a process that exits, or closes its standard input, without reading
    -- all of it is not a failure of the command: its exit code is
    feed :: Maybe Handle -> IO ()
    feed Nothing = pure ()
    feed (Just h) = do
        _ <- try (ByteString.hPut h dat >> hClose h) :: IO (Either IOException ())
        _ <- try (hClose h) :: IO (Either IOException ())
        pure ()

    drain :: Sink -> Channel -> Maybe Handle -> IO ByteString
    drain _ _ Nothing = pure ""
    drain sink channel (Just h) = case sink of
        Stream keep -> streamLines keep channel h
        _ -> ByteString.hGetContents h

    streamLines :: Int -> Channel -> Handle -> IO ByteString
    streamLines keep channel h = go emptyTail
      where
        go acc = do
            eof <- hIsEOF h
            if eof
                then pure (renderTail acc)
                else do
                    line <- C8.hGetLine h
                    onLine channel line
                    go (pushTail keep line acc)

-- | The 'StdStream' each sink asks of the process, with whatever file it
-- needs open for as long as the process runs.
withStreams :: Routing -> (StdStream -> StdStream -> IO a) -> IO a
withStreams routing k =
    case (routing.stdoutTo, routing.stderrTo) of
        -- one file, one handle: two handles on one path would be refused by
        -- the runtime's own file locking, and would interleave badly anyway
        (AppendTo a, AppendTo b)
            | a == b -> IO.withFile a AppendMode $ \h -> k (UseHandle h) (UseHandle h)
        (o, e) -> withStream o $ \outStream -> withStream e $ \errStream -> k outStream errStream
  where
    withStream :: Sink -> (StdStream -> IO a) -> IO a
    withStream sink f = case sink of
        Capture -> f CreatePipe
        Stream _ -> f CreatePipe
        Discard -> IO.withFile "/dev/null" WriteMode (f . UseHandle)
        AppendTo path -> IO.withFile path AppendMode (f . UseHandle)

-- | The last lines of a stream, and how many bytes they are.
data Tail = Tail !Int !(Seq ByteString)

emptyTail :: Tail
emptyTail = Tail 0 Seq.empty

{- | Add a line, then forget lines from the front until what is kept fits in
@keep@ bytes (each line counted with its newline). The newest line is never
forgotten whole: one longer than @keep@ is cut down to its last bytes.
-}
pushTail :: Int -> ByteString -> Tail -> Tail
pushTail keep line (Tail size ls) = trim (Tail (size + cost line) (ls |> line))
  where
    cost l = ByteString.length l + 1
    trim t@(Tail n kept)
        | n <= keep = t
        | otherwise = case Seq.viewl kept of
            EmptyL -> t
            l :< rest
                | Seq.null rest ->
                    let cut = ByteString.drop (ByteString.length l - max 0 (keep - 1)) l
                     in Tail (cost cut) (Seq.singleton cut)
                | otherwise -> trim (Tail (n - cost l) rest)

renderTail :: Tail -> ByteString
renderTail (Tail _ ls) = C8.unlines (toList ls)

{- | What a 'Stream' sink keeping @keep@ bytes hands to the final report for
a stream made of these lines: the longest run of whole trailing lines that
fits, each ended by a newline. Pure, and what 'runRouted' does line by line.
-}
tailOf :: Int -> [ByteString] -> ByteString
tailOf keep = renderTail . foldl (flip (pushTail keep)) emptyTail

-- | Thrown by 'untrackedExec' (and so, transitively, by every node built on 'withBinary') on a non-zero exit.
data CommandFailed
    = CommandFailed
    { commandFailed_process :: CreateProcess
    , commandFailed_exitCode :: Int
    , commandFailed_stdout :: ByteString
    , commandFailed_stderr :: ByteString
    }

instance Show CommandFailed where
    show e =
        mconcat
            [ "command failed (exit "
            , show e.commandFailed_exitCode
            , "): "
            , show (cmdspec e.commandFailed_process)
            , "\nstdout:\n"
            , C8.unpack e.commandFailed_stdout
            , "\nstderr:\n"
            , C8.unpack e.commandFailed_stderr
            ]

instance Exception CommandFailed

{- | A minimal variant of 'CommandFailed' for call sites that only have a
human-readable label for what ran, not the full 'CreateProcess' (e.g. those
built on 'withBinaryIO', which hands back a raw 'ProcessHandle' rather than
a checked result — see "Salmon.Builtin.Nodes.WireGuard" for an example).
-}
data CommandFailedSimple = CommandFailedSimple String Int

instance Show CommandFailedSimple where
    show (CommandFailedSimple label n) = mconcat ["command failed (exit ", show n, "): ", label]

instance Exception CommandFailedSimple

checkExitCode :: String -> ExitCode -> IO ()
checkExitCode _ ExitSuccess = pure ()
checkExitCode label (ExitFailure n) = throwIO (CommandFailedSimple label n)

-------------------------------------------------------------------------------

{- | Thrown in place of 'CommandFailed' (or of the 'IOException' a missing
program raises) by a 'withInvoker' node whose identity switch failed: the
wrapper (@sudo@, @runuser@, @setpriv@) could not be started, or started and
refused, so the command itself never ran. Telling the two apart matters to
the operator: a failed command is the node's business, a failed wrapper is
the box's (a sudoers rule, a missing account, salmon not running as root).
Never thrown for 'RunAsSelf', which has no wrapper.

Its 'Show', which is what a report's failure text is, names the identity,
the wrapper's exit code and a fixed hint per mechanism, and nothing that
the command or the wrapper printed: 'wrapperFailed_stderr' keeps the
wrapper's first line of standard error for a caller that wants it, but it
is not public text.
-}
data WrapperFailed
    = WrapperFailed
    { wrapperFailed_runAs :: RunAs
    , wrapperFailed_failure :: WrapperFailure
    , wrapperFailed_stderr :: ByteString
    }

-- | How an identity switch failed.
data WrapperFailure
    = -- | The wrapper program could not be started: it is not on @PATH@.
      WrapperMissing
    | -- | The wrapper ran and refused to switch, with this exit code.
      WrapperRefused !Int
    deriving (Show, Eq)

instance Show WrapperFailed where
    show e =
        mconcat
            [ "identity switch failed, the command did not run: could not run as "
            , Text.unpack (describeRunAs e.wrapperFailed_runAs)
            , " ("
            , case e.wrapperFailed_failure of
                WrapperMissing -> prog <> " is not on this process's PATH"
                WrapperRefused n -> prog <> " refused, exit " <> show n <> "; " <> hint
            , ")"
            ]
      where
        prog = maybe "the wrapper" fst (wrapper e.wrapperFailed_runAs)
        hint = case e.wrapperFailed_runAs of
            RunAsSelf -> "no wrapper"
            RunAsUser m _ -> case m of
                ViaSudo -> "it needs a sudoers rule allowing this without a password, and an existing account"
                ViaRunuser -> "it needs salmon to run as root, and an existing account"
                ViaSetpriv _ -> "it needs salmon to run as root (or with CAP_SETUID and CAP_SETGID), and an existing account and group"

instance Exception WrapperFailed

{- | Whether a non-zero exit of a command run under this 'RunAs' is its
wrapper refusing rather than the command failing, from the exit code and
the command's standard error. A heuristic, since both come back as one
process's exit: the first line of standard error must be the wrapper's own
(@sudo: @, @runuser: @, @setpriv: @; for @sudo@ also its unprefixed
@… is not in the sudoers file@ and @Sorry, user …@), and not the wrapper
saying it could not start the command (@failed to execute@, @command not
found@), which is the command's failure under that identity. A command that
itself prints such a first line and fails is misread as its wrapper.
'RunAsSelf' never is.
-}
wrapperRefused :: RunAs -> Int -> ByteString -> Bool
wrapperRefused r code err =
    case (r, wrapper r) of
        (RunAsUser m _, Just (prog, _)) | code /= 0 ->
            case take 1 (C8.lines err) of
                [l] -> (own prog l || sudoOwn m l) && not (couldNotStart l)
                _ -> False
        _ -> False
  where
    own prog l = (C8.pack prog <> ": ") `C8.isPrefixOf` l
    sudoOwn ViaSudo l = "is not in the sudoers file" `C8.isInfixOf` l || "Sorry, user " `C8.isPrefixOf` l
    sudoOwn _ _ = False
    couldNotStart l = "failed to execute " `C8.isInfixOf` l || ": command not found" `C8.isSuffixOf` C8.dropWhileEnd (== '\r') l

{- | Runs a command under a 'RunAs', turning a failure of its wrapper into
'WrapperFailed': a 'CommandFailed' that 'wrapperRefused' reads as the
wrapper's, or an 'IOException' raised while the wrapper program cannot be
found on @PATH@. Any other 'CommandFailed' becomes
"Salmon.Builtin.Nodes.RunAs.Cwd".'CwdUnreachable' when 'diagnoseCwd' finds
the account cannot enter the command's working directory (the original
failure is kept in it and shown after). Every other exception passes
through unchanged, and 'RunAsSelf' is the action itself.
-}
guardWrapper :: RunAs -> IO a -> IO a
guardWrapper RunAsSelf act = act
guardWrapper r act = case wrapper r of
    Nothing -> act
    Just (prog, _) ->
        act
            `catches` [ Handler $ \(e :: CommandFailed) ->
                            if wrapperRefused r e.commandFailed_exitCode e.commandFailed_stderr
                                then throwIO (WrapperFailed r (WrapperRefused e.commandFailed_exitCode) (firstLine e.commandFailed_stderr))
                                else diagnoseCwd r e.commandFailed_process (toException e) >>= maybe (throwIO e) throwIO
                      , Handler $ \(e :: IOException) -> do
                            found <- findExecutable prog
                            case found of
                                Nothing -> throwIO (WrapperFailed r WrapperMissing "")
                                Just _ -> throwIO e
                      ]
  where
    firstLine = mconcat . take 1 . C8.lines

type RunningCommand = (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle)

{- | A more general Command where more side-effects are allowed to generate the command and more information is returned.
we recommend using Command until this is no longer practical
intended use case is to redirect inputs/outputs but the mechanism could be abused to significantly alter the command being run based on runtime info (i.e., best avoided)
arg and ioarg allow to split a deterministic arg, which can be directly tracked, and an ioarg that will exist only when executing up/down effects
-}
data CommandIO (wellKnownName :: Symbol) arg ioarg
    = CommandIO
    { prepareIO :: arg -> ioarg -> IO CreateProcess
    }

withBinaryIO :: Track' (Binary x) -> CommandIO x arg ioarg -> arg -> ((ioarg -> IO RunningCommand) -> Op) -> Op
withBinaryIO t = withInvokerIO (asSelf t)

{- | 'withBinaryIO' under an 'Invoker': the 'CreateProcess' the 'CommandIO'
makes is rewritten by 'applyRunAs' once made, so the two ways of rendering a
command do not diverge. Standard input is detached as for 'withBinaryIO'.

The caller waits for the process and reads its exit code itself, so of
'WrapperFailed' only 'WrapperMissing' can be raised here (when the wrapper
cannot be started); a wrapper that starts and refuses is the caller's
non-zero exit, as any command's.
-}
withInvokerIO :: Invoker x -> CommandIO x arg ioarg -> arg -> ((ioarg -> IO RunningCommand) -> Op) -> Op
withInvokerIO inv cmd0 arg consumeIO =
    let cmd = CommandIO (\a io -> prepareIO cmd0 a io >>= invokerSpawn inv . applyCwdPolicy inv.invoker_cwd . applyRunAsEnv inv.invoker_runAs inv.invoker_env)
        mk a = (guardInvoker inv . untrackedExecIO cmd a, Binary)
     in trackingInvoker inv mk arg consumeIO

{- | Starts the command. A command that says nothing about its standard
input gets @\/dev\/null@, not this process's own (see 'detachedStdin'); one
that names a handle or asks for a pipe gets what it asked for.
-}
untrackedExecIO :: CommandIO x a ioarg -> a -> (ioarg -> IO RunningCommand)
untrackedExecIO binary arg = \ioarg -> do
    p <- prepareIO binary arg ioarg
    detachedStdin p createProcess

{- | Runs a process-starting action on the given 'CreateProcess' with its
standard input detached from this process's: where the process would
/inherit/ it ('Inherit', the default of 'proc'), it reads @\/dev\/null@
instead. A 'CreateProcess' that names its own input ('UseHandle',
'CreatePipe', 'NoStream') is passed through untouched.

No process started for a node may inherit the standard input of the pass
that runs it. Under @run serve@ that input is the command channel (a
terminal, a script, a fifo), so a child that prompts — a @gcloud@ asking
whether to enable an API, an @ssh@ asking about a host key — blocks the pass
with nothing in the reports saying a node is waiting on input, and competes
with the loop's own reader for the bytes: it can eat a @quit@, and a line
meant for the loop can answer its prompt. With @\/dev\/null@ a prompt reads
end-of-file at once and the command fails or takes its default.

It is @\/dev\/null@ rather than a closed descriptor ('NoStream') because a
child whose descriptor 0 is closed hands that number to the next file it
opens. 'untrackedExec' and friends need none of this: they give the child a
pipe holding exactly the bytes the node passed, then close it.
-}
detachedStdin :: CreateProcess -> (CreateProcess -> IO a) -> IO a
detachedStdin p start = case std_in p of
    Inherit -> do
        devnull <- openFile "/dev/null" ReadMode
        -- 'createProcess' closes a 'UseHandle' handle in this process once
        -- the child has it; closing twice is harmless.
        (start p{std_in = UseHandle devnull} <* hClose devnull) `onException` hClose devnull
    _ -> start p

{- | Runs a command the way salmon runs its own — an empty standard input
that is closed at once, a non-zero exit thrown as 'CommandFailed' — and hands
back its standard output. For an @up@ or a @check@ written outside this
library that would otherwise reach for 'System.Process.callProcess', which
inherits the pass's standard input (see 'detachedStdin' for why that must
not happen).
-}
execDetached :: CreateProcess -> IO ByteString
execDetached p = do
    (code, out, err) <- readCreateProcessWithExitCode p ""
    case code of
        ExitSuccess -> pure out
        ExitFailure n -> throwIO (CommandFailed p n out err)
