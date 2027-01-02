{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | A long-running convergence loop, fed a stream of seeds.

Where @run up@ is a one-shot "expand this one directive and walk it once",
'serve' keeps a 'World' around: a set of seeds that have been declared, the
graphs those seeds evaluated to, and — unified across all of them by 'Ref' —
a per-node 'NodeState' saying which 'Direction' that node is wanted in and
whether it has 'Converged' there yet.

The unit of input is a /declaration/: a seed, plus what to do with it (see
'ServeCommand'). Declaring a seed evaluates it and folds the result into two
structures: 'worldMagma', one representative per node keyed by 'Ref' (what
each node /is/), and 'worldLedger', a "Salmon.Op.Ledger" entry per
declaration saying which nodes and which precedence edges that declaration
asks for. A @down@ retracts its entry rather than deleting it, because a
retracted declaration's /edges/ are exactly what says what order to take its
nodes down in. From the ledger everything else is derived:

  * a node some live declaration asks for is wanted 'TurnUp';
  * a node this world still tracks and no live declaration still asks for is
    wanted 'TurnDown';
  * flipping a node's direction resets it to 'Pending', so it gets applied
    again in the new direction.

An 'Epoch' — the seed, the directive, and the graph it evaluated to — is
kept only while its declaration is live, because the only thing still needing
a graph is the up pass. The teardown works off the magma and the ledger, so
storage is bounded by node count and by how many declarations are live or
retiring, not by the shape of what has been declared.

Convergence then runs — after every declaration, and on demand via
@converge@ — as one teardown pass followed by one bring-up pass, each of
which is just "Salmon.Actions.UpDown".'UpDown.downTreeWith' /
'UpDown.upTreeWith' over the relevant graphs with a 'UpDown.Gate' that
filters down to the nodes wanted in that pass and not yet converged. The
dependency ordering, the dedup-by-'Ref', and the "a failed node blocks
whatever depended on it" containment therefore behave exactly as they do for
@run up@ / @run down@; the only thing this module adds on top is the memory
of what has already been done. Nodes that end a pass 'Errored' or 'Blocked'
stay non-converged and are retried by the next pass.

That memory is bounded, which matters for a process meant to stay up: a
node leaves when it has settled down, a contribution leaves once none of its
nodes is still on its way down, and an epoch leaves as soon as its
declaration is retired or superseded. 'resettle' collects after every
declaration and every convergence; see 'prune' for the rules. What survives collection is
'worldLog', one small line per declaration ever made, which is what
@history@ prints — so the record of /what was declared/ outlives the graphs
that were declared.

== Between passes, the nodes are tended

A convergence pass is one attempt at whatever is outstanding, and then it is
over. That leaves a gap this loop used to have no answer for: an effect that
goes away on its own — a service that dies, a file something else deletes —
is not noticed until somebody types @converge@.

So while this loop is idle, every node it knows has a machine of its own
("Salmon.Actions.Upkeep"), running in whatever direction the node is wanted.
A node wanted up rechecks its own effect on an adaptive delay and runs @up@
again if it has gone; a node wanted down retries its @down@ until it works,
then stops.

/Idle/ is exactly the condition, and it is 'loop' that enforces it: the
machines start when nothing is waiting in the input and stand down before any
command is handled (stopping /waits for/ an @up@ or @down@ in flight rather
than interrupting one, since a half-applied effect is worse than a slow
command). Two things fall out, and the second is the reason:

  * a piped script has every line, end-of-input included, queued before the
    first pass finishes, so it is never supervised at all — @serve \< script@
    stays a deterministic sequence of passes;
  * there is nothing to race. Starting machines and then stopping them
    because a command had been sitting in the queue all along would make
    "was this node acted on?" depend on thread timing.

@supervise off@ stops them for good and leaves every effect exactly as it is:
@off@ is not a teardown. Note also that a restricted @converge --select@
scopes the /pass/, not the standing watch — a node the pass skipped is still
tended once the loop goes idle.

== Where the lines come from

The loop reads one inbox. What fills it is a list of 'Producer's, each on a
thread of its own, each pushing 'Line's tagged with the 'Origin' that typed
them; 'serveWith' is the one-producer case, standard input, and behaves
exactly as it did when the loop read a 'Handle' directly. The inbox is still
the loop's whole notion of idle — machines are tended while it is empty and
stand down before any command, whoever typed it — and a piped script is
still every line queued before the first pass ends. Two producers
interleave at line granularity and nothing more: a command is handled whole
before the next is read, and the order in which two producers' lines land
in the inbox is the order they are handled.

One decision is new with the list. /Only standard input's end of input ends
the loop./ Any other producer's 'Eof' is not a command — nothing is about to
act, so the machines are not stood down for it — and the loop reads on; a
socket client hanging up or a fetcher going quiet must not take the server
with it. A loop with no 'Stdin' producer at all therefore ends only on
@quit@. Such a producer hanging up is reported, as 'HungUp', at the moment
the loop reads its 'Eof' — which, the inbox being one queue, is after every
line it typed has been handled. Whoever holds a connection for that origin
can close it on that report and know nothing typed on it is still pending.

== Whose report is it

A report emitted while a command is handled belongs to whoever typed the
command; one emitted between commands (the tending machines' own) belongs
to nobody in particular. 'serveAttributed' says which, by stamping every
report with the 'Origin' of the line being handled — 'Nothing' outside a
command — through 'Attributed'. That is what lets a second client be
answered on its own connection rather than on the loop's standard output
("Salmon.Actions.Serve.Socket"); 'serveProducers' is the same loop with the
stamp thrown away.

This is what replaced @serveWakingWith@, an "these nodes want attention" hook
nothing in the repo ever drove. It was there because a node had no state of
its own to block on; now one does, so the hook is not a smaller version of
this — it is unnecessary. Restart policy and watchdogs are per-node and live
in "Salmon.Op.Supervision".
-}
module Salmon.Actions.Serve (
    -- * Running
    serve,
    serveWith,
    serveProducers,
    serveAttributed,
    serveFollowing,
    serveObserved,
    serveObservedWith,
    serveSaying,
    serveSayingWith,
    serveSayingEnding,
    serveJournaled,
    Ending (..),
    quitRefusedText,
    Followed (..),
    AppliedDocument (..),
    RefusedDocument (..),
    BinaryStatus (..),
    BinaryState (..),
    renderBinaryState,
    renderBinary,
    Rest (..),
    Mode (..),
    renderMode,

    -- * The journal
    Journaled (..),
    openJournaled,
    journaledLabels,
    replayWorld,

    -- * Input producers
    Producer (..),
    Line (..),
    keptAtShutdownCone,
    Origin (..),
    Provenance (..),
    renderOrigin,
    originName,
    handleProducer,
    stdinProducer,
    linesProducer,
    quoteArg,

    -- * Attributing reports
    Attributed (..),

    -- * Input language
    ServeCommand (..),
    Declaration (..),
    Selection (..),
    noSelection,
    Topic,
    parseServeCommand,
    parseSelection,
    tokenize,

    -- * World state
    World (..),
    Collision (..),
    emptyWorld,
    Epoch (..),
    EpochId (..),
    LogEntry (..),
    worldLogLimit,
    NodeState (..),
    Direction (..),
    Convergence (..),

    -- * Reading a world
    worldDag,
    worldPaths,
    historyLinesMatching,

    -- * Reporting
    Report (..),
    reportText,
    renderReport,
) where

import Control.Comonad.Cofree (Cofree)
import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.STM (TChan, TVar, atomically, isEmptyTChan, newTChanIO, readTChan, writeTChan)
import Control.Exception (IOException, SomeException, finally, try)
import Control.Monad (forM_, unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, decode, eitherDecode, encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseEither)
import Data.Bifunctor (first, second)
import Data.ByteString.Lazy (ByteString)
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isSpace)
import Data.Foldable (traverse_)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (nub, sortOn)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Data.Time.Clock (UTCTime)
import System.IO (Handle, hFlush, hGetLine, hIsEOF, stdout)
import System.Timeout (timeout)

import qualified Salmon.Actions.Query as Query
import qualified Salmon.Actions.Concurrent as Concurrent
import Salmon.Actions.Serve.Certificate (CertificateStatus, renderCertificate)
import Salmon.Actions.Serve.Journal (Journal, JournalStatus, renderJournal)
import qualified Salmon.Actions.Serve.Journal as Journal
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Actions.UpDown (Requirement (..))
-- imported with their field selectors: OverloadedRecordDot only solves
-- HasField for fields that are in scope.
import Salmon.Builtin.Extension (Extension (..), Op, Track', evalDeps)
import qualified Salmon.Builtin.NodeLog as NodeLog
import Salmon.Op.Actions (Act (..), ShortHand)
import Salmon.Op.Concurrency (ConcurrencyLimit)
import Salmon.Op.KeptAtShutdown (isKeptAtShutdown)
import Salmon.Op.Configure (Configure, gen)
import Salmon.Op.Graph (Graph)
import Salmon.Op.Dag (Dag)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ledger (Ledger)
import qualified Salmon.Op.Ledger as Ledger
import Salmon.Op.Ledger (Contribution (..))
import qualified Salmon.Op.Mailbox as Mailbox
import Salmon.Op.Reattach (reattaches)
import Salmon.Op.Ref (Ref, unRef)
import Salmon.Op.Rewrite (Phase (..), Rewrite, Rewritten)
import qualified Salmon.Op.Rewrite as Rewrite
-- 'Direction' used to be declared here, identically. It belongs with the
-- per-node state now that a node has state of its own, and is re-exported
-- from this module so nothing that named 'Serve.TurnUp' had to change.
import Salmon.Op.Status (Direction (..))
import qualified Salmon.Op.Status as MachineStatus
import Salmon.Op.Supervision (Micros (..))
import qualified Salmon.Op.Window as Window
import Salmon.Op.Track (run)
import Salmon.Reporter
import qualified Salmon.Actions.Upkeep as Upkeep
import Salmon.Builtin.Question (QuestionView)
import qualified Salmon.Builtin.Question as Question

-------------------------------------------------------------------------------

-- | How far a node is from its wanted 'Direction'.
data Convergence
    = -- | never applied in the current direction (new node, or the
      -- direction just flipped under it)
      Pending
    | -- | (I6): was 'Converged', but a later declaration replaced this
      -- 'Ref''s representative with one 'Dag.sameRepresentative' calls
      -- different — so what it means to be converged may have changed too.
      -- Treated exactly like 'Pending' by 'gateFor' (anything but
      -- 'Converged' is worth a pass's attention): the node is handed to
      -- 'UpDown.upDag' again, which asks its own @check@ before doing
      -- anything, same as ever. A node with a content-comparing @check@
      -- (e.g. 'Salmon.Builtin.Nodes.Filesystem.filecontents') settles
      -- straight back to 'Converged' at the cost of one @check@ if the new
      -- declaration didn't actually change what it writes; a node with no
      -- @check@ gets exactly what it already gets under a bare 'Pending' —
      -- an unconditional @up@, which the idempotency convention every node
      -- author is already asked to follow makes safe. Kept as its own
      -- constructor rather than folded into 'Pending' so @status@ can tell
      -- "never touched" from "was up, now re-verifying".
      Stale
    | -- | applied in the current direction, or found to already be there
      Converged
    | -- | the last attempt threw; will be retried
      Errored
    | -- | the last attempt never ran because a neighbour failed; will be retried
      Blocked
    | -- | a question nobody has answered yet ("Salmon.Builtin.Question"): not
      -- a failure; looked at again until there is an answer
      Waiting
    deriving (Show, Eq, Ord)

{- | What 'serve' remembers about one node of the unified graph. Keyed by
'Ref', so the same node reached through several seeds' graphs is one entry.
-}
data NodeState = NodeState
    { nodeShorthand :: !ShortHand
    , nodeHelp :: !Text
    , nodeDirection :: !Direction
    , nodeConvergence :: !Convergence
    , nodeStatus :: !(Maybe MachineStatus.Status)
    -- ^ (R3). What this node's machine last had to say for itself: its own
    -- 'Salmon.Actions.UpDown.CheckResult', how long ago it last did
    -- anything observable, and its ring of output — the same 'Status' a
    -- machine's neighbours block on while tending is running, snapshotted
    -- by 'stopTending' at the one moment it is readable from outside: after
    -- the machine has stood down (or been detached into
    -- 'Salmon.Actions.Upkeep.Kept') but before the 'Upkeep.Supervisor'
    -- holding its 'TVar' is dropped. 'Nothing' for a node that has never
    -- been tended — declared while supervision is off, or not yet reached
    -- by a first idle pass.
    --
    -- Freshness rides the existing rhythm rather than adding one: every
    -- command runs 'stopTending' first (see 'loop'), so a node that /was/
    -- tended has a snapshot from mere moments before whatever just read it.
    -- A holding machine is adopted back into the next 'Upkeep.Supervisor'
    -- the next time tending starts, which is what keeps its snapshot
    -- refreshing across commands too, rather than freezing at whenever it
    -- first started holding.
    , nodeHeld :: !(Maybe (Maybe UTCTime))
    -- ^ held back by the maintenance windows ('serveObservedWith'): the last
    -- pass's gate, or the node's machine, found it due while no window was
    -- open. The inner value is when the next window opens ('Nothing' if none
    -- ever does). Cleared the next time the node is recorded as anything
    -- (applied, found in place, failed...). Always 'Nothing' without windows.
    , nodeQuestion :: !(Maybe QuestionView)
    -- ^ for a node that asks a person something: the question and where it
    -- stood when the node was last recorded as anything
    , nodeWaitsFor :: ![Ref]
    -- ^ for a 'Blocked' node with nothing else wrong below it: the questions
    -- it waits for, as the last pass found them
    }
    deriving (Show)

newtype EpochId = EpochId {unEpochId :: Int}
    deriving (Show, Eq, Ord)

{- | One declaration, and everything derived from it at the time it was made.

An epoch is kept only while its declaration is /live/, because the only thing
it is still needed for is @--select@ resolution, which is about active seeds
and needs the graph's paths rather than the magma's nodes. What a retired declaration leaves
behind is its 'Ledger.Contribution' — two flat sets — plus its nodes in
'worldMagma', which is all a teardown needs and is bounded by node count
rather than by graph shape. Re-declaring the same seed appends a new epoch
and 'prune' drops the superseded one; 'worldLog' remembers that it happened.
-}
data Epoch seed directive = Epoch
    { epochId :: !EpochId
    , epochDeclaration :: !Declaration
    , epochDirection :: !Direction
    , -- | who made this declaration: typed, loaded from a file, or fetched
      -- from a registry. Kept for @history@.
      epochOrigin :: !Origin
    , -- | the argv this seed was declared with, kept for @history@; a
      -- directive-file declaration (@up-directive@ and friends) gets a
      -- synthetic @["<directive-file>", path]@ here instead.
      epochTokens :: [String]
    , -- | 'Nothing' when this epoch was declared straight from a directive
      -- file, which has no seed to keep.
      epochSeed :: Maybe seed
    , epochDirective :: directive
    , -- | identity of the seed for the active set: its encoded directive, so
      -- that two spellings of the same desired state are one active seed
      epochKey :: !ByteString
    , -- | the graph as evaluated when the seed was declared. The one thing
      -- left that needs a graph rather than the magma: @--select@ resolves
      -- path patterns, and a 'Dag' has 'Ref's and edges but no paths.
      epochGraph :: Cofree Graph Op
    }

{- | What @history@ prints, and all that is kept of an 'Epoch' once 'prune'
has collected it. Deliberately small — no graph, no seed, no directive —
which is what makes it affordable to keep long after the epoch itself is
gone. 'logRefs' is the one non-trivial field: the node set the declaration
contributed, kept so @history --select@ still answers for a collected epoch.
-}
data LogEntry = LogEntry
    { logEpoch :: !EpochId
    , logDeclaration :: !Declaration
    , logOrigin :: !Origin
    , logTokens :: [String]
    , logRefs :: !(Set Ref)
    }
    deriving (Show)

-- | How many declarations 'worldLog' remembers.
worldLogLimit :: Int
worldLogLimit = 1000

data World seed directive = World
    { worldNextId :: !Int
    , -- | the epochs whose graphs a future pass could still walk — the
      -- active ones, plus retired ones that still describe a node to turn
      -- down. Newest first; collected by 'prune'.
      worldEpochs :: [Epoch seed directive]
    , -- | one line per declaration ever made, newest first, outliving the
      -- epoch's graph. Capped at 'worldLogLimit'.
      worldLog :: [LogEntry]
    , -- | declarations that have fallen off the end of 'worldLog'
      worldLogDropped :: !Int
    , -- | which declarations still want which nodes and edges — live ones
      -- (what should be up) and retiring ones (whose edges are still the
      -- only description of what order to take their nodes down in). Keyed
      -- by 'epochKey', so two spellings of one desired state are one entry.
      -- This is what replaced keeping a retired seed's whole graph.
      worldLedger :: !(Ledger ByteString)
    , -- | one representative per node, merged across every declaration that
      -- has mentioned it (last writer wins, see "Salmon.Op.Dag"). Holds what
      -- a node /is/ — its @up@\/@check@\/@down@ — where 'worldNodes' holds
      -- where it has got to. Never an 'Op': that would retain the whole
      -- expanded closure and bound nothing.
      worldMagma :: !(Map Ref (Act Extension))
    , -- | the nodes whose current representative won a collision that is
      -- still standing: what @\/dag@ shows beside such a node so a client
      -- that did not catch the pass's 'UpDown.Conflicting' can still show
      -- the pair. See 'Collision' for when an entry appears and goes.
      worldConflicts :: !(Map Ref Collision)
    , -- | every node still being managed or still to be torn down, unified
      -- by 'Ref'. A node that has converged 'TurnDown' is finished and is
      -- dropped, so a fully retired world settles empty.
      worldNodes :: Map Ref NodeState
    }

{- | The machines currently tending this world's nodes, and whether they are
wanted at all.

Deliberately not part of 'World': a 'World' is a pure value this module hands
back to its caller, and a running 'Upkeep.Supervisor' is neither pure nor
meaningful once 'serve' has returned.
-}
data Tending = Tending
    { tendingSup :: !(IORef (Maybe (Upkeep.Supervisor Extension)))
    , tendingKept :: !(IORef (Upkeep.Kept Extension))
    -- ^ machines still holding a 'Salmon.Builtin.Extension.managed' effect
    -- up, between one supervisor and the next. These outlive a command
    -- precisely because stopping a supervisor means "stop tending", and a
    -- @status@ that killed every service would be a poor reading of that.
    -- See 'Salmon.Actions.Upkeep.Kept'.
    , tendingOn :: !(IORef Bool)
    -- ^ @supervise off@ clears this; nothing is tended between passes, and
    -- @serve@ behaves as it did before per-node machines existed.
    , tendingAutoConverge :: !(IORef Bool)
    -- ^ @autoconverge off@ clears this: a declaring command
    -- (@up@\/@only@\/@down@\/@clear@\/the @-directive@ forms) still records
    -- the epoch and updates 'worldNodes'/'worldLedger' as usual, but the
    -- convergence pass that would otherwise follow it immediately is
    -- skipped, leaving whatever @status@\/@query@ already show unchanged
    -- until an explicit @converge@. On by default, matching every existing
    -- caller's behaviour.
    , tendingPending :: !(IORef (Map Ref [Mailbox.Instruction]))
    -- ^ (R2). instructions an operator posted while no supervisor was
    -- running to hand them to. A one-shot machine does not survive a
    -- command the way a holding one does (see 'tendingKept'), so
    -- @force@\/@recheck@\/@pause@\/@resume@ cannot post straight into a
    -- mailbox that is about to be discarded — 'startTending' delivers these
    -- the moment the /next/ supervisor's machines exist (both freshly
    -- started and adopted), then clears the queue. "Force this node next
    -- time you look at it" rather than keeping every one-shot machine alive
    -- just so it has a mailbox to post into.
    , tendingPassed :: !(IORef Bool)
    -- ^ set when a convergence pass has reported its 'ConvergeStop': what
    -- 'AfterFirstPass' ends the loop on
    , tendingCarried :: !(IORef (Upkeep.Carried Extension))
    -- ^ what the stopped supervisors' machines remembered about the nodes
    -- they tended wanted up: a give-up, a 'Salmon.Op.Supervision.Never'
    -- process that exited, a failure count. Read back by 'startTending'
    -- and by a convergence pass, so that no command but @force@,
    -- @recheck@ and a @converge --select@ naming the node undoes a latch
    -- (feature @10b75fd6@). See 'Upkeep.Carried'.
    , tendingKeeping :: !(Maybe Keeping)
    -- ^ with a journal ('serveJournaled'), what the loop keeps to write it
    }

{- | The loop's side of a journal ("Salmon.Actions.Serve.Journal"). -}
data Keeping = Keeping
    { keepJournal :: !Journal
    , keepOwed :: !(IORef Bool)
    -- ^ a pass was put off until 'Settle', or the replay is still to converge
    , keepBatch :: !(IORef Bool)
    -- ^ in a 'Batch': what it declares is recorded in one go, at its end
    , keepUnsettled :: !(IORef (Map Text (Set ByteString, Set (Either [String] ByteString))))
    -- ^ by followed label, until its older documents are dealt with
    -- ('DocumentTaken'): the keys its documents declared in this process,
    -- and the seeds of theirs that could not be declared
    , keepSettled :: !(IORef (Set Text))
    -- ^ the labels for which that is done
    , keepRefused :: !(IORef Bool)
    -- ^ the command at hand could not be declared
    }

{- | A representative that lost to the magma's current one, kept for as
long as somebody still wants the loser's version.

Two kinds of collision land here, through 'record'. One is inside a single
declaration: the graph reaches one 'Ref' from two differently-described
nodes, which is 'Dag.dagConflicts' and has always been reported
'UpDown.Conflicting' at declare time. The other is /across/ declarations:
this declaration describes a 'Ref' differently from what the magma holds,
and another live declaration still wants that 'Ref' — two seeds colliding
on one node, which last-writer-wins resolves silently otherwise (the same
key re-declared with a change is not a collision but (I6)'s 'Stale').

'collisionHolders' is who was standing on the losing side — the other live
declarations for the cross kind, the declaration itself for the inside kind
— and is what keeps the entry honest without keeping every declaration's
representative around: a re-declaration that leaves the magma's
representative as it is keeps the entry while a holder is still live, a
re-declaration that changes it recomputes, and 'prune' drops an entry whose
holders have all retired or whose node has left the magma.
-}
data Collision = Collision
    { collisionConflict :: !(Dag.Conflict Extension)
    -- ^ 'Dag.conflictKept' is the magma's representative at the time of
    -- the write, 'Dag.conflictReplaced' the one it beat
    , collisionHolders :: !(Set ByteString)
    -- ^ 'epochKey's of the declarations on the losing side
    }

emptyWorld :: World seed directive
emptyWorld = World 0 [] [] 0 Ledger.emptyLedger Map.empty Map.empty Map.empty

-------------------------------------------------------------------------------

-- | What declaring a seed does to the active set.
data Declaration
    = -- | @up@: add this seed to the active set
      Add
    | -- | @only@: make this seed the whole active set, retiring the others
      Replace
    | -- | @down@: retire this seed
      Remove
    deriving (Show, Eq, Ord)

{- | A pair of select\/exclude path-patterns, understood the same way as
"Salmon.Actions.Query" ('Query.parsePattern'\/'Query.matchPattern'). An empty
'selSelect' means "everything" (mirrors 'Query.resolveSelectors'); an empty
'selExclude' subtracts nothing. 'noSelection' is both empty, and is what a
bare @status@\/@history@\/@converge@\/@query@ (no @--select@\/@--exclude@ at
all) parses to.
-}
data Selection = Selection
    { selSelect :: ![Text]
    , selExclude :: ![Text]
    }
    deriving (Show, Eq)

noSelection :: Selection
noSelection = Selection [] []

data ServeCommand
    = Declare !Declaration ![String]
    | -- | @up-directive@\/@only-directive@\/@down-directive@: declare a seed
      -- straight from a directive JSON file, skipping seed-arg parsing.
      DeclareDirective !Declaration !FilePath
    | -- | the same declaration with the directive's JSON already in hand
      -- rather than in a file. Not spelled by any line of the input language
      -- ('parseServeCommand' never produces it); it exists for a producer
      -- that holds a document with a directive in it ("Salmon.Actions.Follow")
      -- and would otherwise have to write that directive to a file to name
      -- it. The 'Text' is what @history@ prints in place of an argv.
      DeclareInline !Declaration !Text !Value
    | -- | @load@: run a file of serve-command lines, in order, as if typed.
      Load !FilePath
    | -- | @clear@: retire every seed (everything known goes down)
      Clear
    | -- | @converge@: re-attempt whatever has not converged; a non-empty
      -- 'Selection' restricts this one pass to matching nodes only.
      Converge !Selection
    | Status !Selection
    | History !Selection
    | -- | @query@: annotate the world's nodes with a 'Selection', without
      -- acting on anything.
      QueryCmd !Selection
    | -- | @supervise on@\/@supervise off@: whether to keep tending nodes
      -- between convergence passes. On by default.
      Supervise !Bool
    | -- | @autoconverge on@\/@autoconverge off@: whether a declaring
      -- command (@up@\/@only@\/@down@\/@clear@\/the @-directive@ forms)
      -- triggers a convergence pass on its own. On by default; @off@ lets
      -- several declarations (or an inspection via @status@\/@query@) sit
      -- between the declaration and an explicit @converge@.
      AutoConverge !Bool
    | -- | @force@\/@recheck@\/@pause@\/@resume@ [--select P]... [--exclude
      -- P]...: queue a 'Mailbox.Instruction' for the matching nodes, to be
      -- delivered the next time this world's nodes are tended (R2). An
      -- empty selection means every node, same as @status@\/@query@.
      Instruct !Mailbox.Instruction !Selection
    | -- | @fetch@: ask the fetcher ("Salmon.Actions.Follow") for a round
      -- now — its ladder forgotten, whatever it has pending injected as soon
      -- as the round is over — rather than at its next scheduled one. The
      -- loop cannot call into a producer, so it pulls a hook 'serveFollowing'
      -- was given; without one, nothing is being followed and it says so.
      Fetch
    | -- | everything a followed document asks for has just been declared, the
      -- document's origin being this command's. The follower is told
      -- ('followedTaken'), and with a journal, what the
      -- label's earlier documents declared and this one does not is retired
      -- ('Journal.reconcile'), once in a process for each label. Only sent
      -- by "Salmon.Actions.Follow". Not spelled by any line of the input language.
      DocumentTaken
    | -- | @help@\/@help TOPIC@: print the command reference, or (when
      -- 'Just' a recognised 'Topic') a lengthier explanation of just that
      -- one command. 'Nothing', or a topic 'lookupTopic' doesn't recognise,
      -- both fall back to the same full reference.
      Help !(Maybe Topic)
    | Quit
    | -- | blank line or comment
      Noop
    deriving (Show, Eq)

-- | A @help@ argument, matched case-insensitively against 'helpTopics'.
type Topic = Text

declarationDirection :: Declaration -> Direction
declarationDirection Add = TurnUp
declarationDirection Replace = TurnUp
declarationDirection Remove = TurnDown

{- | Parse one line of 'serve' input: a command word followed, for the
declaring commands, by the seed's own command-line arguments.
-}
parseServeCommand :: String -> Either Text ServeCommand
parseServeCommand line =
    case dropWhile isSpace line of
        [] -> Right Noop
        ('#' : _) -> Right Noop
        _ -> dispatch =<< tokenize line
  where
    dispatch toks =
        case toks of
            [] -> Right Noop
            (w : args) ->
                case w of
                    "up" -> Right (Declare Add args)
                    "only" -> Right (Declare Replace args)
                    "down" -> Right (Declare Remove args)
                    "up-directive" -> onlyFile w args (DeclareDirective Add)
                    "only-directive" -> onlyFile w args (DeclareDirective Replace)
                    "down-directive" -> onlyFile w args (DeclareDirective Remove)
                    "load" -> onlyFile w args Load
                    "clear" -> nullary w args Clear
                    "converge" -> Converge <$> parseSelection args
                    "status" -> Status <$> parseSelection args
                    "history" -> History <$> parseSelection args
                    "query" -> QueryCmd <$> parseSelection args
                    "supervise" -> onOff w args Supervise
                    "autoconverge" -> onOff w args AutoConverge
                    "force" -> Instruct Mailbox.Force <$> parseSelection args
                    "recheck" -> Instruct Mailbox.Recheck <$> parseSelection args
                    "pause" -> Instruct Mailbox.Pause <$> parseSelection args
                    "resume" -> Instruct Mailbox.Resume <$> parseSelection args
                    "fetch" -> nullary w args Fetch
                    "help" -> Help <$> helpTopic w args
                    "?" -> Help <$> helpTopic w args
                    "quit" -> nullary w args Quit
                    "exit" -> nullary w args Quit
                    _ -> Left ("unknown command: " <> Text.pack w)

    nullary w args cmd
        | null args = Right cmd
        | otherwise = Left (Text.pack w <> " takes no argument")

    helpTopic w args =
        case args of
            [] -> Right Nothing
            [t] -> Right (Just (Text.pack t))
            _ -> Left (Text.pack w <> " takes at most one topic argument")

    onlyFile w args mk =
        case args of
            [path] -> Right (mk path)
            _ -> Left (Text.pack w <> " takes exactly one file argument")

    onOff w args mk =
        case args of
            ["on"] -> Right (mk True)
            ["off"] -> Right (mk False)
            _ -> Left (Text.pack w <> " takes exactly one of `on` or `off`")

{- | Scans a token list for repeated @--select PATTERN@\/@--exclude
PATTERN@ pairs, shared by @query@\/@status@\/@history@\/@converge@.
-}
parseSelection :: [String] -> Either Text Selection
parseSelection = go [] []
  where
    go sel exc [] = Right (Selection (reverse sel) (reverse exc))
    go sel exc ("--select" : p : rest) = go (Text.pack p : sel) exc rest
    go sel exc ("--exclude" : p : rest) = go sel (Text.pack p : exc) rest
    go _ _ ["--select"] = Left "--select needs a PATTERN argument"
    go _ _ ["--exclude"] = Left "--exclude needs a PATTERN argument"
    go _ _ (w : _) = Left ("unrecognized argument: " <> Text.pack w)

{- | Split a line into argv-style tokens, honouring single quotes, double
quotes and backslash escapes, so a seed can carry values with spaces in them.
-}
tokenize :: String -> Either Text [String]
tokenize = outside []
  where
    outside toks s =
        case s of
            [] -> Right (reverse toks)
            (c : cs)
                | isSpace c -> outside toks cs
                | otherwise -> word toks "" (c : cs)

    word toks cur s =
        case s of
            [] -> Right (reverse (reverse cur : toks))
            (c : cs)
                | isSpace c -> outside (reverse cur : toks) cs
                | c == '\\' -> escape (word toks) cur cs
                | c == '\'' -> quoted '\'' toks cur cs
                | c == '"' -> quoted '"' toks cur cs
                | otherwise -> word toks (c : cur) cs

    quoted q toks cur s =
        case s of
            [] -> Left "unterminated quote"
            (c : cs)
                | c == q -> word toks cur cs
                | c == '\\' && q == '"' -> escape (quoted q toks) cur cs
                | otherwise -> quoted q toks (c : cur) cs

    escape k cur s =
        case s of
            (d : ds) -> k (d : cur) ds
            [] -> Left "trailing backslash"

-------------------------------------------------------------------------------

data Report
    = Started
    | -- | input closed
      Stopped
    | -- | a producer other than standard input has no more lines, and every
      -- line it did have has been handled. Never for 'Stdin', whose end of
      -- input is 'Stopped'.
      HungUp !Origin
    | BadCommand !Text
    | BadSeed !Text
    | BadDirective !Text
    | -- | reading a @load@ file failed, or its nesting was too deep
      BadLoad !Text
    | Loading !FilePath
    | -- | lines run from a @load@ file
      LoadDone !FilePath !Int
    | -- | epoch, direction, nodes in its graph, live declarations afterwards
      Declared !EpochId !Direction !Int !Int
    | -- | number of seeds retired
      Cleared !Int
    | -- | @supervise on@\/@supervise off@
      Supervised !Bool
    | -- | @autoconverge on@\/@autoconverge off@
      AutoConverged !Bool
    | -- | (R2). a @force@\/@recheck@\/@pause@\/@resume@ was queued for this
      -- many nodes; takes effect once tending next starts, not immediately
      Instructed !Mailbox.Instruction !Int
    | -- | @fetch@: whether anything is being followed (a round was asked
      -- for), or not (nothing to ask)
      FetchRequested !Bool
    | -- | something a node's own machine had to say between convergence
      -- passes. See 'Salmon.Actions.Upkeep.Report'; the chatty half of that
      -- stream is filtered out before it reaches here.
      Tended !(Upkeep.Report Extension)
    | -- | nodes to turn down, nodes to turn up
      ConvergeStart !Int !Int
    | -- | everything applied cleanly, nodes still not converged. Waiting for
      -- a person is not a failure: the first stays 'True' if that is all.
      ConvergeStop !Bool !Int
    | -- | said just before 'ConvergeStop' when the pass met questions nobody
      -- has answered: how many, and how many nodes are left on their account
      -- alone, the questions included
      AwaitingAnswers !Int !Int
    | -- | the loop's 'Mode', then nodes, plus every live declaration's
      -- shortest path(s) to each one (see 'worldPaths') — the thing a
      -- @--select@\/@--exclude@ pattern is actually built from.
      StatusReport !Mode ![(Ref, NodeState)] !(Map Ref [Text])
    | -- | epoch, declaration, still active, who declared it, argv
      HistoryReport ![(EpochId, Declaration, Bool, Origin, [String])]
    | -- | declarations too old to still be in 'worldLog'; emitted after a
      -- 'HistoryReport' so @history@ never silently claims to be complete
      HistoryElided !Int
    | -- | world nodes annotated against a resolved selection: selected, excluded, paths
      QueryReport ![(Ref, NodeState)] !(Set Ref) !(Set Ref) !(Map Ref [Text])
    | -- | @help@: the full reference ('Nothing', or a 'Topic' 'lookupTopic'
      -- didn't recognise), or a lengthier explanation of just that one
      -- recognised 'Topic'.
      HelpText !(Maybe Topic)
    | -- | the status sink ("Salmon.Actions.Serve.StatusSink") could not
      -- write its document: path, why. Emitted from the sink's own thread,
      -- once per run of failures rather than once per attempt, and never
      -- attributed to a typist; the loop keeps serving.
      SinkFailed !FilePath !Text
    | -- | said after a 'StatusReport' by a loop that may replace its own
      -- binary (@--follow-switch@), and by no other
      BinaryReport !BinaryStatus
    | -- | where the certificate of one name stands, from a server that gets
      -- its own ("Salmon.Actions.Serve.Certificate"), and from no other: at
      -- each change, and after a 'StatusReport'
      CertificateReport !CertificateStatus
    | -- | said after a 'StatusReport' by a loop with a journal
      -- ("Salmon.Actions.Serve.Journal"), and by no other
      JournalReport !JournalStatus
    | -- | what a loop with a journal starts from: the file, whether it is a
      -- new one, declarations live and declarations still to be taken down,
      -- whether its last line was cut short (and dropped)
      JournalReplayed !FilePath !Bool !Int !Int !Bool
    | -- | the journal could not be written: path, why. The loop goes on, and
      -- tries again with the next change.
      JournalFailed !FilePath !Text
    | -- | the first document of a label after a restart: how many of the
      -- declarations of the documents before it were retired because it does
      -- not have them, and how many stay because one of its own could not be
      -- declared
      JournalReconciled !Text !Int !Int
    deriving (Show)

-- | Prints 'Report's in a human-readable, one-event-per-block form.
reportText :: Reporter Report
reportText = ReporterM $ \rep -> do
    -- one write per report rather than one per line: another producer's
    -- reporter ("Salmon.Actions.Follow") shares this handle from its own
    -- thread, and two half-lines interleaved are not two reports.
    Text.putStr (Text.unlines (renderReport rep))
    hFlush stdout

renderReport :: Report -> [Text]
renderReport rep =
    case rep of
        Started ->
            [ "serve: ready"
            , "serve: type `help` for the command reference"
            ]
        Stopped -> ["serve: input closed"]
        HungUp origin -> ["serve: " <> originName origin <> " hung up"]
        BadCommand err -> ["serve: " <> err]
        BadSeed err -> ("serve: cannot configure seed:") : Text.lines err
        BadDirective err -> ("serve: cannot decode directive:") : Text.lines err
        BadLoad err -> ["serve: " <> err]
        Loading path -> ["serve: loading " <> Text.pack path]
        LoadDone path n -> ["serve: loaded " <> Text.pack path <> " (" <> tshow n <> " line(s))"]
        Declared eid dir nnodes nactive ->
            [ Text.unwords
                [ "serve: epoch"
                , renderEpochId eid
                , renderDirection dir
                , "(" <> tshow nnodes <> " nodes,"
                , tshow nactive <> " active seed(s))"
                ]
            ]
        Cleared n -> ["serve: retired " <> tshow n <> " seed(s)"]
        Supervised True -> ["serve: supervising (nodes are tended between passes)"]
        Supervised False -> ["serve: not supervising (nodes are left alone between passes)"]
        AutoConverged True -> ["serve: auto-converging (each declaration converges immediately)"]
        AutoConverged False -> ["serve: not auto-converging (declarations wait for an explicit `converge`)"]
        FetchRequested True -> ["serve: fetching now"]
        FetchRequested False -> ["serve: nothing is being followed (start with --follow to fetch declarations)"]
        Instructed instr n ->
            [ Text.unwords
                [ "serve: queued"
                , Text.toLower (tshow instr)
                , "for"
                , tshow n
                , "node(s), to take effect once tending next starts"
                ]
            ]
        Tended t -> renderTended t
        ConvergeStart ndown nup ->
            ["serve: converging (" <> tshow ndown <> " down, " <> tshow nup <> " up)"]
        ConvergeStop ok remaining ->
            [ Text.unwords
                [ "serve:"
                , -- 'remaining' rather than 'ok' decides the headline: a
                  -- restricted pass can leave nodes pending (skipped, not
                  -- attempted) while still reporting 'ok' — nothing it
                  -- actually attempted failed.
                  if remaining == 0 then "converged" else "converge incomplete"
                , "(" <> tshow remaining <> " node(s) left"
                , if ok then ")" else ", including a failure)"
                ]
            ]
        AwaitingAnswers questions nodes ->
            ["serve: waiting for " <> tshow questions <> " answer(s), " <> tshow nodes <> " node(s) left on their account (see `run questions`)"]
        StatusReport mode [] _ -> ["serve: mode: " <> renderMode mode, "serve: no nodes"]
        StatusReport mode xs paths -> ("serve: mode: " <> renderMode mode) : "serve: nodes:" : concatMap (renderNode paths) (sortOn statusOrder xs)
        HistoryReport [] -> ["serve: no seed declared yet"]
        HistoryReport xs -> "serve: seeds:" : fmap renderEpochLine xs
        HistoryElided n -> ["serve: " <> tshow n <> " earlier declaration(s) elided"]
        QueryReport [] _ _ _ -> ["serve: no nodes"]
        QueryReport xs sel exc paths -> "serve: nodes:" : concatMap (renderQueryNode paths sel exc) (sortOn statusOrder xs)
        HelpText mtopic ->
            case mtopic >>= lookupTopic of
                Just detailed -> detailed
                Nothing -> commandReference
        SinkFailed path err -> ("serve: status sink " <> Text.pack path <> " could not be written:") : Text.lines err
        BinaryReport b -> case renderBinary b of
            (l : ls) -> ("serve: " <> l) : ls
            [] -> []
        CertificateReport c -> case renderCertificate c of
            (l : ls) -> ("serve: " <> l) : ls
            [] -> []
        JournalReport j -> case renderJournal j of
            (l : ls) -> ("serve: " <> l) : ls
            [] -> []
        JournalReplayed path new live retiring cut ->
            ( "serve: journal "
                <> Text.pack path
                <> ": "
                <> if new
                    then "there was none; a new one, nothing declared"
                    else tshow live <> " declaration(s) from before" <> (if retiring > 0 then ", " <> tshow retiring <> " still to be taken down" else "")
            )
                : ["serve: its last line was cut short: the command being recorded when the process ended is not in it" | cut]
        JournalFailed path why ->
            ("serve: journal " <> Text.pack path <> " COULD NOT BE WRITTEN; a restart would not know what was just declared:") : Text.lines why
        JournalReconciled lbl retired kept ->
            ["serve: journal: " <> tshow retired <> " declaration(s) of earlier documents for " <> lbl <> " retired: its document has them no more" | retired > 0]
                <> ["serve: journal: " <> tshow kept <> " declaration(s) of earlier documents for " <> lbl <> " stay: something in its document could not be declared" | kept > 0]
  where
    statusOrder :: (Ref, NodeState) -> (Direction, Convergence, ShortHand, Text)
    statusOrder (r, st) = (st.nodeDirection, st.nodeConvergence, st.nodeShorthand, unRef r)

    {- | One summary line, plus (R3) a trailing detail block for a node whose
    last known check was 'Salmon.Actions.UpDown.Failure' — its own ring of
    output, tail-capped so one wedged node cannot bury the rest of the
    listing. A node this has never tended (never supervised, or not yet
    reached by an idle pass) says so rather than showing stale silence as if
    it meant something. -}
    renderNode :: Map Ref [Text] -> (Ref, NodeState) -> [Text]
    renderNode paths (r, st) = summary : pathLines ++ detail
      where
        summary =
            Text.unwords
                [ " "
                , renderDirection st.nodeDirection
                , Text.justifyLeft 9 ' ' (tshow st.nodeConvergence)
                , Text.justifyLeft 10 ' ' (unRef r)
                , st.nodeShorthand
                , renderVerdict st.nodeStatus
                ]
                -- appended rather than a column, so a node that is not held
                -- prints exactly what it always did
                <> maybe "" (\next -> " [held by maintenance window " <> Window.renderHold next <> "]") st.nodeHeld
                <> (if null st.nodeWaitsFor then "" else " [waits for " <> tshow (length st.nodeWaitsFor) <> " answer(s)]")
        pathLines = case Map.findWithDefault [] r paths of
            [] -> ["     path: (none — not reached by any live declaration's graph)"]
            [p] -> ["     path: " <> p]
            ps -> "     paths:" : [ "       " <> p | p <- ps ]
        detail = case st.nodeStatus of
            Just ms | UpDown.Failure _ <- ms.statusCheck -> renderRingTail ms.statusOutput
            _ -> []

    renderVerdict :: Maybe MachineStatus.Status -> Text
    renderVerdict Nothing = "[not yet tended]"
    renderVerdict (Just ms) = "[" <> tshow ms.statusCheck <> "]"

    -- | The last few lines of a node's output ring, oldest of the shown
    -- ones first — enough to see what a failing node was last saying
    -- without dumping the whole (up to 256-line) ring into a status listing.
    renderRingTail :: MachineStatus.Ring -> [Text]
    renderRingTail ring =
        case MachineStatus.ringLines ring of
            [] -> []
            ls ->
                let shown = drop (max 0 (length ls - ringTailLines)) ls
                    omitted = length ls - length shown
                    header
                        | omitted > 0 = "     last output (" <> tshow omitted <> " earlier line(s) omitted):"
                        | otherwise = "     last output:"
                 in header : fmap ("       " <>) shown

    ringTailLines :: Int
    ringTailLines = 10

    renderQueryNode :: Map Ref [Text] -> Set Ref -> Set Ref -> (Ref, NodeState) -> [Text]
    renderQueryNode paths sel exc entry@(r, _) = case renderNode paths entry of
        [] -> []
        (summary : rest) -> (summary <> annotation) : rest
      where
        annotation
            | r `Set.member` exc = " [excluded]"
            | r `Set.member` sel = " [selected]"
            | otherwise = ""

    -- a typed line renders exactly as it did before origins existed; any
    -- other origin is a trailing annotation, so the argv stays where an
    -- operator's eye already looks for it.
    renderEpochLine :: (EpochId, Declaration, Bool, Origin, [String]) -> Text
    renderEpochLine (eid, decl, active, origin, toks) =
        Text.unwords $
            [ " "
            , renderEpochId eid
            , Text.justifyLeft 8 ' ' (renderDeclaration decl)
            , if active then "[active]" else "[retired]"
            , Text.pack (unwords toks)
            ]
                ++ [ann | Just ann <- [renderOrigin origin]]

{- | How @history@ names where a declaration came from: 'Nothing' for a typed
line (the common case, and the one every existing transcript shows), a
bracketed annotation otherwise. A fetched declaration names its registry,
label, document id and digest, which is the whole point of recording it —
see "Salmon.Actions.Follow".
-}
renderOrigin :: Origin -> Maybe Text
renderOrigin origin =
    case origin of
        Stdin -> Nothing
        Origin name -> Just ("[via " <> name <> "]")
        Loaded path -> Just ("[loaded " <> Text.pack path <> "]")
        Fetched prov ->
            Just $
                Text.concat
                    [ "[fetched "
                    , prov.provRegistry
                    , " label="
                    , prov.provLabel
                    , " id="
                    , prov.provDocument
                    , " sha256="
                    , Text.take 12 prov.provDigest
                    , "]"
                    ]

{- | The supervision events worth an operator's attention, one line each.

Everything a machine says about its own progress — state transitions, the
next check's delay — is dropped upstream in 'serve''s own reporter rather
than rendered small here: a per-node line on every nap is a trace, not a
report.
-}
renderTended :: Upkeep.Report Extension -> [Text]
renderTended t =
    case t of
        Upkeep.Supervising nup ndown ->
            ["serve: tending " <> tshow nup <> " node(s) up, " <> tshow ndown <> " down"]
        -- not rendered: the machines stand down before every command,
        -- including a `help`, and a line saying so each time is noise. That
        -- they came back is what the next 'Upkeep.Supervising' says.
        Upkeep.Retired _ -> []
        Upkeep.Wedged act (Micros us) ->
            [ "serve: "
                <> act.shorthand
                <> " has been silent for "
                <> tshow (us `div` 1000)
                <> "ms, past its watchdog"
            ]
        Upkeep.Holding n -> ["serve: " <> tshow n <> " node(s) still holding an effect up"]
        Upkeep.Unwedged act -> ["serve: " <> act.shorthand <> " is moving again"]
        -- not rendered: a live tail is for a client of `/events`; on a
        -- terminal it would interleave every daemon's stdout with the reports.
        Upkeep.Output _ _ -> []
        Upkeep.GaveUp act n ->
            [ "serve: "
                <> act.shorthand
                <> " gave up after "
                <> tshow n
                <> " consecutive failures; force, recheck or converge --select it to try again"
            ]
        -- a machine taken over from the previous supervisor: worth a line,
        -- because the alternative (a restart) would have been visible and an
        -- operator should be able to tell which happened.
        Upkeep.Adopted act -> ["serve: " <> act.shorthand <> " kept running"]
        Upkeep.Released act -> ["serve: " <> act.shorthand <> " let go"]
        -- worth a line even though it is a normal consequence of a
        -- declared policy: it is the one thing in the supervisor that
        -- touches a node nobody asked about, so an operator seeing work
        -- happen on a node they did not expect should be able to find out
        -- why from the same stream.
        Upkeep.Demoted act dep ->
            [ "serve: "
                <> act.shorthand
                <> " sent back to wait: "
                <> unRef dep
                <> " stopped being up"
            ]
        -- said once per episode, so not filtered like 'NextLook': a node
        -- that is due and is not being applied is what an operator wants to
        -- see, with when it will be.
        Upkeep.Held act next ->
            ["serve: " <> act.shorthand <> " held by maintenance window " <> Window.renderHold next]
        Upkeep.Paused act -> ["serve: " <> act.shorthand <> " paused (its effect is untouched)"]
        Upkeep.Resumed act -> ["serve: " <> act.shorthand <> " resumed"]
        Upkeep.Policy act _ ignored ->
            [ "serve: "
                <> act.shorthand
                <> " declares "
                <> tshow (1 + length ignored)
                <> " supervision policies; the first is in force"
            ]
        Upkeep.Escaped act e ->
            ("serve: " <> act.shorthand <> "'s own machine threw:") : Text.lines (tshow e)
        -- filtered out before they get here; listed so a new constructor is
        -- a compile error rather than a silent omission.
        Upkeep.Acted _ -> []
        Upkeep.Upkeep{} -> []
        Upkeep.Downkeep{} -> []
        Upkeep.NextLook{} -> []
        -- the same kind of thing as 'NextLook', and filtered for the same
        -- reason: it is a machine saying what it is waiting on, which is
        -- most nodes most of the time. `status` is where to see it.
        Upkeep.Parked{} -> []
        -- also filtered, and for the same reason as 'Parked' — it is
        -- announced on every sleep of a node that declared
        -- `Op.Supervision.supReapply`, which for a busy directory tree could
        -- be every few seconds. `status` is where to see whether a node is
        -- being reapplied rather than polled.
        Upkeep.Reapplying{} -> []
        Upkeep.Untended{} -> []

renderDirection :: Direction -> Text
renderDirection TurnUp = "up"
renderDirection TurnDown = "down"

renderDeclaration :: Declaration -> Text
renderDeclaration Add = "up"
renderDeclaration Replace = "only"
renderDeclaration Remove = "down"

renderEpochId :: EpochId -> Text
renderEpochId eid = "#" <> tshow eid.unEpochId

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-- | The full command reference, printed by @help@\/@?@ with no topic, or
-- with a topic 'lookupTopic' doesn't recognise.
commandReference :: [Text]
commandReference =
    [ "serve: commands:"
    , "  up <seed args...>              add this seed to the active set"
    , "  only <seed args...>            make this seed the whole active set, retiring the others"
    , "  down <seed args...>            retire this seed"
    , "  up-directive <file>            like `up`, but from a directive JSON file (no seed parsing)"
    , "  only-directive <file>          like `only`, but from a directive JSON file"
    , "  down-directive <file>          like `down`, but from a directive JSON file"
    , "  load <file>                    run a file of these command lines, in order, as if typed"
    , "  clear                          retire every seed (everything known goes down)"
    , "  converge [--select P]... [--exclude P]..."
    , "                                 re-attempt whatever has not converged;"
    , "                                 with --select/--exclude, restrict this one pass to matching nodes"
    , "  status [--select P]... [--exclude P]..."
    , "                                 list nodes and their direction/convergence"
    , "  history [--select P]... [--exclude P]..."
    , "                                 list past declarations"
    , "  query [--select P]... [--exclude P]..."
    , "                                 annotate nodes [selected]/[excluded], without acting on anything"
    , "  supervise on|off               whether to keep tending nodes between passes (default on)"
    , "  autoconverge on|off            whether a declaration converges immediately (default on)"
    , "  force   [--select P]... [--exclude P]..."
    , "                                 run `up` on matching nodes even though their check says not to"
    , "  recheck [--select P]... [--exclude P]..."
    , "                                 look at matching nodes now, rather than at their next delay"
    , "  pause   [--select P]... [--exclude P]..."
    , "                                 stop tending matching nodes, without touching their effect"
    , "  resume  [--select P]... [--exclude P]..."
    , "                                 start tending matching nodes again"
    , "  fetch                          (--follow) fetch the followed documents now, not at the next round"
    , "  help, ? [TOPIC]                print this reference, or (given a topic) more about just it"
    , "  quit, exit                     leave the loop, changing nothing on the way out"
    , "serve: --select/--exclude patterns are /-separated node-path globs (* one segment, ** any depth);"
    , "       may repeat; omitting --select entirely means everything."
    , "serve: `help TOPIC` for more, where TOPIC is one of:"
    , "       up, directive, load, clear, converge, status, history, query, select, supervise,"
    , "       autoconverge, force, fetch"
    ]

{- | @help TOPIC@'s lookup table, matched case-insensitively (several names
may share one block of text, e.g. @up@\/@only@\/@down@ all point at
'declareHelp'). A topic not listed here falls back to 'commandReference'
(see 'lookupTopic').
-}
helpTopics :: [(Topic, [Text])]
helpTopics =
    [ ("up", declareHelp)
    , ("only", declareHelp)
    , ("down", declareHelp)
    , ("directive", directiveHelp)
    , ("up-directive", directiveHelp)
    , ("only-directive", directiveHelp)
    , ("down-directive", directiveHelp)
    , ("load", loadHelp)
    , ("clear", clearHelp)
    , ("converge", convergeHelp)
    , ("status", statusHelp)
    , ("history", historyHelp)
    , ("query", queryHelp)
    , ("supervise", superviseHelp)
    , ("watchdog", superviseHelp)
    , ("autoconverge", autoConvergeHelp)
    , ("force", instructHelp)
    , ("recheck", instructHelp)
    , ("pause", instructHelp)
    , ("resume", instructHelp)
    , ("fetch", fetchHelp)
    , ("select", selectHelp)
    , ("exclude", selectHelp)
    , ("pattern", selectHelp)
    ]

lookupTopic :: Topic -> Maybe [Text]
lookupTopic t = lookup (Text.toLower t) helpTopics

declareHelp :: [Text]
declareHelp =
    [ "serve: up / only / down <seed args...>"
    , ""
    , "  up <seed args...>    parses <seed args...> with the seed's own command-line parser (the"
    , "                       same words that would follow `config` on the command line),"
    , "                       configures it into a directive, and adds the resulting epoch to the"
    , "                       active set."
    , "  only <seed args...>  like `up`, but also retires every other currently active seed. A"
    , "                       node shared with a retiring seed (e.g. an enclosing directory) is"
    , "                       left alone if the new seed still wants it too."
    , "  down <seed args...>  retires this seed. Its nodes go down unless another active seed"
    , "                       still wants them."
    , ""
    , "  A seed is identified by its encoded directive, not by its argv spelling: re-declaring an"
    , "  already-active, unchanged seed is a no-op (nothing pending, nothing re-run)."
    , ""
    , "  Every declaration converges automatically right after being recorded (as if `converge`"
    , "  had been typed next); it is never itself scoped by --select/--exclude. `autoconverge off`"
    , "  turns this off, so several declarations can be recorded and inspected (`status`/`query`)"
    , "  before an explicit `converge` acts on any of them — see `help autoconverge`."
    , ""
    , "  See also: `help directive` (declaring from a pre-generated directive file instead of"
    , "  seed args), `help load` (batch-declaring several seeds from a script file)."
    ]

directiveHelp :: [Text]
directiveHelp =
    [ "serve: up-directive / only-directive / down-directive <file>"
    , ""
    , "  Exactly like `up`/`only`/`down`, but the seed's own command-line parser is skipped"
    , "  entirely: <file> is read and JSON-decoded straight into the directive, e.g. the output"
    , "  of `my-salmon config <seed-args> > configs/foo.json` saved ahead of time."
    , ""
    , "  Useful when a directive was already generated once (or came from somewhere other than"
    , "  this binary's own seed parser) and there is no seed value to reconstruct here — `status`"
    , "  still shows these nodes normally, and `history` records the file path in place of argv."
    , ""
    , "  A malformed or unreadable file reports an error and declares nothing."
    ]

loadHelp :: [Text]
loadHelp =
    [ "serve: load <file>"
    , ""
    , "  Reads <file> and runs each of its lines through this exact same command language, in"
    , "  order, as if they had been typed (or piped) at the prompt one at a time — including"
    , "  further `load` lines, blank lines, and `#`-comments."
    , ""
    , "  A `quit`/`exit` inside a loaded file ends the whole serve session, not just the load."
    , ""
    , "  Nested loads are capped at a small depth to catch a file that (directly or indirectly)"
    , "  loads itself; exceeding it reports an error rather than looping forever."
    , ""
    , "  This is the way to turn a directory of saved scripts (each a sequence of `up`/`only`/"
    , "  `down`/`up-directive`/... lines) into one `load configs/whatever.txt` declaration."
    ]

clearHelp :: [Text]
clearHelp =
    [ "serve: clear"
    , ""
    , "  Retires every currently active seed in one step (equivalent to a `down` for each). Every"
    , "  node no seed wants any more goes down on the convergence pass that follows automatically."
    , "  Takes no arguments."
    ]

convergeHelp :: [Text]
convergeHelp =
    [ "serve: converge [--select PATTERN]... [--exclude PATTERN]..."
    , ""
    , "  Re-attempts whatever has not yet converged: one teardown pass over nodes wanted down,"
    , "  then one bring-up pass over nodes wanted up. This runs automatically after every"
    , "  declaration; a bare `converge` is for retrying after fixing whatever made a node error"
    , "  out, or after a wait for some external condition."
    , ""
    , "  With --select/--exclude, this one pass is additionally restricted to nodes matching the"
    , "  resolved selection (see `help select`) — anything outside it is left exactly as it was,"
    , "  neither attempted nor marked converged, so a later unrestricted `converge` still picks it"
    , "  up. Omitting both flags converges everything pending, as before."
    , ""
    , "  Note the restriction scopes the *pass*, not the world: with supervision on (the"
    , "  default), a node this pass skipped is still tended once the loop goes idle, and may be"
    , "  acted on then. `supervise off` first if you want a pass to be the only thing that"
    , "  touches anything."
    , ""
    , "  The report's headline (`converged` vs. `converge incomplete`) reflects how many nodes are"
    , "  still left afterwards, not just whether anything attempted this pass failed — a"
    , "  restricted pass can report no failure while still leaving excluded nodes pending."
    , ""
    , "  A node that gave up under supervision, or whose process exited under a policy that"
    , "  leaves it stopped, stays so through every command, a bare `converge` included. A"
    , "  `converge --select` whose selection names such a node restarts it, with a fresh failure"
    , "  count. `force` and `recheck` (see `help force`) are the other ways."
    ]

statusHelp :: [Text]
statusHelp =
    [ "serve: status [--select PATTERN]... [--exclude PATTERN]..."
    , ""
    , "  First says which mode the loop is in — `interactive` (nothing followed: every declaration"
    , "  was typed or loaded), `following` (the world is what the registry last said), or `replay`"
    , "  (the registry could not be reached at startup and the world is a cached document: the"
    , "  last one applied before the restart, until a round in which every label answers)."
    , "  Then lists every node this world is still concerned with, unified by Ref across every seed"
    , "  that shares it, with its wanted direction (up/down) and convergence (Pending/Stale/"
    , "  Converged/Errored/Blocked). A node that has finished going down is dropped, so a world whose seeds"
    , "  have all been retired and converged lists nothing at all — `history` still shows they"
    , "  were declared."
    , ""
    , "  With no flags at all, lists everything, exactly as before --select/--exclude existed"
    , "  (including nodes still on their way down). With --select/--exclude given, narrows the"
    , "  listing to the resolved selection (see `help select`) — this can, unlike the unfiltered"
    , "  form, only show nodes belonging to a currently active seed."
    , ""
    , "  Each line also carries what the node's own machine last had to say for itself (its"
    , "  check, in brackets) once it has been tended at least once; `[not yet tended]` means"
    , "  supervision has not reached it yet. A node whose last word was a failure additionally"
    , "  shows the tail of its own output ring underneath — what it was doing right before it"
    , "  failed, which is otherwise nowhere to see."
    , ""
    , "  Underneath each summary line is the path (or paths, if more than one live seed's graph"
    , "  reaches the same node) a --select/--exclude PATTERN would match to name it — the same"
    , "  slash-separated form `run tree`/`query` print, pasteable straight back in. This is the"
    , "  only place those paths are discoverable at all; a node with none listed belongs to no"
    , "  currently active seed (it is on its way down after being retired)."
    ]

historyHelp :: [Text]
historyHelp =
    [ "serve: history [--select PATTERN]... [--exclude PATTERN]..."
    , ""
    , "  Lists the declarations made, newest last, each tagged [active]/[retired] and showing the"
    , "  original argv (or, for a directive-file declaration, the file path). This is a log of"
    , "  what was asked for, kept long after the graph a declaration built has been collected —"
    , "  so a [retired] line here does not mean that graph is still held in memory."
    , ""
    , "  A line typed at this loop shows nothing more. One run from a `load`ed file ends in"
    , "  [loaded <file>]; one made by the fetcher (`run serve --follow`) ends in"
    , "  [fetched <registry> label=<label> id=<document id> sha256=<digest prefix>], which is"
    , "  how to tell what you typed from what a document said."
    , ""
    , "  The log is capped; if older declarations have fallen off the end, a line after the"
    , "  listing says how many."
    , ""
    , "  With --select/--exclude, only declarations that named at least one node in the resolved"
    , "  selection (see `help select`) are shown."
    ]

queryHelp :: [Text]
queryHelp =
    [ "serve: query [--select PATTERN]... [--exclude PATTERN]..."
    , ""
    , "  Lists every node (like a plain `status`), annotating each one [selected] or [excluded]"
    , "  against the resolved selection (see `help select`), without acting on anything — no"
    , "  convergence pass runs. Useful for checking what a `converge --select/--exclude` would"
    , "  touch before actually running it."
    ]

superviseHelp :: [Text]
superviseHelp =
    [ "serve: supervise on|off"
    , ""
    , "  Whether nodes are *tended* between convergence passes, rather than only applied by"
    , "  them. On by default."
    , ""
    , "  While supervising, every node this world knows has a small state machine of its own,"
    , "  running in whatever direction the node is wanted. A node wanted up rechecks its own"
    , "  effect on an adaptive delay — doubling to a minute while the effect is there, halving"
    , "  to half a second when it is not — and runs `up` again if the effect has gone. A node"
    , "  wanted down retries its `down` on the same schedule until it succeeds, then stops."
    , ""
    , "  The machines run only while this loop is idle. They start when there is nothing"
    , "  waiting in the input and stand down before any command is handled (stopping waits for"
    , "  any `up`/`down` in flight rather than cutting it), so a piped script — every line of"
    , "  which is queued before the first pass ends — is never supervised at all, and behaves"
    , "  exactly as it did before any of this existed."
    , ""
    , "  Turning supervision off stops the machines and leaves every effect exactly as it is:"
    , "  `off` is not a teardown, it is `serve` behaving as it did before nodes had machines."
    , ""
    , "  What a node does about its effect going away is the node author's choice, stated as a"
    , "  supervision policy on the node itself (see Salmon.Op.Supervision):"
    , ""
    , "    OnFailure  put it back when the check says the effect is gone. The default."
    , "    Never      report it and leave it; an operator decides."
    , "    Always     also rerun a node whose check says it ran to completion and stopped."
    , ""
    , "  A check that cannot tell (`Unknown`) never triggers a restart: nothing here re-runs"
    , "  `up` on a node that looked and could not say. A node with no check of its own — most"
    , "  of them — answers `Immaterial` instead (\"asking would cost what applying costs\"), is"
    , "  brought up once, and is then parked rather than polled: still reachable by `force`,"
    , "  `recheck` and by a dependency that takes its dependants with it, but no longer woken"
    , "  on a timer to be told the same thing. A node whose effect can go away behind salmon's"
    , "  back wants a real check; that is what makes it noticeable at all."
    , ""
    , "  A node may instead opt into `supReapply`: rather than being parked, it re-runs `up`"
    , "  on the same adaptive delay, in place of asking. Only sound for an `up` that is both"
    , "  cheap and genuinely idempotent — a directory is the case it exists for, a build or a"
    , "  clone is not — and ignored for a node that owns a running process, whose `up` is not"
    , "  meant to be re-run at all."
    , ""
    , "  A node may also declare a watchdog: how long it may go without doing anything"
    , "  observable before that silence should be reported. Nodes that declare none are never"
    , "  called wedged, which is the right default — silence is evidence only once somebody has"
    , "  said what silence would mean."
    ]

autoConvergeHelp :: [Text]
autoConvergeHelp =
    [ "serve: autoconverge on|off"
    , ""
    , "  Whether a declaring command (`up`/`only`/`down`/`clear`, and the `-directive` forms)"
    , "  triggers a convergence pass immediately after recording its epoch. On by default, which"
    , "  is what makes `up <seed>` on its own bring the seed's nodes up: the declaration and the"
    , "  pass that acts on it happen as one step."
    , ""
    , "  `autoconverge off` splits that in two. A declaration still updates the active set and"
    , "  `worldLedger`/`worldNodes` right away — `status`/`query`/`history` see it immediately —"
    , "  but nothing is applied until an explicit `converge` (optionally restricted with"
    , "  --select/--exclude). This is the way to record several declarations (e.g. `up a`, then"
    , "  `down b`, then `up c`) and inspect the combined result with `query`/`status` before"
    , "  anything actually runs, or to review a directive-driven declaration for a mistake before"
    , "  committing to it."
    , ""
    , "  Supervision (`help supervise`) is unaffected either way: a node already up and already"
    , "  supervised keeps being tended regardless of this setting, which only governs whether a"
    , "  *new* declaration's own pass fires on its own. `converge` (with no autoconverge caveat)"
    , "  always still runs a pass, whichever way this is set."
    ]

instructHelp :: [Text]
instructHelp =
    [ "serve: force | recheck | pause | resume [--select PATTERN]... [--exclude PATTERN]..."
    , ""
    , "  Tell the matching nodes' own machines something a check cannot: (see `help supervise`"
    , "  for what those machines are). Omitting --select entirely means every node, same as"
    , "  `status`/`query`."
    , ""
    , "    force    run `up` even though the check says not to — the operator knows something"
    , "             it does not. For a node that owns a process, this is how to restart one"
    , "             that is healthy, which is otherwise not sayable at all. Also restarts a"
    , "             node that gave up or stopped, with a fresh count."
    , "    recheck  look now instead of waiting out the current delay. A node that gave up, or"
    , "             whose process exited under a policy that leaves it stopped, is asked its"
    , "             check and, if the effect is missing, started again with a fresh count."
    , "    pause    stop tending, without touching the effect. For a node that owns a process,"
    , "             this leaves it running, unwatched — the operational verb for \"stop caring"
    , "             about this without stopping it\"."
    , "    resume   start tending again."
    , ""
    , "  These act on a node's machine, and a node only has one while supervision is tending it"
    , "  (see `help supervise`) — a piped script, or `supervise off`, means there is nothing to"
    , "  instruct. A one-shot machine (most nodes) does not survive the command that named it"
    , "  either: `serve` stands every one-shot machine down before handling any command, `status`"
    , "  included, so there is no live mailbox to post into at the moment this is typed. So the"
    , "  instruction is queued instead and delivered the moment tending next starts — the next"
    , "  time this loop goes idle, immediately after the command that queued it. A node a"
    , "  selection matched that never gets a machine (excluded, retired, or simply never tended)"
    , "  is not an error: the count this command reports is how many nodes matched, not how many"
    , "  machines heard it."
    ]

fetchHelp :: [Text]
fetchHelp =
    [ "serve: fetch"
    , ""
    , "  Only meaningful under --follow. The fetcher polls its registry on a schedule: at a base"
    , "  interval while rounds succeed, backing off (times --follow-factor, up to --follow-cap)"
    , "  while they fail; and a changed document is not applied at once but held until the"
    , "  registry has been quiet for --follow-debounce (or --follow-max-wait has elapsed since the"
    , "  first pending change), so a publisher writing several times in a row is one pass."
    , ""
    , "  `fetch` cuts both short: a round runs now, the backoff is forgotten, and whatever is"
    , "  pending afterwards is applied without waiting out the quiet window — for an operator"
    , "  who just published and does not want to wait. Without --follow it only says so."
    ]

selectHelp :: [Text]
selectHelp =
    [ "serve: --select PATTERN / --exclude PATTERN"
    , ""
    , "  Shared by `converge`/`status`/`history`/`query`. A PATTERN is a /-separated glob over a"
    , "  node's tree position (the same path `run tree`/`run dag` print): a plain segment must"
    , "  match literally, `*` matches exactly one segment, `**` matches any number of segments"
    , "  (including zero), so `**` alone matches everything."
    , ""
    , "  Both flags may repeat; each is unioned with itself first. The selected set is every node"
    , "  matching some --select pattern (or, if --select is omitted entirely, every node), minus"
    , "  every node matching some --exclude pattern."
    , ""
    , "  The same node (a shared predecessor, e.g. a directory two files sit in) can occur at"
    , "  several paths; matching any one of them is enough to select or exclude it."
    , ""
    , "  `status`/`query` are where these paths actually come from — each node's listing there"
    , "  shows every path it currently has, pasteable straight back in as a PATTERN. A path built"
    , "  from op kinds alone (`directory`, `file-contents`, ...) can be the same for two different"
    , "  nodes when a recipe reuses the same shorthand at each position; when that happens, prefix"
    , "  the node's own Ref (also printed on its `status` line) with `#` instead — `#fragment`"
    , "  matches any node whose Ref starts with that text, which is always unique."
    ]

-------------------------------------------------------------------------------

{- | Read declarations from a handle until EOF (or @quit@), converging after
each one, and hand back the 'World' as it stands when the loop ends. Never
tears anything down on its way out: exiting the loop leaves the machine as
the last convergence left it. The handle is the loop's standard input
('stdinProducer'); see 'serveProducers' for feeding it from more than one
place.
-}
serve ::
    forall seed directive.
    (ToJSON directive, FromJSON directive) =>
    -- | loop-level events
    Reporter Report ->
    -- | per-node events, same reporter @run up@ uses
    Reporter (UpDown.Report Extension) ->
    -- | parses a seed out of one declaration's arguments
    ([String] -> Either Text seed) ->
    Configure IO seed directive ->
    Track' directive ->
    Handle ->
    IO (World seed directive)
serve = serveWith [] Nothing True

{- | 'serve', with "Salmon.Op.Rewrite" phases registered. They run after every
fold, so a convergence walks the /computed/ graph — the one where a
collection node has replaced the nodes it batches — while the ledger and
'worldNodes' keep speaking in terms of what was declared. See
'Salmon.Op.Rewrite' for why that split is the only place cross-declaration
knowledge can live.

The 'Maybe' 'ConcurrencyLimit' bounds each convergence pass's two concurrent
walks (see "Salmon.Actions.Concurrent"): 'Nothing' is unbounded, matching
'serve's behaviour before the limit existed. One limit covers both the
teardown and the bring-up half of every pass, not one each, since the two
never run at the same time (teardown is awaited before bring-up starts) and
so never contend with each other for it.

The 'Bool' is the starting value of @autoconverge@ (see 'AutoConverge'):
'True' matches every version of 'serve' before the setting existed (each
declaration converges immediately), 'False' starts the loop the way an
in-session @autoconverge off@ would, for a caller (e.g. a CLI flag) that
wants declarations held back from the very first line rather than needing
the operator to type it first.
-}
serveWith ::
    forall seed directive.
    (ToJSON directive, FromJSON directive) =>
    [Rewrite Extension] ->
    Maybe ConcurrencyLimit ->
    Bool ->
    Reporter Report ->
    Reporter (UpDown.Report Extension) ->
    ([String] -> Either Text seed) ->
    Configure IO seed directive ->
    Track' directive ->
    Handle ->
    IO (World seed directive)
serveWith rewrites limit autoConverge0 r nodeReporter parseSeed configure program h =
    serveProducers rewrites limit autoConverge0 r nodeReporter parseSeed configure program [stdinProducer h]

-------------------------------------------------------------------------------
-- input producers

{- | Who typed a line. Standard input is singled out because its end of input
is the one that ends the loop (see 'serveProducers'); every other source is
named, so that a report or a history entry can one day say where a
declaration came from.
-}
data Origin
    = -- | the process's own standard input
      Stdin
    | -- | any other source: a socket connection, a test
      Origin !Text
    | -- | a line run from a @load@ed file (never pushed by a producer: the
      -- loop itself tags the file's lines as it runs them)
      Loaded !FilePath
    | -- | a declaration "Salmon.Actions.Follow" made from a fetched
      -- document; see 'Provenance' for what @history@ says about it
      Fetched !Provenance
    deriving (Show, Eq, Ord)

{- | Where a fetched declaration came from, in enough detail that an operator
reading @history@ can tell "I typed this" from "the document said so", and
/which/ document: the registry, the label addressed in it, the document's
own @id@ and the digest of its bytes.
-}
data Provenance = Provenance
    { provRegistry :: !Text
    , provLabel :: !Text
    , provDocument :: !Text
    , provDigest :: !Text
    }
    deriving (Show, Eq, Ord)

{- | An 'Origin' as a report names it in a sentence ("stdin hung up"), as
opposed to 'renderOrigin', the bracketed annotation @history@ appends.
-}
originName :: Origin -> Text
originName Stdin = "stdin"
originName (Origin t) = t
originName (Loaded path) = "loaded " <> Text.pack path
originName (Fetched prov) = "fetched " <> prov.provRegistry <> " label=" <> prov.provLabel

{- | A report, and the 'Origin' of the command it was emitted for: 'Nothing'
for one emitted between commands (the tending loop's), or before the first
and after the last. See 'serveAttributed'.
-}
data Attributed a = Attributed
    { attributedTo :: !(Maybe Origin)
    , attributed :: !a
    }
    deriving (Show, Functor)

{- | What a 'Producer' pushes into the loop's inbox.

A 'Batch' is the unit a fetched document is injected as: its commands run
back to back with @autoconverge@ held off, so the declarations record without
each one converging on its own, then the setting is put back to whatever it
was — an operator's @autoconverge off@ is not silently re-enabled — and one
@converge@ runs. The batch carries its own commands rather than text lines
so a seed's words survive without a quoting round trip, and it is one inbox
entry rather than several so nothing another producer types can land in the
middle of it. Each command carries its own 'Origin', because one batch can
carry several documents' worth of declarations (several labels changed
inside one quiet window) and @history@ must still say which document each
came from.
-}
data Line
    = -- | one line of the input language, as the producer read it
      Line !Origin !String
    | -- | several commands, handled as one: see above
      Batch ![(Origin, ServeCommand)]
    | -- | this producer has nothing more to say and its thread is about to end
      Eof !Origin
    | {- | stand down and end the loop: every effect a machine still holds
      (a @managed@ node: a service) is let go in reverse dependency order,
      dependants first ('Upkeep.releaseKeptInOrder'), and the loop ends
      as on 'Eof' 'Stdin'. Nothing else is torn down: a one-shot node's
      effect (a file, a database) stays where it is. Never read from text;
      the role supervisor pushes it when @salmon-init@ asks it to stand
      down for a shutdown (@specs\/salmon-as-init.md@, milestone 6).
      -}
      Shutdown !Origin
    | {- | 'Shutdown' with a full down, for a role that opted in
      (@RoleSupervisor.roleDownAtShutdown@): every seed is retired, as
      @clear@ does, and one down pass runs over the whole graph, dependants
      first, with the usual containment (a failed @down@ blocks what it
      stands on). A held node (a service) is let go when the pass reaches
      it, so a one-shot node standing on a service comes down while the
      service still runs. A node marked "Salmon.Op.KeptAtShutdown" (its
      @down@ destroys data) and everything it stands on are skipped, held
      services among them still let go ('keptAtShutdownCone'). The 'Int' is
      the pass's budget in seconds: once
      it is spent the pass is cancelled (a @down@ in flight is interrupted,
      what it had not reached stays as it is) and every effect still held
      is let go as for 'Shutdown'; @0@ or less runs no pass at all. Then
      the loop ends. Never read from text.
      -}
      ShutdownFullDown !Origin !Int
    | {- | run this once the command in hand is over and every machine that
      holds nothing has stood down: no pass, and no @up@ or @down@, is in
      flight. For something that ends or replaces this process while its
      services go on ("Salmon.Actions.Follow.Switch"): the action is handed
      the shorthands of the nodes whose effect would end with this process,
      because it holds them itself and nothing re-attaches to them
      ("Salmon.Op.Reattach"). If the action comes back the loop goes on. It
      must not throw. Never read from text.
      -}
      AtRest !Origin !Rest
    | {- | with a journal: the declarations made at the start are all in (the
      command line's, a followed registry's first round). Until it is read
      nothing converges but by a typed @converge@, and nothing is tended, so
      that what was retired while the loop was down is not brought up once
      more before the registry has been asked. Then the pass that was put off
      runs, unless @autoconverge@ is off. Without a journal it does nothing.
      Never read from text.
      -}
      Settle !Origin
    deriving (Show, Eq)

-- | What an 'AtRest' runs. Shown as a name and equal to nothing.
newtype Rest = Rest {atRest :: [Text] -> IO ()}

instance Show Rest where
    show _ = "Rest"

instance Eq Rest where
    _ == _ = False

{- | What the full down at shutdown ('ShutdownFullDown') leaves alone: every
node marked 'Salmon.Op.KeptAtShutdown.KeptAtShutdown' (a node whose @down@
destroys data) and everything it stands on, transitively. A held service in
it is still let go (stopping a process destroys nothing); no other node in it
has its @down@ run. See "Salmon.Op.KeptAtShutdown".
-}
keptAtShutdownCone :: Dag Extension -> Set Ref
keptAtShutdownCone dag =
    reach Set.empty [rf | (rf, act) <- Map.toList (Dag.dagNodes dag), isKeptAtShutdown act.extension]
  where
    reach seen [] = seen
    reach seen (x : xs)
        | Set.member x seen = reach seen xs
        | otherwise = reach (Set.insert x seen) (Dag.dependenciesOf dag x <> xs)

{- | A source of 'Line's. 'serveProducers' runs 'produceInto' on a thread of
its own, hands it the loop's one inbox, and kills the thread when the loop
ends; a producer is expected to push an 'Eof' as its last word and return.
-}
newtype Producer = Producer {produceInto :: TChan Line -> IO ()}

-- | Read a handle line by line until end of file, then 'Eof'.
handleProducer :: Origin -> Handle -> Producer
handleProducer origin h = Producer go
  where
    go inbox = do
        eof <- hIsEOF h
        if eof
            then atomically (writeTChan inbox (Eof origin))
            else do
                line <- hGetLine h
                atomically (writeTChan inbox (Line origin line))
                go inbox

{- | The producer 'serveWith' runs: 'handleProducer' with the 'Stdin' origin,
which is what makes its end of input the loop's. The handle need not be the
process's actual standard input — a test's pipe or script file is the same
thing to the loop.
-}
stdinProducer :: Handle -> Producer
stdinProducer = handleProducer Stdin

{- | A fixed list of lines, pushed in order, then @primed@ — what @run serve
--no-supervise@ and @--up-directive FILE@ are: the commands an operator would
otherwise type first, under their own 'Origin'. A caller that wants them run
before anything else gates its other producers on @primed@ (the way the
fetcher's first round gates standard input, see
'Salmon.Actions.Follow.gated'): the inbox is one
queue, so lines pushed before the gate opens are read first.

It pushes no 'Eof': nobody waits on this origin's hang-up (no connection
belongs to it), and an 'Eof' from it would only add a 'HungUp' report.
-}
linesProducer :: Origin -> [String] -> IO () -> Producer
linesProducer origin ls primed = Producer $ \inbox -> do
    atomically (mapM_ (writeTChan inbox . Line origin) ls)
    primed

{- | One argument spelled so that the line protocol's 'tokenize' reads it
back as exactly that one word, spaces, quotes and backslashes included: it
is single-quoted, and a single quote inside it closes the quote, is escaped,
and reopens it. For building a line out of a value the caller holds, such as
a file name given on the command line.
-}
quoteArg :: String -> String
quoteArg a = "'" <> concatMap esc a <> "'"
  where
    esc '\'' = "'\\''"
    esc c = [c]

{- | 'serveWith', fed by any number of 'Producer's rather than one handle.
Each runs on its own thread so that the loop is never itself blocked in a
read: the supervisor's machines run while it waits, and stopping them has to
be able to interleave with a command arriving.

The loop ends on @quit@, or on 'Eof' from the 'Stdin' origin; an 'Eof' from
any other origin is read past. With no 'Stdin' producer in the list, only
@quit@ ends it.
-}
serveProducers ::
    forall seed directive.
    (ToJSON directive, FromJSON directive) =>
    [Rewrite Extension] ->
    Maybe ConcurrencyLimit ->
    Bool ->
    Reporter Report ->
    Reporter (UpDown.Report Extension) ->
    ([String] -> Either Text seed) ->
    Configure IO seed directive ->
    Track' directive ->
    [Producer] ->
    IO (World seed directive)
serveProducers rewrites limit autoConverge0 r nodeReporter parseSeed configure program =
    serveFollowing rewrites limit autoConverge0 r nodeReporter parseSeed configure program Nothing

{- | What the loop knows of a fetcher producer ("Salmon.Actions.Follow"):
how to wake it (what @fetch@ pulls) and which 'Mode' it is in (what @status@
prints). It is a pair of hooks rather than a producer's methods because the
loop reads lines and does not know which producer it has; these two are the
only things it needs of the fetcher, and both are read-only from its side.
-}
data Followed = Followed
    { followedFetch :: IO ()
    -- ^ a round now; see 'Salmon.Actions.Follow.Scheduler.poke'
    , followedMode :: IO Mode
    -- ^ never 'Interactive'
    , followedApplied :: IO [AppliedDocument]
    -- ^ the document last applied per label, for the status sink
    -- ("Salmon.Actions.Serve.StatusSink"); read-only, a plain read of the
    -- fetcher's own cell
    , followedTaken :: Provenance -> IO ()
    -- ^ the loop has declared all of this document ('DocumentTaken'): only
    -- now is it one that 'followedApplied' lists. Listed when it was sent,
    -- it would stand beside nodes of the one before, all of them converged
    , followedRefused :: IO [RefusedDocument]
    -- ^ per label, the newest document when it was refused; the same kind of read
    , followedBinary :: IO (Maybe BinaryStatus)
    -- ^ which binary this process is, and which one a document wants
    -- ("Salmon.Actions.Follow.Switch"); 'Nothing' without @--follow-switch@
    }

{- | Where this process stands with the binary its documents name
(@run serve --follow-switch@, "Salmon.Actions.Follow.Switch"), for @status@.
Defined here for the reason 'AppliedDocument' is.
-}
data BinaryStatus = BinaryStatus
    { binaryState :: !BinaryState
    , binaryRunning :: !Text
    -- ^ the SHA-256 of the program this process runs
    , binaryNamed :: !Bool
    -- ^ whether a document named it; 'False' is the one the service or the
    -- slot was installed with
    , binaryWanted :: !(Maybe Text)
    -- ^ the SHA-256 of the one a document asks for and this process is not
    , binaryLabel :: !(Maybe Text)
    , binaryDocument :: !(Maybe Text)
    -- ^ the document this is about
    , binaryWhy :: !(Maybe Text)
    -- ^ why the running one was kept
    }
    deriving (Show, Eq)

data BinaryState
    = -- | the documents applied are for this one, or name none
      BinaryRuns
    | -- | started from a document, its first pass not over yet
      BinaryTrial
    | -- | another one is being fetched, looked at or started
      BinarySwitching
    | -- | another one was asked for and could not be used
      BinaryKept
    deriving (Show, Eq, Ord, Enum, Bounded)

renderBinaryState :: BinaryState -> Text
renderBinaryState st = case st of
    BinaryRuns -> "running"
    BinaryTrial -> "trial"
    BinarySwitching -> "switching"
    BinaryKept -> "kept"

-- | One line, and the reason under it.
renderBinary :: BinaryStatus -> [Text]
renderBinary b =
    Text.unwords
        ( ["binary:", Text.take 12 b.binaryRunning, if b.binaryNamed then "(named by a document)" else "(the one installed here)"]
            <> case b.binaryState of
                BinaryRuns -> ["runs"]
                BinaryTrial -> ["runs, on trial until its first pass is over"]
                BinarySwitching -> ["runs, being replaced by" <> wanted]
                BinaryKept -> ["was kept" <> maybe "" (const (", not replaced by" <> wanted)) b.binaryWanted <> maybe "" (const ":") b.binaryWhy]
        )
        : maybe [] Text.lines b.binaryWhy
  where
    wanted = foldMap (\w -> " " <> Text.take 12 w) b.binaryWanted <> foldMap (" for " <>) b.binaryLabel <> foldMap (\d -> " (id=" <> d <> ")") b.binaryDocument

{- | What the fetcher last applied for one label, as the status sink
publishes it: the label, the document's @id@, its sha256 and when it was
injected. Defined here rather than in "Salmon.Actions.Follow" because the
loop's 'Followed' names it and the fetcher imports the loop, not the other
way round. -}
data AppliedDocument = AppliedDocument
    { appliedDocLabel :: !Text
    , appliedDocId :: !Text
    , appliedDocDigest :: !Text
    , appliedDocAt :: !UTCTime
    }
    deriving (Show, Eq)

instance ToJSON AppliedDocument where
    toJSON a = object ["label" .= a.appliedDocLabel, "id" .= a.appliedDocId, "sha256" .= a.appliedDocDigest, "applied" .= a.appliedDocAt]

instance FromJSON AppliedDocument where
    parseJSON = withObject "applied document" $ \o ->
        AppliedDocument <$> o .: "label" <*> o .: "id" <*> o .: "sha256" <*> o .: "applied"

{- | The newest document of a label, when the fetcher did not take it: the one
in 'AppliedDocument' stays in force. For the status sink.
-}
data RefusedDocument = RefusedDocument
    { refusedDocLabel :: !Text
    , refusedDocDigest :: !Text
    -- ^ of the bytes as fetched
    , refusedDocWhy :: !Text
    , refusedDocAt :: !UTCTime
    }
    deriving (Show, Eq)

instance ToJSON RefusedDocument where
    toJSON a = object ["label" .= a.refusedDocLabel, "sha256" .= a.refusedDocDigest, "why" .= a.refusedDocWhy, "refused" .= a.refusedDocAt]

instance FromJSON RefusedDocument where
    parseJSON = withObject "refused document" $ \o ->
        RefusedDocument <$> o .: "label" <*> o .: "sha256" <*> o .: "why" <*> o .: "refused"

{- | Which guarantees apply to the world right now, for @status@ (see
@specs/pull-mode.md@, "what this does not solve"). 'Interactive' when nothing
is followed: every declaration was typed, loaded or batched by a client.
'Following' when a fetcher is running and the world is what the registry
last said. 'Replay' when the registry could not be reached at startup and
the fetcher applied its cached document instead — the world is the last
thing this host knew, not necessarily what the registry says now — until a
later round in which every followed label answers. -}
data Mode = Interactive | Replay | Following
    deriving (Show, Eq, Ord)

renderMode :: Mode -> Text
renderMode Interactive = "interactive"
renderMode Replay = "replay"
renderMode Following = "following"

{- | 'serveProducers', with a 'Followed' for what @fetch@ and @status@ ask
of a fetcher producer. 'Nothing' when nothing is being followed: @fetch@
then only says so, and @status@ reports 'Interactive'. -}
serveFollowing ::
    forall seed directive.
    (ToJSON directive, FromJSON directive) =>
    [Rewrite Extension] ->
    Maybe ConcurrencyLimit ->
    Bool ->
    Reporter Report ->
    Reporter (UpDown.Report Extension) ->
    ([String] -> Either Text seed) ->
    Configure IO seed directive ->
    Track' directive ->
    Maybe Followed ->
    [Producer] ->
    IO (World seed directive)
serveFollowing rewrites limit autoConverge0 r nodeReporter =
    serveAttributed rewrites limit autoConverge0 (contramap attributed r) (contramap attributed nodeReporter)

{- | 'serveProducers', reporting through reporters that are told whose
report each one is.

The loop keeps one private "line being handled" cell, written when a line
is taken off the inbox and cleared when its command is done, and every
report — the loop's own and the per-node ones a pass emits — is stamped
with it on the way out ('Salmon.Reporter.pulls'). Nothing else about the
loop changes: a command is handled whole before the next is read, so the
cell is stable for as long as a command's reports are being emitted, and
the concurrent walks a pass runs all report inside that window. What
arrives outside it — a machine tending a node between commands — is stamped
'Nothing'.

The cell is written /after/ 'stopTending', not before: the machines standing
down are not something the operator who typed the command asked for, so
whatever they say on their way out is nobody's.
-}
serveAttributed ::
    forall seed directive.
    (ToJSON directive, FromJSON directive) =>
    [Rewrite Extension] ->
    Maybe ConcurrencyLimit ->
    Bool ->
    Reporter (Attributed Report) ->
    Reporter (Attributed (UpDown.Report Extension)) ->
    ([String] -> Either Text seed) ->
    Configure IO seed directive ->
    Track' directive ->
    Maybe Followed ->
    [Producer] ->
    IO (World seed directive)
serveAttributed = serveObserved (const (pure ()))

{- | 'serveAttributed', handing an observer a way to read the 'World' before
the first line is read.

The accessor is a plain read of the loop's own cell — never a copy, never a
lock — so what it returns is whatever the loop has committed so far: a
declaration's nodes the moment it is recorded (a pass has not necessarily
run), and the tending snapshot 'stopTending' last filed on each node. It is
what a server answering reads ("Salmon.Actions.Serve.Http") holds instead of
a seat in the inbox, which is the whole of how a read stays a read: it never
stands the machines down and never waits behind a command, including one
whose @up@ is taking a while.

The observer is called once, synchronously, before any producer starts; a
server that wants to run for the loop's lifetime forks from it. The loop
does not kill anything the observer started — a server's own bracket owns
that — but it does return, so an observer holding the accessor after that
reads the final 'World', the same value this returns. It is the first
argument, ahead of everything 'serveAttributed' takes, so that the two
signatures read as one prefixed by the other.
-}
serveObserved ::
    forall seed directive.
    (ToJSON directive, FromJSON directive) =>
    (IO (World seed directive) -> IO ()) ->
    [Rewrite Extension] ->
    Maybe ConcurrencyLimit ->
    Bool ->
    Reporter (Attributed Report) ->
    Reporter (Attributed (UpDown.Report Extension)) ->
    ([String] -> Either Text seed) ->
    Configure IO seed directive ->
    Track' directive ->
    Maybe Followed ->
    [Producer] ->
    IO (World seed directive)
serveObserved = serveObservedWith Window.noWindows

{- | 'serveObserved' under maintenance windows (@run serve
--maintenance-window@). A node marked 'Window.disruptive' is brought up only
while a window is open: outside every window a convergence pass skips it
without recording it 'Converged' (so it stays outstanding, and @status@ says
until when it is held: 'nodeHeld'), and its machine, when one tends it, waits
for the next opening before running its @up@ ('Upkeep.startUpkeepWith').
Nothing wanted down is held, and with 'Window.noWindows' this is
'serveObserved'.
-}
serveObservedWith ::
    forall seed directive.
    (ToJSON directive, FromJSON directive) =>
    Window.Windows ->
    (IO (World seed directive) -> IO ()) ->
    [Rewrite Extension] ->
    Maybe ConcurrencyLimit ->
    Bool ->
    Reporter (Attributed Report) ->
    Reporter (Attributed (UpDown.Report Extension)) ->
    ([String] -> Either Text seed) ->
    Configure IO seed directive ->
    Track' directive ->
    Maybe Followed ->
    [Producer] ->
    IO (World seed directive)
serveObservedWith windows observe rewrites limit autoConverge0 rAttributed nodeReporterAttributed parseSeed configure program onFetch producers = do
    handling <- newIORef Nothing
    serveLoop Nothing UntilQuit windows observe rewrites limit autoConverge0 handling (stamp handling rAttributed) (stamp handling nodeReporterAttributed) parseSeed configure program onFetch producers
  where
    stamp :: IORef (Maybe Origin) -> Reporter (Attributed a) -> Reporter a
    stamp handling = pulls (\rep -> (`Attributed` rep) <$> readIORef handling)

{- | 'serveObserved', with a listener for what nodes say while they work
("Salmon.Builtin.NodeLog"), registered for as long as the loop runs and
stamped from the same "line being handled" cell as every report: a line a
node says during the pass a command started belongs to whoever typed the
command, one said while it is being tended between commands to nobody. That
is what lets a socket client be sent the lines of its own commands
("Salmon.Actions.Serve.Socket"). One caveat the cell carries for reports too:
a held action that says something while a command is being handled is
stamped with that command.
-}
serveSaying ::
    forall seed directive.
    (ToJSON directive, FromJSON directive) =>
    Reporter (Attributed NodeLog.Line) ->
    (IO (World seed directive) -> IO ()) ->
    [Rewrite Extension] ->
    Maybe ConcurrencyLimit ->
    Bool ->
    Reporter (Attributed Report) ->
    Reporter (Attributed (UpDown.Report Extension)) ->
    ([String] -> Either Text seed) ->
    Configure IO seed directive ->
    Track' directive ->
    Maybe Followed ->
    [Producer] ->
    IO (World seed directive)
serveSaying = serveSayingWith Window.noWindows

-- | 'serveSaying' under maintenance windows; see 'serveObservedWith'.
serveSayingWith ::
    forall seed directive.
    (ToJSON directive, FromJSON directive) =>
    Window.Windows ->
    Reporter (Attributed NodeLog.Line) ->
    (IO (World seed directive) -> IO ()) ->
    [Rewrite Extension] ->
    Maybe ConcurrencyLimit ->
    Bool ->
    Reporter (Attributed Report) ->
    Reporter (Attributed (UpDown.Report Extension)) ->
    ([String] -> Either Text seed) ->
    Configure IO seed directive ->
    Track' directive ->
    Maybe Followed ->
    [Producer] ->
    IO (World seed directive)
serveSayingWith = serveSayingEnding UntilQuit

{- | When the loop ends of its own accord, besides @quit@ (and 'Eof' from
'Stdin'), which always end it.

'UntilQuit' is every version of 'serve' before the choice existed.
'AfterFirstPass' (@run serve --once@) ends it once the first convergence
pass has run and the command that started it is done — a declaration's
auto-converge, an explicit @converge@, or a fetched 'Batch' alike. Anything
still in the inbox behind that command is left unread, and so are the lines
of a @load@ed file after the one whose pass it was, so exactly one pass runs
however much input was already queued. It also starts with
supervision off (as if @supervise off@ were the first line): a one-pass
session has no "between passes" for a machine to tend in, and a node tended
while declarations wait for an explicit @converge@ would be acted on outside
the pass whose verdict is reported. A @supervise on@ is still obeyed.

The verdict is the first pass's 'ConvergeStop', which the loop reports as it
always does; a caller wanting an exit code reads it off the report stream
(see @run serve --once@ in "Salmon.Builtin.CommandLine"). The loop reports
nothing else on the way out: no 'Stopped', since input did not close.

'QuitRefused' is 'UntilQuit' except that @quit@\/@exit@ do not end it: the
command is answered with a 'BadCommand' saying so and the loop reads on.
It is the role supervisor's ("Salmon.Builtin.RoleSupervisor"): under
@salmon-init@ the loop is PID 1's supervisor slot, and a @quit@ typed on its
socket would at best be a restart by PID 1. Like 'UntilQuit' it starts
supervising. 'Eof' from 'Stdin' still ends it; such a loop is run with no
'Stdin' producer.
-}
data Ending = UntilQuit | AfterFirstPass | QuitRefused
    deriving (Show, Eq)

-- | What a 'QuitRefused' loop answers to @quit@.
quitRefusedText :: Text
quitRefusedText = "quit is refused here: this loop is a role supervisor (restart it through salmon-init instead)"

-- | 'serveSayingWith', choosing when the loop ends; see 'Ending'.
serveSayingEnding ::
    forall seed directive.
    (ToJSON directive, FromJSON directive) =>
    Ending ->
    Window.Windows ->
    Reporter (Attributed NodeLog.Line) ->
    (IO (World seed directive) -> IO ()) ->
    [Rewrite Extension] ->
    Maybe ConcurrencyLimit ->
    Bool ->
    Reporter (Attributed Report) ->
    Reporter (Attributed (UpDown.Report Extension)) ->
    ([String] -> Either Text seed) ->
    Configure IO seed directive ->
    Track' directive ->
    Maybe Followed ->
    [Producer] ->
    IO (World seed directive)
serveSayingEnding = serveJournaled Nothing

{- | A journal, read, with what this binary makes of its directives. -}
data Journaled directive = Journaled
    { journaledFile :: !Journal
    , journaledEntries :: [(Journal.Entry, directive)]
    -- ^ in the order they were declared
    , journaledNew :: !Bool
    , journaledCut :: !Bool
    }

{- | Lock and read the journal at a path, for the program of that name
('Journal.openJournal'), and decode every directive in it. A 'Left' is a
reason not to start: whatever is wrong, starting without what the file says
would look converged, and taking something down on the strength of the rest
could take down what the unreadable part still wants. Nothing has been
written then. No reason quotes the file, but for what a directive's own parser
says, which is what @up-directive@ says of the same directive.
-}
openJournaled :: forall directive. (ToJSON directive, FromJSON directive) => FilePath -> Text -> IO (Either Text (Journaled directive))
openJournaled path program = do
    opened <- Journal.openJournal path program
    case opened of
        Left why -> pure (Left why)
        Right (j, o) -> case traverse readBack (Map.elems o.openedState.stateEntries) of
            Left why -> Journal.closeJournal j >> pure (Left why)
            Right entries -> do
                let book = Journal.bookOf o.openedState [(e, encode d) | (e, d) <- entries]
                    kept = book.bookState.stateEntries
                writeIORef (Journal.journalBook j) book
                pure (Right (Journaled j [(e', d) | (e, d) <- entries, Just e' <- [Map.lookup e.entryId kept]] o.openedNew o.openedCut))
  where
    readBack :: Journal.Entry -> Either Text (Journal.Entry, directive)
    readBack e = case parseEither parseJSON e.entryDirective of
        Right d -> Right (e, d)
        Left err -> Left ("this program cannot read the directive of declaration " <> tshow e.entryId <> ": " <> Text.pack err)

-- | The labels a journal knows: what it says of these stands in for a cached document.
journaledLabels :: Journaled directive -> IO (Set Text)
journaledLabels j = (.bookState.stateLabels) <$> readIORef (Journal.journalBook j.journaledFile)

{- | The world a journal's declarations make, nothing converged in it: the
live ones in the order they were made, then those still to be taken down as
the retractions they are, which describe no node anybody else has. Also the
collisions found on the way.
-}
replayWorld :: forall seed directive. (ToJSON directive) => Track' directive -> [(Journal.Entry, directive)] -> (World seed directive, [Dag.Conflict Extension])
replayWorld program entries =
    let (w, conflicts) = List.foldl' one (emptyWorld, []) (live <> retiring)
     in (resettle w, conflicts)
  where
    (live, retiring) = List.partition ((.entryLive) . fst) (sortOn ((.entryId) . fst) entries)
    one :: (World seed directive, [Dag.Conflict Extension]) -> (Journal.Entry, directive) -> (World seed directive, [Dag.Conflict Extension])
    one (w, conflicts) (e, directive) =
        let gr = evalDeps (run program directive)
            dag = Dag.foldDag Dag.sameRepresentative gr
            decl = if e.entryLive then Add else Remove
            ep =
                Epoch
                    { epochId = EpochId w.worldNextId
                    , epochDeclaration = decl
                    , epochDirection = declarationDirection decl
                    , epochOrigin = originOf e.entrySource
                    , epochTokens = map Text.unpack e.entryWords
                    , epochSeed = Nothing
                    , epochDirective = directive
                    , epochKey = encode directive
                    , epochGraph = gr
                    }
            (w', crossed) = recordWith decl ep dag w
         in (w', conflicts <> reverse (Dag.dagConflicts dag) <> crossed)

sourceOf :: Origin -> Journal.Source
sourceOf origin = case origin of
    Stdin -> Journal.SourceStdin
    Origin t -> Journal.SourceNamed t
    Loaded path -> Journal.SourceFile (Text.pack path)
    Fetched p -> Journal.SourceDocument p.provRegistry p.provLabel p.provDocument p.provDigest

originOf :: Journal.Source -> Origin
originOf source = case source of
    Journal.SourceStdin -> Stdin
    Journal.SourceNamed t -> Origin t
    Journal.SourceFile path -> Loaded (Text.unpack path)
    Journal.SourceDocument reg lbl doc dg -> Fetched (Provenance reg lbl doc dg)

{- | 'serveSayingEnding' with a journal ('Nothing': without, which is every
version of @serve@ before it).

It starts from the declarations in the journal instead of from nothing, and
records each change to them before the pass that acts on it. Convergence is
not in the journal: every node starts 'Pending', and its own @check@ says
whether there is anything to do. A declaration that was being taken down is
taken down.

__Somebody has to push a 'Settle'__, once the declarations made at the start
are in: until then the replay does not converge (see there).

What is not remembered: @supervise@, @autoconverge@, @pause@, @resume@. And a
'ShutdownFullDown' is not recorded: it empties the machine for a shutdown, and
the declarations are what the next start is to bring back.
-}
serveJournaled ::
    forall seed directive.
    (ToJSON directive, FromJSON directive) =>
    Maybe (Journaled directive) ->
    Ending ->
    Window.Windows ->
    Reporter (Attributed NodeLog.Line) ->
    (IO (World seed directive) -> IO ()) ->
    [Rewrite Extension] ->
    Maybe ConcurrencyLimit ->
    Bool ->
    Reporter (Attributed Report) ->
    Reporter (Attributed (UpDown.Report Extension)) ->
    ([String] -> Either Text seed) ->
    Configure IO seed directive ->
    Track' directive ->
    Maybe Followed ->
    [Producer] ->
    IO (World seed directive)
serveJournaled journaled ending windows said observe rewrites limit autoConverge0 rAttributed nodeReporterAttributed parseSeed configure program onFetch producers = do
    handling <- newIORef Nothing
    NodeLog.withSink (stamp handling said) $
        serveLoop journaled ending windows observe rewrites limit autoConverge0 handling (stamp handling rAttributed) (stamp handling nodeReporterAttributed) parseSeed configure program onFetch producers
  where
    stamp :: IORef (Maybe Origin) -> Reporter (Attributed a) -> Reporter a
    stamp handling = pulls (\rep -> (`Attributed` rep) <$> readIORef handling)

-- | The loop itself: 'serveAttributed' with the stamping already applied
-- and the cell it reads from in hand.
serveLoop ::
    forall seed directive.
    (ToJSON directive, FromJSON directive) =>
    Maybe (Journaled directive) ->
    Ending ->
    Window.Windows ->
    (IO (World seed directive) -> IO ()) ->
    [Rewrite Extension] ->
    Maybe ConcurrencyLimit ->
    Bool ->
    IORef (Maybe Origin) ->
    Reporter Report ->
    Reporter (UpDown.Report Extension) ->
    ([String] -> Either Text seed) ->
    Configure IO seed directive ->
    Track' directive ->
    Maybe Followed ->
    [Producer] ->
    IO (World seed directive)
serveLoop journaled ending windows observe rewrites limit autoConverge0 handling r nodeReporter parseSeed configure program onFetch producers = do
    let (world0, conflicts0) = maybe (emptyWorld, []) (replayWorld program . journaledEntries) journaled
    world <- newIORef world0
    observe (readIORef world)
    keeping <- traverse (\j -> Keeping (journaledFile j) <$> newIORef (not (null (journaledEntries j))) <*> newIORef False <*> newIORef Map.empty <*> newIORef Set.empty <*> newIORef False) journaled
    tending <- Tending <$> newIORef Nothing <*> newIORef Upkeep.noKept <*> newIORef (ending /= AfterFirstPass) <*> newIORef autoConverge0 <*> newIORef Map.empty <*> newIORef False <*> newIORef Upkeep.noCarried <*> pure keeping
    inbox <- newTChanIO
    readers <- traverse (\p -> forkIO (produceInto p inbox)) producers
    runReporter r Started
    forM_ journaled $ \j -> do
        st <- Journal.journalStatus (journaledFile j)
        runReporter r (JournalReplayed st.statusPath (journaledNew j) st.statusLive st.statusRetiring (journaledCut j))
        forM_ conflicts0 $ \c ->
            runReporter nodeReporter (UpDown.Conflicting c.conflictRef c.conflictKept c.conflictReplaced)
    loop tending world inbox `finally` (stopTending tending world >> traverse_ killThread readers)
    readIORef world
  where
    -- | Deepest chain of nested @load@s allowed, to bound a self-referential
    -- (or mutually-referential) load file rather than looping forever.
    maxLoadDepth :: Int
    maxLoadDepth = 8

    loop :: Tending -> IORef (World seed directive) -> TChan Line -> IO ()
    loop tending world inbox = do
        {- Tend the nodes only while there is genuinely nothing to do.

        The reader thread queues input as fast as it arrives, so an empty
        inbox means the loop is idle and a non-empty one means the next
        command is already waiting. Starting machines only when idle is worth
        more than the two lines it costs:

          * a piped script behaves exactly as it did before any of this
            existed. Every line, end-of-input included, is already queued by
            the time the first pass finishes, so nothing is ever tended and
            @serve < script@ stays a deterministic sequence of passes;
          * there is nothing to race. Starting machines and then stopping
            them because a command had been sitting in the queue all along
            would mean whether a node got acted on depended on thread
            timing.

        Which leaves supervision doing exactly what it is for: minding the
        nodes while whoever is driving this loop is not saying anything. -}
        idle <- atomically (isEmptyTChan inbox)
        held <- holding tending
        when (idle && not held) (startTending tending world)
        line <- atomically (readTChan inbox)
        case line of
            -- another producer hanging up is not a command: nothing is about
            -- to act, so the machines are not stood down, and the loop goes
            -- back to waiting (they are left running if they were). It is
            -- said, though: every line that origin typed has been handled
            -- by now, which is what whoever holds its connection waits for.
            Eof origin | origin /= Stdin -> do
                runReporter r (HungUp origin)
                loop tending world inbox
            _ -> do
                -- a command is about to act on these nodes, so the machines
                -- stand down. Waits for anything in flight rather than
                -- cutting it.
                stopTending tending world
                journalSettled tending world
                case line of
                    Eof _ -> runReporter r Stopped
                    Settle origin -> do
                        writeIORef handling (Just origin)
                        settle tending world
                        writeIORef handling Nothing
                        continue True
                    Shutdown origin -> do
                        writeIORef handling (Just origin)
                        standDown tending world
                        writeIORef handling Nothing
                        runReporter r Stopped
                    ShutdownFullDown origin budget -> do
                        writeIORef handling (Just origin)
                        fullDown tending world budget
                        standDown tending world
                        writeIORef handling Nothing
                        runReporter r Stopped
                    AtRest origin act -> do
                        writeIORef handling (Just origin)
                        kept <- readIORef (tendingKept tending)
                        atRest act [a.shorthand | a <- Map.elems (Upkeep.keptHeld kept), not (reattaches a.extension)]
                        writeIORef handling Nothing
                        continue True
                    Line origin l -> do
                        writeIORef handling (Just origin)
                        keepGoing <- step tending 0 world origin l
                        writeIORef handling Nothing
                        continue keepGoing
                    Batch cmds -> do
                        keepGoing <- batch tending world cmds
                        continue keepGoing
      where
        continue keepGoing = do
            done <- ended tending
            when (keepGoing && not done) (loop tending world inbox)

    -- | Whether 'AfterFirstPass' says the loop is over: checked between
    -- commands, and between the lines of a @load@ed file.
    ended :: Tending -> IO Bool
    ended tending
        | ending == AfterFirstPass = readIORef (tendingPassed tending)
        | otherwise = pure False

    {- | Run a 'Batch': every command with @autoconverge@ held off, the
    setting put back afterwards (a @finally@, so a command that stops the
    loop still leaves it as the operator had it), then one full convergence
    pass — the sequence the fetcher would otherwise have to spell as
    @autoconverge off@ … @autoconverge on@ … @converge@ on the inbox, except
    that only the loop knows what to put the setting back /to/. An empty
    batch converges nothing: there is no declaration to act on. -}
    batch :: Tending -> IORef (World seed directive) -> [(Origin, ServeCommand)] -> IO Bool
    batch tending world cmds = do
        was <- readIORef (tendingAutoConverge tending)
        writeIORef (tendingAutoConverge tending) False
        inBatch True
        keepGoing <-
            runAll cmds `finally` (writeIORef (tendingAutoConverge tending) was >> inBatch False)
        journalSync tending
        when (keepGoing && not (null cmds)) (convergeUnlessHeld tending world)
        pure keepGoing
      where
        inBatch b = forM_ (tendingKeeping tending) $ \k -> writeIORef (keepBatch k) b
        runAll [] = pure True
        runAll ((origin, cmd) : rest) = do
            forM_ (tendingKeeping tending) $ \k -> writeIORef (keepRefused k) False
            go <- stepCommand tending 0 world origin cmd
            journalTried tending origin cmd
            if go then runAll rest else pure False

    -------------------------------------------------------------------------
    -- the journal: all of this does nothing without one

    -- | Whether the replay still waits for 'Settle'.
    holding :: Tending -> IO Bool
    holding tending = maybe (pure False) (readIORef . Journal.journalHold . keepJournal) (tendingKeeping tending)

    settle :: Tending -> IORef (World seed directive) -> IO ()
    settle tending world = forM_ (tendingKeeping tending) $ \k -> do
        writeIORef (Journal.journalHold (keepJournal k)) False
        owed <- atomicModifyIORef' (keepOwed k) ((,) False)
        when owed (convergeIfAuto tending world)

    -- | The full pass a declaration is followed by, or a note that it is owed.
    convergeUnlessHeld :: Tending -> IORef (World seed directive) -> IO ()
    convergeUnlessHeld tending world = do
        held <- holding tending
        if held
            then forM_ (tendingKeeping tending) (\k -> writeIORef (keepOwed k) True)
            else converge tending world Nothing

    {- | Bring the file up to the book, before anything acts on it. Not in the
    middle of a 'Batch', whose end does it. -}
    journalSync :: Tending -> IO ()
    journalSync tending = forM_ (tendingKeeping tending) $ \k -> do
        batching <- readIORef (keepBatch k)
        unless batching $ do
            written <- Journal.recordBook (keepJournal k)
            case written of
                Right () -> pure ()
                Left why -> do
                    st <- Journal.journalStatus (keepJournal k)
                    runReporter r (JournalFailed st.statusPath why)

    -- | Take over what the ledger says of every declaration, and record it.
    journalAlign :: Tending -> World seed directive -> IO ()
    journalAlign tending w = forM_ (tendingKeeping tending) $ \k -> do
        modifyIORef' (Journal.journalBook (keepJournal k)) (Journal.alignTo (\key -> contribLive <$> Map.lookup key w.worldLedger))
        journalSync tending

    {- | A machine may have finished taking a node down since the last pass:
    a declaration that was only waiting for that is over, and is not to be
    taken down again by the next start. -}
    journalSettled :: Tending -> IORef (World seed directive) -> IO ()
    journalSettled tending world = forM_ (tendingKeeping tending) $ \k -> do
        book <- readIORef (Journal.journalBook (keepJournal k))
        unless (all (.entryLive) book.bookState.stateEntries) $
            readIORef world >>= journalAlign tending . resettle

    -- | One declaration: @w1@ is the world with it in.
    journalDeclared :: Tending -> Epoch seed directive -> World seed directive -> IO ()
    journalDeclared tending ep w1 = forM_ (tendingKeeping tending) $ \k -> do
        let fits = (encode <$> (decode ep.epochKey :: Maybe directive)) == Just ep.epochKey
            up' = ep.epochDirection == TurnUp
        modifyIORef' (Journal.journalBook (keepJournal k)) $
            Journal.declareIn
                Journal.Declared
                    { Journal.declaredKey = ep.epochKey
                    , Journal.declaredUp = up'
                    , Journal.declaredFits = fits
                    , Journal.declaredSource = sourceOf ep.epochOrigin
                    , Journal.declaredWords = map Text.pack ep.epochTokens
                    , Journal.declaredDirective = fromMaybe (toJSON ep.epochDirective) (decode ep.epochKey)
                    }
        case ep.epochOrigin of
            Fetched prov -> unsettled k prov.provLabel (first ((if up' then Set.insert else Set.delete) ep.epochKey))
            _ -> pure ()
        journalAlign tending w1
        unless fits $ do
            st <- Journal.journalStatus (keepJournal k)
            runReporter r (JournalFailed st.statusPath "its directive does not read back as itself, so it cannot be recorded")

    -- | What is known of a label's documents in this process, until its
    -- older ones are dealt with.
    unsettled :: Keeping -> Text -> ((Set ByteString, Set (Either [String] ByteString)) -> (Set ByteString, Set (Either [String] ByteString))) -> IO ()
    unsettled k lbl f = do
        done <- Set.member lbl <$> readIORef (keepSettled k)
        unless done $ modifyIORef' (keepUnsettled k) (Map.alter (Just . f . fromMaybe (Set.empty, Set.empty)) lbl)

    -- | The command at hand could not be declared.
    journalRefused :: Tending -> IO ()
    journalRefused tending = forM_ (tendingKeeping tending) $ \k -> writeIORef (keepRefused k) True

    -- | One command of a batch was run: note a seed of a document that could
    -- not be declared, and forget it once the document has it no more.
    journalTried :: Tending -> Origin -> ServeCommand -> IO ()
    journalTried tending origin cmd = forM_ (tendingKeeping tending) $ \k -> do
        refused <- readIORef (keepRefused k)
        let tried decl it = case origin of
                Fetched prov -> unsettled k prov.provLabel (second ((if refused && declarationDirection decl == TurnUp then Set.insert else Set.delete) it))
                _ -> pure ()
        case cmd of
            Declare decl ws -> tried decl (Left ws)
            DeclareInline decl _ value -> tried decl (Right (encode value))
            _ -> pure ()

    {- | See 'DocumentTaken'. Nothing is retired while a seed of the label's
    document could not be declared: what it stands for may well be what an
    older declaration is. -}
    documentTaken :: Tending -> IORef (World seed directive) -> Text -> IO ()
    documentTaken tending world lbl = forM_ (tendingKeeping tending) $ \k -> do
      done <- Set.member lbl <$> readIORef (keepSettled k)
      unless done $ do
        (fresh, bad) <- Map.findWithDefault (Set.empty, Set.empty) lbl <$> readIORef (keepUnsettled k)
        let refused = not (Set.null bad)
        book <- readIORef (Journal.journalBook (keepJournal k))
        let (book', retired) = Journal.reconcile lbl fresh book
            n = length retired
        if refused
            then do
                writeIORef (Journal.journalBook (keepJournal k)) (Journal.noteLabel lbl book)
                when (n > 0) $ runReporter r (JournalReconciled lbl 0 n)
            else do
                modifyIORef' (keepSettled k) (Set.insert lbl)
                modifyIORef' (keepUnsettled k) (Map.delete lbl)
                writeIORef (Journal.journalBook (keepJournal k)) (Journal.noteLabel lbl book')
                modifyIORef' world $ \w -> resettle w{worldLedger = foldr Ledger.retract w.worldLedger retired}
                when (n > 0) $ runReporter r (JournalReconciled lbl n 0)
        readIORef world >>= journalAlign tending

    -------------------------------------------------------------------------
    -- supervision

    {- | Start tending every node this world knows, in whatever direction it
    is wanted. Called by 'loop' when it has nothing to do, and stopped again
    the moment it has. -}
    startTending :: Tending -> IORef (World seed directive) -> IO ()
    startTending tending world = do
        already <- readIORef (tendingSup tending)
        case already of
            -- a read-only command does not stand the machines down, so by
            -- the time the loop is idle again they are still running and
            -- there is nothing to do. Restarting them would re-check every
            -- node for no reason, and would drop the mailboxes an operator
            -- may have posted into.
            Just _ -> pure ()
            Nothing -> do
                on <- readIORef (tendingOn tending)
                auto <- readIORef (tendingAutoConverge tending)
                w <- readIORef world
                unless (not on || Map.null w.worldNodes) $ do
                    -- the same computed dag a pass walks: a rewrite's
                    -- collection node is what actually gets tended, and
                    -- 'membersOf' is what keeps the bookkeeping in declared
                    -- terms.
                    let computed = Rewrite.rewrite rewrites (phaseOf w Nothing) (worldDag w)
                    kept <- readIORef (tendingKept tending)
                    carried <- pruneCarried tending w computed
                    forced <- Map.keysSet <$> readIORef (tendingPending tending)
                    sup <-
                        Upkeep.startUpkeepCarrying
                            windows
                            (tendReporter world computed)
                            kept
                            carried
                            (tendOf auto forced w computed)
                            (Rewrite.computedDag computed)
                    -- the supervisor owns them now: it adopted what it could
                    -- and released the rest.
                    writeIORef (tendingKept tending) Upkeep.noKept
                    writeIORef (tendingSup tending) (Just sup)
                    deliverPending tending sup

    {- | (R2). Hand every queued instruction to the machine it was meant for,
    now that one exists, and forget it. Delivered in the order they were
    posted, which matters for e.g. a @pause@ followed by a @resume@.

    A node an instruction named that this supervisor is not tending at all
    (excluded by the selection at declare time, retired, or simply never
    matched a live node) silently drops it here exactly as 'Upkeep.instruct'
    always has — there was nothing to queue it *for* once its target never
    showed up, and the operator already saw how many nodes matched when the
    command was typed ('Instructed'). -}
    deliverPending :: Tending -> Upkeep.Supervisor Extension -> IO ()
    deliverPending tending sup = do
        pending <- readIORef (tendingPending tending)
        unless (Map.null pending) $ do
            forM_ (Map.toList pending) $ \(aref, instrs) ->
                forM_ instrs (Upkeep.instruct sup aref)
            writeIORef (tendingPending tending) Map.empty

    -- | (R2). Queue an instruction for every named node, oldest first per
    -- node, for 'deliverPending' to hand to the next supervisor.
    queueInstruction :: Tending -> Set Ref -> Mailbox.Instruction -> IO ()
    queueInstruction tending refs instr =
        modifyIORef' (tendingPending tending) $ \pending ->
            Set.foldr (\aref -> Map.insertWith (flip (<>)) aref [instr]) pending refs

    {- | Stop tending, without tearing anything down.

    Two different things happen to the two kinds of machine, and the
    difference is the whole of why 'Upkeep.Kept' exists. A machine tending an
    effect that persists on its own is wound down, waiting for any @up@ or
    @down@ in flight rather than interrupting it. A machine /holding/ an
    effect up keeps running: this is called before every command, @status@
    included, and a supervisor that took its processes with it would restart
    every service every time anybody typed anything.

    (R3). Before the supervisor's 'TVar's go out of reach, every machine's
    'Status' is read and stored on its node — the only place this is ever
    readable from, since a running machine's own 'TVar' is not part of
    'World' and a discarded 'Upkeep.Supervisor' offers no way back in. Read
    from @sup@ itself rather than from 'Upkeep.stopUpkeep''s result, so a
    holding machine's status is captured here too and not only a one-shot
    one's — 'Upkeep.supervisorStatuses' covers every machine this supervisor
    had, before 'Upkeep.stopUpkeep' partitions them into stopped and kept. -}
    stopTending :: Tending -> IORef (World seed directive) -> IO ()
    stopTending tending world = do
        current <- readIORef (tendingSup tending)
        forM_ current $ \sup -> do
            snapshotStatuses world (Upkeep.supervisorStatuses sup)
            kept <- Upkeep.stopUpkeep sup
            writeIORef (tendingKept tending) kept
            -- read once every machine has stood down, so nothing writes
            -- after it; merged over the older entries, which hold the
            -- nodes this supervisor did not tend (autoconverge off, say).
            carried <- Upkeep.supervisorCarried sup
            modifyIORef' (tendingCarried tending) (Upkeep.mergeCarried carried)
        writeIORef (tendingSup tending) Nothing

    {- | Forget what the stopped machines remembered about every node no
    longer wanted up (a @down@ or @clear@ took it down, an @only@ dropped
    the seed that wanted it), and return the rest. A node taken down and
    later wanted up again is new work and starts with a clean tally. A
    node whose representative changed is not dropped here: the next
    supervisor starts it afresh ('Upkeep.startUpkeepCarrying' compares)
    and its own machine's carry replaces the entry. A 'Ref' this world
    has no state for at all (a rewrite's collection node outside a
    restricted pass's computed dag) is kept: nothing says it went down,
    and a node that did go down was wanted 'TurnDown' at the start of the
    pass that took it down, which is when this runs. -}
    pruneCarried :: Tending -> World seed directive -> Rewritten Extension -> IO (Upkeep.Carried Extension)
    pruneCarried tending w computed = do
        let wantedUpNow aref =
                case [st | rf <- Set.toList (Rewrite.membersOf computed aref), Just st <- [Map.lookup rf w.worldNodes]] of
                    [] -> True
                    sts -> any (\st -> st.nodeDirection == TurnUp) sts
        atomicModifyIORef' (tendingCarried tending) $ \c ->
            let c' = Upkeep.pruneCarried wantedUpNow c in (c', c')

    {- | Forget the latch (and the tally with it) of every node a
    @converge --select@ named, given up or stopped alike: the pass then
    retries a one-shot node like any other 'Errored' one ('refuseLatched'
    finds nothing to refuse), and the next supervisor starts the node's
    machine afresh, which for a managed node means starting its process
    again. A node of the selection that has not latched keeps its tally.
    A rewrite's collection node counts as named when any node it stands in
    for is ('Rewrite.membersOf'). Only a restricted pass calls this: a bare
    @converge@ is not an operator naming a node.

    A managed node's machine that stopped by policy can still be alive and
    'Upkeep.Kept' (a holding machine outlives its supervisor), and the next
    supervisor would adopt it, latch and all, without reading the carry. So
    such a machine is released here too: it holds no process, so releasing
    it tears nothing down, and the next supervisor starts the node fresh. -}
    releaseLatched :: Tending -> IORef (World seed directive) -> Rewritten Extension -> Set Ref -> IO ()
    releaseLatched tending world computed named = do
        let isNamed aref = not (Set.null (Set.intersection named (Rewrite.membersOf computed aref)))
        latched <- Map.keysSet . Map.filterWithKey (\aref _ -> isNamed aref) . Upkeep.carriedLatches <$> readIORef (tendingCarried tending)
        unless (Set.null latched) $ do
            w <- readIORef world
            kept <- readIORef (tendingKept tending)
            kept' <- Upkeep.releaseKeptInOrder releaseReporter (`Set.notMember` latched) (Dag.dependantsOf (worldDag w)) kept
            writeIORef (tendingKept tending) kept'
        modifyIORef' (tendingCarried tending) (Upkeep.releaseLatched isNamed)

    {- | The pass's dag with the @up@ of every one-shot node that gave up
    under supervision (same representative, still wanted up) replaced by a
    refusal. The pass then runs no @up@ for it: it is reported 'UpDown.Failed'
    (so 'Errored', which it already was) with a text saying how to retry,
    and its dependants are 'UpDown.Blocked', as its parked machine holds
    them. A @converge@, or the pass after an @up@\/@only@\/@down@\/@clear@,
    would otherwise retry it, undoing the give-up (feature @10b75fd6@);
    @force@\/@recheck@ reach its machine instead, and a @converge --select@
    naming it has already dropped its latch ('releaseLatched'). A managed node is not this
    pass's business anyway ('gateFor'). -}
    refuseLatched :: Upkeep.Carried Extension -> Dag Extension -> Dag Extension
    refuseLatched carried dag =
        dag{Dag.dagNodes = Map.mapWithKey refuse (Dag.dagNodes dag)}
      where
        latched = Upkeep.carriedLatches carried
        refuse aref a = case Map.lookup aref latched of
            Just (was, Upkeep.GaveUpLatch _ n)
                | isNothing a.extension.managed
                , Dag.sameRepresentative was a ->
                    a{extension = a.extension{up = ioError (userError (gaveUpText n))}}
            _ -> a
        gaveUpText n =
            "gave up after "
                <> show n
                <> " consecutive failures under supervision; not retried by a pass: force, recheck or converge --select it"

    -- | Read every machine's live 'Status' and file it on its node. See
    -- 'stopTending'.
    snapshotStatuses :: IORef (World seed directive) -> Map Ref (TVar MachineStatus.Status) -> IO ()
    snapshotStatuses world statuses = do
        snapshot <- traverse MachineStatus.readStatus statuses
        modifyIORef' world $ \w ->
            w{worldNodes = Map.foldrWithKey record w.worldNodes snapshot}
      where
        record aref st = Map.adjust (\ns -> ns{nodeStatus = Just st}) aref

    {- | Tear down the machines still holding effects for nodes this world no
    longer wants up, and record those nodes as down.

    This runs __before__ a convergence pass rather than as part of it, and
    the ordering is the point: a daemon's dependencies — its config file, its
    working directory — must not be removed while it is still running, and
    the down pass is what removes them. 'Upkeep.releaseKeptInOrder' cancels
    and waits, so by the time the pass starts the processes really are gone.

    And among themselves they go in reverse dependency order, the same as a
    'Shutdown''s 'standDown': a held node is cancelled only once every going
    machine standing on it (through any chain of nodes, by 'worldDag', whose
    retiring declarations still carry their edges at this point) has
    finished; machines with nothing between them go together. Until feature
    f7ecb943 this was 'Upkeep.releaseKept', by 'Ref', one at a time.

    Recording them down here is exact rather than optimistic: for a node
    whose effect only exists while something holds it, "nothing holds it" is
    what being down /is/. Which is also why a managed node is invisible to
    both passes ('gateFor'): there is nothing for a one-shot @down@ to do
    that this has not already done, and nothing a one-shot @up@ could do at
    all. -}
    settleManaged :: Tending -> IORef (World seed directive) -> IO ()
    settleManaged tending world = do
        w <- readIORef world
        kept <- readIORef (tendingKept tending)
        kept' <- Upkeep.releaseKeptInOrder releaseReporter (wantedUp w) (Dag.dependantsOf (worldDag w)) kept
        writeIORef (tendingKept tending) kept'
        let goners =
                [ rf
                | (rf, a) <- Map.toList w.worldMagma
                , isJust a.extension.managed
                , Just st <- [Map.lookup rf w.worldNodes]
                , st.nodeDirection == TurnDown
                ]
        unless (null goners) $
            modifyIORef' world $ \w0 ->
                foldr (\rf acc -> setConvergence TurnDown rf Converged acc) w0 goners

    {- | Let go of every effect a machine still holds, dependants first,
    for a 'Shutdown'. The world is not changed: nothing was retracted, the
    loop is ending, and what was declared is what a next boot declares. -}
    standDown :: Tending -> IORef (World seed directive) -> IO ()
    standDown tending world = do
        w <- readIORef world
        kept <- readIORef (tendingKept tending)
        kept' <- Upkeep.releaseKeptInOrder releaseReporter (const False) (Dag.dependantsOf (worldDag w)) kept
        writeIORef (tendingKept tending) kept'

    {- | The full down of a 'ShutdownFullDown': retire every seed (as
    @clear@), then one down pass over everything, within @budget@ seconds.

    The pass is 'converge''s down half with two differences. A held
    (@managed@) node is let go by the gate when the pass reaches it, that
    is once everything standing on it has come down, instead of all of
    them up front ('settleManaged'): a database's @down@ that needs its
    server running runs while it still does. And the pass is bounded: at
    the budget 'timeout' cancels it, which interrupts the @down@s in
    flight (their children get the @process@ library's cleanup) and leaves
    what the pass had not reached as it is; @ConvergeStop False n@ says how
    many nodes did not come down. A held node the pass did not let go (the
    budget, or a dependant's failed @down@ blocking it) is the caller's
    following 'standDown'.

    A kept machine whose node is not in the graph any more stands on
    nothing the pass knows about; it is let go first, in order, before the
    pass starts. -}
    fullDown :: Tending -> IORef (World seed directive) -> Int -> IO ()
    fullDown tending world budget
        | budget <= 0 = pure ()
        | otherwise = do
            w0 <- readIORef world
            writeIORef world (resettle w0{worldLedger = Ledger.retractAll w0.worldLedger})
            runReporter r (Cleared (Ledger.liveCount w0.worldLedger))
            w <- readIORef world
            let computed = Rewrite.rewrite rewrites (phaseOf w Nothing) (worldDag w)
                dag = Rewrite.computedDag computed
                inDag rf = isJust (Dag.representativeOf dag rf)
            strays <- atomicModifyIORef' (tendingKept tending) (Upkeep.splitKept (not . inDag))
            _ <- Upkeep.releaseKeptInOrder releaseReporter (const False) (Dag.dependantsOf (worldDag w)) strays
            let (nup, ndown) = pendingCounts w
            runReporter r (ConvergeStart ndown nup)
            heldNow <- newIORef Map.empty
            let spared = keptAtShutdownCone dag
                gate act
                    | isJust act.extension.managed = do
                        let rf = act.extension.ref
                        -- cancelled first, taken out after: a pass cut short
                        -- by the budget in the middle of this cancel leaves
                        -- the machine kept, for 'standDown' to cancel again
                        -- (a no-op on a machine that did end)
                        going <- snd . Upkeep.splitKept (== rf) <$> readIORef (tendingKept tending)
                        _ <- Upkeep.releaseKept releaseReporter (const False) going
                        atomicModifyIORef' (tendingKept tending) (\k -> (fst (Upkeep.splitKept (== rf) k), ()))
                        atomicModifyIORef' world (\w1 -> (setConvergence TurnDown rf Converged w1, ()))
                        pure Skippable
                    -- a data-destroying node opted out, or something it
                    -- stands on: its down is not run ("Salmon.Op.KeptAtShutdown")
                    | Set.member act.extension.ref spared = pure Skippable
                    | otherwise = gateFor world computed TurnDown Nothing heldNow act
            finished <-
                timeout
                    (budget `min` (maxBound `div` 1000000) * 1000000)
                    (Concurrent.downDagConcurrent gate (recorder world computed TurnDown Nothing heldNow) Concurrent.noMailboxes limit dag)
            modifyIORef' world resettle
            w' <- readIORef world
            let (rup, rdown) = pendingCounts w'
            runReporter r (ConvergeStop (finished == Just True) (rup + rdown))

    wantedUp :: World seed directive -> Ref -> Bool
    wantedUp w rf =
        case Map.lookup rf w.worldNodes of
            Just st -> st.nodeDirection == TurnUp
            Nothing -> False

    -- | Just enough of 'tendReporter' for 'Upkeep.releaseKeptInOrder', which is
    -- called outside any particular pass and so has no 'Rewritten' to
    -- translate through.
    releaseReporter :: Reporter (Upkeep.Report Extension)
    releaseReporter = ReporterM $ \rep ->
        case rep of
            Upkeep.Acted inner -> runReporter nodeReporter inner
            _ -> runReporter r (Tended rep)

    {- | Which nodes the supervisor tends, and how.

    'gateFor' is the convergence version of this and differs in one place: it
    demands the node has /not/ converged yet, because a pass is one attempt
    at whatever is outstanding. Tending is the opposite — a converged node is
    precisely the one worth keeping an eye on — so convergence becomes
    'Upkeep.Standing' rather than a filter: a converged node starts already
    where it wants to be and is only watched, and a 'Pending'\/'Errored'\/
    'Blocked' one is acted on.

    That distinction is load-bearing rather than an optimisation. Almost no
    node in this repository has a @check@, so almost every node answers
    'UpDown.Unknown'; without it, starting a supervisor after a pass would
    re-run every @up@ in the graph.

    The first 'Bool' is @autoconverge@'s current value, and it narrows
    "acted on" for a plain (non-'managed') node: with autoconverge off, a
    not-yet-'Converged' one-shot node is left untended (returns 'Nothing')
    rather than 'Unsettled', because applying it is exactly the convergence
    work an operator just asked to defer to an explicit @converge@ — without
    this, a node the idle loop reached before that @converge@ would get 'up'
    run on it anyway, since almost every node's @check@ answers
    'UpDown.Immaterial'\/'UpDown.Unknown' and 'Unsettled' treats either as
    "go ahead". A 'managed' node is exempt: it has no other path to ever
    start (the convergence pass ignores it categorically, see
    'settleManaged'), so autoconverge being off must not also mean "never".
    Already-'Converged' nodes are unaffected either way — self-healing an
    effect already brought up is not the convergence work being deferred.

    The 'Set' 'Ref' is every node with an instruction still queued in
    'tendingPending' — a @force@\/@recheck@\/@pause@\/@resume@ typed while
    autoconverge is off. Deferring convergence must not also swallow an
    operator naming a node explicitly: that instruction has nowhere to be
    delivered at all (no machine exists to post it to, see
    'deliverPending') unless a machine starts for it here, autoconverge or
    not. This is the same exemption 'managed' gets and for the same reason
    — an explicit, targeted ask is not the batched convergence work
    @autoconverge off@ defers — it just reaches that ask through a
    different field than @managed@ does.
    -}
    tendOf :: Bool -> Set Ref -> World seed directive -> Rewritten Extension -> Ref -> Maybe Upkeep.Tend
    tendOf autoConverge forced w computed aref =
        case [st | rf <- Set.toList (Rewrite.membersOf computed aref), Just st <- [Map.lookup rf w.worldNodes]] of
            [] -> Nothing
            sts ->
                -- a collection node standing in for members that disagree
                -- goes up: the conservative direction, the same call
                -- 'Salmon.Op.Rewrite' asks its phases to make. And it counts
                -- as standing only if /every/ member it speaks for does,
                -- which is the same all-or-nothing attribution a batch makes
                -- everywhere else.
                let ups = [st | st <- sts, st.nodeDirection == TurnUp]
                    mine = if null ups then sts else ups
                    converged = all (\st -> st.nodeConvergence == Converged) mine
                    managed = maybe False (isJust . (.extension.managed)) (Map.lookup aref (Dag.dagNodes (Rewrite.computedDag computed)))
                    instructed = not (Set.null (Set.intersection forced (Rewrite.membersOf computed aref)))
                 in if not converged && not autoConverge && not managed && not instructed
                        then Nothing
                        else
                            Just
                                Upkeep.Tend
                                    { Upkeep.tendDirection = if null ups then TurnDown else TurnUp
                                    , Upkeep.tendStanding =
                                        if converged
                                            then Upkeep.Settled
                                            else Upkeep.Unsettled
                                    }

    {- | Where a machine's reports go.

    Node-level events ('Upkeep.Acted') are the one-shot drivers' own
    vocabulary, so they go where a pass's do: into the convergence
    bookkeeping, and on to the caller's node reporter. Two filters, both
    about volume rather than meaning:

    * a 'UpDown.Skip' is recorded but not printed. The supervisor re-checks
      every node when it starts, and saying "nothing to do" once per node
      per convergence on top of what the pass already said is noise;
    * 'Upkeep.NextLook' and the state transitions are dropped entirely. Every
      node emits one on every nap, forever, which is a trace rather than a
      report. What survives is what an operator would want woken for: a
      wedged node, a paused one, a contradictory policy, a machine that
      escaped. -}
    tendReporter :: IORef (World seed directive) -> Rewritten Extension -> Reporter (Upkeep.Report Extension)
    tendReporter world computed = ReporterM $ \rep ->
        case rep of
            Upkeep.Acted inner -> do
                runReporter (tendWriter world computed) inner
                case inner of
                    UpDown.Skip _ -> pure ()
                    _ -> runReporter nodeReporter inner
            Upkeep.Upkeep{} -> pure ()
            Upkeep.Downkeep{} -> pure ()
            Upkeep.NextLook{} -> pure ()
            Upkeep.Untended{} -> pure ()
            -- recorded for @status@ as well as said; whatever the machine
            -- records next about the node clears it ('setConvergence').
            Upkeep.Held act next -> do
                forM_ (Set.toList (Rewrite.membersOf computed act.extension.ref)) $ \rf ->
                    atomicModifyIORef' world (\w -> (setHeld rf next w, ()))
                runReporter r (Tended rep)
            _ -> runReporter r (Tended rep)

    {- | 'stateWriter', for a driver that tends both directions at once.

    The convergence version is told which direction its pass is for; a
    supervisor is not, so each node's own currently-wanted direction is what
    its outcome is recorded against. There is no @restriction@ either: a
    supervisor is never scoped by a @--select@, because the operator restricts
    a /pass/, not what is kept running. -}
    tendWriter :: IORef (World seed directive) -> Rewritten Extension -> Reporter (UpDown.Report Extension)
    tendWriter world computed = ReporterM $ \rep ->
        case rep of
            UpDown.Eval _ -> pure ()
            UpDown.Done act -> mark act Converged
            UpDown.Skip act -> mark act Converged
            UpDown.Failed act _ -> mark act Errored
            UpDown.Blocked act -> mark act Blocked
            UpDown.Waiting act _ -> mark act Waiting
            UpDown.Conflicting{} -> pure ()
            UpDown.Instructed{} -> pure ()
            UpDown.DroppedInstructions{} -> pure ()
            -- the node's own 'Failed'\/'Blocked' came first and is what it
            -- is recorded as; this only says the failure went no further.
            UpDown.Contained{} -> pure ()
      where
        mark :: Act Extension -> Convergence -> IO ()
        mark act c = do
            view <- viewed act
            forM_ (Set.toList (Rewrite.membersOf computed act.extension.ref)) $ \rf ->
                atomicModifyIORef' world (\w -> (setQuestion rf view (setConvergenceHere rf c w), ()))

    step :: Tending -> Int -> IORef (World seed directive) -> Origin -> String -> IO Bool
    step tending depth world origin line =
        case parseServeCommand line of
            Left err -> do
                runReporter r (BadCommand err)
                pure True
            Right cmd -> stepCommand tending depth world origin cmd

    stepCommand :: Tending -> Int -> IORef (World seed directive) -> Origin -> ServeCommand -> IO Bool
    stepCommand tending depth world origin cmd =
                case cmd of
                    Noop -> pure True
                    Quit
                        | ending == QuitRefused -> do
                            runReporter r (BadCommand quitRefusedText)
                            pure True
                        | otherwise -> pure False
                    Help mtopic -> do
                        runReporter r (HelpText mtopic)
                        pure True
                    Status sel -> do
                        w <- readIORef world
                        mode <- maybe (pure Interactive) followedMode onFetch
                        runReporter r (StatusReport mode (filterNodes w sel) (worldPaths w))
                        binary <- maybe (pure Nothing) followedBinary onFetch
                        forM_ binary (runReporter r . BinaryReport)
                        forM_ (tendingKeeping tending) $ \k ->
                            runReporter r . JournalReport =<< Journal.journalStatus (keepJournal k)
                        pure True
                    History sel -> do
                        w <- readIORef world
                        let (selr, excr) = resolveWorldSelectors w sel
                        let allowed = selr `Set.difference` excr
                        let matches :: LogEntry -> Bool
                            matches e = sel == noSelection || not (Set.null (Set.intersection e.logRefs allowed))
                        runReporter r (HistoryReport (historyLinesMatching matches w))
                        when (w.worldLogDropped > 0) $
                            runReporter r (HistoryElided w.worldLogDropped)
                        pure True
                    QueryCmd sel -> do
                        w <- readIORef world
                        let (selr, excr) = resolveWorldSelectors w sel
                        runReporter r (QueryReport (Map.toList w.worldNodes) selr excr (worldPaths w))
                        pure True
                    Converge sel -> do
                        restriction <-
                            if sel == noSelection
                                then pure Nothing
                                else do
                                    w <- readIORef world
                                    let (selr, excr) = resolveWorldSelectors w sel
                                    pure (Just (selr `Set.difference` excr))
                        converge tending world restriction
                        pure True
                    Clear -> do
                        w <- readIORef world
                        let cleared = resettle w{worldLedger = Ledger.retractAll w.worldLedger}
                        journalAlign tending cleared
                        writeIORef world cleared
                        runReporter r (Cleared (Ledger.liveCount w.worldLedger))
                        convergeIfAuto tending world
                        pure True
                    Declare decl args -> do
                        declare tending world origin decl args
                        pure True
                    DeclareDirective decl path -> do
                        declareDirective tending world origin decl path
                        pure True
                    DeclareInline decl name value -> do
                        declareDecoded tending world origin decl ["<directive>", Text.unpack name] (parseEither parseJSON value)
                        pure True
                    Load path -> loadFile tending world (depth + 1) path
                    Supervise on -> do
                        writeIORef (tendingOn tending) on
                        -- turning it off has to take effect now; turning it
                        -- on happens the moment this loop is next idle,
                        -- which is immediately after this command.
                        unless on (stopTending tending world)
                        runReporter r (Supervised on)
                        pure True
                    AutoConverge on -> do
                        writeIORef (tendingAutoConverge tending) on
                        runReporter r (AutoConverged on)
                        pure True
                    Instruct instr sel -> do
                        w <- readIORef world
                        let (selr, excr) = resolveWorldSelectors w sel
                            allowed = selr `Set.difference` excr
                        queueInstruction tending allowed instr
                        runReporter r (Instructed instr (Set.size allowed))
                        pure True
                    Fetch -> do
                        traverse_ followedFetch onFetch
                        runReporter r (FetchRequested (isJust onFetch))
                        pure True
                    DocumentTaken -> do
                        case origin of
                            Fetched prov -> do
                                documentTaken tending world prov.provLabel
                                forM_ onFetch (`followedTaken` prov)
                            _ -> pure ()
                        pure True

    -- | Filters 'worldNodes' by a 'Selection', preserving today's exact
    -- unfiltered listing (including nodes wanted 'TurnDown') when no
    -- @--select@\/@--exclude@ was given at all.
    filterNodes :: World seed directive -> Selection -> [(Ref, NodeState)]
    filterNodes w sel
        | sel == noSelection = Map.toList w.worldNodes
        | otherwise =
            let (selr, excr) = resolveWorldSelectors w sel
                allowed = selr `Set.difference` excr
             in [(rf, st) | (rf, st) <- Map.toList w.worldNodes, rf `Set.member` allowed]

    loadFile :: Tending -> IORef (World seed directive) -> Int -> FilePath -> IO Bool
    loadFile tending world depth path
        | depth > maxLoadDepth = do
            runReporter r (BadLoad ("refusing to load " <> Text.pack path <> ": nesting too deep (possible cycle)"))
            pure True
        | otherwise = do
            runReporter r (Loading path)
            result <- try (readFile path) :: IO (Either IOException String)
            case result of
                Left ex -> do
                    runReporter r (BadLoad ("cannot read " <> Text.pack path <> ": " <> Text.pack (show ex)))
                    pure True
                Right contents -> go 0 (lines contents)
      where
        go n [] = do
            runReporter r (LoadDone path n)
            pure True
        go n (ln : rest) = do
            keepGoing <- step tending depth world (Loaded path) ln
            -- 'AfterFirstPass' stops a file at the line whose pass it was,
            -- unread lines and all (the loop then ends, see 'continue')
            done <- ended tending
            if keepGoing && not done then go (n + 1) rest else pure keepGoing

    -- | A 'Configure' that throws is reported as a bad seed and the loop
    -- reads on, same as a seed that fails to parse. It used to take the whole
    -- loop down, which for a typed line was a nuisance and for a fetched
    -- document (whose author is not at this keyboard) would be a host
    -- losing its supervisor to somebody else's typo.
    declare :: Tending -> IORef (World seed directive) -> Origin -> Declaration -> [String] -> IO ()
    declare tending world origin decl args =
        case parseSeed args of
            Left err -> journalRefused tending >> runReporter r (BadSeed err)
            Right seed -> do
                configured <- try (gen configure seed) :: IO (Either SomeException directive)
                case configured of
                    Left ex -> journalRefused tending >> runReporter r (BadSeed (Text.pack (unwords args) <> ": configure threw: " <> Text.pack (show ex)))
                    Right directive -> declareConfigured tending world origin decl args seed directive

    declareConfigured :: Tending -> IORef (World seed directive) -> Origin -> Declaration -> [String] -> seed -> directive -> IO ()
    declareConfigured tending world origin decl args seed directive = do
                w0 <- readIORef world
                let o = run program directive
                let gr = evalDeps o
                let ep =
                        Epoch
                            { epochId = EpochId w0.worldNextId
                            , epochDeclaration = decl
                            , epochDirection = declarationDirection decl
                            , epochOrigin = origin
                            , epochTokens = args
                            , epochSeed = Just seed
                            , epochDirective = directive
                            , epochKey = encode directive
                            , epochGraph = gr
                            }
                commitEpoch tending world w0 decl ep

    declareDirective :: Tending -> IORef (World seed directive) -> Origin -> Declaration -> FilePath -> IO ()
    declareDirective tending world origin decl path = do
        result <- try (LByteString.readFile path) :: IO (Either IOException ByteString)
        case result of
            Left ex -> runReporter r (BadDirective ("cannot read " <> Text.pack path <> ": " <> Text.pack (show ex)))
            Right bytes -> declareDecoded tending world origin decl ["<directive-file>", path] (eitherDecode bytes)

    -- | The tail of a directive declaration once its JSON has been read from
    -- wherever it was: a decode failure is reported and nothing is declared.
    declareDecoded :: Tending -> IORef (World seed directive) -> Origin -> Declaration -> [String] -> Either String directive -> IO ()
    declareDecoded tending world origin decl tokens decoded =
                case decoded of
                    Left err -> journalRefused tending >> runReporter r (BadDirective (Text.pack err))
                    Right directive -> do
                        w0 <- readIORef world
                        let o = run program directive
                        let gr = evalDeps o
                        let ep =
                                Epoch
                                    { epochId = EpochId w0.worldNextId
                                    , epochDeclaration = decl
                                    , epochDirection = declarationDirection decl
                                    , epochOrigin = origin
                                    , epochTokens = tokens
                                    , epochSeed = Nothing
                                    , epochDirective = directive
                                    , epochKey = encode directive
                                    , epochGraph = gr
                                    }
                        commitEpoch tending world w0 decl ep

    -- | Appends and records a freshly-built epoch, then converges (fully:
    -- a declaration is never itself scoped by a 'Selection') — unless
    -- @autoconverge off@ has asked declarations to just record and wait.
    commitEpoch :: Tending -> IORef (World seed directive) -> World seed directive -> Declaration -> Epoch seed directive -> IO ()
    commitEpoch tending world w0 decl ep = do
        let dag = Dag.foldDag Dag.sameRepresentative ep.epochGraph
        -- the fold is where a Ref collision inside one declaration is
        -- visible; the down pass no longer folds anything, so this is the
        -- only place left that can say so.
        forM_ (reverse (Dag.dagConflicts dag)) $ \c ->
            runReporter nodeReporter (UpDown.Conflicting c.conflictRef c.conflictKept c.conflictReplaced)
        let (recorded, crossed) = recordWith decl ep dag w0
        -- ... and a collision with another live declaration is only
        -- visible once the ledger says who else wants the node.
        forM_ crossed $ \c ->
            runReporter nodeReporter (UpDown.Conflicting c.conflictRef c.conflictKept c.conflictReplaced)
        let w1 = resettle recorded
        journalDeclared tending ep w1
        writeIORef world w1
        runReporter r $
            Declared
                ep.epochId
                ep.epochDirection
                (Map.size (Dag.dagNodes dag))
                (length w1.worldEpochs)
        convergeIfAuto tending world

    -- | 'converge's the whole world, unless @autoconverge off@ is in
    -- effect, in which case a declaring command's own report is the only
    -- thing the operator sees until an explicit @converge@.
    convergeIfAuto :: Tending -> IORef (World seed directive) -> IO ()
    convergeIfAuto tending world = do
        auto <- readIORef (tendingAutoConverge tending)
        when auto (convergeUnlessHeld tending world)

    -- | Runs one down-then-up convergence pass. @restriction@, when
    -- present, additionally 'Skippable'-gates any node whose 'Ref' isn't in
    -- it — used only by an explicit @converge --select\/--exclude@; the
    -- auto-converge that follows every declaration always passes 'Nothing'.
    converge :: Tending -> IORef (World seed directive) -> Maybe (Set Ref) -> IO ()
    converge tending world restriction = do
        -- 'loop' has already stood the one-shot machines down. What it did
        -- not do is let go of the effects something is still /holding/,
        -- because at that point this world had not yet been told what the
        -- command changed. Now it has, so: anything no longer wanted up goes
        -- first, before the down pass starts removing what it stood on.
        settleManaged tending world
        w <- readIORef world
        -- the rewrites run per pass rather than per declaration, because
        -- what they partition on ('Ledger.desired') is a property of the
        -- whole ledger at this moment, not of any one declaration.
        let computed = Rewrite.rewrite rewrites (phaseOf w restriction) (worldDag w)
        -- a @converge --select@ that names a given-up or stopped node
        -- restarts it with a fresh count (the owner's answer, 2026-12-21);
        -- a bare @converge@ (no restriction) releases nothing.
        traverse_ (releaseLatched tending world computed) restriction
        carried <- pruneCarried tending w computed
        let dag = refuseLatched carried (Rewrite.computedDag computed)
        let (nup, ndown) = pendingCounts w
        runReporter r (ConvergeStart ndown nup)
        -- teardown first: a node being replaced by an incompatible one
        -- (different content, hence a different 'Ref') has to go before its
        -- successor is brought up.
        -- the nodes this pass's gate held back for the maintenance windows,
        -- so that their 'UpDown.Skip' is not taken for convergence.
        heldNow <- newIORef Map.empty
        okDown <-
            if ndown == 0
                then pure True
                else
                    Concurrent.downDagConcurrent
                        (gateFor world computed TurnDown restriction heldNow)
                        (recorder world computed TurnDown restriction heldNow)
                        Concurrent.noMailboxes
                        limit
                        dag
        cameUp <-
            if nup == 0
                then pure (UpDown.Outcome UpDown.PassConverged Set.empty Map.empty)
                else
                    Concurrent.upDagConcurrentOutcome
                        (gateFor world computed TurnUp restriction heldNow)
                        (recorder world computed TurnUp restriction heldNow)
                        Concurrent.noMailboxes
                        limit
                        dag
        -- this pass is what turns nodes converged-'TurnDown', so it is also
        -- where the graphs that described them stop being needed.
        let ofMembers refs = Set.toList (Set.unions (map (Rewrite.membersOf computed) (Set.toList refs)))
            waiting = [(rf, ofMembers qs) | (aref, qs) <- Map.toList cameUp.outcomeWaitsFor, rf <- Set.toList (Rewrite.membersOf computed aref)]
        modifyIORef' world $ \w0 ->
            w0{worldNodes = foldr (\(rf, qs) -> Map.adjust (\st -> if st.nodeConvergence == Blocked then st{nodeWaitsFor = qs} else st) rf) w0.worldNodes waiting}
        modifyIORef' world resettle
        w' <- readIORef world
        journalAlign tending w'
        let (rup, rdown) = pendingCounts w'
        let questions = ofMembers cameUp.outcomeWaiting
        unless (null questions) $
            runReporter r (AwaitingAnswers (length questions) (length questions + length waiting))
        runReporter r (ConvergeStop (okDown && cameUp.outcomeVerdict /= UpDown.PassFailed) (rup + rdown))
        writeIORef (tendingPassed tending) True

    {- | Only touch what this pass is for: a node wanted the other way (it
    belongs to some other seed), already converged, or excluded by this
    pass's own 'restriction' (an explicit @converge --select\/--exclude@) is
    left alone.

    And on the way up, a node the pass would touch but the maintenance
    windows hold back ('Window.holdOf'): skipped, filed in @heldNow@ so
    'recorder' does not take the skip for convergence, and marked 'nodeHeld'
    for @status@. Asked after everything else, so the clock is read only
    for a 'Window.disruptive' node this pass is actually about to apply. -}
    gateFor :: IORef (World seed directive) -> Rewritten Extension -> Direction -> Maybe (Set Ref) -> IORef (Map Ref (Maybe UTCTime)) -> UpDown.Gate Extension
    gateFor world computed dir restriction heldNow = \act -> do
        w <- readIORef world
        -- a node a rewrite introduced has no 'NodeState' of its own; it is
        -- worth touching iff any of the declared nodes it stands in for is.
        -- For every other node 'membersOf' is the singleton of itself, so
        -- this is the same predicate it always was.
        let members = Set.toList (Rewrite.membersOf computed act.extension.ref)
        let due =
                -- a node whose effect only exists while something holds it is
                -- not this pass's business in either direction: bringing it up
                -- needs a driver that can hold it (so its @up@ throws, on
                -- purpose — see "Salmon.Builtin.Nodes.Daemon"), and taking it
                -- down is 'settleManaged', which has already run.
                if isJust act.extension.managed
                    then Skippable
                    else
                        if any (wants w) members
                            then Required
                            else Skippable
        case (due, dir) of
            (Required, TurnUp) -> do
                hold <- Window.holdOf windows act.extension
                case hold of
                    Window.Free -> pure Required
                    Window.HeldUntil next -> do
                        atomicModifyIORef' heldNow (\m -> (Map.insert act.extension.ref next m, ()))
                        forM_ members $ \rf -> atomicModifyIORef' world (\w' -> (setHeld rf next w', ()))
                        pure Skippable
            _ -> pure due
      where
        wants :: World seed directive -> Ref -> Bool
        wants w rf =
            case Map.lookup rf w.worldNodes of
                Nothing -> False
                Just st ->
                    st.nodeDirection == dir
                        && st.nodeConvergence /= Converged
                        && maybe True (Set.member rf) restriction

    {- | A node 'gateFor' held back for the maintenance windows was skipped,
    but is not converged and was not found in place: its 'UpDown.Skip' is
    neither recorded nor printed, and the pass says 'Upkeep.Held' instead,
    the same report its machine gives when it is the one holding. -}
    recorder :: IORef (World seed directive) -> Rewritten Extension -> Direction -> Maybe (Set Ref) -> IORef (Map Ref (Maybe UTCTime)) -> Reporter (UpDown.Report Extension)
    recorder world computed dir restriction heldNow = ReporterM $ \rep -> do
        held <- case rep of
            UpDown.Skip act -> fmap ((,) act) . Map.lookup act.extension.ref <$> readIORef heldNow
            _ -> pure Nothing
        case held of
            Just (act, next) -> runReporter r (Tended (Upkeep.Held act next))
            Nothing -> runReporter (reportBoth (stateWriter world computed dir restriction) nodeReporter) rep

    {- 'upTree'/'downTree' report an 'Eval' before running a node and, once
    it returns, exactly one of 'Done' (succeeded) or 'Failed' (threw) — so
    recording convergence off 'Done'/'Failed' rather than 'Eval' is exact. A
    'Skip' is either this pass's own gate (already converged, not ours — both
    fine to record as converged, the direction check below drops the latter
    — or restricted out by an explicit @converge --select\/--exclude@, which
    must leave the node's actual convergence untouched so a later
    unrestricted @converge@ still retries it) or, on the way up, the node's
    own 'check' saying its effect is already in place, which is convergence
    too. -}
    stateWriter :: IORef (World seed directive) -> Rewritten Extension -> Direction -> Maybe (Set Ref) -> Reporter (UpDown.Report Extension)
    stateWriter world computed dir restriction = ReporterM $ \rep ->
        case rep of
            UpDown.Eval _ -> pure ()
            UpDown.Done act -> mark act Converged
            UpDown.Skip act
                | maybe False (Set.notMember act.extension.ref) restriction -> pure ()
                -- 'gateFor' skips every managed node, and that skip says
                -- nothing about whether the node is up: only the machine
                -- holding it can say that, and it does so through
                -- 'tendWriter'.
                | isJust act.extension.managed -> pure ()
                | otherwise -> mark act Converged
            UpDown.Failed act _ -> mark act Errored
            UpDown.Blocked act -> mark act Blocked
            UpDown.Waiting act _ -> mark act Waiting
            -- not a node outcome: it says two declarations describe one
            -- node differently, which the operator wants to see but which
            -- leaves no node any more or less converged than it was.
            UpDown.Conflicting{} -> pure ()
            -- likewise not node outcomes: an instruction being applied, or
            -- an older one being evicted, says what was asked for rather
            -- than what happened.
            UpDown.Instructed{} -> pure ()
            UpDown.DroppedInstructions{} -> pure ()
            -- the node's own 'Failed'\/'Blocked' came first and is what it
            -- is recorded as; this only says the failure went no further.
            UpDown.Contained{} -> pure ()
      where
        -- what happened to a collection node happened to every declared node
        -- it stands in for — that is the whole of what makes a batch's
        -- outcome legible in per-package terms, and it is why a batch
        -- reports failure for all of its members.
        -- 'atomicModifyIORef'', not 'modifyIORef'': the concurrent driver
        -- runs several nodes at once and they all report into this same
        -- world, so a read-modify-write that is not atomic silently loses
        -- convergence records.
        mark :: Act Extension -> Convergence -> IO ()
        mark act c = do
            view <- viewed act
            forM_ (Set.toList (Rewrite.membersOf computed act.extension.ref)) $ \rf ->
                atomicModifyIORef' world (\w -> (setQuestion rf view (setConvergence dir rf c w), ()))

-------------------------------------------------------------------------------

{- | Folds one declaration in: its nodes into 'worldMagma', its nodes and
edges into 'worldLedger', its graph into 'worldEpochs', and a line into
'worldLog'. 'worldNextId' only ever grows, so an id in the log stays
meaningful after 'prune' has collected the epoch it names.

Every declaration is 'Ledger.declare'd before the retraction is applied,
@down@ included. That is not a detour: a @down@ re-evaluates its seed, and
folding that evaluation in first is what makes the teardown use the /current/
description of those nodes rather than whatever was declared last time. It is
also why the ledger entry is replaced rather than accumulated — the same key
declared twice is one declaration, so one @down@ retracts it.
-}
record :: Declaration -> Epoch seed directive -> Dag Extension -> World seed directive -> World seed directive
record decl ep dag w = fst (recordWith decl ep dag w)

{- | 'record', also handing back the collisions this declaration has with
/other/ live declarations (one per 'Ref', kept-and-replaced), which the loop
reports 'UpDown.Conflicting' beside the ones the fold found inside the
declaration itself. See 'Collision' for the rule.
-}
recordWith :: Declaration -> Epoch seed directive -> Dag Extension -> World seed directive -> (World seed directive, [Dag.Conflict Extension])
recordWith decl ep dag w =
    ( w
        { worldNextId = w.worldNextId + 1
        , worldEpochs = ep : w.worldEpochs
        , worldLog = kept
        , worldLogDropped = w.worldLogDropped + length dropped
        , worldMagma = case decl of
            -- a retraction says who no longer wants a node, not what the
            -- node is: the magma keeps what it has (what was applied, and
            -- what any other live declaration describes), and only gains
            -- the nodes it had never heard of, which a `down` of something
            -- never declared still has to be able to walk.
            Remove -> Map.union w.worldMagma (Dag.dagNodes dag)
            -- left-biased: this declaration's representatives win, which is
            -- 'Salmon.Op.Dag''s last-writer-wins across declarations.
            _ -> Map.union (Dag.dagNodes dag) w.worldMagma
        , worldLedger = ledger'
        , worldConflicts = Map.union collisions (Map.withoutKeys w.worldConflicts described)
        , -- (I6): a 'Ref' this declaration redescribes goes 'Stale' rather
          -- than staying silently 'Converged' under a representative it was
          -- never actually applied against.
          worldNodes = foldr demoteIfChanged w.worldNodes (Set.toList changed)
        }
    , crossed
    )
  where
    contrib = Ledger.contribution dag
    described = Map.keysSet (Dag.dagNodes dag)

    retraction = case decl of
        Add -> id
        Replace -> Ledger.retractOthers ep.epochKey
        Remove -> Ledger.retract ep.epochKey

    ledger' = retraction (Ledger.declare ep.epochKey contrib w.worldLedger)

    -- the other live declarations still wanting a node — read off the
    -- ledger /after/ the retraction, so an @only@ does not collide with the
    -- very seeds it is retiring
    othersHolding :: Ref -> Set ByteString
    othersHolding rf =
        Map.keysSet (Map.filterWithKey (\k c -> k /= ep.epochKey && c.contribLive && Set.member rf c.contribRefs) ledger')

    -- the fold's own collisions, oldest first so the newest wins the map
    inside :: Map Ref (Dag.Conflict Extension)
    inside = Map.fromList [(c.conflictRef, c) | c <- reverse (Dag.dagConflicts dag)]

    -- the collisions this declaration is the last writer of: a node it
    -- describes differently from the magma while another live declaration
    -- still wants it. Reported, as the fold's own are.
    crossed :: [Dag.Conflict Extension]
    crossed =
        [ Dag.Conflict rf newAct oldAct
        | (rf, newAct) <- Map.toList (Dag.dagNodes dag)
        , Set.member rf changed
        , Just oldAct <- [Map.lookup rf w.worldMagma]
        , not (Set.null (othersHolding rf))
        ]

    crossedByRef :: Map Ref (Dag.Conflict Extension)
    crossedByRef = Map.fromList [(c.conflictRef, c) | c <- crossed]

    -- one entry per 'Ref' this declaration describes, or none
    collisions :: Map Ref Collision
    collisions = Map.mapMaybe id (Map.mapWithKey collisionOf (Dag.dagNodes dag))

    collisionOf :: Ref -> Act Extension -> Maybe Collision
    collisionOf rf _
        | Just c <- Map.lookup rf crossedByRef =
            Just (Collision c (othersHolding rf))
        | Just c <- Map.lookup rf inside =
            Just (Collision c (Set.singleton ep.epochKey))
        | not (Set.member rf changed)
        , Just standing <- Map.lookup rf w.worldConflicts
        , any (`Ledger.isLive` ledger') (Set.toList standing.collisionHolders) =
            Just standing
        | otherwise = Nothing
      where
        others = othersHolding rf

    {- | Every 'Ref' this declaration describes differently than whatever is
    already in the magma — the same 'Dag.sameRepresentative' comparison
    'Dag.foldDag' itself uses to decide a re-declaration is a genuine
    conflict rather than the overwhelmingly common "one node, reached
    again" case. A brand-new 'Ref' (absent from 'worldMagma') is not
    "changed": it has nothing to differ from, and 'retune' already gives it
    a fresh 'Pending' on its own.

    A retraction redescribes nothing. Without that, retiring the older of
    two declarations that describe one node differently -- the way to
    replace a declaration without @only@: declare the new one, then retire
    the old -- put the retired description back in the magma, marked the
    node 'Stale', and had the next pass re-apply it as the declaration that
    had just been withdrawn.
    -}
    changed :: Set Ref
    changed
        | Remove <- decl = Set.empty
        | otherwise = redescribed

    redescribed :: Set Ref
    redescribed =
        Set.fromList
            [ rf
            | (rf, newAct) <- Map.toList (Dag.dagNodes dag)
            , Just oldAct <- [Map.lookup rf w.worldMagma]
            , not (Dag.sameRepresentative oldAct newAct)
            ]

    -- only a node currently believed 'Converged' has anything to lose by
    -- this: one already 'Pending'\/'Stale'\/'Errored'\/'Blocked' is getting
    -- a fresh look regardless, and relabelling it would only blur why.
    demoteIfChanged :: Ref -> Map Ref NodeState -> Map Ref NodeState
    demoteIfChanged rf =
        Map.adjust (\st -> if st.nodeConvergence == Converged then st{nodeConvergence = Stale} else st) rf

    entry =
        LogEntry
            { logEpoch = ep.epochId
            , logDeclaration = ep.epochDeclaration
            , logOrigin = ep.epochOrigin
            , logTokens = ep.epochTokens
            , logRefs = Ledger.contribRefs contrib
            }
    (kept, dropped) = splitAt worldLogLimit (entry : w.worldLog)

{- | Re-derives the world after anything that could have changed it: first
'retune' (every node's wanted 'Direction', from the active seeds), then
'prune' (drop what is finished).

The order is load-bearing and is the one way to get this wrong. 'prune' asks
which nodes are still on their way down, and immediately after a @down@
declaration is 'record'ed those nodes still look 'TurnUp' and 'Converged' —
so pruning first would collect the very contribution the teardown is about to
be run from. 'retune' is what flips them to 'TurnDown'\/'Pending', after
which 'prune' keeps their contribution. (@Test.ServeSpec@'s "a retired
declaration survives a failed down" case pins this.)
-}
resettle :: World seed directive -> World seed directive
resettle = prune . retune

{- | Re-derives every node's wanted 'Direction' from the active seeds. A node
whose direction is unchanged keeps its 'Convergence'; one that just flipped
goes back to 'Pending', because whatever was done to it was done the other way.
-}
retune :: World seed directive -> World seed directive
retune w =
    w{worldNodes = Map.mapWithKey adjust known}
  where
    desired :: Set Ref
    desired = Ledger.desired w.worldLedger

    -- every node any retained contribution still mentions, with its metadata
    -- taken from the magma — i.e. from the last declaration to describe it.
    known :: Map Ref (ShortHand, Text, Maybe QuestionView)
    known =
        Map.fromList
            [ (r, (act.shorthand, act.extension.help, Question.uncheckedView <$> Question.questionOf act.extension))
            | r <- Set.toList (Ledger.knownRefs w.worldLedger)
            , Just act <- [Map.lookup r w.worldMagma]
            ]

    adjust r (sh, hlp, asks) =
        let dir = if Set.member r desired then TurnUp else TurnDown
         in case Map.lookup r w.worldNodes of
                Just st
                    | st.nodeDirection == dir ->
                        st{nodeShorthand = sh, nodeHelp = hlp}
                _ -> NodeState sh hlp dir Pending Nothing Nothing asks []

{- | Drops what is finished, which is what keeps a long-lived @serve@
bounded. Three rules that have to agree with each other:

  * a node converged 'TurnDown' is done — it is off the machine and nothing
    will be done to it again — so it leaves 'worldNodes' and 'worldMagma';
  * a /retired/ contribution is kept only while one of its nodes is still to
    be turned down, since its edges are the only remaining statement of what
    order to do that in. A live one is never dropped: it is what holds its
    nodes up;
  * an epoch is kept only while its declaration is live, and then only the
    newest for that key. Nothing else needs a graph any more — this is where
    the storage saving is, and it is the rule that used to also have to keep
    a retired seed's graph for the teardown to walk.

The two 'Map.restrictKeys' are implied by the rules rather than adding to
them: they make "every node in 'worldNodes' is described by some retained
contribution, and every one has a representative" hold structurally instead
of by argument.

Note this is why re-declaring an unchanged seed is cheap forever: the
superseded epoch is no longer newest for its key while its nodes stay
'TurnUp' under the new one, so its graph goes.
-}
prune :: forall seed directive. World seed directive -> World seed directive
prune w =
    w
        { worldEpochs = keptEpochs
        , worldLedger = ledger
        , worldMagma = Map.restrictKeys w.worldMagma (Map.keysSet retained)
        , worldConflicts = Map.filter standing (Map.restrictKeys w.worldConflicts (Map.keysSet retained))
        , worldNodes = retained
        }
  where
    nodes = Map.filter (not . finished) w.worldNodes

    -- a collision stands while somebody on its losing side is still live
    standing :: Collision -> Bool
    standing c = any (`Ledger.isLive` ledger) (Set.toList c.collisionHolders)
    retained = Map.restrictKeys nodes (Ledger.knownRefs ledger)

    -- these locals are annotated because a record-dot binding without a
    -- signature generalizes over 'HasField' and would need FlexibleContexts.
    finished :: NodeState -> Bool
    finished st = st.nodeDirection == TurnDown && st.nodeConvergence == Converged

    ledger = Ledger.collect stillToTurnDown w.worldLedger

    stillToTurnDown :: Ref -> Bool
    stillToTurnDown r =
        case Map.lookup r nodes of
            Just st -> st.nodeDirection == TurnDown
            Nothing -> False

    -- newest-first, so the first epoch seen for a key is the current one.
    keptEpochs :: [Epoch seed directive]
    keptEpochs = go Set.empty w.worldEpochs
      where
        go :: Set ByteString -> [Epoch seed directive] -> [Epoch seed directive]
        go _ [] = []
        go seen (ep : eps)
            | Set.member ep.epochKey seen = go seen eps
            | Ledger.isLive ep.epochKey ledger = ep : go (Set.insert ep.epochKey seen) eps
            | otherwise = go (Set.insert ep.epochKey seen) eps

setConvergence :: Direction -> Ref -> Convergence -> World seed directive -> World seed directive
setConvergence dir r c w =
    w{worldNodes = Map.adjust upd r w.worldNodes}
  where
    upd st
        | st.nodeDirection == dir = st{nodeConvergence = c, nodeHeld = Nothing, nodeWaitsFor = []}
        | otherwise = st

{- | 'setConvergence' against whichever direction the node is currently
wanted in, rather than against a stated one.

The convergence passes know their own direction and use it as a filter — a
node wanted the other way belongs to another pass and must not be recorded.
A supervisor tends both directions at once and has no such filter to apply,
so the node's own state is the answer.
-}
setConvergenceHere :: Ref -> Convergence -> World seed directive -> World seed directive
setConvergenceHere r c w =
    case Map.lookup r w.worldNodes of
        Nothing -> w
        Just st -> setConvergence st.nodeDirection r c w

-- | Where a node's question stands, for a node that asks one.
viewed :: Act Extension -> IO (Maybe QuestionView)
viewed act = traverse Question.questionView (Question.questionOf act.extension)

setQuestion :: Ref -> Maybe QuestionView -> World seed directive -> World seed directive
setQuestion _ Nothing w = w
setQuestion r view w = w{worldNodes = Map.adjust (\st -> st{nodeQuestion = view}) r w.worldNodes}

-- | Held back by the maintenance windows until then; its convergence is untouched.
setHeld :: Ref -> Maybe UTCTime -> World seed directive -> World seed directive
setHeld r next w = w{worldNodes = Map.adjust (\st -> st{nodeHeld = Just next}) r w.worldNodes}

-- | (nodes wanted up, nodes wanted down) that have not converged yet.
pendingCounts :: World seed directive -> (Int, Int)
pendingCounts w =
    (count TurnUp, count TurnDown)
  where
    count dir = length [() | st <- Map.elems w.worldNodes, st.nodeDirection == dir, st.nodeConvergence /= Converged]

{- | What the "Salmon.Op.Rewrite" phases are told about the pass about to
run: which nodes some live declaration still wants (so a rewrite can tell an
install from a removal), and which ones an explicit @converge
--select@\/@--exclude@ has put out of scope (so a rewrite does not quietly
batch up work the operator asked to skip).
-}
phaseOf :: World seed directive -> Maybe (Set Ref) -> Phase
phaseOf w restriction =
    Phase
        { phaseDesired = Ledger.desired w.worldLedger
        , phaseIgnored = maybe Set.empty (Map.keysSet w.worldNodes `Set.difference`) restriction
        }

{- | What both convergence passes walk: the magma, wired back up with the
precedence the ledger holds. No graph is involved, which is the point — a
retired declaration's graph is long gone, and its two flat sets are enough.

One structure for both directions, rather than a union of graphs per pass.
Nodes this pass is not for are in it too, exactly as they used to be in the
epoch graphs the old @upOps@\/@downOps@ handed over; the pass's
'UpDown.Gate' is what leaves them alone, and a 'UpDown.Skip'ped node releases
its neighbours just like an applied one.
-}
worldDag :: World seed directive -> Dag Extension
worldDag w = Dag.fromMagma w.worldMagma (Ledger.precedenceOf w.worldLedger)

{- | Read off 'worldLog', not 'worldEpochs' — a declaration is still worth
printing long after 'prune' has collected the graph it made. The
@[active]@\/@[retired]@ flag stays exact regardless: a collected epoch is
never in 'worldActive'. The only caller is 'HistoryReport', with a predicate
of @const True@ for a plain @history@; there is no unfiltered version left
to call directly, since there was never a caller for one.
-}
historyLinesMatching ::
    (LogEntry -> Bool) ->
    World seed directive ->
    [(EpochId, Declaration, Bool, Origin, [String])]
historyLinesMatching p w =
    [ (e.logEpoch, e.logDeclaration, Set.member e.logEpoch activeIds, e.logOrigin, e.logTokens)
    | e <- reverse w.worldLog
    , p e
    ]
  where
    activeIds = activeEpochIds w

{- | Resolves a 'Selection' against every currently-/active/ epoch's graph,
unioning the per-epoch matches — there is no single unified cograph for the
whole 'World', only the unified 'worldNodes' map. An empty 'selSelect' still
resolves to "everything" per epoch, so the union over active epochs is
exactly every active node, mirroring 'retune''s own @desired@ computation.

A pattern beginning with @#@ is, exactly as 'Query.resolveRewrittenSelectors'
already does for @run up@\/@run down@, matched by 'Ref' instead of by path: a
fragment of the text 'status'\/'query' now print on every node's line (either
the short, disambiguating tag or the full 'Ref'). This is what makes a node
addressable at all when two of them share every path — a recipe that reuses
the same shorthand (\"directory\", \"file-contents\", ...) at each position
gives a path pattern no way to tell them apart, and printing the
paths in 'worldPaths' cannot invent a distinction that was never there.
-}
resolveWorldSelectors :: World seed directive -> Selection -> (Set Ref, Set Ref)
resolveWorldSelectors w sel =
    (selectedBase `Set.difference` excluded, excluded)
  where
    (selRefPats, selPathPats) = List.partition isRefFragment sel.selSelect
    (excRefPats, excPathPats) = List.partition isRefFragment sel.selExclude

    -- one entry per node and never the list of paths, whose length is
    -- exponential in the shared dependencies (see 'Query.Outline').
    outlines = [Query.outline ep.epochGraph | ep <- w.worldEpochs]

    allRefs = Set.unions (map Query.outlineRefs outlines)

    pathMatches :: [Text] -> Set Ref
    pathMatches pats = Set.unions [Query.matchOutline (Query.parsePattern pat) o | pat <- pats, o <- outlines]

    refMatches :: [Text] -> Set Ref
    refMatches pats = Set.fromList [rf | rf <- Set.toList allRefs, pat <- pats, matchesRefFragment pat rf]

    matchesRefFragment :: Text -> Ref -> Bool
    matchesRefFragment pat rf =
        let fragment = Text.drop 1 pat
         in fragment `Text.isPrefixOf` Query.shortRef rf || fragment `Text.isPrefixOf` unRef rf

    isRefFragment :: Text -> Bool
    isRefFragment = Text.isPrefixOf "#"

    matchesOf :: [Text] -> [Text] -> Set Ref
    matchesOf pathPats refPats = pathMatches pathPats `Set.union` refMatches refPats

    selectedBase = if null sel.selSelect then allRefs else matchesOf selPathPats selRefPats
    excluded = matchesOf excPathPats excRefPats

{- | The epochs 'prune' retained are exactly the live declarations' newest
ones, so this needs no separate active-seed index — the ledger's liveness is
the only source of truth for what is declared up.
-}
activeEpochIds :: World seed directive -> Set EpochId
activeEpochIds w = Set.fromList (fmap epochId w.worldEpochs)

{- | Paths (rendered @\/@-separated, root-to-node, exactly the shape
@--select@\/@--exclude@ patterns match against) at which a live declaration's
graph reaches each 'Ref' — the thing @status@\/@query@ never showed despite
being the only practical way to /build/ a selector pattern in the first
place: without this, a node was nameable only by its 'Ref' (opaque) or by
guessing the path back from its 'nodeShorthand' and hoping there is exactly
one node with that shorthand. A node reached by more than one seed, or twice
within one seed's graph, can have more than one path, and any one is a valid
selector. __A path longer than 'Query.pathCap' characters is shown as
@**\/@ and its tail__ ('Query.renderListedPath'), still a pattern that
selects the node (and maybe others), so that a node deep in a long chain
does not cost its depth to list; shorter ones are unchanged, and are sorted
before it by the full path's length, as they always were.
__At most 'Query.pathLimit' are listed__, the shortest: a shared
dependency is a path again under each node standing on it, so the number of
paths doubles with every diamond above a node, and listing them all is what
kept @\/dag@ and @\/status@ from ever answering on a 138-node graph. A
pattern built from a path that is not listed still selects the node. Sourced from 'worldEpochs' only, same as
'resolveWorldSelectors' — a retired seed's graph is gone, and a node with no
entry here (nothing in it, or absent from the map) is one no /live/
declaration's graph currently reaches by path at all, addressable only by its
'Ref' (the @#@-prefixed form 'Query.resolveRewrittenSelectors' understands).
-}
worldPaths :: World seed directive -> Map Ref [Text]
worldPaths w =
    Map.map (take Query.pathLimit . nub . map Query.renderListedPath . sortOn (.listedWidth)) $
        Map.unionsWith
            (++)
            [ Query.outlinePaths Query.pathLimit Query.pathCap (Query.outline ep.epochGraph)
            | ep <- w.worldEpochs
            ]
