{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The concurrent driver: one thread per node, ordering by STM rather than
by counters on a traversal's stack.

Same contract as "Salmon.Actions.UpDown"'s synchronous drivers — same
'UpDown.Report' stream, same @'IO' 'Bool'@, same failure containment — and
the same one pass, one attempt per node. What differs is that independent
subtrees no longer wait for each other, and that each node has state of its
own while it runs, which is what everything after this is built on.

= How ordering works here

Each node gets a @'TVar' 'Status'@ and a thread. The thread blocks on
'waitStability' over its neighbours in the direction it waits — dependencies
going up, dependants coming down — and 'retry' does the scheduling. No
counters, no ready-queue, no wakeup channel: a node wakes exactly when a
neighbour's state changes and not otherwise. The teardown ordering that
'UpDown.walk' spends a countdown map on is the same code with the two
adjacency directions swapped.

= Failure is still a property of the pass

'waitStability' reads direction and stability only, so a node that settled
having failed looks exactly like one that settled having succeeded. That is
deliberate — whether to proceed past a failure is the /driver's/ policy, not
the neighbour's property — and this driver answers it the way the synchronous
one does: a node whose neighbour did not succeed reports 'UpDown.Blocked',
settles, and contains the failure to that sub-DAG. A supervisor would answer
it differently (wait, because the neighbour may yet be repaired), which is
why it is not baked into 'Status'.

= Two things concurrency forces that the sequential drivers never had to face

* __Reports are serialised.__ Every 'runReporter' call goes through one
  'MVar', so a multi-line report cannot interleave with another node's. The
  reporter belongs to the caller and cannot be assumed thread-safe.
* __A cycle has to be found before the walk, not after.__ The sequential
  drivers discover unreachable nodes by finishing and noticing what they
  never touched. A thread waiting on a node in a cycle simply never wakes, so
  'Dag.stuck' is consulted up front and those nodes are reported 'Blocked'
  without being spawned.

= Instructions

A node consults its mailbox once, immediately before deciding what to do —
which is all a single-pass driver can honour. 'Force' makes it act regardless
of what 'check' or the 'UpDown.Gate' says; 'Satisfy' makes it treat the node
as already done. The last of those two in the mailbox wins, since a later
instruction supersedes an earlier statement of intent. 'Recheck', 'Pause' and
'Resume' are meaningful only to a driver that tends a node continuously; here
they are read, reported and otherwise ignored.

= Bounding width

Ordering is unbounded by design (an edge, a collection or a shared name is the
only thing that ever serialises two nodes here — see "Salmon.Op.Concurrency"'s
header for why that is deliberate and what it does not cover). Both drivers below
take an optional 'ConcurrencyLimit' that bounds something orthogonal to
ordering: how many nodes may be inside their own 'check'\/'up'\/'down' at
once, across the whole pass. 'Nothing' reproduces this module's behaviour
before the limit existed.

= Names two nodes share

A node that declares names ("Salmon.Op.Exclusive") takes them once its
neighbours have settled and before a place of the limit, for its gate, its
'check' and its action. While it waits for one it says so, once, as a line of
its own ("Salmon.Builtin.NodeLog").
-}
module Salmon.Actions.Concurrent (
    upDagConcurrent,
    upDagConcurrentOutcome,
    downDagConcurrent,
    noMailboxes,
) where

import Control.Concurrent.Async (forConcurrently_)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, check, modifyTVar', newTVarIO, readTVar, readTVarIO, writeTVar)
import Control.Monad (forM, forM_, unless, when)
import Data.Dynamic (Dynamic)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as Text
import GHC.Records (HasField)

import Salmon.Actions.UpDown (CheckResult (..), Gate, Outcome (..), Report (..), Requirement (..), containedIn, notUp, reportContained, requirement, runCheck, standingGatherings, trySync)
import qualified Salmon.Builtin.NodeLog as NodeLog
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Concurrency (ConcurrencyLimit, withConcurrencyLimit)
import Salmon.Op.Dag (Dag)
import qualified Salmon.Op.Dag as Dag
import qualified Salmon.Op.Exclusive as Exclusive
import Salmon.Op.Mailbox (Instruction (..), Mailbox)
import qualified Salmon.Op.Mailbox as Mailbox
import Salmon.Op.Question (Cause, Verdict (..))
import qualified Salmon.Op.Question as Question
import Salmon.Op.Ref (Ref)
import Salmon.Op.Status (Direction (..), Stability (..), Status (..), newStatus, note, waitStability)
import Salmon.Reporter

-- | No node can be instructed: what a driver with no control plane in front
-- of it passes.
noMailboxes :: Map Ref Mailbox
noMailboxes = Map.empty

{- | 'Salmon.Actions.UpDown.upDag', concurrently. Every node runs as soon as
the nodes it depends on have settled, rather than as soon as the traversal
gets to it.
-}
upDagConcurrent ::
    forall ext.
    ( HasField "up" ext (IO ())
    , HasField "check" ext (IO CheckResult)
    , HasField "ref" ext Ref
    , -- read for the "Salmon.Op.Contained" marker and the names of
      -- "Salmon.Op.Exclusive" only
      HasField "dynamics" ext [Dynamic]
    ) =>
    Gate ext ->
    Reporter (Report ext) ->
    Map Ref Mailbox ->
    -- | caps how many nodes are inside 'check'\/'up' at once across this
    -- pass; 'Nothing' is unbounded. See "Salmon.Op.Concurrency".
    Maybe ConcurrencyLimit ->
    Dag ext ->
    IO Bool
upDagConcurrent gate r boxes limit dag =
    (== PassConverged) . outcomeVerdict <$> upDagConcurrentOutcome gate r boxes limit dag

-- | 'upDagConcurrent' with 'UpDown.upDagOutcome''s answer.
upDagConcurrentOutcome ::
    forall ext.
    ( HasField "up" ext (IO ())
    , HasField "check" ext (IO CheckResult)
    , HasField "ref" ext Ref
    , HasField "dynamics" ext [Dynamic]
    ) =>
    Gate ext ->
    Reporter (Report ext) ->
    Map Ref Mailbox ->
    Maybe ConcurrencyLimit ->
    Dag ext ->
    IO Outcome
upDagConcurrentOutcome gate r boxes limit dag =
    walkConcurrent TurnUp r boxes limit dag (Dag.dagGatherings dag) Dag.dependenciesOf Dag.dependantsOf (containedIn dag) apply
  where
    apply :: Say ext -> TVar Status -> Act ext -> [Instruction] -> IO Settled
    apply say status act instructions = do
        wanted <- decide
        case wanted of
            Skippable -> do
                say (Skip act)
                pure (Reached Skipped)
            Required -> do
                say (Eval act)
                note status "eval"
                result <- trySync act.extension.up
                case result of
                    Left e -> do
                        let (rep, cause) = notUp act e
                        say rep
                        note status (Text.pack (show e))
                        pure (NotReached cause (Failure (Text.pack (show e))))
                    Right () -> do
                        say (Done act)
                        note status "done"
                        pure (Reached Success)
      where
        decide =
            case override instructions of
                Just Force -> pure Required
                Just Satisfy -> pure Skippable
                _ -> do
                    asked <- gate act
                    case asked of
                        Skippable -> pure Skippable
                        Required -> requirement <$> runCheck act

{- | 'Salmon.Actions.UpDown.downDag', concurrently. A node comes down as soon
as everything standing on it has, which is the same STM wait with the two
adjacency directions swapped.

A node's own 'Salmon.Builtin.Extension.check' is not consulted, as in the
sequential teardown: it answers "does my effect still need creating", which
is not the question. 'Force' and 'Satisfy' still apply, since they are
statements about whether to act at all.
-}
downDagConcurrent ::
    forall ext.
    ( HasField "down" ext (IO ())
    , HasField "ref" ext Ref
    , -- read for the names of "Salmon.Op.Exclusive" only
      HasField "dynamics" ext [Dynamic]
    ) =>
    Gate ext ->
    Reporter (Report ext) ->
    Map Ref Mailbox ->
    -- | caps how many nodes are inside 'down' at once across this pass;
    -- 'Nothing' is unbounded. See "Salmon.Op.Concurrency".
    Maybe ConcurrencyLimit ->
    Dag ext ->
    IO Bool
downDagConcurrent gate r boxes limit dag =
    -- nothing is contained going down, as in 'UpDown.downDag'
    (== PassConverged) . outcomeVerdict <$> walkConcurrent TurnDown r boxes limit dag [] Dag.dependantsOf Dag.dependenciesOf (const False) apply
  where
    apply :: Say ext -> TVar Status -> Act ext -> [Instruction] -> IO Settled
    apply say status act instructions = do
        wanted <- decide
        case wanted of
            Skippable -> do
                say (Skip act)
                pure (Reached Skipped)
            Required -> do
                say (Eval act)
                note status "eval"
                result <- trySync act.extension.down
                case result of
                    Left e -> do
                        say (Failed act e)
                        note status (Text.pack (show e))
                        pure (NotReached Question.failure (Failure (Text.pack (show e))))
                    Right () -> do
                        say (Done act)
                        note status "done"
                        pure (Reached Success)
      where
        decide =
            case override instructions of
                Just Force -> pure Required
                Just Satisfy -> pure Skippable
                _ -> gate act

-------------------------------------------------------------------------------

-- | A serialised 'runReporter': see the module header on why.
type Say ext = Report ext -> IO ()

-- | How one node settled: as this pass wanted, or not and why.
data Settled
    = Reached !CheckResult
    | NotReached !Cause !CheckResult

-- | The last 'Force' or 'Satisfy' in the mailbox, if either is there. Later
-- supersedes earlier: these are statements of current intent.
override :: [Instruction] -> Maybe Instruction
override = go Nothing
  where
    go acc [] = acc
    go acc (i : is)
        | i `elem` [Force, Satisfy] = go (Just i) is
        | otherwise = go acc is

{- | The ordering, containment and completeness machinery both concurrent
drivers share, parameterised by which adjacency direction a node waits on.

@apply@ returns what the node has to say about itself afterwards, in the
vocabulary of the direction it is going: 'Reached' means the node is in the
state this pass wanted (the effect is up, or the effect is gone) or that nobody
asked it to try ('Skipped'), 'NotReached' that it is not, and why.

@contained@ is 'UpDown.walk''s: a marked node that did not settle as wanted
is not recorded where its neighbours look, so they proceed; the pass's verdict
and the 'Contained' reports come from 'UpDown.reportContained' over every node
that did not settle as wanted, after the walk.

The gatherings are 'UpDown.walk''s too: waited for beside the neighbours, and
never a reason to be blocked. Each has a count of the nodes still to settle
and a flag for when there is none, so that those waiting wake once and not
at every node.
-}
walkConcurrent ::
    forall ext.
    (HasField "ref" ext Ref, HasField "dynamics" ext [Dynamic]) =>
    Direction ->
    Reporter (Report ext) ->
    Map Ref Mailbox ->
    Maybe ConcurrencyLimit ->
    Dag ext ->
    [Dag.Gathering] ->
    (Dag ext -> Ref -> [Ref]) ->
    (Dag ext -> Ref -> [Ref]) ->
    (Ref -> Bool) ->
    (Say ext -> TVar Status -> Act ext -> [Instruction] -> IO Settled) ->
    IO Outcome
walkConcurrent dir r boxes limit dag gathered waitsOn releases contained apply = do
    let order = Dag.dagOrder dag
    let stuckRefs = Dag.stuck waitsOn dag

    gates <- forM (standingGatherings dag gathered) $ \(Dag.Gathering first next) -> do
        left <- newTVarIO (Set.size first)
        open <- newTVarIO False
        pure (first, next, left, open)
    let gatesBefore = Map.fromListWith (<>) [(aref, [open]) | (_, next, _, open) <- gates, aref <- Set.toList next]
        gatesOf = Map.fromListWith (<>) [(aref, [(left, open)]) | (first, _, left, open) <- gates, aref <- Set.toList first]
        passed aref = forM_ (Map.findWithDefault [] aref gatesOf) $ \(left, open) -> do
            n <- subtract 1 <$> readTVar left
            writeTVar left n
            when (n == 0) (writeTVar open True)

    statuses <- Map.fromList <$> traverse (\aref -> (,) aref <$> newStatus dir) order
    -- nodes that did not reach what this pass wanted, and why. Read by a node's
    -- neighbours once they have settled, which is why it is a TVar and not
    -- an IORef.
    failedVar <- newTVarIO (Map.empty :: Map Ref Cause)
    -- every node that did not settle as wanted, contained or not: what the
    -- verdict is computed from.
    notOkVar <- newTVarIO (Map.empty :: Map Ref Cause)

    reportLock <- newMVar ()
    let say :: Say ext
        say rep = withMVar reportLock (\() -> runReporter r rep)

    -- A node on a cycle never becomes ready, so it is never spawned; nothing
    -- live waits on it, since everything that does is on or behind the same
    -- cycle and therefore also here.
    forM_ [aref | aref <- order, Set.member aref stuckRefs] $ \aref -> do
        forM_ (Dag.representativeOf dag aref) $ \act -> say (Blocked act)
        atomically $ do
            modifyTVar' failedVar (Map.insert aref Question.failure)
            modifyTVar' notOkVar (Map.insert aref Question.failure)
            passed aref

    forConcurrently_ [aref | aref <- order, Set.notMember aref stuckRefs] $ \aref ->
        forM_ (Dag.representativeOf dag aref) $ \act -> do
            let status = statuses Map.! aref
            let neighbours = waitsOn dag aref
            atomically (waitStability dir Stable [statuses Map.! n | n <- neighbours])
            forM_ (Map.findWithDefault [] aref gatesBefore) $ \open -> atomically (readTVar open >>= check)
            blocked <- failedAmong failedVar neighbours
            outcome <-
                case blocked of
                    Just cause -> do
                        say (Blocked act)
                        note status "blocked"
                        pure (NotReached cause (Failure "a neighbour did not settle as wanted"))
                    Nothing -> do
                        instructions <- takeInstructions say act aref
                        -- a node's own thread throwing would leave its
                        -- neighbours waiting forever, so nothing synchronous
                        -- is allowed to escape here even though `apply`
                        -- catches already. An asynchronous exception (the
                        -- pass being cancelled) does escape: `forConcurrently_`
                        -- then cancels every other node's thread and re-throws
                        -- it to whoever ran the pass, so nobody is left waiting.
                        -- the slot is held only around this call: every
                        -- neighbour this node waited on above has already
                        -- released its own by the time `waitStability`
                        -- returns, so this can never wait on a slot held by
                        -- something in turn waiting on this node.
                        -- the names go around the slot, so a node waiting
                        -- for a name has no slot, and one that has a slot
                        -- waits for no name.
                        let waits line = note status line >> NodeLog.say aref line
                        escaped <-
                            trySync $
                                Exclusive.holding waits act.shorthand (Exclusive.exclusiveNames act.extension) $
                                    withConcurrencyLimit limit (apply say status act instructions)
                        case escaped of
                            Right result -> pure result
                            Left e -> do
                                say (Failed act e)
                                pure (NotReached Question.failure (Failure (Text.pack (show e))))
            -- recording the outcome and settling has to be one transaction:
            -- a neighbour that saw `Stable` before the failure was recorded
            -- would proceed against a node that had in fact failed.
            atomically $ do
                verdict <- case outcome of
                    Reached cr -> pure cr
                    NotReached cause cr -> do
                        modifyTVar' notOkVar (Map.insert aref cause)
                        unless (contained aref) $ modifyTVar' failedVar (Map.insert aref cause)
                        pure cr
                modifyTVar' status $ \st ->
                    st{statusStability = Stable, statusCheck = verdict}
                passed aref

    notOk <- readTVarIO notOkVar
    reportContained (ReporterM say) dag contained (releases dag) notOk
  where
    failedAmong :: TVar (Map Ref Cause) -> [Ref] -> IO (Maybe Cause)
    failedAmong var neighbours = do
        f <- readTVarIO var
        pure $ case mapMaybe (`Map.lookup` f) neighbours of
            [] -> Nothing
            causes -> Just (mconcat causes)

    takeInstructions :: Say ext -> Act ext -> Ref -> IO [Instruction]
    takeInstructions say act aref =
        case Map.lookup aref boxes of
            Nothing -> pure []
            Just box -> do
                before <- Mailbox.dropped box
                instructions <- atomically (Mailbox.takeAll box)
                unless (before == 0) $ say (DroppedInstructions act before)
                forM_ instructions $ \i -> say (Instructed act i)
                pure instructions
