{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}

module Salmon.Actions.UpDown (
    module Salmon.Actions.UpDown,
    Verdict (..),
) where

import Control.Concurrent.STM (atomically, orElse, retry)
import Control.Exception (SomeAsyncException, SomeException, fromException, onException, throwIO, try)
import Control.Monad (forM_, unless, when)
import Data.Maybe (isJust)
import Data.Dynamic (Dynamic)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Records
import System.Directory (doesDirectoryExist, doesFileExist)

import Salmon.FoldBranch
import Salmon.Op.Actions
import Salmon.Op.Aside (Standing (..), Stood (..), takeTurn)
import qualified Salmon.Op.Contained as Contained
import Salmon.Op.Dag (Dag)
import Salmon.Op.Mailbox (Instruction)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Eval
import Salmon.Op.OpGraph
import Salmon.Op.PassHint (standsAside)
import Salmon.Op.Question (AwaitingAnswer (..), Cause, Verdict (..))
import qualified Salmon.Op.Question as Question
import Salmon.Op.Ref
import Salmon.Reporter

-------------------------------------------------------------------------------

{- | 'try' for a node's own 'up', 'check' or 'down': a synchronous exception
is the node failing and comes back as a 'Left', but an asynchronous one
(anything under 'SomeAsyncException': 'Control.Concurrent.Async.cancel',
'killThread', 'System.Timeout.timeout' around the whole pass) is not the
node's doing, so it is re-thrown and ends the pass instead of being reported
as that node's 'Failed' while the walk carries on. Every driver
('Salmon.Actions.Concurrent', 'Salmon.Actions.Upkeep') catches through this.
-}
trySync :: IO a -> IO (Either SomeException a)
trySync act = do
    result <- try act
    case result of
        Left e | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
        _ -> pure result

{- | 'Failed' and 'Blocked' are new relative to the early history of this
module: 'upTree' used to run every node's 'up' unconditionally and never
looked at whether it actually succeeded (a failing subprocess only ever
showed up, if at all, buried in a 'Salmon.Builtin.Nodes.Binary.Report').
Now a thrown exception from 'up' — which "Salmon.Builtin.Nodes.Binary".'Salmon.Builtin.Nodes.Binary.untrackedExec'
raises on a non-zero exit, so this isn't opt-in per node — is caught,
reported as 'Failed', and every node that (transitively) depends on it gets
'Blocked' instead of being evaluated against an unmet precondition. Nodes
outside that failed subtree are untouched: one broken branch doesn't halt
the whole traversal.
-}
data Report ext
    = Skip !(Act ext)
    | Eval !(Act ext)
    | Done !(Act ext)
    | Failed !(Act ext) !SomeException
    | Blocked !(Act ext)
    | -- | Two nodes in this graph share one 'Ref' — the same effect site,
      -- reached from two declarations that describe it differently. The
      -- second 'Act' is the representative that lost to last-writer-wins and
      -- was /not/ run; the first is the one that replaced it. See
      -- "Salmon.Op.Dag" for why the comparison is a heuristic, and why
      -- last-wins.
      --
      Conflicting !Ref !(Act ext) !(Act ext)
    | -- | an operator's 'Instruction' overrode what this node would otherwise
      -- have done. Only the concurrent driver can emit these: a one-shot
      -- 'upTree' has no mailboxes to read.
      Instructed !(Act ext) !Instruction
    | -- | this node's mailbox was full and evicted this many older
      -- instructions. Reported because forcing a node has to be either
      -- reliable or visibly unreliable.
      DroppedInstructions !(Act ext) !Int
    | -- | this node did not come up ('Failed' or 'Blocked', reported
      -- already), and the failure stopped at a node marked contained, so it
      -- blocked nothing above that node and does not count against the pass.
      -- Emitted after the walk, once per such node, in 'Dag.dagOrder'; only
      -- ever on the way up. See "Salmon.Op.Contained".
      Contained !(Act ext)
    | -- | this node waits for a person's answer ("Salmon.Builtin.Question"):
      -- said where 'Failed' would be, and not a failure. Its dependants are
      -- 'Blocked'. Only ever on the way up.
      Waiting !(Act ext) !AwaitingAnswer
    deriving (Show)

-------------------------------------------------------------------------------

{- | What a node's own 'Salmon.Builtin.Extension.check' answers about the
effect that node is responsible for.

This is the merge of what used to be two fields: @prelim :: IO Requirement@,
implemented by 22 nodes and consulted by 'upTreeWith', and @check :: IO ()@,
implemented by none and consulted only by a module with no callers. See
@specs/per-node-state-machines.md@ — the per-node state machines that spec
describes are driven by exactly this answer, so it has to say more than
"should I act".

Four of the six constructors describe the /effect/. The other two describe a
decision somebody made /about/ the node: 'Skipped' is an operator's ("treat
this as satisfied", from 'Salmon.Actions.Query.forceSkip') and 'Immaterial'
is the node author's ("there is nothing here worth asking about").
-}
data CheckResult
    = -- | the effect is in place
      Success
    | -- | treat as satisfied without looking; see 'Salmon.Actions.Query.forceSkip'
      Skipped
    | -- | the effect ran to completion and stopped on purpose — a job rather
      -- than a service. Converged, but not running.
      Completed
    | -- | the effect is not in place, with a reason. Note this is the
      -- ordinary answer on a first run and not an error report: "the file
      -- isn't there yet" and "the file is there but wrong" are the same
      -- answer to the only question 'upTreeWith' asks, which is whether to
      -- run 'up'.
      Failure !Text
    | -- | the check looked and could not tell. Acts like 'Failure' when
      -- deciding whether to run 'up', and is kept distinct so that a
      -- supervisor can tell "I looked and it is gone" from "I could not
      -- look" — see "Salmon.Builtin.Nodes.Systemd", where a unit part-way
      -- through starting is exactly this and calling it gone is how a slow
      -- starter becomes a restart loop.
      Unknown
    | -- | there is nothing here worth asking about: applying the effect
      -- costs about what finding out would, so the node's author declined
      -- to write a check and said so. @mkdir -p@ against
      -- 'System.Directory.doesDirectoryExist' is the shape of it, and so is
      -- @ip route replace@ — the whole family of nodes whose idempotency
      -- comes from the underlying tool having a "set" verb.
      --
      -- __This is the default__ for a node that supplies no 'check', which
      -- 'Unknown' used to be. The one-shot drivers cannot tell the two
      -- apart, both being 'Required': running an idempotent @up@ once is
      -- precisely the cheap thing being claimed. The difference is under
      -- "Salmon.Actions.Upkeep", where a node that answers this /parks/
      -- rather than waking on a timer to be told the same thing again. It
      -- also leaves 'Unknown' meaning only what it says, which it could not
      -- while it doubled as "nobody wrote a check".
      Immaterial
    deriving (Show, Eq)

{- | Least-satisfied wins, mirroring 'Requirement''s "'Required' wins": if
either half of a merged node still needs doing, the merged node does. Only
reachable through @instance Semigroup Salmon.Builtin.Extension.Extension@,
which nothing on the execution path uses.
-}
instance Semigroup CheckResult where
    Failure a <> Failure b = Failure (a <> "; " <> b)
    Failure a <> _ = Failure a
    _ <> Failure b = Failure b
    Unknown <> _ = Unknown
    _ <> Unknown = Unknown
    Immaterial <> _ = Immaterial
    _ <> Immaterial = Immaterial
    Completed <> _ = Completed
    _ <> Completed = Completed
    Skipped <> b = b
    Success <> b = b

data Requirement
    = Required
    | Skippable
    deriving (Show, Ord, Eq)

instance Semigroup Requirement where
    Skippable <> Skippable = Skippable
    _ <> _ = Required

{- | What 'upTreeWith' does with a 'CheckResult'.

'Failure', 'Unknown' and 'Immaterial' all mean 'Required'. Erring that way
is safe because 'Salmon.Builtin.Extension.up' is required to be idempotent
regardless (see CLAUDE.md), and it is the direction that keeps a node with a
broken check converging rather than stalling. It is also why a one-shot
@run up@ behaves exactly as it did before 'Immaterial' existed.
-}
requirement :: CheckResult -> Requirement
requirement Success = Skippable
requirement Skipped = Skippable
requirement Completed = Skippable
requirement (Failure _) = Required
requirement Unknown = Required
requirement Immaterial = Required

skipIfDirectoryIsMissing :: FilePath -> IO CheckResult
skipIfDirectoryIsMissing path = do
    exists <- doesDirectoryExist path
    if not exists
        then pure Success
        else pure (Failure $ "still present: " <> Text.pack path)

skipIfFileExists :: FilePath -> IO CheckResult
skipIfFileExists path = do
    exists <- doesFileExist path
    if exists
        then pure Success
        else pure (Failure $ "missing: " <> Text.pack path)

{- | An extra, caller-supplied precondition, consulted per node /before/ the
node's own opinion about itself is asked for.

Where a node's own 'Salmon.Builtin.Extension.check' answers "is my effect
already in place on this machine", a 'Gate' answers the orthogonal question
"does this traversal want to touch this node at all" — which only the caller
knows. It exists for
"Salmon.Actions.Serve".'Salmon.Actions.Serve.serve', which walks a graph
that is the union of several seeds' graphs and must leave alone the nodes
that belong to some /other/ seed, or that it has already converged.

A 'Gate' returning 'Skippable' short-circuits: for 'upTreeWith' the node's
own 'check' is not even consulted, and either way the node is reported
'Skip'ped. Returning 'Required' means "this traversal does want this node",
and the usual per-node logic proceeds unchanged.
-}
type Gate ext = Act ext -> IO Requirement

-- | The 'Gate' that wants every node: what plain 'upTree'/'downTree' use.
alwaysRequired :: Gate ext
alwaysRequired = const (pure Required)

{- | Returns 'True' iff every node actually ran (or was legitimately
'Skip'ped via 'check') — i.e. 'False' means at least one node threw and
something downstream of it was 'Blocked'. Callers that only care about
side effects (the historical behaviour) can ignore the result; callers that
want a process exit code to reflect reality (e.g. a CLI) now can.

The exception is a failure that stopped at a node marked contained
("Salmon.Op.Contained"): it is reported ('Failed' or 'Blocked', then
'Contained'), blocks nothing above that node, and leaves the result 'True'.
-}
upTree ::
    forall a m ext.
    ( Monad m
    , HasField "up" ext (IO ())
    , HasField "check" ext (IO CheckResult)
    , HasField "ref" ext Ref
    , -- the fields 'Salmon.Op.Dag.sameRepresentative' compares two colliding
      -- representatives on; see 'Conflicting'.
      HasField "help" ext Text
    , HasField "notes" ext [Text]
    , HasField "dynamics" ext [Dynamic]
    ) =>
    Reporter (Report ext) ->
    (forall a. m a -> IO a) ->
    OpGraph m (Actions ext) ->
    IO Bool
upTree = upTreeWith alwaysRequired

-- | 'upTree', but only touching the nodes a caller-supplied 'Gate' asks for.
upTreeWith ::
    forall a m ext.
    ( Monad m
    , HasField "up" ext (IO ())
    , HasField "check" ext (IO CheckResult)
    , HasField "ref" ext Ref
    , -- the fields 'Salmon.Op.Dag.sameRepresentative' compares two colliding
      -- representatives on; see 'Conflicting'.
      HasField "help" ext Text
    , HasField "notes" ext [Text]
    , HasField "dynamics" ext [Dynamic]
    ) =>
    Gate ext ->
    Reporter (Report ext) ->
    (forall a. m a -> IO a) ->
    OpGraph m (Actions ext) ->
    IO Bool
upTreeWith gate r nat graph = upDag gate r =<< expandDag r nat graph

{- | 'upTreeWith' once the graph has already been collapsed: one pass over a
'Dag.Dag' in dependency order, one attempt per node, 'Salmon.Builtin.Extension.check'
then 'Salmon.Builtin.Extension.up'.

The exact mirror of 'downDag', which is the point — the two drivers now share
the collapse, the ordering machinery and the failure containment, and differ
only in which adjacency direction they follow and which action they run. A
long-running driver that keeps a magma and a "Salmon.Op.Ledger" rather than
graphs gets here through 'Dag.fromMagma'.

Termination is structural in the finite 'Dag.Dag' this walks: one attempt per
node, no retries, no waiting. That is what keeps @run up@ a command that
returns rather than a supervisor.

One node at a time, but for the wait at the end of an @up@ that has one
("Salmon.Op.Aside", and the node says so with 'Salmon.Op.PassHint.StandsAside'):
the walk goes on with other nodes meanwhile, and takes the node up again when
its wait is over, before the next node or, with none left to start, then.
-}
upDag ::
    forall ext.
    ( HasField "up" ext (IO ())
    , HasField "check" ext (IO CheckResult)
    , HasField "ref" ext Ref
    , -- read for the 'Contained.Contained' marker and the hints only
      HasField "dynamics" ext [Dynamic]
    ) =>
    Gate ext ->
    Reporter (Report ext) ->
    Dag ext ->
    IO Bool
upDag gate r dag = (== PassConverged) . outcomeVerdict <$> upDagOutcome gate r dag

{- | 'upDag', saying more than yes or no: whether questions are all that is
left ("Salmon.Op.Question"), and which nodes wait for which.
-}
upDagOutcome ::
    forall ext.
    ( HasField "up" ext (IO ())
    , HasField "check" ext (IO CheckResult)
    , HasField "ref" ext Ref
    , HasField "dynamics" ext [Dynamic]
    ) =>
    Gate ext ->
    Reporter (Report ext) ->
    Dag ext ->
    IO Outcome
upDagOutcome gate r dag =
    walk r dag (Dag.dagGatherings dag) Dag.dependenciesOf Dag.dependantsOf (Dag.leaves dag) (containedIn dag) apply
  where
    -- returns why this node did not come up, if it did not, so that its
    -- dependants are not run against an unmet precondition.
    apply :: Act ext -> IO Step
    apply act = do
        wanted <- gate act
        st <- case wanted of
            Skippable -> pure Skippable
            Required -> requirement <$> runCheck act
        case st of
            Skippable -> do
                runReporter r (Skip act)
                pure (Settled Nothing)
            Required -> do
                runReporter r (Eval act)
                if standsAside act.extension.dynamics
                    then takeTurn act.extension.up >>= stood act
                    else Settled <$> (trySync act.extension.up >>= ended act)

    stood :: Act ext -> Stood -> IO Step
    stood act (Finished result) = Settled <$> ended act result
    stood act (StandingAside s) = pure (Later s (stood act))

    ended :: Act ext -> Either SomeException () -> IO (Maybe Cause)
    ended act result =
        case result of
            Left e -> do
                let (rep, cause) = notUp act e
                runReporter r rep
                pure (Just cause)
            Right () -> do
                runReporter r (Done act)
                pure Nothing

-- | How far applying a node has come: 'walk' is told why it is not as
-- wanted, if it is not, or gets the wait it stands aside for and what to
-- make of the rest.
data Step
    = Settled !(Maybe Cause)
    | Later !Standing !(Stood -> IO Step)

{- | The gatherings a walk has to wait for, cut to the nodes of the 'Dag': one
with nothing to wait for, or nobody waiting, is none.
-}
standingGatherings :: Dag ext -> [Dag.Gathering] -> [Dag.Gathering]
standingGatherings dag gathered =
    [ Dag.Gathering first next
    | Dag.Gathering f n <- gathered
    , let first = Set.intersection f known
    , let next = Set.intersection n known
    , not (Set.null first)
    , not (Set.null next)
    ]
  where
    known = Map.keysSet (Dag.dagNodes dag)

{- | How an @up@ that threw is reported, and what it means for the nodes
standing on it: 'Waiting' for 'AwaitingAnswer', 'Failed' for anything else.
-}
notUp :: (HasField "ref" ext Ref) => Act ext -> SomeException -> (Report ext, Cause)
notUp act e = case fromException e of
    Just awaiting -> (Waiting act awaiting, Question.waitingFor act.extension.ref)
    Nothing -> (Failed act e, Question.failure)

-- | What a one-shot pass came to.
data Outcome = Outcome
    { outcomeVerdict :: !Verdict
    , outcomeWaiting :: !(Set Ref)
    -- ^ the questions nobody has answered
    , outcomeWaitsFor :: !(Map.Map Ref (Set Ref))
    -- ^ the blocked nodes that would run once those questions are answered,
    -- as far as this pass could see: nothing else is wrong below them
    }
    deriving (Show, Eq)

{- | The ordering, containment and completeness machinery both drivers share,
parameterised by which way round they read the 'Dag.Dag'.

@ready@ is the direction a node waits on (dependencies for a bring-up,
dependants for a teardown) and @release@ its opposite; @start@ is the nodes
waiting on nothing. A node is applied once everything it waits on is done;
if @apply@ (or a prior 'Blocked') says it is not safe to proceed past this
node, everything it would have released is 'Blocked' instead — one failure
contains a whole sub-DAG rather than a single branch, in whichever direction
that sub-DAG lies.

@contained@ says which nodes stop a failure (see "Salmon.Op.Contained"): such a
node, failed or blocked, releases what it would have released as if it had
succeeded. After the walk, every node that did not come up and whose failure
stopped at one is reported 'Contained', and only the others make the walk
return 'False'.

A gathering ('Dag.Gathering') is one more thing its later nodes wait for, over
once all its first ones have settled, however they did: it orders, and blocks
nobody.

A node may stand aside ('Later'): it has not settled, and the walk goes on
with those that are ready. Before each of them, and once there is none left,
the nodes whose wait is over are taken up again, one at a time.

The final sweep is what a walk over a 'Dag.Dag' needs and a walk over a
'Cofree' did not: an edge set can describe a cycle, and a node on one never
reaches a count of zero. Reporting those 'Blocked' turns "silently did
nothing and claimed success" into a visible failure.
-}
walk ::
    forall ext.
    (HasField "ref" ext Ref) =>
    Reporter (Report ext) ->
    Dag ext ->
    [Dag.Gathering] ->
    (Dag ext -> Ref -> [Ref]) ->
    (Dag ext -> Ref -> [Ref]) ->
    [Ref] ->
    (Ref -> Bool) ->
    (Act ext -> IO Step) ->
    IO Outcome
walk r dag gathered ready release start contained apply = do
    let order = Dag.dagOrder dag
        gates = zip [0 :: Int ..] (standingGatherings dag gathered)
        -- how many gatherings a node waits for, and which ones wait for it
        waitsFor = Map.fromListWith (+) [(aref, 1 :: Int) | (_, g) <- gates, aref <- Set.toList (Dag.gatherThen g)]
        gatesOf = Map.fromListWith (<>) [(aref, [i]) | (i, g) <- gates, aref <- Set.toList (Dag.gatherFirst g)]
        behind = Map.fromList [(i, Dag.gatherThen g) | (i, g) <- gates]
        gatesWaited aref = Map.findWithDefault 0 aref waitsFor
    countRef <- newIORef (Map.fromList [(aref, length (ready dag aref) + gatesWaited aref) | aref <- order])
    gateRef <- newIORef (Map.fromList [(i, Set.size (Dag.gatherFirst g)) | (i, g) <- gates])
    -- the nodes standing aside, the oldest first
    asideRef <- newIORef ([] :: [(Ref, Standing, Stood -> IO Step)])
    -- why each node that must not run must not
    blockedRef <- newIORef (Map.empty :: Map.Map Ref Cause)
    doneRef <- newIORef (Set.empty :: Set Ref)
    -- the nodes that did not reach what this walk wanted, and why
    notOkRef <- newIORef (Map.empty :: Map.Map Ref Cause)
    let
        processNode :: Act ext -> IO Step
        processNode act = do
            let aref = act.extension.ref
            blocked <- Map.lookup aref <$> readIORef blockedRef
            case blocked of
                Just cause -> do
                    runReporter r (Blocked act)
                    pure (Settled (Just cause))
                Nothing -> apply act

        processReady :: Ref -> IO ()
        processReady aref = do
            takeUp
            modifyIORef' doneRef (Set.insert aref)
            maybe (pure (Settled Nothing)) processNode (Dag.representativeOf dag aref) >>= proceed aref

        proceed :: Ref -> Step -> IO ()
        proceed aref (Later s next) = modifyIORef' asideRef (<> [(aref, s, next)])
        proceed aref (Settled notOk) = do
            forM_ notOk $ \cause -> modifyIORef' notOkRef (Map.insert aref cause)
            -- why what this node would release must be blocked, if it must
            let stop = if contained aref then Nothing else notOk
            forM_ (release dag aref) $ \d -> do
                forM_ stop $ \cause -> modifyIORef' blockedRef (Map.insertWith (<>) d cause)
                oneLess d
            forM_ (Map.findWithDefault [] aref gatesOf) $ \i -> do
                n <- atomicModifyIORef' gateRef $ \m ->
                    let k = Map.findWithDefault 0 i m - 1 in (Map.insert i k m, k)
                when (n == 0) $ do
                    let next = Map.findWithDefault Set.empty i behind
                    mapM_ oneLess (filter (`Set.member` next) order)

        oneLess :: Ref -> IO ()
        oneLess d = do
            n <- atomicModifyIORef' countRef $ \m ->
                let k = Map.findWithDefault 0 d m - 1 in (Map.insert d k m, k)
            when (n == 0) $ processReady d

        -- the nodes aside whose wait is over, until there is none
        takeUp :: IO ()
        takeUp = do
            waiting <- readIORef asideRef
            unless (null waiting) $ do
                over <- atomically ((Just <$> firstOver waiting) `orElse` pure Nothing)
                forM_ over $ \aref -> goOnWith aref >> takeUp

        -- every node aside, waiting for them
        drain :: IO ()
        drain = do
            waiting <- readIORef asideRef
            unless (null waiting) $ atomically (firstOver waiting) >>= goOnWith >> drain

        firstOver waiting = foldr (\(aref, s, _) other -> (aref <$ s.wantsTurn) `orElse` other) retry waiting

        goOnWith :: Ref -> IO ()
        goOnWith aref = do
            (mine, others) <- (\w -> ([x | x@(a, _, _) <- w, a == aref], [x | x@(a, _, _) <- w, a /= aref])) <$> readIORef asideRef
            forM_ mine $ \(_, s, next) -> do
                stoodNow <- s.goOn
                writeIORef asideRef others
                next stoodNow >>= proceed aref

    -- a pass cut short leaves no wait behind it
    (mapM_ processReady [aref | aref <- start, gatesWaited aref == 0] >> drain)
        `onException` (readIORef asideRef >>= mapM_ (\(_, s, _) -> s.abandon))

    -- anything a cycle kept from ever becoming ready.
    reached <- readIORef doneRef
    forM_ [aref | aref <- order, Set.notMember aref reached] $ \aref -> do
        forM_ (Dag.representativeOf dag aref) $ \act -> runReporter r (Blocked act)
        modifyIORef' notOkRef (Map.insert aref Question.failure)

    notOk <- readIORef notOkRef
    reportContained r dag contained (release dag) notOk

{- | Report 'Contained' for every node of @notOk@ whose failure stopped at a
contained node ('Contained.containment'), in 'Dag.dagOrder', and say whether
that was all of them: the pass's verdict. Of what is left, a pass is waiting
rather than failed iff every node's cause is a question. Shared by both drivers.
-}
reportContained ::
    Reporter (Report ext) ->
    Dag ext ->
    (Ref -> Bool) ->
    (Ref -> [Ref]) ->
    Map.Map Ref Cause ->
    IO Outcome
reportContained r dag contained dependants causes
    | Map.null causes = pure (outcome PassConverged)
    | otherwise = do
        let safe = Contained.containment contained dependants (Map.keysSet causes)
        forM_ [aref | aref <- Dag.dagOrder dag, Set.member aref safe] $ \aref ->
            forM_ (Dag.representativeOf dag aref) $ \act -> runReporter r (Contained act)
        pure . outcome $ case Map.elems (Map.withoutKeys causes safe) of
            [] -> PassConverged
            left
                | all (isJust . Question.waitsOnly) left -> PassWaiting
                | otherwise -> PassFailed
  where
    waits = Map.mapMaybe Question.waitsOnly causes
    -- a question's only cause is itself
    (asked, blocked) = Map.partitionWithKey (\aref refs -> refs == Set.singleton aref) waits
    outcome verdict = Outcome verdict (Map.keysSet asked) blocked

-- | Which nodes of this 'Dag' carry the 'Contained.Contained' marker.
containedIn :: (HasField "dynamics" ext [Dynamic]) => Dag ext -> Ref -> Bool
containedIn dag aref = maybe False (Contained.isContained . (.extension)) (Dag.representativeOf dag aref)

{- | Everything both drivers do before either of them walks anything: expand
the effectful @predecessors@ recipes, collapse the result to a 'Dag.Dag', and
report any 'Ref' collision the collapse had to resolve.

Exposed rather than inlined because this is the seam a
"Salmon.Op.Rewrite" phase goes in: a caller that has rewrites registered folds
here, rewrites, and hands 'upDag'\/'downDag' the computed graph instead of
the declared one.
-}
expandDag ::
    forall a m ext.
    ( Monad m
    , HasField "ref" ext Ref
    , HasField "help" ext Text
    , HasField "notes" ext [Text]
    , HasField "dynamics" ext [Dynamic]
    ) =>
    Reporter (Report ext) ->
    (forall a. m a -> IO a) ->
    OpGraph m (Actions ext) ->
    IO (Dag ext)
expandDag r nat graph = do
    cofree <- nat (expand graph)
    let dag = Dag.foldDag Dag.sameRepresentative cofree
    reportConflicts r dag
    pure dag

-- | Emit one 'Conflicting' per representative that lost to last-writer-wins,
-- oldest first. Both drivers do this before touching anything.
reportConflicts :: Reporter (Report ext) -> Dag ext -> IO ()
reportConflicts r dag =
    forM_ (reverse (Dag.dagConflicts dag)) $ \c ->
        runReporter r (Conflicting c.conflictRef c.conflictKept c.conflictReplaced)

{- | Runs a node's own 'Salmon.Builtin.Extension.check', containing a thrower
as a 'Failure' rather than letting it escape.

This is the one behaviour change in merging @prelim@ into @check@: @prelim@
was evaluated outside the 'try' that wraps 'Salmon.Builtin.Extension.up', so
a @prelim@ that threw took the whole traversal down with it instead of
failing the one node. A check that throws now just means the node's effect
could not be confirmed, and 'requirement' turns that into "run 'up'".
-}
runCheck ::
    (HasField "check" ext (IO CheckResult)) =>
    Act ext ->
    IO CheckResult
runCheck act = do
    result <- trySync act.extension.check
    pure $ case result of
        Left e -> Failure (Text.pack (show e))
        Right x -> x

{- | Tears a graph down in reverse-dependency (topological) order: a node is
torn down only after /every/ node that depends on it already has been. This
matters precisely for a predecessor shared by several dependents — e.g. a
directory two files sit in: the naive "walk the tree top-down, dedupe by
'Ref'" would tear that directory down at the /first/ dependent it was reached
through, while the other dependents were still standing on top of it (a
directory-not-empty failure, in the filesystem case). So this does not walk
the 'Cofree' structurally; it first collapses it with
"Salmon.Op.Dag".'Salmon.Op.Dag.foldDag' into a 'Ref'-level DAG that knows
each node's /dependants/ as well as its dependencies, and then tears nodes
down as they become free — a node is processed once all its dependants are
done, and only then are its own predecessors released. A 'Ref' collision
inside the graph is reported 'Conflicting' before anything runs.

Failure is contained the mirror image of 'upTree's: a node whose 'down' threw
is reported 'Failed', and because it is therefore /still standing/, every one
of its predecessors is 'Blocked' — it would be unsafe to pull a dependency
out from under a node that is still up. A predecessor is likewise blocked if
/any/ of its dependents was blocked, so one failure contains a whole
still-standing sub-DAG rather than a single tree branch. A 'Gate' 'Skip'
(caller says "leave this node alone") is /not/ a failure and does not block
predecessors. Returns 'True' iff everything wanted was actually torn down (no
'Failed'/'Blocked'). Unlike the old structural walk, a shared node is visited
exactly once, so 'downTree' never emits 'Redundant'.
-}
downTree ::
    forall a m ext.
    ( Monad m
    , HasField "down" ext (IO ())
    , HasField "ref" ext Ref
    , -- the fields 'Salmon.Op.Dag.sameRepresentative' compares two colliding
      -- representatives on; see 'Conflicting'.
      HasField "help" ext Text
    , HasField "notes" ext [Text]
    , HasField "dynamics" ext [Dynamic]
    ) =>
    Reporter (Report ext) ->
    (forall a. m a -> IO a) ->
    OpGraph m (Actions ext) ->
    IO Bool
downTree = downTreeWith alwaysRequired

{- | 'downTree', but only tearing down the nodes a caller-supplied 'Gate'
asks for. Note that, unlike 'upTreeWith', this is the /only/ way a node gets
'Skip'ped on the way down: a node's own 'Salmon.Builtin.Extension.check' is
never consulted for teardown (it is written to answer "does my effect still
need creating", which is not the question a teardown needs answered).

The @help@\/@notes@\/@dynamics@ constraints are
'Salmon.Op.Dag.sameRepresentative''s, not this function's. GHC only solves a
'HasField' constraint when the field selector is in scope, so a caller that
imports 'Salmon.Builtin.Extension' selectively has to name those three
fields even though it never mentions them.
-}
downTreeWith ::
    forall a m ext.
    ( Monad m
    , HasField "down" ext (IO ())
    , HasField "ref" ext Ref
    , -- the fields 'Salmon.Op.Dag.sameRepresentative' compares two colliding
      -- representatives on; see 'Conflicting'.
      HasField "help" ext Text
    , HasField "notes" ext [Text]
    , HasField "dynamics" ext [Dynamic]
    ) =>
    Gate ext ->
    Reporter (Report ext) ->
    (forall a. m a -> IO a) ->
    OpGraph m (Actions ext) ->
    IO Bool
downTreeWith gate r nat graph = downDag gate r =<< expandDag r nat graph

{- | 'downTreeWith' once the graph has already been collapsed — the exact
mirror of 'upDag': the same 'walk', read the other way round, running
'Salmon.Builtin.Extension.down' instead of
'Salmon.Builtin.Extension.up'.

A node's own 'Salmon.Builtin.Extension.check' is never consulted here (it
answers "does my effect still need creating", which is not the question a
teardown asks), so a 'Gate' is the only thing that skips a node on the way
down.

Split out from 'downTreeWith' because a long-running driver does not keep
graphs: it keeps a magma and a "Salmon.Op.Ledger" of who still wants what,
and rebuilds something walkable with 'Dag.fromMagma'. Expanding a 'Cofree' is
one way to get here, not the only one.
-}
downDag ::
    forall ext.
    ( HasField "down" ext (IO ())
    , HasField "ref" ext Ref
    ) =>
    Gate ext ->
    Reporter (Report ext) ->
    Dag ext ->
    IO Bool
downDag gate r dag =
  (== PassConverged) . outcomeVerdict
    <$>
    -- nothing is contained going down: a node whose @down@ failed is still
    -- standing, marked or not.
    walk r dag [] Dag.dependantsOf Dag.dependenciesOf (Dag.roots dag) (const False) (fmap Settled . apply)
  where
    -- returns a cause iff the node is still standing, so its predecessors
    -- must not be pulled out from under it.
    apply :: Act ext -> IO (Maybe Cause)
    apply act = do
        wanted <- gate act
        case wanted of
            Skippable -> do
                runReporter r (Skip act)
                pure Nothing
            Required -> do
                runReporter r (Eval act)
                result <- trySync act.extension.down
                case result of
                    Left e -> do
                        runReporter r (Failed act e)
                        pure (Just Question.failure)
                    Right () -> do
                        runReporter r (Done act)
                        pure Nothing
