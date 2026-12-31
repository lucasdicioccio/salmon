{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0/1 coverage for "Salmon.Actions.Concurrent": the same contract as
the sequential drivers, plus the things only a concurrent one has to get
right.

Three groups of case here. The first are the sequential drivers' own
guarantees restated — ordering, one application per 'Ref', failure
containment — because "same contract" is the whole claim being made. The
second is that independent nodes really do overlap, asserted by having them
block on each other rather than by timing. The third is what only appears
once nodes run at once: a cycle that no thread can ever get past, and a
mailbox delivering an operator's instruction into a running pass.

A fourth is the names of "Salmon.Op.Exclusive". That one node is kept out
while another is in is not left to luck: whoever is in stays until the other
has said that it waits. The properties run random graphs of
"Test.GraphFixture". (The names are the process's, and the suite runs in one:
every case has names of its own. Tending is in "Test.ExclusiveSpec".)
-}
module Test.ConcurrentSpec (tests) where

import Control.Concurrent (threadDelay, yield)
import Control.Concurrent.Async (waitCatch, withAsync)
import qualified Control.Concurrent.Async as Async
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar, tryPutMVar)
import Control.Concurrent.STM (atomically, newTVarIO, readTVar, readTVarIO, retry, writeTVar)
import Control.Exception (bracket_)
import Control.Monad (forever, replicateM_, unless, void, when)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (elemIndex, sort)
import Data.Maybe (isJust, isNothing)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import System.Timeout (timeout)
import Test.QuickCheck (Arbitrary (..), Gen, Property, choose, conjoin, counterexample, elements, forAll, frequency, ioProperty, listOf1, resize, sublistOf, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.Concurrent as Concurrent
import Salmon.Actions.UpDown (CheckResult (..), Report (..), Requirement (..), alwaysRequired, upDag)
import Salmon.Builtin.Extension (Extension, Op, check, deps, down, dynamics, evalDeps, help, nodeps, notes, op, opAct, ref, up)
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Aside (aside)
import qualified Salmon.Op.Concurrency as Concurrency
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Exclusive (exclusive, exclusiveNames, holding)
import Salmon.Op.Mailbox (Instruction (..))
import qualified Salmon.Op.Mailbox as Mailbox
import Salmon.Op.Ref (Ref, mkRef)

import qualified Test.GraphFixture as Fixture
import Test.Harness (capture, hearing)

tests :: TestTree
tests =
    testGroup
        "Salmon.Actions.Concurrent"
        [ testCase "a predecessor is applied before its dependants" predecessorFirst
        , testCase "a shared node is applied exactly once" sharedNodeOnce
        , testCase "a failed node blocks its dependants, not its siblings" failureBlocksDependants
        , testCase "independent nodes really do run at the same time" trulyConcurrent
        , testCase "teardown waits for every dependant, concurrently" teardownWaitsForDependants
        , testCase "a cycle is reported rather than hanging" cycleDoesNotHang
        , testCase "a mailbox Force overrides a satisfied check" mailboxForces
        , testCase "a mailbox Satisfy stops a node acting" mailboxSatisfies
        , testCase "an overflowing mailbox drops the oldest and says so" mailboxOverflows
        , testCase "a ConcurrencyLimit of 1 serialises otherwise-concurrent nodes" limitSerialisesNodes
        , testCase "a ConcurrencyLimit does not deadlock an ordinary graph" limitDoesNotDeadlockOrdinaryGraph
        , testGroup
            "names two nodes share (Salmon.Op.Exclusive)"
            [ testCase "two nodes that share a name never overlap, while an unrelated one runs beside them" sharersTakeTurns
            , testCase "...nor on the way down" sharersTakeTurnsDown
            , testCase "a node waiting for a name takes no place of the limit" waitingTakesNoPlace
            , testCase "a node that waited decides afterwards: its check sees what the other did" waitedThenAsked
            , testCase "a name is free again after a failure" freeAfterFailure
            , testCase "a wait set aside keeps the name and gives the place back" asideKeepsTheName
            , testCase "a graph run inside a holder does not wait for the holder's name" nestedDoesNotWait
            , testCase "what a waiting node says" whatIsSaid
            , testCase "a node without a name renders as it did; one with a name shows it" howItRenders
            , testProperty "one holder a name, everything ends, and the outcome is that of the graph without names" propOneHolder
            , testProperty "as many nodes are in at once as there are unrelated names" propUnrelatedOverlap
            , testProperty "a pass that is cancelled leaves every name free" propFreeAfterCancel
            , testProperty "a node's names are all those it declares" propNamesDeclared
            ]
        ]

-------------------------------------------------------------------------------

dagOf :: Op -> Dag.Dag Extension
dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps

runUp :: Op -> IO ([Report Extension], Bool)
runUp = runUpLimited Nothing

runUpLimited :: Maybe Concurrency.ConcurrencyLimit -> Op -> IO ([Report Extension], Bool)
runUpLimited limit o = do
    (r, readBack) <- capture
    ok <- Concurrent.upDagConcurrent alwaysRequired r Concurrent.noMailboxes limit (dagOf o)
    (,) <$> readBack <*> pure ok

runDown :: Op -> IO ([Report Extension], Bool)
runDown o = do
    (r, readBack) <- capture
    ok <- Concurrent.downDagConcurrent alwaysRequired r Concurrent.noMailboxes Nothing (dagOf o)
    (,) <$> readBack <*> pure ok

-- | Fail the test rather than hanging forever if ordering deadlocks.
within :: Int -> IO a -> IO a
within seconds act = do
    result <- timeout (seconds * 1000000) act
    case result of
        Just a -> pure a
        Nothing -> fail ("timed out after " <> show seconds <> "s")

-------------------------------------------------------------------------------

predecessorFirst :: IO ()
predecessorFirst = within 10 $ do
    logRef <- newIORef []
    let rec name = atomicModifyIORef' logRef (\xs -> (name : xs, ()))
        shared = op "shared" nodeps $ \x -> x{ref = mkRef "leaf" ("shared" :: Text), up = rec "shared"}
        a = op "a" (deps [shared]) $ \x -> x{ref = mkRef "mid" ("a" :: Text), up = rec "a"}
        b = op "b" (deps [shared]) $ \x -> x{ref = mkRef "mid" ("b" :: Text), up = rec "b"}
        root = op "root" (deps [a, b]) $ \x -> x{ref = mkRef "root" (), up = rec "root"}
    (_, ok) <- runUp root
    order <- reverse <$> readIORef logRef
    assertBool "clean" ok
    assertEqual "each node applied exactly once" (sort ["root", "a", "b", "shared"]) (sort order)
    assertEqual "the shared predecessor went first" (Just 0) (elemIndex "shared" order)
    assertEqual "and the root last" (Just 3) (elemIndex "root" order)

sharedNodeOnce :: IO ()
sharedNodeOnce = within 10 $ do
    logRef <- newIORef []
    let rec name = atomicModifyIORef' logRef (\xs -> (name : xs, ()))
        apex = op "apex" nodeps $ \x -> x{ref = mkRef "leaf" ("apex" :: Text), up = rec "apex"}
        left = op "left" (deps [apex]) $ \x -> x{ref = mkRef "mid" ("left" :: Text), up = rec "left"}
        right = op "right" (deps [apex]) $ \x -> x{ref = mkRef "mid" ("right" :: Text), up = rec "right"}
        root = op "root" (deps [left, right]) $ \x -> x{ref = mkRef "root" (), up = rec "root"}
    (reports, _) <- runUp root
    order <- readIORef logRef
    assertEqual "apex applied once" 1 (length (filter (== "apex") order))
    assertEqual "four nodes, four Evals" 4 (length [() | Eval _ <- reports])

failureBlocksDependants :: IO ()
failureBlocksDependants = within 10 $ do
    logRef <- newIORef []
    let rec name = atomicModifyIORef' logRef (\xs -> (name : xs, ()))
        a = op "a" nodeps $ \x -> x{ref = mkRef "mid" ("a" :: Text), up = rec "a" >> ioError (userError "boom")}
        b = op "b" nodeps $ \x -> x{ref = mkRef "mid" ("b" :: Text), up = rec "b"}
        root = op "root" (deps [a, b]) $ \x -> x{ref = mkRef "root" (), up = rec "root"}
    (reports, ok) <- runUp root
    order <- readIORef logRef
    assertBool "the run reports failure" (not ok)
    assertBool "an unrelated sibling still ran" ("b" `elem` order)
    assertBool "the blocked dependant did not" ("root" `notElem` order)
    assertEqual "and is reported Blocked" ["root"] [act.shorthand | Blocked act <- reports]

{- | Two independent nodes, each of which will not finish until the /other/
has started. Under a sequential driver this deadlocks; under a concurrent one
it completes, which is the assertion. No sleeps and no timing: the overlap is
what makes it terminate at all.
-}
trulyConcurrent :: IO ()
trulyConcurrent = within 10 $ do
    aStarted <- newEmptyMVar
    bStarted <- newEmptyMVar
    let a = op "a" nodeps $ \x -> x{ref = mkRef "mid" ("a" :: Text), up = putMVar aStarted () >> readMVar bStarted}
        b = op "b" nodeps $ \x -> x{ref = mkRef "mid" ("b" :: Text), up = putMVar bStarted () >> readMVar aStarted}
        root = op "root" (deps [a, b]) $ \x -> x{ref = mkRef "root" ()}
    (_, ok) <- runUp root
    assertBool "both nodes were in flight at once" ok

{- | The mirror of 'trulyConcurrent': the same two nodes, each unable to
finish until the /other/ has started, but under a 'Concurrency.ConcurrencyLimit'
of 1. With no limit this graph completes ('trulyConcurrent' above); with the
limit it provably cannot, since whichever node acquires the sole slot then
blocks forever waiting on the other, which can never acquire a slot to run
and signal back. A short 'timeout' standing in for "never" is the only way to
observe a real deadlock rather than a slow success, and is deterministic
here: the run either completes almost immediately (the limit did nothing) or
hangs until the deadline (it serialised the two nodes), never something in
between.
-}
limitSerialisesNodes :: IO ()
limitSerialisesNodes = do
    limit <- Concurrency.newConcurrencyLimit 1
    aStarted <- newEmptyMVar
    bStarted <- newEmptyMVar
    let a = op "a" nodeps $ \x -> x{ref = mkRef "mid" ("a" :: Text), up = putMVar aStarted () >> readMVar bStarted}
        b = op "b" nodeps $ \x -> x{ref = mkRef "mid" ("b" :: Text), up = putMVar bStarted () >> readMVar aStarted}
        root = op "root" (deps [a, b]) $ \x -> x{ref = mkRef "root" ()}
    result <- timeout 500000 (runUpLimited (Just limit) root)
    assertBool "each node needs the other to finish, but only one may ever hold the slot" (isNothing result)

{- | The limit must not introduce a deadlock of its own on a graph with real
dependency edges: a node's slot is released before its dependants even
attempt to acquire one (see "Salmon.Actions.Concurrent"'s module header), so
a limit of 1 should still let a whole DAG converge, one node at a time.
-}
limitDoesNotDeadlockOrdinaryGraph :: IO ()
limitDoesNotDeadlockOrdinaryGraph = within 10 $ do
    limit <- Concurrency.newConcurrencyLimit 1
    logRef <- newIORef []
    let rec name = atomicModifyIORef' logRef (\xs -> (name : xs, ()))
        shared = op "shared" nodeps $ \x -> x{ref = mkRef "leaf" ("shared" :: Text), up = rec "shared"}
        a = op "a" (deps [shared]) $ \x -> x{ref = mkRef "mid" ("a" :: Text), up = rec "a"}
        b = op "b" (deps [shared]) $ \x -> x{ref = mkRef "mid" ("b" :: Text), up = rec "b"}
        root = op "root" (deps [a, b]) $ \x -> x{ref = mkRef "root" (), up = rec "root"}
    (_, ok) <- runUpLimited (Just limit) root
    order <- reverse <$> readIORef logRef
    assertBool "clean, despite the limit" ok
    assertEqual "each node still applied exactly once" (sort ["root", "a", "b", "shared"]) (sort order)

{- | The teardown ordering guarantee, under concurrency: the directory two
files live in must not be removed until both files are, and the two files may
go at the same time.
-}
teardownWaitsForDependants :: IO ()
teardownWaitsForDependants = within 10 $ do
    logRef <- newIORef []
    aStarted <- newEmptyMVar
    bStarted <- newEmptyMVar
    let rec name = atomicModifyIORef' logRef (\xs -> (name : xs, ()))
        shared = op "shared" nodeps $ \x -> x{ref = mkRef "leaf" ("shared" :: Text), down = rec "shared"}
        -- as above: neither finishes until both have started, so this only
        -- terminates if they overlap.
        a = op "a" (deps [shared]) $ \x -> x{ref = mkRef "mid" ("a" :: Text), down = putMVar aStarted () >> readMVar bStarted >> rec "a"}
        b = op "b" (deps [shared]) $ \x -> x{ref = mkRef "mid" ("b" :: Text), down = putMVar bStarted () >> readMVar aStarted >> rec "b"}
        root = op "root" (deps [a, b]) $ \x -> x{ref = mkRef "root" (), down = rec "root"}
    (_, ok) <- runDown root
    order <- reverse <$> readIORef logRef
    assertBool "clean" ok
    assertEqual "the shared node came down last" (Just 3) (elemIndex "shared" order)
    assertEqual "and the root first" (Just 0) (elemIndex "root" order)

{- | A node on a cycle never becomes ready, so a driver that waits for
neighbours would wait forever rather than finishing and noticing. The cycle
has to be found before the walk.
-}
cycleDoesNotHang :: IO ()
cycleDoesNotHang = within 10 $ do
    let leaf name = op name nodeps $ \x -> x{ref = mkRef "cyc" (name :: Text)}
        magma =
            Map.fromList
                [ (act.extension.ref, act)
                | o <- [leaf "a", leaf "b"]
                , Just act <- [opAct o]
                ]
        looped = Set.fromList [(mkRef "cyc" ("a" :: Text), mkRef "cyc" ("b" :: Text)), (mkRef "cyc" ("b" :: Text), mkRef "cyc" ("a" :: Text))]
    (r, readBack) <- capture
    ok <- Concurrent.upDagConcurrent alwaysRequired r Concurrent.noMailboxes Nothing (Dag.fromMagma magma looped)
    reports <- readBack
    assertBool "reported as a failure rather than hanging" (not ok)
    assertEqual "both nodes named" 2 (length [() | Blocked _ <- reports])
    assertEqual "and neither evaluated" 0 (length [() | Eval _ <- reports])

-------------------------------------------------------------------------------

-- | A node whose check says it is already satisfied, so nothing runs unless
-- an operator says otherwise.
satisfied :: Text -> IO () -> Op
satisfied name action =
    op "target" nodeps $ \x ->
        x{ref = mkRef "target" name, check = pure Success, up = action, down = action}

withMailbox :: Op -> [Instruction] -> IO ([Report Extension], Bool)
withMailbox o instructions = do
    box <- Mailbox.newMailbox Mailbox.defaultCapacity
    mapM_ (Mailbox.post box) instructions
    (r, readBack) <- capture
    let dag = dagOf o
    ok <- Concurrent.upDagConcurrent alwaysRequired r (Map.fromList [(rf, box) | rf <- Dag.dagOrder dag]) Nothing dag
    (,) <$> readBack <*> pure ok

mailboxForces :: IO ()
mailboxForces = within 10 $ do
    ran <- newIORef (0 :: Int)
    let o = satisfied "forced" (atomicModifyIORef' ran (\n -> (n + 1, ())))
    (quiet, _) <- withMailbox o []
    assertEqual "with no instruction the satisfied check wins" 1 (length [() | Skip _ <- quiet])
    assertEqual "so nothing ran" 0 =<< readIORef ran

    (forced, _) <- withMailbox o [Force]
    assertEqual "Force overrides it" 1 (length [() | Eval _ <- forced])
    assertEqual "and the instruction is reported" [Force] [i | Instructed _ i <- forced]
    assertEqual "so it ran" 1 =<< readIORef ran

mailboxSatisfies :: IO ()
mailboxSatisfies = within 10 $ do
    ran <- newIORef (0 :: Int)
    let o =
            op "target" nodeps $ \x ->
                x{ref = mkRef "target" ("s" :: Text), up = atomicModifyIORef' ran (\n -> (n + 1, ()))}
    (plain, _) <- withMailbox o []
    assertEqual "a node with no check runs by default" 1 (length [() | Eval _ <- plain])
    (told, _) <- withMailbox o [Satisfy]
    assertEqual "Satisfy stops it" 1 (length [() | Skip _ <- told])
    assertEqual "so it ran only the first time" 1 =<< readIORef ran

{- | An instruction lost silently would make forcing a node unreliable in a
way nobody could see, so the eviction is reported.
-}
mailboxOverflows :: IO ()
mailboxOverflows = within 10 $ do
    box <- Mailbox.newMailbox 2
    results <- mapM (Mailbox.post box) [Recheck, Recheck, Recheck, Force]
    assertEqual "the first two fit, the next two evicted one each" [True, True, False, False] results
    assertEqual "two evictions recorded" 2 =<< Mailbox.dropped box
    held <- atomically (Mailbox.takeAll box)
    assertEqual "the newest survive, oldest first" [Recheck, Force] held

-------------------------------------------------------------------------------
-- names two nodes share

named :: Text -> [Text] -> (Extension -> Extension) -> Op
named name names f = op name nodeps $ \x -> f x{ref = mkRef "exclusive" name, dynamics = [exclusive names]}

over :: [Op] -> Op
over os = op "root" (deps os) $ \x -> x{ref = mkRef "root" ()}

{- | @a@ and @b@ share a name; @c@ shares nothing. The first of the two to get
in stays in until the other has said that it waits and until @c@ has run, so
the pass ends only if the other was kept out and @c@ was not.
-}
sharing :: (Extension -> IO () -> Extension) -> (Op -> IO ([Report Extension], Bool)) -> Text -> IO ()
sharing doing pass name = within 20 $ hearing $ \heard _ -> do
    cRan <- newEmptyMVar
    inside <- newIORef (0 :: Int)
    most <- newIORef (0 :: Int)
    let turn = bracket_ enter leave (heard ("waiting for " <> name) >> readMVar cRan)
        enter = atomicModifyIORef' inside (\n -> (n + 1, n + 1)) >>= \n -> atomicModifyIORef' most (\m -> (max m n, ()))
        leave = atomicModifyIORef' inside (\n -> (n - 1, ()))
        a = named "a" [name] (`doing` turn)
        b = named "b" [name] (`doing` turn)
        c = op "c" nodeps $ \x -> (x `doing` putMVar cRan ()){ref = mkRef "exclusive" ("c" :: Text)}
    (reports, ok) <- pass (over [a, b, c])
    assertBool "clean" ok
    assertEqual "all of them ran" ["a", "b", "c", "root"] (sort [act.shorthand | Done act <- reports])
    assertEqual "one at a time" 1 =<< readIORef most

sharersTakeTurns :: IO ()
sharersTakeTurns = sharing (\x act -> x{up = act}) runUp "conc-up"

sharersTakeTurnsDown :: IO ()
sharersTakeTurnsDown = sharing (\x act -> x{down = act}) runDown "conc-down"

{- | Two places. One is with whichever of @a@ and @b@ is in; the other is
needed by @before@, which ends once the second of them waits for the name. Did
that one wait with a place, there would be none left for @before@.
-}
waitingTakesNoPlace :: IO ()
waitingTakesNoPlace = within 20 $ hearing $ \heard _ -> do
    limit <- Concurrency.newConcurrencyLimit 2
    done <- newEmptyMVar
    let sharer name = named name ["conc-place"] $ \x -> x{up = readMVar done}
        before = op "before" nodeps $ \x -> x{ref = mkRef "exclusive" ("before" :: Text), up = heard "waiting for conc-place"}
        after = op "after" (deps [before]) $ \x -> x{ref = mkRef "exclusive" ("after" :: Text), up = putMVar done ()}
    (_, ok) <- runUpLimited (Just limit) (over [sharer "a", sharer "b", after])
    assertBool "clean" ok

-- | Two declarations of one effect: the second to get in finds it in place.
waitedThenAsked :: IO ()
waitedThenAsked = within 20 $ hearing $ \heard _ -> do
    there <- newIORef False
    let installs name = named name ["conc-fresh"] $ \x ->
            x
                { check = (\t -> if t then Success else Failure "missing") <$> readIORef there
                , up = heard "waiting for conc-fresh" >> atomicModifyIORef' there (const (True, ()))
                }
    (reports, ok) <- runUp (over [installs "a", installs "b"])
    assertBool "clean" ok
    assertEqual "one applied it" 1 (length [() | Eval act <- reports, act.shorthand /= "root"])
    assertEqual "the other had nothing to do" 1 (length [() | Skip _ <- reports])

freeAfterFailure :: IO ()
freeAfterFailure = within 20 $ hearing $ \heard _ -> do
    ran <- newIORef (0 :: Int)
    let failing name = named name ["conc-fail", "conc-fail-" <> name] $ \x ->
            x{up = heard "waiting for conc-fail" >> atomicModifyIORef' ran (\n -> (n + 1, ())) >> ioError (userError "boom")}
    (reports, ok) <- runUp (over [failing "a", failing "b"])
    assertBool "a failure" (not ok)
    assertEqual "both ran, and failed" ["a", "b"] (sort [act.shorthand | Failed act _ <- reports])
    assertEqual "" 2 =<< readIORef ran
    assertFree ["conc-fail", "conc-fail-a", "conc-fail-b"]

-- | One place. @a@ is in, waiting aside: @c@ gets the place, @b@ not the name.
asideKeepsTheName :: IO ()
asideKeepsTheName = within 20 $ hearing $ \heard _ -> do
    limit <- Concurrency.newConcurrencyLimit 1
    cRan <- newEmptyMVar
    let sharer name = named name ["conc-aside"] $ \x -> x{up = aside (heard "waiting for conc-aside" >> readMVar cRan)}
        c = op "c" nodeps $ \x -> x{ref = mkRef "exclusive" ("c" :: Text), up = putMVar cRan ()}
    (_, ok) <- runUpLimited (Just limit) (over [sharer "a", sharer "b", c])
    assertBool "clean" ok

nestedDoesNotWait :: IO ()
nestedDoesNotWait = within 20 $ do
    ran <- newIORef (0 :: Int)
    let inner = named "inner" ["conc-nested"] $ \x -> x{up = atomicModifyIORef' ran (\n -> (n + 1, ()))}
        outer = named "outer" ["conc-nested"] $ \x -> x{up = capture >>= \(r, _) -> void (upDag alwaysRequired r (dagOf inner))}
    (_, ok) <- runUp outer
    assertBool "clean" ok
    assertEqual "the inner node ran" 1 =<< readIORef ran

whatIsSaid :: IO ()
whatIsSaid = within 20 $ hearing $ \_ said -> do
    let names = ["conc-said-1", "conc-said-2"]
    waiting <- newEmptyMVar
    let first = holding (const (pure ())) "first" (Set.fromList names) (readMVar waiting)
        o = named "second" ("conc-said-3" : names) id
    withAsync first $ \f -> do
        atomicallyTaken "conc-said-1"
        withAsync (runUp o) $ \p -> do
            awaitSaid said
            putMVar waiting ()
            Async.wait f
            void (Async.wait p)
    ls <- filter ("conc-said" `Text.isInfixOf`) <$> said
    assertEqual "once, with the names that were taken and who had them" ["waiting for conc-said-1 (first has it), conc-said-2 (first has it)"] ls
  where
    awaitSaid said = do
        ls <- said
        unless (any ("conc-said" `Text.isInfixOf`) ls) (threadDelay 1000 >> awaitSaid said)

-- | Wait until somebody has the name.
atomicallyTaken :: Text -> IO ()
atomicallyTaken name = do
    refused <- newIORef False
    void (timeout 1000 (holding (const (atomicModifyIORef' refused (const (True, ())))) "probe" (Set.singleton name) (pure ())))
    was <- readIORef refused
    unless was (atomicallyTaken name)

howItRenders :: IO ()
howItRenders = do
    let bare = op "x" nodeps $ \x -> x{ref = mkRef "exclusive" ("x" :: Text), help = "h", notes = ["n"]}
        with names = op "x" nodeps $ \x -> x{ref = mkRef "exclusive" ("x" :: Text), help = "h", notes = ["n"], dynamics = [exclusive names]}
        shown o = Dag.representative <$> opAct o
        conflicts o = length (Dag.dagConflicts (dagOf o))
    assertEqual "nothing is added" (Just (Dag.Representative "x" "h" ["n"] [])) (shown bare)
    assertEqual "the names, sorted" (Just (Dag.Representative "x" "h" ["n"] ["Exclusive (fromList [\"a\",\"b\"])"])) (shown (with ["b", "a"]))
    assertEqual "a declaration that loses its name to another is reported" 1 (conflicts (over [with ["a"], bare]))
    assertEqual "the same names are the same node" 0 (conflicts (over [with ["a", "b"], with ["b", "a"]]))

-- | Fails if any of the names is still taken.
assertFree :: [Text] -> IO ()
assertFree names = do
    got <- timeout 5000000 (holding (const (pure ())) "the test" (Set.fromList names) (pure ()))
    assertBool ("free again: " <> show names) (isJust got)

-------------------------------------------------------------------------------

-- | A graph, what each node needs and whether it fails (both by node number,
-- repeated), and how the pass is run.
data Case = Case
    { caseShape :: Fixture.Shape
    , caseSize :: Int
    , caseSeed :: Fixture.Seed
    , caseNames :: [[Text]]
    , caseFails :: [Bool]
    , caseLimit :: Maybe Int
    , caseDown :: Bool
    }
    deriving (Show)

caseVocabulary :: [Text]
caseVocabulary = ["conc-prop-a", "conc-prop-b", "conc-prop-c"]

instance Arbitrary Case where
    arbitrary =
        Case
            <$> elements [Fixture.Fan, Fixture.Chain, Fixture.Tree 3, Fixture.Diamonds 4, Fixture.Layered 5 2, Fixture.RandomLayered 6 2]
            <*> choose (1, 40)
            <*> arbitrary
            <*> resize 12 (listOf1 (sublistOf caseVocabulary))
            <*> resize 12 (listOf1 (frequency [(8, pure False), (1, pure True)]))
            <*> elements [Nothing, Just 1, Just 2, Just 3]
            <*> arbitrary
    shrink c =
        [c{caseSize = n} | n <- shrink c.caseSize, n > 0]
            <> [c{caseNames = ns} | ns <- shrinkOne c.caseNames]
            <> [c{caseFails = [False]} | or c.caseFails]
            <> [c{caseLimit = Nothing} | isJust c.caseLimit]
      where
        shrinkOne xs = [take n xs | n <- [1 .. length xs - 1]]

-- | Run the pass, with this for every node's action.
runCase :: Case -> (Int -> [Text]) -> (Int -> IO ()) -> IO ([Report Extension], Bool)
runCase c names action = do
    (r, readBack) <- capture
    limit <- traverse Concurrency.newConcurrencyLimit c.caseLimit
    let fixture = Fixture.dagOf (Fixture.generateWith Fixture.defaultOptions{Fixture.optDynamics = \i -> [exclusive (names i) | not (null (names i))]} c.caseShape c.caseSize c.caseSeed)
        doing act = let i = numberOf act in act{extension = act.extension{up = action i, down = action i}}
        dag = fixture{Dag.dagNodes = Map.map doing (Dag.dagNodes fixture)}
        pass = if c.caseDown then Concurrent.downDagConcurrent else Concurrent.upDagConcurrent
    ok <- pass alwaysRequired r Concurrent.noMailboxes limit dag
    (,) <$> readBack <*> pure ok

numberOf :: Act Extension -> Int
numberOf act = read (Text.unpack (Text.drop 1 act.shorthand))

byNumber :: [a] -> Int -> a
byNumber xs i = xs !! (i `mod` length xs)

propOneHolder :: Case -> Property
propOneHolder c = ioProperty $ within 60 $ do
    inside <- newTVarIO (Set.empty :: Set.Set Text)
    clashes <- newTVarIO ([] :: [Int])
    let names = byNumber c.caseNames
        act i = do
            let mine = Set.fromList (names i)
            atomically $ do
                now <- readTVar inside
                unless (Set.disjoint now mine) (readTVar clashes >>= writeTVar clashes . (i :))
                writeTVar inside (Set.union now mine)
            replicateM_ 5 yield
            atomically (readTVar inside >>= writeTVar inside . (`Set.difference` mine))
            fails i
        fails i = when (byNumber c.caseFails i) (ioError (userError "boom"))
    with <- outcome <$> runCase c names act
    without <- outcome <$> runCase c (const []) fails
    clashed <- readTVarIO clashes
    pure (conjoin [counterexample "in at once" (clashed === []), with === without])
  where
    outcome (reports, ok) =
        ( ok
        , sort [numberOf a | Done a <- reports]
        , sort [numberOf a | Failed a _ <- reports]
        , sort [numberOf a | Blocked a <- reports]
        )

{- | A fan of groups, each with a name of its own, some with several nodes. The
first of each group to get in stays until one of every group is.
-}
propUnrelatedOverlap :: Property
propUnrelatedOverlap = forAll groups $ \sizes -> ioProperty $ within 60 $ do
    arrived <- newTVarIO (Set.empty :: Set.Set Int)
    let name g = "conc-group-" <> Text.pack (show (g :: Int))
        members = [(g, k) | (g, n) <- zip [0 ..] sizes, k <- [1 .. n]]
        node (g, k) = named (name g <> "/" <> Text.pack (show (k :: Int))) [name g] $ \x -> x{up = meet g}
        meet g = do
            atomically (readTVar arrived >>= writeTVar arrived . Set.insert g)
            atomically (readTVar arrived >>= \s -> if Set.size s == length sizes then pure () else retry)
    (_, ok) <- runUp (over (map node members))
    pure (ok === True)
  where
    groups :: Gen [Int]
    groups = resize 8 (listOf1 (choose (1, 4)))

-- | The pass is cancelled while the n-th action to start is in, and stays in.
propFreeAfterCancel :: Case -> Property
propFreeAfterCancel c = forAll (choose (1, 20)) $ \nth -> ioProperty $ within 60 $ do
    started <- newIORef (0 :: Int)
    reached <- newEmptyMVar
    let act _ = do
            n <- atomicModifyIORef' started (\k -> (k + 1, k + 1))
            when (n == nth) (putMVar reached () >> forever (threadDelay 1000000))
    withAsync (runCase c (byNumber c.caseNames) act) $ \pass -> do
        -- a graph with fewer nodes than that just ends
        withAsync (waitCatch pass >> void (tryPutMVar reached ())) $ \_ -> takeMVar reached
        Async.cancel pass
    free <- timeout 5000000 (holding (const (pure ())) "the test" (Set.fromList caseVocabulary) (pure ()))
    pure (isJust free === True)

propNamesDeclared :: Property
propNamesDeclared = forAll (resize 4 (listOf1 (sublistOf caseVocabulary))) $ \declared ->
    let o = op "x" nodeps $ \x -> x{dynamics = map exclusive declared}
     in fmap (\act -> exclusiveNames act.extension) (opAct o) === Just (Set.fromList (concat declared))
