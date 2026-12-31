{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0: the names of "Salmon.Op.Exclusive" while nodes are tended
("Salmon.Actions.Upkeep"). The names in a pass are in "Test.ConcurrentSpec",
those of a batch in "Test.RewriteSpec".

A machine that waits for a name is a machine that does something else than
its work, so most of the cases take the name from outside ('occupying') and
ask what the machine does meanwhile. Nothing here sleeps to see: a case waits
for a report, or for the line the waiting node says.
-}
module Test.ExclusiveSpec (tests) where

import Control.Concurrent (yield)
import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryPutMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, retry, writeTVar)
import Control.Exception (bracket)
import Control.Monad (replicateM_, unless, void, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import System.Exit (ExitCode)
import System.Timeout (timeout)
import Test.QuickCheck (Property, choose, conjoin, counterexample, elements, forAll, frequency, ioProperty, listOf1, resize, sublistOf, withMaxSuccess, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.Concurrent as Concurrent
import Salmon.Actions.UpDown (CheckResult (..), alwaysRequired)
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Actions.Upkeep (DownkeepState (..), Report (..), Standing (..), Supervisor, Tend (..), UpkeepState (..))
import qualified Salmon.Actions.Upkeep as Upkeep
import Salmon.Builtin.Extension (Extension, Op, check, deps, down, dynamics, evalDeps, help, managed, nodeps, notes, op, ref, up)
import Salmon.Builtin.Guarded (Guarding (..), Precondition (..), defaultGuarding, guarded)
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Exclusive (exclusive, holding)
import Salmon.Op.Mailbox (Instruction (..))
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Status (Direction (..), Status (..))
import Salmon.Op.Supervision (Supervision (..), defaultSupervision, millis, supervised)
import qualified Salmon.Op.Window as Window
import Salmon.Reporter (ReporterM (..), silent)
import Test.Harness (hearing)
import qualified Test.GraphFixture as Fixture

tests :: TestTree
tests =
    testGroup
        "Salmon.Op.Exclusive, tended nodes"
        [ testCase "two nodes that share a name are brought up one at a time, an unrelated one beside them" takeTurns
        , testCase "a pass and a tended node share the names" passAndTending
        , testCase "stopping does not wait for a name, and takes none" stopEndsTheWait
        , testCase "Satisfy ends the wait without acting" satisfyEndsTheWait
        , testCase "a Force is remembered through what is said during the wait" forceIsKept
        , testCase "Pause during the wait holds the node still until Resume" pauseDuringTheWait
        , testCase "a window that closed during the wait holds the node, and Force goes ahead" windowIsAskedAgain
        , testCase "a node at rest is checked whoever has its name" checksDoNotWait
        , testCase "a node coming down waits for its name" downWaits
        , testCase "a re-apply waits for its name" reapplyWaits
        , testCase "a node that waits is not silent to its watchdog" waitingIsActivity
        , testCase "a node that is a running process does not keep its name" managedKeepsNoName
        , testCase "two guarded operations holding each other still, with one name, both run" guardedPair
        , testProperty "one holder a name, everything comes up, and stopping leaves every name free" propTended
        ]

-------------------------------------------------------------------------------

type Trace = TVar [Report Extension]

within :: IO a -> IO a
within act = timeout 30000000 act >>= maybe (fail "timed out") pure

await :: Trace -> ([Report Extension] -> Bool) -> IO ()
await trace p = atomically (readTVar trace >>= \rs -> unless (p rs) retry)

supervisingUnder :: Window.Windows -> Tend -> [Op] -> (Supervisor Extension -> Trace -> IO a) -> IO a
supervisingUnder windows tend os body = do
    trace <- newTVarIO []
    let r = ReporterM $ \rep -> atomically (modifyTVar' trace (rep :))
        root = refOf "root"
        dag = dagOf (op "root" (deps os) $ \x -> x{ref = root})
        stop sup = Upkeep.stopUpkeep sup >>= void . Upkeep.releaseKept r (const False)
    bracket (Upkeep.startUpkeepWith windows r Upkeep.noKept (\rf -> if rf == root then Nothing else Just tend) dag) stop (`body` trace)

supervising :: Tend -> [Op] -> (Supervisor Extension -> Trace -> IO a) -> IO a
supervising = supervisingUnder Window.noWindows

bringUp, bringDown, resting :: Tend
bringUp = Tend TurnUp Unsettled
bringDown = Tend TurnDown Unsettled
resting = Tend TurnUp Settled

dagOf :: Op -> Dag.Dag Extension
dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps

refOf :: Text -> Ref
refOf = mkRef "exclusive-tended"

-- | A node that needs these names.
named :: Text -> [Text] -> (Extension -> Extension) -> Op
named name names f = op name nodeps $ \x -> f x{ref = refOf name, dynamics = [exclusive names]}

{- | Have the names, as somebody else, until the action handed to the body is
run (or the body is over).
-}
occupying :: [Text] -> (IO () -> IO a) -> IO a
occupying names body = do
    inside <- newEmptyMVar
    go <- newEmptyMVar
    withAsync (holding (const (pure ())) "somebody else" (Set.fromList names) (putMVar inside () >> takeMVar go)) $ \h -> do
        takeMVar inside
        body (tryPutMVar go () >> wait h)

isFree :: [Text] -> IO Bool
isFree names = isJust <$> timeout 5000000 (holding (const (pure ())) "the test" (Set.fromList names) (pure ()))

counter :: IO (IORef Int, IO ())
counter = do
    v <- newIORef 0
    pure (v, atomicModifyIORef' v (\n -> (n + 1, ())))

tell :: Supervisor Extension -> Text -> Instruction -> IO ()
tell sup name = void . Upkeep.instruct sup (refOf name)

dones, ups, downs, looks :: Text -> [Report Extension] -> Int
dones name rs = length [() | Acted (UpDown.Done a) <- rs, a.shorthand == name]
ups name rs = length [() | Upkeep a Up <- rs, a.shorthand == name]
downs name rs = length [() | Downkeep a Down <- rs, a.shorthand == name]
looks name rs = length [() | NextLook a _ _ <- rs, a.shorthand == name]

heardBy :: Text -> Instruction -> [Report Extension] -> Bool
heardBy name i rs = not (null [() | Acted (UpDown.Instructed a j) <- rs, a.shorthand == name, i == j])

-------------------------------------------------------------------------------

takeTurns :: IO ()
takeTurns = within $ hearing $ \heard _ -> do
    cRan <- newEmptyMVar
    inside <- newIORef (0 :: Int)
    most <- newIORef (0 :: Int)
    let turn = do
            n <- atomicModifyIORef' inside (\k -> (k + 1, k + 1))
            atomicModifyIORef' most (\m -> (max m n, ()))
            heard "waiting for tend-turns"
            takeMVar cRan
            putMVar cRan ()
            atomicModifyIORef' inside (\k -> (k - 1, ()))
        sharer name = named name ["tend-turns"] $ \x -> x{up = turn}
        c = named "c" ["tend-turns-other"] $ \x -> x{up = putMVar cRan ()}
    supervising bringUp [sharer "a", sharer "b", c] $ \_ trace ->
        await trace (\rs -> all (\n -> dones n rs == 1) ["a", "b", "c"])
    assertEqual "one at a time" 1 =<< readIORef most

-- | The tended node is in, and stays until the pass has said that it waits.
passAndTending :: IO ()
passAndTending = within $ hearing $ \heard _ -> do
    isIn <- newEmptyMVar
    let tended = named "tended" ["tend-pass"] $ \x -> x{up = putMVar isIn () >> heard "waiting for tend-pass (tended has it)"}
        passed = named "passed" ["tend-pass"] id
    supervising bringUp [tended] $ \_ trace -> do
        takeMVar isIn
        ok <- Concurrent.upDagConcurrent alwaysRequired silent Concurrent.noMailboxes Nothing (dagOf passed)
        assertBool "the pass went on once the name was free" ok
        await trace (\rs -> dones "tended" rs == 1)

stopEndsTheWait :: IO ()
stopEndsTheWait = within $ hearing $ \heard _ -> do
    (ran, bump) <- counter
    occupying ["tend-stop"] $ \release -> do
        supervising bringUp [named "n" ["tend-stop"] $ \x -> x{up = bump}] $ \_ _ ->
            heard "waiting for tend-stop"
        -- here the supervisor has stopped, and the name is still taken
        release
    assertEqual "it never acted" 0 =<< readIORef ran
    assertBool "and the name is free" =<< isFree ["tend-stop"]

satisfyEndsTheWait :: IO ()
satisfyEndsTheWait = within $ hearing $ \heard _ -> do
    (ran, bump) <- counter
    occupying ["tend-satisfy"] $ \_ ->
        supervising bringUp [named "n" ["tend-satisfy"] $ \x -> x{up = bump}] $ \sup trace -> do
            heard "waiting for tend-satisfy"
            tell sup "n" Satisfy
            await trace (\rs -> ups "n" rs == 1)
    assertEqual "it never acted" 0 =<< readIORef ran

-- | The check is satisfied, so only the 'Force' makes the node act.
forceIsKept :: IO ()
forceIsKept = within $ hearing $ \heard _ -> do
    (ran, bump) <- counter
    occupying ["tend-force"] $ \release ->
        supervising resting [named "n" ["tend-force"] $ \x -> x{check = pure Success, up = bump}] $ \sup trace -> do
            tell sup "n" Force
            heard "waiting for tend-force"
            tell sup "n" Recheck
            await trace (heardBy "n" Recheck)
            assertEqual "not while the name is taken" 0 =<< readIORef ran
            release
            await trace (\rs -> dones "n" rs == 1)
    assertEqual "forced" 1 =<< readIORef ran

pauseDuringTheWait :: IO ()
pauseDuringTheWait = within $ hearing $ \heard _ -> do
    (ran, bump) <- counter
    occupying ["tend-pause"] $ \release ->
        supervising bringUp [named "n" ["tend-pause"] $ \x -> x{up = bump}] $ \sup trace -> do
            heard "waiting for tend-pause"
            tell sup "n" Pause
            await trace (\rs -> not (null [() | Paused _ <- rs]))
            release
            assertBool "the name goes to others meanwhile" =<< isFree ["tend-pause"]
            assertEqual "standing still" 0 =<< readIORef ran
            tell sup "n" Resume
            await trace (\rs -> dones "n" rs == 1)

windowIsAskedAgain :: IO ()
windowIsAskedAgain = within $ hearing $ \heard _ -> do
    (ran, bump) <- counter
    clock <- newIORef (at 2)
    let windows =
            Window.Windows
                { Window.windowsSpans = either (error . Text.unpack) pure (Window.parseWindow "01:00-03:00@UTC")
                , Window.windowsClock = readIORef clock
                , Window.windowsRecheck = millis 60000
                }
        restart = named "n" ["tend-window"] $ \x -> Window.disruptive x{up = bump, dynamics = [exclusive ["tend-window"]]}
    supervisingUnder windows bringUp [restart] $ \sup trace -> do
        -- 'occupying' is inside: the node may have run before, once
        await trace (\rs -> dones "n" rs == 1)
        occupying ["tend-window"] $ \release -> do
            writeIORef clock (at 2)
            tell sup "n" Force
            heard "waiting for tend-window"
            writeIORef clock (at 4)
            release
            await trace (\rs -> dones "n" rs == 2)
    assertEqual "a Force goes ahead" 2 =<< readIORef ran
    writeIORef clock (at 2)
    occupying ["tend-window-2"] $ \release ->
        supervisingUnder windows bringUp [named "m" ["tend-window-2"] $ \x -> Window.disruptive x{up = bump, dynamics = [exclusive ["tend-window-2"]]}] $ \_ trace -> do
            heard "waiting for tend-window-2"
            writeIORef clock (at 4)
            release
            await trace (\rs -> not (null [() | Held _ _ <- rs]))
            assertBool "a held node has no name" =<< isFree ["tend-window-2"]
    assertEqual "held, not run" 2 =<< readIORef ran
  where
    at h = UTCTime (fromGregorian 2026 10 17) (secondsToDiffTime (h * 3600))

checksDoNotWait :: IO ()
checksDoNotWait = within $ do
    (asked, bump) <- counter
    occupying ["tend-check"] $ \_ ->
        supervising resting [named "n" ["tend-check"] $ \x -> x{check = Success <$ bump}] $ \sup trace -> do
            tell sup "n" Recheck
            await trace (\rs -> looks "n" rs >= 2)
    n <- readIORef asked
    assertBool "asked" (n >= 1)

downWaits :: IO ()
downWaits = within $ hearing $ \heard _ -> do
    (ran, bump) <- counter
    occupying ["tend-down"] $ \release ->
        supervising bringDown [named "n" ["tend-down"] $ \x -> x{down = bump}] $ \_ trace -> do
            heard "waiting for tend-down"
            assertEqual "not while the name is taken" 0 =<< readIORef ran
            release
            await trace (\rs -> downs "n" rs == 1)
    assertEqual "" 1 =<< readIORef ran

reapplyWaits :: IO ()
reapplyWaits = within $ hearing $ \heard _ -> do
    (ran, bump) <- counter
    occupying ["tend-reapply"] $ \release ->
        supervising
            resting
            [named "n" ["tend-reapply"] $ \x -> x{up = bump, dynamics = [exclusive ["tend-reapply"], supervised defaultSupervision{supReapply = True}]}]
            $ \_ trace -> do
                heard "waiting for tend-reapply"
                assertEqual "not while the name is taken" 0 =<< readIORef ran
                release
                await trace (\rs -> dones "n" rs >= 1)

waitingIsActivity :: IO ()
waitingIsActivity = within $ hearing $ \heard _ ->
    occupying ["tend-watchdog"] $ \_ ->
        supervising
            bringUp
            [named "n" ["tend-watchdog"] $ \x -> x{dynamics = [exclusive ["tend-watchdog"], supervised defaultSupervision{supWatchdog = Just (millis 400)}]}]
            $ \sup _ -> do
                heard "waiting for tend-watchdog"
                case Map.lookup (refOf "n") (Upkeep.supervisorStatuses sup) of
                    Nothing -> fail "no machine"
                    Just var -> replicateM_ 2 $ do
                        before <- statusLastActive <$> readTVarIO var
                        atomically (readTVar var >>= \st -> unless (statusLastActive st > before) retry)

managedKeepsNoName :: IO ()
managedKeepsNoName = within $ do
    let process = named "process" ["tend-managed"] $ \x -> x{managed = Just Fixture.holdUntilCancelled}
    supervising bringUp [process] $ \_ trace -> do
        await trace (\rs -> ups "process" rs == 1)
        assertBool "free while it runs" =<< isFree ["tend-managed"]

guardedPair :: IO ()
guardedPair = within $ do
    inside <- newIORef (0 :: Int)
    most <- newIORef (0 :: Int)
    a <- operation inside most "a" "b"
    b <- operation inside most "b" "a"
    supervising bringUp [a, b] $ \_ trace -> await trace (\rs -> dones "a" rs >= 1 && dones "b" rs >= 1)
    assertEqual "one at a time" 1 =<< readIORef most
  where
    operation inside most name other = do
        done <- newIORef False
        let act = do
                n <- atomicModifyIORef' inside (\k -> (k + 1, k + 1))
                atomicModifyIORef' most (\m -> (max m n, ()))
                replicateM_ 50 yield
                atomicModifyIORef' inside (\k -> (k - 1, ()))
                writeIORef done True
        pure $ named name ["tend-guarded"] $ \x ->
            guarded
                defaultGuarding{guardingHolds = [refOf other]}
                (pure Met)
                x{check = (\d -> if d then Success else Failure "not done") <$> readIORef done, up = act}

-------------------------------------------------------------------------------

{- | A few nodes, some of which fail the first time, tended until so many have
come up; then the supervisor is stopped, in the middle of what it does.
-}
propTended :: Property
propTended = withMaxSuccess 30 $
    forAll (resize 8 (listOf1 ((,) <$> sublistOf vocabulary <*> frequency [(6, pure False), (1, pure True)]))) $ \nodes ->
        forAll (elements [length nodes, length nodes `div` 2]) $ \enough ->
            forAll (choose (1, 5)) $ \steps -> ioProperty $ within $ do
                inside <- newTVarIO (Set.empty :: Set.Set Text)
                clashes <- newTVarIO ([] :: [Int])
                failing <- newTVarIO (Set.fromList [i | (i, (_, True)) <- zip [0 ..] nodes])
                let act i names = do
                        let mine = Set.fromList names
                        atomically $ do
                            now <- readTVar inside
                            unless (Set.disjoint now mine) (modifyTVar' clashes (i :))
                            writeTVar inside (Set.union now mine)
                        replicateM_ steps yield
                        bad <- atomically $ do
                            modifyTVar' inside (`Set.difference` mine)
                            was <- Set.member i <$> readTVar failing
                            modifyTVar' failing (Set.delete i)
                            pure was
                        when bad (ioError (userError "the first time"))
                    one (i, (names, _)) = named ("n" <> Text.pack (show (i :: Int))) names $ \x -> x{up = act i names}
                supervising bringUp (map one (zip [0 ..] nodes)) $ \_ trace ->
                    await trace (\rs -> length [() | Acted (UpDown.Done _) <- rs] >= enough)
                clashed <- readTVarIO clashes
                free <- isFree vocabulary
                pure (conjoin [counterexample "in at once" (clashed === []), counterexample "free again" free])
  where
    vocabulary = ["tend-prop-a", "tend-prop-b", "tend-prop-c"]
