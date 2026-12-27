{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for one reload a pass and for containers watched together:
"Salmon.Op.Gather" (what like nodes are done first), "Salmon.Op.Aside" (a
wait that holds nobody up), "Salmon.Builtin.Together" (one question for many)
and what "Salmon.Builtin.Nodes.Systemd" makes of them.

The graphs of the properties are random, and run by the three ways a pass has
of walking: one node at a time, all at once, and two at a time. The systemd of
'reloadTests' is three maps (what the files say, what the manager read, what
runs), its reload the real 'Systemd.loadingUnit' and its verdict the real
'Systemd.interpretShowNoted'. The real one is in "Test.SystemdSpec" and
"Test.QuadletUserSpec".
-}
module Test.GatherSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel, forConcurrently, wait, waitCatch)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Exception (throwIO)
import Control.Monad (forM, forM_, unless, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (elemIndex, nub, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Clock (getMonotonicTimeNSec)
import System.Timeout (timeout)
import Test.QuickCheck hiding (Failure, Success)
import Test.QuickCheck.Monadic (assert, monadicIO, monitor, run)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.Concurrent as Concurrent
import Salmon.Actions.UpDown (CheckResult (..), Report (..), alwaysRequired, upDag)
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.Systemd.Job as Job
import Salmon.Builtin.Together (askTogether, newTogether)
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Aside (aside)
import qualified Salmon.Op.Concurrency as Concurrency
import Salmon.Op.Dag (Dag (..), Gathering (..))
import qualified Salmon.Op.Dag as Dag
import qualified Salmon.Op.Gather as Gather
import Salmon.Op.PassHint (PassHint (..), passHintsOf, withPassHint)
import Salmon.Op.Ref (Ref, mkRef)
import qualified Salmon.Op.Rewrite as Rewrite
import Salmon.Reporter (silent)
import Test.Harness (capture)

tests :: TestTree
tests =
    testGroup
        "one reload a pass, and containers watched together"
        [ testGroup "Salmon.Op.Gather" gatherTests
        , testGroup "Salmon.Op.Aside" asideTests
        , testGroup "Salmon.Builtin.Together" togetherTests
        , testGroup "Salmon.Builtin.Nodes.Systemd, a pass over its units" reloadTests
        , testGroup "what systemctl says" shownTests
        ]

-------------------------------------------------------------------------------
-- random graphs

data N = N
    { nId :: Int
    , nDeps :: [Int]
    , nHints :: [PassHint]
    , nFails :: Bool
    }
    deriving (Show)

newtype G = G [N] deriving (Show)

instance Arbitrary G where
    arbitrary = do
        n <- choose (1, 14)
        G <$> forM [0 .. n - 1] (\i -> N i <$> below i <*> hints <*> frequency [(6, pure False), (1, pure True)])
      where
        below 0 = pure []
        below i = do
            k <- choose (0, 3)
            nub <$> vectorOf k (choose (0, i - 1))
        hints = frequency [(2, pure []), (3, (\x -> [Prepares x]) <$> name), (3, (\x -> [Uses x]) <$> name), (1, pure [StandsAside])]
        name = elements ["a", "b"]
    shrink (G ns) =
        [G (drop' (nId x)) | x <- ns]
            <> [G [if nId y == nId x then x{nFails = False} else y | y <- ns] | x <- ns, nFails x]
      where
        drop' i = [y{nDeps = filter (/= i) (nDeps y)} | y <- ns, nId y /= i]

refOfN :: Int -> Ref
refOfN = mkRef "n"

graphOf :: (N -> IO ()) -> G -> Op
graphOf act (G ns) = op "root" (deps (Map.elems built)) $ \x -> x{ref = mkRef "root" ()}
  where
    built = Map.fromList [(nId n, one n) | n <- ns]
    one n = op (Text.pack (show (nId n))) (deps (mapMaybe (`Map.lookup` built) (nDeps n))) $ \x ->
        x{ref = refOfN (nId n), dynamics = foldr withPassHint [] (nHints n), up = act n}

folded, gathered :: Op -> Dag Extension
folded = Dag.foldDag Dag.sameRepresentative . evalDeps
gathered o = let dag = folded o in Rewrite.computedDag (Rewrite.rewrite [Gather.gather] (Rewrite.wholeGraph dag) dag)

data Walk = OneByOne | AllAtOnce | TwoAtATime
    deriving (Show, Eq, Enum, Bounded)

walking :: Walk -> Dag Extension -> IO ([Report Extension], Bool)
walking w dag = do
    (r, readBack) <- capture
    ok <- case w of
        OneByOne -> upDag alwaysRequired r dag
        AllAtOnce -> Concurrent.upDagConcurrent alwaysRequired r Concurrent.noMailboxes Nothing dag
        TwoAtATime -> do
            limit <- Concurrency.newConcurrencyLimit 2
            Concurrent.upDagConcurrent alwaysRequired r Concurrent.noMailboxes (Just limit) dag
    reports <- readBack
    pure (reports, ok)

data Event = Began Int | Ended Int
    deriving (Show, Eq)

running :: Walk -> (Op -> Dag Extension) -> G -> IO ([Event], [Text], [Text], Bool)
running w toDag g = do
    logRef <- newIORef []
    let say e = atomicModifyIORef' logRef (\es -> (e : es, ()))
        act n = do
            say (Began (nId n))
            when (StandsAside `elem` nHints n) (aside (threadDelay 200))
            say (Ended (nId n))
            when (nFails n) (throwIO (userError "boom"))
    (reports, ok) <- walking w (toDag (graphOf act g))
    events <- reverse <$> readIORef logRef
    pure (events, sort [a.shorthand | Failed a _ <- reports], sort [a.shorthand | Blocked a <- reports], ok)

withinTime :: IO a -> IO a
withinTime act = timeout 20000000 act >>= maybe (fail "the pass did not end") pure

gatherTests :: [TestTree]
gatherTests =
    [ testProperty "whatever is prepared settles before anything gathered behind it starts" $ \g -> forAll arbitraryBoundedEnum $ \w -> monadicIO $ do
        (events, _, _, _) <- run (withinTime (running w gathered g))
        monitor (counterexample (show events))
        let at e = elemIndex e events
            byRef = Map.fromList [(refOfN i, i) | let G ns = g, N i _ _ _ <- ns]
            ids = mapMaybe (`Map.lookup` byRef) . Set.toList
        assert $ and [e < b | Gathering f t <- dagGatherings (gathered (graphOf (const (pure ())) g)), i <- ids f, j <- ids t, Just e <- [at (Ended i)], Just b <- [at (Began j)]]
    , testProperty "nothing is lost and nobody more is blocked: the same nodes run, fail and are blocked, with it and without" $ \g -> forAll arbitraryBoundedEnum $ \w -> monadicIO $ do
        (e1, f1, b1, ok1) <- run (withinTime (running w gathered g))
        (e0, f0, b0, ok0) <- run (withinTime (running OneByOne folded g))
        monitor (counterexample (show ((e1, f1, b1, ok1), (e0, f0, b0, ok0))))
        let ran es = sort [i | Began i <- es]
        assert (ran e1 == ran e0 && f1 == f0 && b1 == b0 && ok1 == ok0)
    , testProperty "a node runs once, after what it stands on" $ \g -> forAll arbitraryBoundedEnum $ \w -> monadicIO $ do
        (events, _, _, _) <- run (withinTime (running w gathered g))
        monitor (counterexample (show events))
        let G ns = g
        assert $ and [length (filter (== Began (nId n)) events) <= 1 | n <- ns]
        assert $ and [maybe True (> d) (elemIndex (Began (nId n)) events) | n <- ns, i <- nDeps n, Just d <- [elemIndex (Ended i) events]]
    , testProperty "with the edges, the gatherings make no cycle" $ \g ->
        let dag = gathered (graphOf (const (pure ())) g)
            before = Map.fromListWith (<>) [(t, Set.toList f) | Gathering f ts <- dagGatherings dag, t <- Set.toList ts]
         in Dag.stuck (\d r -> Dag.dependenciesOf d r <> Map.findWithDefault [] r before) dag === Set.empty
    , testProperty "where no edge is in the way, all are gathered at once" $ \(Positive files) (Positive uses) ->
        let g = G ([N i [] [Prepares "a"] False | i <- [0 .. files - 1]] <> [N (files + i) [] [Uses "a"] False | i <- [0 .. uses - 1]])
         in dagGatherings (gathered (graphOf (const (pure ())) g))
                === [Gathering (Set.fromList (map refOfN [0 .. files - 1])) (Set.fromList (map refOfN [files .. files + uses - 1]))]
    , testProperty "it changes nothing but the order: nodes, edges, and which nodes are the same" $ \g ->
        let o = graphOf (const (pure ())) g
            (a, b) = (folded o, gathered o)
         in Dag.dagOrder a === Dag.dagOrder b .&&. Dag.dagEdges a === Dag.dagEdges b
    , testCase "a hint is not part of what a node is" $ do
        let bare = op "x" nodeps $ \x -> x{ref = refOfN 1}
            hinted = amendNode (\x -> x{dynamics = foldr withPassHint x.dynamics [Prepares "a", Uses "a", StandsAside]}) bare
        assertEqual "" (Just True) (Dag.sameRepresentative <$> opAct bare <*> opAct hinted)
    , testCase "only what the pass wants up is gathered" $ do
        let dag = folded (graphOf (const (pure ())) (G [N 0 [] [Prepares "a"] False, N 1 [] [Prepares "a"] False, N 2 [] [Uses "a"] False, N 3 [] [Uses "a"] False]))
            phase = Rewrite.Phase (Set.fromList (map refOfN [0, 2, 3])) (Set.singleton (refOfN 3))
        assertEqual "" [Gathering (Set.singleton (refOfN 0)) (Set.singleton (refOfN 2))] (dagGatherings (Gather.gather phase (Rewrite.Rewritten dag Map.empty)).computedDag)
        assertEqual "nothing wanted, as in a run down" [] (dagGatherings (Gather.gather (Rewrite.Phase Set.empty Set.empty) (Rewrite.Rewritten dag Map.empty)).computedDag)
    , testCase "a batch stands in a gathering for the nodes it collected" $ do
        let dag = gathered (graphOf (const (pure ())) (G [N 0 [] [Prepares "a"] False, N 1 [] [Prepares "a"] False, N 2 [] [Uses "a"] False]))
            batch = op "batch" nodeps $ \x -> x{ref = refOfN 9}
        case opAct batch of
            Nothing -> fail "no act"
            Just act ->
                assertEqual "" [Gathering (Set.singleton (refOfN 9)) (Set.singleton (refOfN 2))] (dagGatherings (Dag.collapseInto (refOfN 9) act (Set.fromList (map refOfN [0, 1])) dag))
    , testCase "every node that writes or uses a unit file says so, a watched container that it stands aside" $ do
        let hintsAt sh o = [passHintsOf a.extension.dynamics | a <- Map.elems (dagNodes (folded o)), a.shorthand == sh]
            files = Systemd.unitFilesOf Systemd.System
            c = Quadlet.container (Podman.ContainerName "c") "img"
            watched = c{Quadlet.containerReady = Just (Quadlet.stillUp 3)}
            j = Job.job "j" ["/bin/true"]
            container = Quadlet.quadletContainer silent ignoreTrack ignoreTrack
        assertEqual "quadlet file" [[Prepares files]] (hintsAt "file-contents" (container c))
        assertEqual "container" [[Uses files]] (hintsAt "podman-quadlet" (container c))
        assertEqual "watched container" [Set.fromList [Uses files, StandsAside]] (map Set.fromList (hintsAt "podman-quadlet" (container watched)))
        assertEqual "container job" [[Uses files]] (hintsAt "podman-quadlet-job" (Quadlet.quadletJob silent ignoreTrack ignoreTrack c))
        assertEqual "service file" [[Prepares files]] (hintsAt "file-contents" (Systemd.systemdService silent ignoreTrack ignoreTrack (config 0)))
        assertEqual "service" [[Uses files]] (hintsAt "systemd-service" (Systemd.systemdService silent ignoreTrack ignoreTrack (config 0)))
        let timed = Job.scheduledJob silent ignoreTrack ignoreTrack j [Job.OnCalendar "daily"]
        assertEqual "job and timer files" [[Prepares files], [Prepares files]] (hintsAt "file-contents" timed)
        assertEqual "job" [[Uses files]] (hintsAt "systemd-job" timed)
        assertEqual "timer" [[Uses files]] (hintsAt "systemd-timer" timed)
    ]

config :: Int -> Systemd.Config
config i =
    Systemd.Config
        Systemd.System
        "/etc/systemd/system"
        ("s" <> Text.pack (show i) <> ".service")
        (Systemd.Unit "d" "network-online.target")
        (Systemd.Service Systemd.Simple "nobody" "nogroup" "0022" (Systemd.Start "/bin/true" []) Systemd.OnFailure Systemd.Process "/" Systemd.noHardening)
        (Systemd.Install "multi-user.target")

-------------------------------------------------------------------------------
-- standing aside

-- | How many actions have a turn now, and the most there ever were.
data Turns = Turns (IORef Int) (IORef Int)

inTurn :: Turns -> IO a -> IO a
inTurn (Turns now most) act = do
    n <- atomicModifyIORef' now (\n -> (n + 1, n + 1))
    atomicModifyIORef' most (\m -> (max m n, ()))
    r <- act
    atomicModifyIORef' now (\k -> (k - 1, ()))
    pure r

-- | An @up@ that works, waits aside for so many milliseconds, then works again.
waiter :: Turns -> Int -> IO () -> IO ()
waiter turns ms after = do
    inTurn turns (threadDelay 1000)
    aside (threadDelay (ms * 1000))
    inTurn turns (threadDelay 1000)
    after

leafNamed :: Text -> IO () -> Op
leafNamed name act = op name nodeps $ \x -> x{ref = mkRef "leaf" name, up = act, dynamics = withPassHint StandsAside []}

seconds :: IO a -> IO (Double, a)
seconds act = do
    t <- getMonotonicTimeNSec
    r <- act
    t' <- getMonotonicTimeNSec
    pure (fromIntegral (t' - t) / 1e9, r)

asideTests :: [TestTree]
asideTests =
    [ testCase "twenty waits of 300 ms, one node at a time: at the same time, and one turn at a time" $ manyWaits (upDag alwaysRequired silent) 1
    , testCase "the same under a limit of one" $ do
        limit <- Concurrency.newConcurrencyLimit 1
        manyWaits (Concurrent.upDagConcurrent alwaysRequired silent Concurrent.noMailboxes (Just limit)) 1
    , testCase "one that fails while it is watched fails as itself: what stands on it is blocked, the others are done" $
        forM_ [minBound .. maxBound] $ \w -> do
            ran <- newIORef []
            let name i = "c" <> Text.pack (show (i :: Int))
                container i = leafNamed (name i) (aside (threadDelay 50000 >> when (i == 2) (throwIO (userError "it died"))))
                user i = op ("user of " <> name i) (deps [container i]) $ \x -> x{ref = mkRef "user" i, up = atomicModifyIORef' ran (\r -> (i : r, ()))}
            (reports, ok) <- withinTime (walking w (folded (op "root" (deps (map user [0 .. 4])) $ \x -> x{ref = mkRef "root" ()})))
            assertBool "" (not ok)
            assertEqual (show w) ["c2"] [a.shorthand | Failed a _ <- reports]
            assertEqual (show w) ["root", "user of c2"] (sort [a.shorthand | Blocked a <- reports])
            assertEqual (show w) [0, 1, 3, 4] . sort =<< readIORef ran
    , testCase "what wraps an up runs after its wait, and a node is done only then" $
        forM_ [minBound .. maxBound] $ \w -> do
            said <- newIORef []
            let say t = atomicModifyIORef' said (\s -> (t : s, ()))
                inner = leafNamed "inner" (aside (threadDelay 20000) >> say ("watched" :: Text))
                wrapped = amendNode (\x -> x{up = x.up >> say "wrapped"}) inner
                next = op "next" (deps [wrapped]) $ \x -> x{ref = mkRef "next" (), up = say "next"}
            _ <- withinTime (walking w (folded next))
            assertEqual (show w) ["next", "wrapped", "watched"] =<< readIORef said
    , testCase "without a driver, or in a second one inside, it is the action" $ do
        assertEqual "" 3 =<< aside (aside (pure (3 :: Int)))
        order <- newIORef []
        let say t = atomicModifyIORef' order (\s -> (t : s, ()))
            inner = folded (leafNamed "inner" (aside (threadDelay 1000) >> say ("inner" :: Text)))
            outer = leafNamed "outer" $ do
                aside (() <$ upDag alwaysRequired silent inner)
                _ <- upDag alwaysRequired silent inner
                aside (pure ())
                say "outer"
        assertBool "" =<< withinTime (upDag alwaysRequired silent (folded outer))
        assertEqual "" ["outer", "inner", "inner"] =<< readIORef order
    , testCase "a wait that is over at once is not missed" $
        forM_ [minBound .. maxBound] $ \w -> do
            let short i = leafNamed (Text.pack (show (i :: Int))) (aside (pure ()) >> aside (pure ()))
            (_, ok) <- withinTime (walking w (folded (op "root" (deps (map short [1 .. 300])) $ \x -> x{ref = mkRef "root" ()})))
            assertBool (show w) ok
    , testCase "a pass that is cancelled ends the waits with it" $
        forM_ [minBound .. maxBound] $ \w -> do
            started <- newEmptyMVar
            finished <- newIORef (0 :: Int)
            let waits = leafNamed "waits" (putMVar started () >> aside (threadDelay 300000) >> atomicModifyIORef' finished (\n -> (n + 1, ())))
            pass <- async (walking w (folded waits))
            takeMVar started
            threadDelay 20000
            withinTime (cancel pass)
            threadDelay 400000
            assertEqual (show w) 0 =<< readIORef finished
    ]
  where
    manyWaits :: (Dag Extension -> IO Bool) -> Int -> IO ()
    manyWaits pass most = do
        turns@(Turns _ peak) <- Turns <$> newIORef 0 <*> newIORef 0
        done <- newIORef (0 :: Int)
        let one i = leafNamed (Text.pack (show (i :: Int))) (waiter turns 300 (atomicModifyIORef' done (\n -> (n + 1, ()))))
        (took, ok) <- seconds (withinTime (pass (folded (op "root" (deps (map one [1 .. 20])) $ \x -> x{ref = mkRef "root" ()}))))
        assertBool "" ok
        assertEqual "all finished" 20 =<< readIORef done
        assertEqual "turns at once" most =<< readIORef peak
        assertBool ("20 waits of 0.3 s took " <> show took <> " s") (took < 3)

-------------------------------------------------------------------------------
-- one question for many

togetherTests :: [TestTree]
togetherTests =
    [ testProperty "everybody gets the answer to their own question" $ \(keys :: [Small Int]) -> monadicIO $ do
        answers <- run $ do
            t <- newTogether
            forConcurrently keys $ \(Small k) -> askTogether t (\ks -> threadDelay 100 >> pure (map (* 2) ks)) k
        assert (answers == [2 * k | Small k <- keys])
    , testCase "those who ask while a question is out are answered by the next one, together" $ do
        t <- newTogether
        asked <- newIORef ([] :: [[Int]])
        out <- newEmptyMVar
        gate <- newEmptyMVar
        let question ks = do
                atomicModifyIORef' asked (\a -> (sort ks : a, ()))
                when (ks == [0]) (putMVar out () >> readMVar gate)
                pure ks
        first <- async (askTogether t question 0)
        takeMVar out
        others <- forM [1 .. 50] (async . askTogether t question)
        threadDelay 100000
        putMVar gate ()
        assertEqual "" [0 .. 50] =<< mapM wait (first : others)
        assertEqual "" [[1 .. 50], [0]] =<< readIORef asked
    , testCase "a question that fails fails for those it was put for, and for nobody after" $ do
        t <- newTogether
        r <- waitCatch =<< async (askTogether t (\_ -> throwIO (userError "no")) (1 :: Int) :: IO Int)
        assertBool "" (either (const True) (const False) r)
        assertEqual "" 2 =<< askTogether t pure 2
        short <- waitCatch =<< async (askTogether t (const (pure [])) 3)
        assertBool "too few answers" (either (const True) (const False) short)
    , testCase "one who is cancelled with the question out leaves the others to one of them" $ do
        t <- newTogether
        out <- newEmptyMVar
        let stuck ks = putMVar out () >> threadDelay 10000000 >> pure ks
        first <- async (askTogether t stuck (1 :: Int))
        takeMVar out
        other <- async (askTogether t pure 2)
        threadDelay 50000
        cancel first
        assertEqual "" (Just 2) =<< timeout 5000000 (wait other)
    ]

-------------------------------------------------------------------------------
-- a systemd of three maps

data S = S
    { sChanged :: Bool
    , sNew :: Bool
    -- ^ not there before this pass
    , sFileStandsOn :: Maybe Int
    -- ^ this service's file waits for that one to run
    , sFileFails, sStartFails :: Bool
    , sReloadedBy :: Bool
    -- ^ something else has systemd reload right after this file is written
    }
    deriving (Show)

newtype Services = Services [S] deriving (Show)

instance Arbitrary Services where
    arbitrary = do
        n <- choose (1, 10)
        Services <$> forM [0 .. n - 1] one
      where
        rarely = frequency [(5, pure False), (1, pure True)]
        one i = S <$> arbitrary <*> rarely <*> (if i == 0 then pure Nothing else frequency [(5, pure Nothing), (1, Just <$> choose (0, i - 1))]) <*> rarely <*> rarely <*> rarely
    shrink (Services ss) =
        [Services (take k ss) | k <- [1 .. length ss - 1]]
            <> [Services [if i == j then calm s else s | (j, s) <- zip [0 ..] ss] | i <- [0 .. length ss - 1], noisy (ss !! i)]
      where
        calm s = s{sFileStandsOn = Nothing, sFileFails = False, sStartFails = False, sReloadedBy = False}
        noisy s = sFileFails s || sStartFails s || sReloadedBy s || sFileStandsOn s /= Nothing

data World = World
    { wFiles, wRead, wRuns :: IORef (Map Int Int)
    -- ^ the version the file has, systemd has read, and runs
    , wInvocation, wNoted :: IORef (Map Int Int)
    , wReloads :: IORef Int
    , wStarts :: IORef [Int]
    , wOldStarts :: IORef [Int]
    -- ^ started from another version than the file's
    }

worldOf :: [S] -> IO World
worldOf ss = World <$> before <*> before <*> before <*> newIORef (Map.fromList [(i, i) | (i, s) <- ix, not (sNew s)]) <*> newIORef Map.empty <*> newIORef 0 <*> newIORef [] <*> newIORef []
  where
    ix = zip [0 ..] ss
    before = newIORef (Map.fromList [(i, 1) | (i, s) <- ix, not (sNew s)])

wantedVersion :: S -> Int
wantedVersion s = if sChanged s || sNew s then 2 else 1

servicesGraph :: World -> Bool -> [S] -> Op
servicesGraph w faulty ss = op "all" (deps (map service ix)) $ \x -> x{ref = mkRef "all" ()}
  where
    ix = zip [0 ..] ss
    at ref_ i = Map.lookup i <$> readIORef ref_
    set ref_ i v = atomicModifyIORef' ref_ (\m -> (Map.insert i v m, ()))
    readAll = readIORef (wFiles w) >>= writeIORef (wRead w)
    name i = Text.pack (show (i :: Int))

    file (i, s) = op ("file " <> name i) (deps [service (j, ss !! j) | Just j <- [sFileStandsOn s]]) $ \x ->
        x
            { ref = mkRef "file" i
            , dynamics = withPassHint (Prepares "units") []
            , check = (\v -> if v == Just (wantedVersion s) then Success else Failure "other bytes") <$> at (wFiles w) i
            , up = do
                when (faulty && sFileFails s) (throwIO (userError "disk full"))
                at (wInvocation w) i >>= mapM_ (set (wNoted w) i)
                set (wFiles w) i (wantedVersion s)
                when (sReloadedBy s) readAll
            }

    service (i, s) = op ("service " <> name i) (deps [file (i, s)]) $ \x ->
        x
            { ref = mkRef "service" i
            , dynamics = withPassHint (Uses "units") []
            , check = do
                (inFile, inManager, runs, invocation) <- (,,,) <$> at (wFiles w) i <*> at (wRead w) i <*> at (wRuns w) i <*> at (wInvocation w) i
                noted <- at (wNoted w) i
                pure $
                    Systemd.interpretShowNoted
                        (Text.pack . show <$> noted)
                        [ "ActiveState=" <> maybe "inactive" (const "active") runs
                        , "UnitFileState=enabled"
                        , "NeedDaemonReload=" <> (if inFile == inManager then "no" else "yes")
                        , "InvocationID=" <> maybe "" (Text.pack . show) invocation
                        ]
            , up = do
                Systemd.loadingUnit Systemd.User ((==) <$> at (wFiles w) i <*> at (wRead w) i) (atomicModifyIORef' (wReloads w) (\n -> (n + 1, ())) >> readAll)
                when (faulty && sStartFails s) (throwIO (userError "it does not start"))
                v <- at (wRead w) i
                inFile <- at (wFiles w) i
                unless (v == inFile) $ atomicModifyIORef' (wOldStarts w) (\o -> (i : o, ()))
                atomicModifyIORef' (wStarts w) (\o -> (i : o, ()))
                mapM_ (set (wRuns w) i) v
                set (wInvocation w) i . (+ 100) . maybe i id =<< at (wInvocation w) i
            }

-- | The services this pass can bring to what they are declared as.
reachable :: [S] -> [Int]
reachable ss = [i | i <- [0 .. length ss - 1], good i]
  where
    good i =
        let s = ss !! i
            writes = wantedVersion s == 2
         in not (writes && (sFileFails s || sStartFails s)) && maybe True good (sFileStandsOn s)

reloadTests :: [TestTree]
reloadTests =
    [ testProperty "what changed runs as declared and what did not is not started again, whoever reloads and whatever fails beside it" $ \(Services ss) -> forAll arbitraryBoundedEnum $ \walk -> monadicIO $ do
        w <- run (worldOf ss)
        (reports, _) <- run (withinTime (walking walk (gathered (servicesGraph w True ss))))
        runs <- run (readIORef (wRuns w))
        starts <- run (readIORef (wStarts w))
        old <- run (readIORef (wOldStarts w))
        monitor (counterexample (show (runs, starts, old, [a.shorthand | Failed a _ <- reports])))
        assert (null old)
        assert (and [Map.lookup i runs == Just (wantedVersion (ss !! i)) | i <- reachable ss])
        assert (and [wantedVersion (ss !! i) == 2 | i <- starts])
        assert (length (nub starts) == length starts)
    , testProperty "at most one reload where no file waits for a service, none when nothing changed" $ \(Services ss0) -> forAll arbitraryBoundedEnum $ \walk -> monadicIO $ do
        let ss = [s{sFileStandsOn = Nothing} | s <- ss0]
        w <- run (worldOf ss)
        _ <- run (withinTime (walking walk (gathered (servicesGraph w True ss))))
        n <- run (readIORef (wReloads w))
        monitor (counterexample (show n))
        assert (n <= 1)
        when (all ((== 1) . wantedVersion) ss) (assert (n == 0))
    , testProperty "otherwise at most one a place of the longest chain of such waits" $ \(Services ss) -> forAll arbitraryBoundedEnum $ \walk -> monadicIO $ do
        w <- run (worldOf ss)
        _ <- run (withinTime (walking walk (gathered (servicesGraph w True ss))))
        n <- run (readIORef (wReloads w))
        let depth i = 1 + maybe 0 depth (sFileStandsOn (ss !! i)) :: Int
        assert (n <= maximum (map depth [0 .. length ss - 1]))
    , testProperty "a pass cut short anywhere is made good by the next one: every service then runs as declared" $ \(Services ss) -> forAll arbitraryBoundedEnum $ \walk -> forAll (choose (0, 2 * length ss)) $ \reached -> monadicIO $ do
        w <- run (worldOf ss)
        -- the first so many actions, and then no more
        left <- run (newIORef reached)
        let cut = fmap (fmap (\x -> x{up = atomicModifyIORef' left (\n -> (n - 1, n)) >>= \n -> if n > 0 then x.up else throwIO (userError "killed")}))
        _ <- run (withinTime (walking walk (gathered (cut (servicesGraph w False ss)))))
        (_, ok) <- run (withinTime (walking walk (gathered (servicesGraph w False ss))))
        runs <- run (readIORef (wRuns w))
        old <- run (readIORef (wOldStarts w))
        monitor (counterexample (show (runs, old)))
        assert (ok && null old && runs == Map.fromList (zip [0 ..] (map wantedVersion ss)))
    , testCase "a hundred new services one node at a time: one reload; without the gathering, a hundred" $ do
        let ss = replicate 100 (S True True Nothing False False False)
            reloadsWith f = do
                w <- worldOf ss
                _ <- walking OneByOne (f (servicesGraph w False ss))
                readIORef (wReloads w)
        assertEqual "gathered" 1 =<< reloadsWith gathered
        assertEqual "as declared" 100 =<< reloadsWith folded
    , testCase "a reload that fails is nobody's but its caller's: the next one asks for its own" $ do
        tries <- newIORef (0 :: Int)
        done <- newIORef False
        let reload = do
                n <- atomicModifyIORef' tries (\n -> (n + 1, n + 1))
                if n == 1 then throwIO (userError "Reload daemon failed") else writeIORef done True
            one = Systemd.loadingUnit Systemd.User (readIORef done) reload
        r <- waitCatch =<< async one
        assertBool "" (either (const True) (const False) r)
        one >> one
        assertEqual "" 2 =<< readIORef tries
    , testCase "after removals: a reload begun since does for all who wait, one that failed for none" $ do
        begun <- newEmptyMVar
        gate <- newEmptyMVar
        count <- newIORef (0 :: Int)
        let counted = atomicModifyIORef' count (\n -> (n + 1, ()))
        first <- async (Systemd.reloadingAfterRemoval Systemd.User (counted >> putMVar begun () >> readMVar gate))
        takeMVar begun
        others <- forM [1 .. 20 :: Int] (const (async (Systemd.reloadingAfterRemoval Systemd.User counted)))
        threadDelay 100000
        putMVar gate ()
        mapM_ wait (first : others)
        assertEqual "the one that was out, and one for the twenty" 2 =<< readIORef count
        r <- waitCatch =<< async (Systemd.reloadingAfterRemoval Systemd.User (throwIO (userError "no")))
        assertBool "" (either (const True) (const False) r)
        Systemd.reloadingAfterRemoval Systemd.User counted
        assertEqual "" 3 =<< readIORef count
    ]

-------------------------------------------------------------------------------

shownTests :: [TestTree]
shownTests =
    [ testCase "a unit is held when systemd loaded it from this file as it is" $ do
        let path = "/etc/systemd/system/a.service"
            held = ["LoadState=loaded", "NeedDaemonReload=no", "FragmentPath=/etc/systemd/system/a.service"]
        assertBool "" (Systemd.interpretHeld path held)
        assertBool "any order" (Systemd.interpretHeld path (reverse held))
        assertBool "changed since" (not (Systemd.interpretHeld path ["LoadState=loaded", "NeedDaemonReload=yes", "FragmentPath=/etc/systemd/system/a.service"]))
        assertBool "a package's" (not (Systemd.interpretHeld path ["LoadState=loaded", "NeedDaemonReload=no", "FragmentPath=/usr/lib/systemd/system/a.service"]))
        assertBool "not found" (not (Systemd.interpretHeld path ["LoadState=not-found", "NeedDaemonReload=no", "FragmentPath="]))
        assertBool "nothing said" (not (Systemd.interpretHeld path []))
    , testCase "a unit noted as outdated is not in place until it is started again" $ do
        let shown i = ["ActiveState=active", "UnitFileState=enabled", "NeedDaemonReload=no", "InvocationID=" <> i]
        assertEqual "no note" Success (Systemd.interpretShowNoted Nothing (shown "aa"))
        assertEqual "started since" Success (Systemd.interpretShowNoted (Just "aa") (shown "bb"))
        assertBool "not started since" (isFailure (Systemd.interpretShowNoted (Just "aa") (shown "aa")))
        assertEqual "in between" Unknown (Systemd.interpretShowNoted (Just "aa") ["ActiveState=activating", "InvocationID=aa"])
    , testCase "only a unit that is up has an invocation to note" $ do
        assertEqual "" (Just "aa") (Systemd.runningInvocation ["ActiveState=active", "InvocationID=aa"])
        assertEqual "" (Just "aa") (Systemd.runningInvocation ["InvocationID=aa", "ActiveState=activating"])
        assertEqual "" Nothing (Systemd.runningInvocation ["ActiveState=inactive", "InvocationID=aa"])
        assertEqual "" Nothing (Systemd.runningInvocation ["ActiveState=failed", "InvocationID=aa"])
        assertEqual "" Nothing (Systemd.runningInvocation ["ActiveState=active", "InvocationID="])
        assertEqual "" Nothing (Systemd.runningInvocation [])
    , testProperty "several units' answers are told apart, or not at all" $ \(paragraphs :: [NonEmptyList (Positive Int)]) ->
        let ps = [["K=" <> Text.pack (show n) | Positive n <- p] | NonEmpty p <- paragraphs]
            printed = concat [p <> [""] | p <- ps]
         in Quadlet.splitShown (length ps) printed === Just ps .&&. Quadlet.splitShown (length ps + 1) printed === Nothing
    , testCase "one systemctl show asks about all of them, in either scope" $ do
        assertEqual "" ["show", "a.service", "b.service", "--property=ActiveState,SubState,NRestarts,Result"] (Quadlet.samplesArgs Systemd.System ["a.service", "b.service"])
        assertEqual "" ["--user", "show", "a.service", "--property=ActiveState,SubState,NRestarts,Result"] (Quadlet.samplesArgs Systemd.User ["a.service"])
    ]
  where
    isFailure (Failure _) = True
    isFailure _ = False
