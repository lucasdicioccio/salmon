{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The ordered shutdown's Haskell half (@specs\/salmon-as-init.md@,
milestone 6): the order a stand-down lets go of held effects in, and the
serve loop's 'Serve.Shutdown'.

Layer 0: 'Upkeep.releaseWaves', unit cases and QuickCheck properties over
random graphs (a partition of what goes; a dependant, however far up,
always in an earlier wave; as early as possible; total on cycles).

Layer 1: a serve loop in-process holding four @managed@ nodes (a chain
@base@ <- @middle@ <- two leaves @a@ and @b@, over a one-shot file node),
fed 'Serve.Shutdown' by a producer the way the role supervisor's
'RoleSupervisor.standDownProducer' feeds it: every held action is cancelled
dependants first (the two leaves together, @middle@ after both have
finished, @base@ last), the file is left in place, and the loop ends. And
'RoleSupervisor.superviseRoleWith' given a stand-down producer returns once
it fires.

No PID 1 here and no real signal: @salmon-init@'s half is in
@rs\/salmon-init@ (@tests\/init_loop.rs@, @tests\/pretend.rs@), and the
whole of it under a real PID 1 is "Test.InitReattachVmSpec"'s @PolicyBoot@
power-off.

Layer 1, @down@\/@clear@\/@only@ (feature f7ecb943): the serve loop's
@settleManaged@ lets go of what a command retired in the same order, before
the down pass. Two declarations @x@ and @y@, each the same chain under its
own refs: @down x@ stops @x@'s leaves together, @middle@ after both,
@base@ last, and only then does the down pass remove @x@'s file; @clear@
stops all four leaves of both together; @only y@ stops @x@'s chain in order
and leaves @y@'s running.

Layer 1, changed actions (feature 19493149): @up x v1@ then @only x v2@,
the same refs with other notes, so no held node is adopted: they are let
go in the same order (leaves together, @middle@, @base@) before they start
again.
-}
module Test.OrderedShutdownSpec (tests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryTakeMVar)
import Control.Concurrent.STM (atomically, newTChanIO, readTChan, writeTChan)
import Control.Exception (bracket, onException)
import Control.Monad (forM, forever)
import Data.Aeson (FromJSON, ToJSON)
import Data.Functor.Contravariant (contramap)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (elemIndex, nub, sort)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Options.Generic (ParseRecord)
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.QuickCheck (Gen, Property, chooseInt, counterexample, conjoin, elements, forAll, sublistOf, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.Serve as Serve
import qualified Salmon.Actions.Upkeep as Upkeep
import Salmon.Builtin.Extension (Op, Track', amendNode, deps, managed, notes, op, ref, up)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.RoleSupervisor (Role (..), defaultRole, standDownProducer, superviseRoleWith)
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track (..))
import qualified Salmon.Op.Window as Window
import Salmon.Reporter (silent)
import Test.Harness (capture, withSocketDir, withTempDir)

tests :: TestTree
tests =
    testGroup
        "ordered shutdown: stand-down order and Serve.Shutdown (Layer 0 + Layer 1)"
        [ testGroup
            "Layer 0: releaseWaves"
            [ testCase "a chain goes top first, one at a time" chainWaves
            , testCase "siblings go together; what is not going does not order anything" siblingWaves
            , testCase "an order through a node that is not going still holds" throughOthers
            , testCase "a cycle still ends, its members together" cycleWaves
            , testProperty "every going ref exactly once, dependants first, as early as possible" propWaves
            , testProperty "on any graph, cycles included, every going ref exactly once" propWavesTotal
            ]
        , testGroup
            "Layer 1: the serve loop"
            [ testCase "Shutdown lets go of every held effect dependants first, leaves the file, ends the loop" shutdownInOrder
            , testCase "a role supervisor given a stand-down producer returns once it fires" supervisorStandsDown
            ]
        , testGroup
            "Layer 1: down/clear/only let go in the same order"
            [ testCase "down x: dependants first, then the down pass removes the file" downInOrder
            , testCase "clear: both declarations' leaves together, each chain in order" clearInOrder
            , testCase "only y: x's chain in order, y's left running" onlyInOrder
            ]
        , testGroup
            "Layer 1: services whose action changed are let go in the same order (feature 19493149)"
            [ testCase "a changed chain still wanted up: leaves together, middle after both, base last, then all back" changedInOrder
            ]
        ]

-------------------------------------------------------------------------------
-- Layer 0

r :: Int -> Ref
r i = mkRef "ordered-shutdown-test" i

-- | Dependants from (dependant, dependency) edges.
dependantsFrom :: [(Int, Int)] -> Ref -> [Ref]
dependantsFrom edges x = [r a | (a, b) <- edges, r b == x]

waves :: [(Int, Int)] -> [Int] -> [[Ref]]
waves edges going = Upkeep.releaseWaves (dependantsFrom edges) (map r going)

chainWaves :: Assertion
chainWaves =
    -- 3 stands on 2 stands on 1
    assertEqual "top, middle, base" [[r 3], [r 2], [r 1]] (waves [(3, 2), (2, 1)] [1, 2, 3])

siblingWaves :: Assertion
siblingWaves = do
    assertEqual "two leaves, then their base" [sort [r 2, r 3], [r 1]] (map sort (waves [(2, 1), (3, 1)] [1, 2, 3]))
    -- 2 is not going: 1 is free at once
    assertEqual "only the going ones" [[r 1]] (waves [(2, 1)] [1])
    assertEqual "nothing going" [] (waves [(2, 1)] [])

throughOthers :: Assertion
throughOthers =
    -- 3 stands on 2 (a file, not going), which stands on 1
    assertEqual "3 first though 2 is between" [[r 3], [r 1]] (waves [(3, 2), (2, 1)] [1, 3])

cycleWaves :: Assertion
cycleWaves = do
    let ws = waves [(1, 2), (2, 1), (3, 1)] [1, 2, 3]
    assertEqual "3 first, then the cycle together" [[r 3], sort [r 1, r 2]] (map sort ws)

-- | A dag over n nodes (edges from a higher index to a lower one: the
-- higher stands on the lower), and a subset going.
genDag :: Gen ([(Int, Int)], [Int])
genDag = do
    n <- chooseInt (0, 12)
    edges <- fmap concat $ forM [0 .. n - 1] $ \a -> do
        bs <- sublistOf [0 .. a - 1]
        pure [(a, b) | b <- bs]
    going <- sublistOf [0 .. n - 1]
    pure (edges, going)

-- | Every node above x (its transitive dependants).
aboveOf :: [(Int, Int)] -> Int -> Set.Set Int
aboveOf edges = go Set.empty . pure
  where
    go seen [] = seen
    go seen (y : ys) =
        let ds = [a | (a, b) <- edges, b == y, not (Set.member a seen)]
         in go (foldr Set.insert seen ds) (ds <> ys)

propWaves :: Property
propWaves = forAll genDag $ \(edges, going) ->
    let ws = waves edges going
        waveOf x = fromMaybe (-1) (elemIndex True [r x `elem` w | w <- ws])
        pairs = [(x, y) | x <- going, y <- going, y `Set.member` aboveOf edges x]
     in counterexample (show (edges, going, ws)) $
            conjoin
                [ sort (concat ws) === sort (map r going)
                , counterexample "a dependant after what it stands on" (all (\(x, y) -> waveOf y < waveOf x) pairs)
                , -- as early as possible: anything after the first wave waits
                  -- for something going above it in the wave just before
                  counterexample "a ref held back for nothing" $
                    and
                        [ any (\y -> waveOf y == k - 1) (filter (`elem` going) (Set.toList (aboveOf edges x)))
                        | x <- going
                        , let k = waveOf x
                        , k > 0
                        ]
                , counterexample "an empty wave" (all (not . null) ws)
                ]

propWavesTotal :: Property
propWavesTotal = forAll gen $ \(edges, going) ->
    let ws = waves edges going
     in counterexample (show (edges, going, ws)) (sort (concat ws) === sort (nub (map r going)))
  where
    gen = do
        n <- chooseInt (1, 10)
        k <- chooseInt (0, 20)
        edges <- forM [1 .. k] (const ((,) <$> elements [0 .. n - 1] <*> elements [0 .. n - 1]))
        going <- sublistOf ([0 .. n - 1] <> [0 .. n - 1])
        pure (edges, going)

-------------------------------------------------------------------------------
-- Layer 1: a serve loop holding a chain of four managed nodes

newtype Spec = Spec {specRoot :: FilePath}
    deriving (Show, Eq, Generic)

instance FromJSON Spec
instance ToJSON Spec

-- | What the held actions say, in order: @start X@, @stopping X@, @stopped X@.
type Journal = IORef [Text]

say :: Journal -> Text -> IO ()
say j t = atomicModifyIORef' j (\ls -> (ls <> [t], ()))

{- | A held effect: starts, then holds until cancelled; on its way out it
takes @stopMs@ to stop, so that what goes after it can be seen waiting.
-}
held :: Journal -> Text -> Int -> [Op] -> Op
held j name stopMs below = heldThen j name stopMs (pure ()) below

-- | 'held', running one more action once it has stopped (still inside the
-- cancellation, so before anything after it is let go).
heldThen :: Journal -> Text -> Int -> IO () -> [Op] -> Op
heldThen j name stopMs afterStop below =
    op name (deps below) $ \e ->
        e
            { ref = mkRef "ordered-shutdown-held" name
            , managed = Just $ \_ -> do
                say j ("start " <> name)
                (threadDelay maxBound >> pure ExitSuccess) `onException` do
                    say j ("stopping " <> name)
                    threadDelay (stopMs * 1000)
                    say j ("stopped " <> name)
                    afterStop
            , up = ioError (userError "a held node is not brought up by a pass")
            }

-- | The file, @base@ on it, @middle@ on @base@, @a@ and @b@ on @middle@.
chain :: Journal -> Track' Spec
chain j = Track $ \spec ->
    let file = FS.filecontents (FS.FileContents (spec.specRoot </> "config") ("kept" :: Text))
        base = held j "base" 50 [file]
        middle = held j "middle" 50 [base]
     in op "services" (deps [held j "a" 300 [middle], held j "b" 300 [middle]]) id

-- | A producer forwarding whatever the test writes.
feeding :: IO (Serve.Line -> IO (), Serve.Producer)
feeding = do
    chan <- newTChanIO
    pure (atomically . writeTChan chan, Serve.Producer (\inbox -> forever (atomically (readTChan chan >>= writeTChan inbox))))

shutdownInOrder :: Assertion
shutdownInOrder = withTempDir $ \root -> do
    j <- newIORef []
    (push, producer) <- feeding
    (serveR, reports) <- capture
    done <- newEmptyMVar
    let loop =
            Serve.serveSayingEnding
                Serve.QuitRefused
                Window.noWindows
                silent
                (const (pure ()))
                []
                Nothing
                True
                (contramap Serve.attributed serveR)
                silent
                (\_ -> Right (Spec root))
                (Configure pure)
                (chain j)
                Nothing
                [producer]
    bracket (forkIO (loop >>= putMVar done)) killThread $ \_ -> do
        push (Serve.Line (Serve.Origin "test") "up x")
        waitFor "all four held" $ (\ls -> all (`elem` ls) ["start base", "start middle", "start a", "start b"]) <$> readIORef j
        doesFileExist (root </> "config") >>= assertBool "the file is in place"
        -- a quit is refused, as under the role supervisor
        push (Serve.Line (Serve.Origin "test") "quit")
        push (Serve.Shutdown (Serve.Origin "salmon-init"))
        ended <- timeout 20000000 (takeMVar done)
        case ended of
            Nothing -> assertFailure "the loop did not end on Shutdown"
            Just _ -> pure ()
    ls <- readIORef j
    let stops = [l | l <- ls, any (`Text.isPrefixOf` l) ["stopping ", "stopped "]]
        at l = fromMaybe (error ("no " <> show l <> " in " <> show ls)) (elemIndex l ls)
    assertEqual ("every held node stopped once: " <> show stops) 8 (length stops)
    -- the leaves together: both started stopping before either was done
    assertBool ("a and b stop together: " <> show ls) (max (at "stopping a") (at "stopping b") < min (at "stopped a") (at "stopped b"))
    assertBool ("middle after both leaves are gone: " <> show ls) (at "stopping middle" > max (at "stopped a") (at "stopped b"))
    assertBool ("base last: " <> show ls) (at "stopping base" > at "stopped middle")
    doesFileExist (root </> "config") >>= assertBool "a one-shot effect is not torn down by a shutdown"
    rs <- reports
    assertEqual "four let go" 4 (length [() | Serve.Tended (Upkeep.Released _) <- rs])
    assertBool "quit was refused" (not (null [() | Serve.BadCommand t <- rs, t == Serve.quitRefusedText]))
    assertBool "the loop said it stopped" (not (null [() | Serve.Stopped <- rs]))

waitFor :: String -> IO Bool -> IO ()
waitFor what cond = go (1000 :: Int)
  where
    go 0 = assertFailure ("timed out waiting for " <> what)
    go n = cond >>= \ok -> if ok then pure () else threadDelay 20000 >> go (n - 1)

-------------------------------------------------------------------------------
-- the role supervisor's stand-down

newtype TSeed = TSeed {path :: FilePath}
    deriving (Show, Generic)

instance ParseRecord TSeed

supervisorStandsDown :: Assertion
supervisorStandsDown = withSocketDir $ \tmp -> do
    let role = (defaultRole "ordered-shutdown-role"){roleBootDocument = tmp </> "none.json", roleListen = tmp </> "s.sock"}
        configure = Configure (\(s :: TSeed) -> pure s.path)
        program :: Track' FilePath
        program = Track (\p -> FS.filecontents (FS.FileContents p ("x" :: Text)))
    trigger <- newEmptyMVar
    done <- newEmptyMVar
    bracket (forkIO (superviseRoleWith [standDownProducer role (takeMVar trigger)] role silent silent [] configure program >> putMVar done ())) killThread $ \_ -> do
        waitFor "the socket" (doesFileExist role.roleListen)
        early <- tryTakeMVar done
        assertEqual "still serving before the stand-down" Nothing early
        putMVar trigger ()
        ended <- timeout 20000000 (takeMVar done)
        assertEqual "returned once asked to stand down" (Just ()) ended

-------------------------------------------------------------------------------
-- Layer 1: down/clear/only under serve

-- | One declaration per seed: the seed's word names its chain.
data Named = Named {namedRoot :: FilePath, namedName :: Text}
    deriving (Show, Eq, Generic)

instance FromJSON Named
instance ToJSON Named

namedFile :: Named -> FilePath
namedFile n = n.namedRoot </> (Text.unpack n.namedName <> "-config")

{- | 'chain' under the declaration's own refs (@x:base@, ...). @base@ says,
once stopped, whether its file was still there.
-}
namedChain :: Journal -> Track' Named
namedChain j = Track $ \n ->
    let nm t = n.namedName <> ":" <> t
        file = FS.filecontents (FS.FileContents (namedFile n) ("kept" :: Text))
        probe = do
            present <- doesFileExist (namedFile n)
            say j ((if present then "file present after " else "file gone after ") <> nm "base")
        base = heldThen j (nm "base") 50 probe [file]
        middle = held j (nm "middle") 50 [base]
     in op (nm "services") (deps [held j (nm "a") 300 [middle], held j (nm "b") 300 [middle]]) id

-- | A serve loop over 'namedChain', the test body, then a 'Serve.Shutdown'
-- so nothing is left holding; the journal and the reports.
withNamedLoop :: FilePath -> ((Serve.Line -> IO ()) -> Journal -> IO ()) -> IO ([Text], [Serve.Report])
withNamedLoop root body = do
    j <- newIORef []
    (push, producer) <- feeding
    (serveR, reports) <- capture
    done <- newEmptyMVar
    let parse ws = case ws of
            [w] -> Right (Named root (Text.pack w))
            _ -> Left "one word"
        loop =
            Serve.serveSayingEnding
                Serve.QuitRefused
                Window.noWindows
                silent
                (const (pure ()))
                []
                Nothing
                True
                (contramap Serve.attributed serveR)
                silent
                parse
                (Configure pure)
                (namedChain j)
                Nothing
                [producer]
    bracket (forkIO (loop >>= putMVar done)) killThread $ \_ -> do
        body push j
        push (Serve.Shutdown (Serve.Origin "test"))
        ended <- timeout 20000000 (takeMVar done)
        case ended of
            Nothing -> assertFailure "the loop did not end on Shutdown"
            Just _ -> pure ()
    (,) <$> readIORef j <*> reports

cmd :: (Serve.Line -> IO ()) -> String -> IO ()
cmd push = push . Serve.Line (Serve.Origin "test")

startedAll :: Journal -> [Text] -> IO ()
startedAll j names = waitFor ("started " <> show names) $ (\ls -> all (\n -> ("start " <> n) `elem` ls) names) <$> readIORef j

chainOf :: Text -> [Text]
chainOf x = [x <> ":base", x <> ":middle", x <> ":a", x <> ":b"]

-- | Index of a journal line, failing loudly when it is missing.
lineAt :: [Text] -> Text -> Int
lineAt ls l = fromMaybe (error ("no " <> show l <> " in " <> show ls)) (elemIndex l ls)

-- | x's chain went dependants first: its leaves together, middle after
-- both, base after middle.
assertChainOrder :: [Text] -> Text -> Assertion
assertChainOrder ls x = do
    let k t = x <> ":" <> t
        i = lineAt ls
    assertBool (show x <> " leaves together: " <> show ls) (max (i ("stopping " <> k "a")) (i ("stopping " <> k "b")) < min (i ("stopped " <> k "a")) (i ("stopped " <> k "b")))
    assertBool (show x <> " middle after both leaves: " <> show ls) (i ("stopping " <> k "middle") > max (i ("stopped " <> k "a")) (i ("stopped " <> k "b")))
    assertBool (show x <> " base after middle: " <> show ls) (i ("stopping " <> k "base") > i ("stopped " <> k "middle"))

downInOrder :: Assertion
downInOrder = withTempDir $ \root -> do
    (ls, _) <- withNamedLoop root $ \push j -> do
        cmd push "up x"
        startedAll j (chainOf "x")
        doesFileExist (root </> "x-config") >>= assertBool "x's file is in place"
        cmd push "down x"
        waitFor "x's file removed by the down pass" (not <$> doesFileExist (root </> "x-config"))
    assertChainOrder ls "x"
    assertBool ("base stopped before its file went: " <> show ls) ("file present after x:base" `elem` ls)
    -- x was let go by the down; the Shutdown found nothing left to stop
    assertEqual "each held node stopped once" 4 (length [() | l <- ls, "stopped " `Text.isPrefixOf` l])

clearInOrder :: Assertion
clearInOrder = withTempDir $ \root -> do
    (ls, rs) <- withNamedLoop root $ \push j -> do
        cmd push "up x"
        cmd push "up y"
        startedAll j (chainOf "x" <> chainOf "y")
        cmd push "clear"
        waitFor "both files removed" $ (\a b -> not a && not b) <$> doesFileExist (root </> "x-config") <*> doesFileExist (root </> "y-config")
    assertChainOrder ls "x"
    assertChainOrder ls "y"
    let leaves = [n <> ":" <> t | n <- ["x", "y"], t <- ["a", "b"]]
    assertBool
        ("all four leaves stop together: " <> show ls)
        (maximum [lineAt ls ("stopping " <> l) | l <- leaves] < minimum [lineAt ls ("stopped " <> l) | l <- leaves])
    assertEqual "eight let go" 8 (length [() | Serve.Tended (Upkeep.Released _) <- rs])

onlyInOrder :: Assertion
onlyInOrder = withTempDir $ \root -> do
    (ls, _) <- withNamedLoop root $ \push j -> do
        cmd push "up x"
        cmd push "up y"
        startedAll j (chainOf "x" <> chainOf "y")
        cmd push "only y"
        waitFor "x's file removed" (not <$> doesFileExist (root </> "x-config"))
        now <- readIORef j
        assertEqual ("y untouched by only y: " <> show now) [] [l | l <- now, "stopping y:" `Text.isPrefixOf` l]
        doesFileExist (root </> "y-config") >>= assertBool "y's file stays"
    assertChainOrder ls "x"
    assertBool ("x's base stopped before its file went: " <> show ls) ("file present after x:base" `elem` ls)

-------------------------------------------------------------------------------
-- Layer 1: changed-action services under serve (feature 19493149)

-- | A declaration whose held nodes' notes carry a version: same refs, a
-- changed action when the version changes.
data Versioned = Versioned {versionedRoot :: FilePath, versionedName :: Text, versionedVersion :: Text}
    deriving (Show, Eq, Generic)

instance FromJSON Versioned
instance ToJSON Versioned

versionedChain :: Journal -> Track' Versioned
versionedChain j = Track $ \v ->
    let nm t = v.versionedName <> ":" <> t
        file = FS.filecontents (FS.FileContents (v.versionedRoot </> (Text.unpack v.versionedName <> "-config")) ("kept" :: Text))
        versioned = amendNode (\e -> e{notes = ["version " <> v.versionedVersion]})
        h name stopMs below = versioned (held j (nm name) stopMs below)
        base = h "base" 50 [file]
        middle = h "middle" 50 [base]
     in op (nm "services") (deps [h "a" 300 [middle], h "b" 300 [middle]]) id

changedInOrder :: Assertion
changedInOrder = withTempDir $ \root -> do
    j <- newIORef []
    (push, producer) <- feeding
    (serveR, reports) <- capture
    done <- newEmptyMVar
    let parse ws = case ws of
            [n, v] -> Right (Versioned root (Text.pack n) (Text.pack v))
            _ -> Left "two words"
        loop =
            Serve.serveSayingEnding
                Serve.QuitRefused
                Window.noWindows
                silent
                (const (pure ()))
                []
                Nothing
                True
                (contramap Serve.attributed serveR)
                silent
                parse
                (Configure pure)
                (versionedChain j)
                Nothing
                [producer]
    mark <- newIORef 0
    bracket (forkIO (loop >>= putMVar done)) killThread $ \_ -> do
        cmd push "up x v1"
        startedAll j (chainOf "x")
        readIORef j >>= \ls -> atomicModifyIORef' mark (const (length ls, ()))
        -- the same refs, another action: still wanted up, not adopted
        cmd push "only x v2"
        waitFor "the chain back up" $ (\ls -> length [() | l <- ls, "start x:" `Text.isPrefixOf` l] == 8) <$> readIORef j
        push (Serve.Shutdown (Serve.Origin "test"))
        ended <- timeout 20000000 (takeMVar done)
        case ended of
            Nothing -> assertFailure "the loop did not end on Shutdown"
            Just _ -> pure ()
    ls0 <- readIORef j
    from <- readIORef mark
    -- the release of the changed machines: what came after the first ups,
    -- up to the second round of starts
    let changed = takeWhile (not . ("start " `Text.isPrefixOf`)) (drop from ls0)
    assertEqual ("each of the four let go once on the change: " <> show changed) 4 (length [() | l <- changed, "stopped " `Text.isPrefixOf` l])
    assertChainOrder changed "x"
    rs <- reports
    assertBool "nothing adopted: every action changed" (null [() | Serve.Tended (Upkeep.Adopted _) <- rs])
