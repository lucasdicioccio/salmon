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
import Salmon.Builtin.Extension (Op, Track', deps, managed, op, ref, up)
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
held j name stopMs below =
    op name (deps below) $ \e ->
        e
            { ref = mkRef "ordered-shutdown-held" name
            , managed = Just $ \_ -> do
                say j ("start " <> name)
                (threadDelay maxBound >> pure ExitSuccess) `onException` do
                    say j ("stopping " <> name)
                    threadDelay (stopMs * 1000)
                    say j ("stopped " <> name)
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
