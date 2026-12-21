{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Feature @10b75fd6@: a serve command does not undo a 'Never' or a
give-up.

Every command the serve loop is handed (@status@ included) stops its
supervisor first and starts a new one once idle. A machine that had latched
off (a managed node whose 'Never' process exited, a node that gave up after
'supGiveUpAfter' failures) used to be tended afresh by the next supervisor:
started again, its failure count back at zero. The owner's answer
(2026-12-20): a bug; only @force@, @recheck@ and @resume@ may restart such
a node. These run the loop in-process, with managed actions and @up@s that
only write to a journal, and fail without the fix.
-}
module Test.ServeLatchSpec (tests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (atomically, newTChanIO, readTChan, writeTChan)
import Control.Exception (bracket)
import Control.Monad (forever)
import Data.Aeson (FromJSON, ToJSON)
import Data.Functor.Contravariant (contramap)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import System.Exit (ExitCode (..))
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, assertFailure, testCase)

import qualified Salmon.Actions.Serve as Serve
import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Actions.Upkeep as Upkeep
import Salmon.Builtin.Extension (Op, Track', check, deps, dynamics, managed, nodeps, op, ref, up)
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Ref (Ref, mkRef, unRef)
import Salmon.Op.Supervision (Restart (..), Supervision (..), defaultSupervision, supervised)
import Salmon.Op.Track (Track (..))
import qualified Salmon.Op.Window as Window
import Salmon.Reporter (silent)
import Test.Harness (capture)

tests :: TestTree
tests =
    testGroup
        "serve keeps a Never and a give-up across commands (feature 10b75fd6, Layer 0, in-process)"
        [ testCase "an exited Never node is not started again by status, history, converge, up, only; force starts it" neverStays
        , testCase "a crash loop keeps counting across a command, stays given up after status/history/converge; recheck starts it over" crasherStays
        , testCase "a one-shot node that gave up: no pass retries it, its dependant stays blocked; force retries it" oneShotStays
        ]

-------------------------------------------------------------------------------

-- | The seed's one word names the graph.
newtype Seed = Seed {seedWord :: Text}
    deriving (Show, Eq, Generic)

instance FromJSON Seed
instance ToJSON Seed

type Journal = IORef [Text]

say :: Journal -> Text -> IO ()
say j t = atomicModifyIORef' j (\ls -> (ls <> [t], ()))

count :: Journal -> Text -> IO Int
count j t = length . filter (== t) <$> readIORef j

refOf :: Text -> Ref
refOf = mkRef "serve-latch-test"

-- | A managed node whose process ends at once with @code@, its check saying
-- it is not running, under @policy@.
exiting :: Journal -> Text -> ExitCode -> Supervision -> Op
exiting j name code policy =
    op name nodeps $ \e ->
        e
            { ref = refOf name
            , managed = Just $ \_ -> say j ("start " <> name) >> pure code
            , up = ioError (userError "a held node is not brought up by a pass")
            , check = pure (Failure "not running")
            , dynamics = [supervised policy]
            }

graph :: Journal -> Track' Seed
graph j = Track $ \s -> case s.seedWord of
    "never" -> exiting j "never" ExitSuccess defaultSupervision{supRestart = Never}
    "crasher" -> exiting j "crasher" (ExitFailure 1) defaultSupervision{supGiveUpAfter = Just 3}
    "oneshot" ->
        let flaky =
                op "flaky" nodeps $ \e ->
                    e
                        { ref = refOf "flaky"
                        , up = say j "up flaky" >> ioError (userError "flaky fails")
                        , dynamics = [supervised defaultSupervision{supGiveUpAfter = Just 2}]
                        }
         in op "after" (deps [flaky]) $ \e -> e{ref = refOf "after", up = say j "up after"}
    other ->
        op "other" nodeps $ \e -> e{ref = refOf ("other-" <> other), up = say j ("up other-" <> other)}

-- | A serve loop over 'graph', the test body, then a 'Serve.Shutdown'.
withLoop :: ((String -> IO ()) -> Journal -> IO [Serve.Report] -> IO ()) -> IO ()
withLoop body = do
    j <- newIORef []
    chan <- newTChanIO
    let push = atomically . writeTChan chan
        producer = Serve.Producer (\inbox -> forever (atomically (readTChan chan >>= writeTChan inbox)))
    (serveR, reports) <- capture
    done <- newEmptyMVar
    let parse ws = case ws of
            [w] -> Right (Seed (Text.pack w))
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
                (graph j)
                Nothing
                [producer]
    bracket (forkIO (loop >>= putMVar done)) killThread $ \_ -> do
        body (push . Serve.Line (Serve.Origin "test")) j reports
        push (Serve.Shutdown (Serve.Origin "test"))
        ended <- timeout 20000000 (takeMVar done)
        case ended of
            Nothing -> assertFailure "the loop did not end on Shutdown"
            Just _ -> pure ()

waitFor :: String -> IO Bool -> IO ()
waitFor what cond = go (1000 :: Int)
  where
    go 0 = assertFailure ("timed out waiting for " <> what)
    go n = cond >>= \ok -> if ok then pure () else threadDelay 20000 >> go (n - 1)

-- | Each command, with time for the loop to go idle (and tend) after it.
commands :: (String -> IO ()) -> [String] -> IO ()
commands cmd = mapM_ (\c -> cmd c >> threadDelay 400000)

select :: Text -> String
select name = "--select #" <> Text.unpack (unRef (refOf name))

gaveUps :: IO [Serve.Report] -> IO Int
gaveUps reports = (\rs -> length [() | Serve.Tended (Upkeep.GaveUp _ _) <- rs]) <$> reports

-------------------------------------------------------------------------------

neverStays :: Assertion
neverStays = withLoop $ \cmd j _ -> do
    cmd "up never"
    waitFor "never started" ((== 1) <$> count j "start never")
    -- its machine sees the exit and settles stopped
    threadDelay 1000000
    commands cmd ["status", "history", "converge", "up other", "only never", "status"]
    threadDelay 1500000
    count j "start never" >>= assertEqual "the Never node was not started again by any command" 1
    cmd ("force " <> select "never")
    waitFor "force started it again" ((== 2) <$> count j "start never")

crasherStays :: Assertion
crasherStays = withLoop $ \cmd j reports -> do
    cmd "up crasher"
    waitFor "the crasher's first start" ((>= 1) <$> count j "start crasher")
    -- a command in the middle of the crash loop: the count goes on from
    -- where it was rather than from zero
    cmd "status"
    waitFor "the crasher gave up" ((>= 1) <$> gaveUps reports)
    threadDelay 500000
    count j "start crasher" >>= assertEqual "three starts in all (supGiveUpAfter 3), the status in the middle included" 3
    commands cmd ["status", "history", "converge", "up other", "status"]
    threadDelay 1500000
    count j "start crasher" >>= assertEqual "no command started the given-up crasher" 3
    gaveUps reports >>= assertEqual "it gave up once" 1
    cmd ("recheck " <> select "crasher")
    waitFor "recheck started it over, to a second give-up" ((>= 2) <$> gaveUps reports)
    count j "start crasher" >>= assertEqual "three more starts after the recheck" 6

oneShotStays :: Assertion
oneShotStays = withLoop $ \cmd j reports -> do
    cmd "up oneshot"
    -- the pass's attempt, then the machine's two (supGiveUpAfter 2)
    waitFor "flaky gave up" ((>= 1) <$> gaveUps reports)
    threadDelay 300000
    count j "up flaky" >>= assertEqual "the pass's up, then two under supervision" 3
    commands cmd ["converge", "status", "up other", "converge"]
    threadDelay 1500000
    count j "up flaky" >>= assertEqual "no pass and no command retried the given-up node" 3
    count j "up after" >>= assertEqual "its dependant never came up" 0
    cmd ("force " <> select "flaky")
    waitFor "force retried it" ((>= 4) <$> count j "up flaky")
