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
(2026-12-20): a bug. The owner's answers of 2026-12-21: @force@ restarts
such a node; @recheck@ asks its check and restarts it if the effect is
missing; a @converge --select@ that names it restarts it with a fresh
count. A bare @converge@, @status@, @history@, @up@, @only@, @down@ and
@clear@ never do. These run the loop in-process, with managed actions and
@up@s that only write to a journal, and fail without the fix.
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
import Salmon.Builtin.Extension (Extension, Op, Track', amendNode, check, deps, dynamics, managed, nodeps, op, ref, up)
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
        [ testCase "an exited Never node is not started again by status, history, converge, up, only, a converge --select of another node; recheck, converge --select and force start it" neverStays
        , testCase "a stopped Never node: recheck leaves it while its check says the effect is there, restarts it once the effect is missing" recheckAsksCheck
        , testCase "a crash loop keeps counting across a command, stays given up after status/history/converge; recheck and converge --select start it over" crasherStays
        , testCase "a one-shot node that gave up: no bare pass retries it, its dependant stays blocked; force, converge --select and recheck retry it" oneShotStays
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

graph :: Journal -> IORef Bool -> Track' Seed
graph j present = Track $ \s -> case s.seedWord of
    "never" -> exiting j "never" ExitSuccess defaultSupervision{supRestart = Never}
    -- a Never node whose check says the effect is there while the flag is set
    "watched" ->
        amend (exiting j "watched" ExitSuccess defaultSupervision{supRestart = Never}) $ \e ->
            e{check = (\p -> if p then Success else Failure "not running") <$> readIORef present}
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

-- | The one node an 'exiting' builds, with its extension changed.
amend :: Op -> (Extension -> Extension) -> Op
amend o f = amendNode f o

-- | A serve loop over 'graph', the test body, then a 'Serve.Shutdown'.
withLoop :: ((String -> IO ()) -> Journal -> IO [Serve.Report] -> IO ()) -> IO ()
withLoop body = withLoopFlag (\cmd j reports _ -> body cmd j reports)

-- | 'withLoop', also handing the body the flag "watched"'s check reads.
withLoopFlag :: ((String -> IO ()) -> Journal -> IO [Serve.Report] -> IORef Bool -> IO ()) -> IO ()
withLoopFlag body = do
    j <- newIORef []
    present <- newIORef False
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
                (graph j present)
                Nothing
                [producer]
    bracket (forkIO (loop >>= putMVar done)) killThread $ \_ -> do
        body (push . Serve.Line (Serve.Origin "test")) j reports present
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
    commands cmd ["status", "history", "converge", "up other", "only never", "status", "converge " <> select "other-other"]
    threadDelay 1500000
    count j "start never" >>= assertEqual "the Never node was not started again by any command" 1
    -- its check says "not running": a recheck starts it
    cmd ("recheck " <> select "never")
    waitFor "recheck started it again" ((== 2) <$> count j "start never")
    threadDelay 1000000
    commands cmd ["status", "converge"]
    threadDelay 1000000
    count j "start never" >>= assertEqual "stopped again, and a bare converge does not restart it" 2
    cmd ("converge " <> select "never")
    waitFor "converge --select started it again" ((== 3) <$> count j "start never")
    threadDelay 1000000
    cmd ("force " <> select "never")
    waitFor "force started it again" ((== 4) <$> count j "start never")
    threadDelay 1000000
    count j "start never" >>= assertEqual "one start per restarting command" 4

recheckAsksCheck :: Assertion
recheckAsksCheck = withLoopFlag $ \cmd j _ present -> do
    cmd "up watched"
    waitFor "watched started" ((== 1) <$> count j "start watched")
    threadDelay 1000000
    -- something else holds the effect up now: a recheck asks, and leaves it
    atomicModifyIORef' present (const (True, ()))
    commands cmd ["recheck " <> select "watched", "status", "converge"]
    threadDelay 1500000
    count j "start watched" >>= assertEqual "the effect is there: the recheck started nothing, nor did status or converge" 1
    -- the effect goes away: a status restarts nothing, a recheck does
    atomicModifyIORef' present (const (False, ()))
    commands cmd ["status"]
    threadDelay 1000000
    count j "start watched" >>= assertEqual "the effect went away: status still starts nothing" 1
    cmd ("recheck " <> select "watched")
    waitFor "recheck restarted it" ((== 2) <$> count j "start watched")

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
    threadDelay 500000
    count j "start crasher" >>= assertEqual "three more starts after the recheck" 6
    commands cmd ["converge", "status"]
    threadDelay 1000000
    count j "start crasher" >>= assertEqual "a bare converge does not start it" 6
    cmd ("converge " <> select "crasher")
    waitFor "converge --select started it over, to a third give-up" ((>= 3) <$> gaveUps reports)
    threadDelay 500000
    count j "start crasher" >>= assertEqual "three more starts (a fresh count) after the converge --select" 9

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
    waitFor "force retried it, to a second give-up" ((>= 2) <$> gaveUps reports)
    threadDelay 300000
    count j "up flaky" >>= assertEqual "force: two more ups under supervision (a fresh count)" 5
    cmd ("converge " <> select "flaky")
    waitFor "converge --select retried it, to a third give-up" ((>= 3) <$> gaveUps reports)
    threadDelay 300000
    count j "up flaky" >>= assertEqual "converge --select: the pass's up, then two under supervision (a fresh count)" 8
    commands cmd ["converge", "status"]
    threadDelay 1000000
    count j "up flaky" >>= assertEqual "a bare converge still does not retry it" 8
    -- no check (Immaterial): nothing says the effect is there, so a recheck applies
    cmd ("recheck " <> select "flaky")
    waitFor "recheck retried it, to a fourth give-up" ((>= 4) <$> gaveUps reports)
    threadDelay 300000
    count j "up flaky" >>= assertEqual "recheck: two more ups under supervision" 10
    count j "up after" >>= assertEqual "its dependant never came up" 0
