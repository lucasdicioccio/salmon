{-# LANGUAGE ScopedTypeVariables #-}

{- | A node that only waits lets the others go on.

A container's @up@ starts it and then watches it for some seconds, to see
that it stays up. The watching needs nothing the pass is short of, but the
sequential driver has one node at a time, and the concurrent one gives a slot
of its limit ("Salmon.Op.Concurrency") to a node until its @up@ returns: a
hundred containers are then watched one after the other.

The node says so with 'aside' around its wait:

@up = start >> aside (watch >>= orThrow)@

While the inner action runs the node has no turn; it takes one again before
'aside' returns or throws, so whatever wraps the @up@ is run as it was, and
what the wait throws is the node's own failure. The node has not settled in
the meantime: nothing that stands on it starts.

Where the @up@ is run by somebody who knows nothing of this (a test, a nested
'Salmon.Actions.UpDown.upTree', "Salmon.Actions.Upkeep"), 'aside' is the
action and nothing more.

The driver and the @up@ find each other by the thread the @up@ runs on: an
'aside' in a thread the @up@ forked is not seen, and waits in place.
-}
module Salmon.Op.Aside (
    aside,

    -- * For a driver
    Turn (..),
    withTurn,

    -- ** One at a time
    Stood (..),
    Standing (..),
    takeTurn,
) where

import Control.Concurrent (ThreadId, myThreadId)
import Control.Concurrent.Async (async, cancel, pollSTM)
import Control.Concurrent.STM (STM, TVar, atomically, newTVarIO, orElse, readTVar, retry, writeTVar)
import Control.Exception (SomeAsyncException, SomeException, finally, fromException, mask, onException, throwIO, try)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import System.IO.Unsafe (unsafePerformIO)

-- | What a node's turn is to the driver that gave it.
data Turn = Turn
    { giveBack :: IO ()
    , takeAgain :: IO ()
    -- ^ may block; interruptible
    }

-- | The turn each thread running a node's action holds.
turns :: IORef (Map ThreadId Turn)
turns = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE turns #-}

{- | Run an action that only waits, without a turn. Within itself, and
anywhere no driver gave a turn, it is the action.

An asynchronous exception ends it at once, without a turn: whoever sent it is
ending the pass, and may be the one the turn would come from.
-}
aside :: IO a -> IO a
aside act = do
    me <- myThreadId
    held <- atomicModifyIORef' turns (\m -> (Map.delete me m, Map.lookup me m))
    case held of
        Nothing -> act
        Just turn -> mask $ \restore -> do
            turn.giveBack
            result <- try (restore act)
            case result of
                Left (e :: SomeException) | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
                _ -> do
                    turn.takeAgain
                    atomicModifyIORef' turns (\m -> (Map.insert me turn m, ()))
                    either throwIO pure result

-- | Run a node's action on this thread, with this turn for 'aside' to give back.
withTurn :: Turn -> IO a -> IO a
withTurn turn act = do
    me <- myThreadId
    mask $ \restore -> do
        outer <- atomicModifyIORef' turns (\m -> (Map.insert me turn m, Map.lookup me m))
        restore act `finally` atomicModifyIORef' turns (\m -> (Map.alter (const outer) me m, ()))

-------------------------------------------------------------------------------

-- | How far an action run by 'takeTurn' has come.
data Stood
    = Finished !(Either SomeException ())
    | StandingAside !Standing

-- | An action that is waiting without a turn.
data Standing = Standing
    { wantsTurn :: STM ()
    -- ^ retries until it wants its turn back
    , goOn :: IO Stood
    -- ^ gives it, and waits until it is finished or aside again
    , abandon :: IO ()
    -- ^ cancels it, and waits until it has ended
    }

data Place = Here | Away | Asking
    deriving (Eq)

{- | Run an action until it is finished or stands aside, on a thread of its
own: between the two either the action runs or the caller does, never both,
but for what the action does inside 'aside'.

An asynchronous exception the action ended with is thrown here, as it would
be had the caller run it.
-}
takeTurn :: IO () -> IO Stood
takeTurn act = mask $ \restore -> do
    place <- newTVarIO Here
    let turn =
            Turn
                { giveBack = atomically (writeTVar place Away)
                , takeAgain = do
                    atomically (writeTVar place Asking)
                    atomically (await place Here)
                }
        -- a short wait may be over, and ask again, before anybody looks
        left = readTVar place >>= \p -> if p == Here then retry else pure ()
    running <- async (restore (withTurn turn act))
    let step = do
            done <-
                restore (atomically ((Just <$> settled running) `orElse` (Nothing <$ left)))
                    `onException` cancel running
            case done of
                Nothing -> pure (StandingAside standing)
                Just (Left e) | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
                Just r -> pure (Finished r)
        standing =
            Standing
                { -- or has ended: a wait cut short asks for nothing
                  wantsTurn = await place Asking `orElse` (() <$ settled running)
                , goOn = mask $ \_ -> atomically (writeTVar place Here) >> step
                , abandon = cancel running
                }
    step
  where
    settled running = pollSTM running >>= maybe retry pure

await :: TVar Place -> Place -> STM ()
await place wanted = do
    now <- readTVar place
    if now == wanted then pure () else retry
