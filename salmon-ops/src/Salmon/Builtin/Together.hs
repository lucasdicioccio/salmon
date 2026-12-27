{-# LANGUAGE ScopedTypeVariables #-}

{- | One question for everybody who asks at the same time.

A hundred containers watched at once are a hundred @systemctl show@ every
half second; systemd answers for a hundred units in one. Whoever asks while
a question is out waits for it, and then one of those waiting asks for all of
them: an answer is always to a question put after it was asked for.
-}
module Salmon.Builtin.Together (
    Together,
    newTogether,
    askTogether,
) where

import Control.Concurrent.MVar (MVar, newEmptyMVar, newMVar, putMVar, readMVar, tryReadMVar, withMVar)
import Control.Exception (SomeAsyncException, SomeException, fromException, mask, throwIO, try)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Maybe (isNothing)

data Together k v = Together
    { asking :: !(MVar ())
    -- ^ held by the one whose question is out
    , waiting :: !(IORef [Asked k v])
    -- ^ newest first
    }

data Asked k v = Asked !k !(MVar (Either SomeException v))

newTogether :: IO (Together k v)
newTogether = Together <$> newMVar () <*> newIORef []

{- | Ask for one key, with the question that answers for several: one answer
a key, in their order. What the question throws, everybody it was put for is
thrown.

Cancelled while its question is out, the asker leaves the others to one of
them, who puts it again.
-}
askTogether :: Together k v -> ([k] -> IO [v]) -> k -> IO v
askTogether t question key = do
    mine <- newEmptyMVar
    atomicModifyIORef' t.waiting (\w -> (Asked key mine : w, ()))
    withMVar t.asking $ \() -> do
        still <- isNothing <$> tryReadMVar mine
        if still then askForAll else pure ()
    readMVar mine >>= either throwIO pure
  where
    askForAll = mask $ \restore -> do
        everybody <- reverse <$> atomicModifyIORef' t.waiting (\w -> ([], w))
        result <- try (restore (question [k | Asked k _ <- everybody] >>= answersFor everybody))
        case result of
            Left (e :: SomeException)
                | Just (_ :: SomeAsyncException) <- fromException e -> do
                    atomicModifyIORef' t.waiting (\w -> (w <> reverse everybody, ()))
                    throwIO e
                | otherwise -> mapM_ (\(Asked _ var) -> putMVar var (Left e)) everybody
            Right answers -> mapM_ (\(Asked _ var, v) -> putMVar var (Right v)) (zip everybody answers)

    answersFor everybody answers
        | length answers == length everybody = pure answers
        | otherwise = throwIO (userError ("asked for " <> show (length everybody) <> " and answered for " <> show (length answers)))
