-- Waiting on a file descriptor that is already closed: does the IO manager lose the lock for it?
module Main (main) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import GHC.Conc (closeFdWith)
import System.Exit
import System.IO
import System.Posix.IO (closeFd, createPipe, dupTo, fdWrite)
import System.Posix.Types (Fd)
import System.Timeout (timeout)

said :: String -> IO a -> IO ()
said what act = do
    r <- try act
    putStrLn (what <> ": " <> either (\e -> "threw " <> show (e :: IOException)) (const "fine") r)

-- a pipe whose reading end is this fd
pipeAt :: Fd -> IO Fd
pipeAt fd = do
    (r, w) <- createPipe
    _ <- dupTo r fd
    closeFd r
    pure w

wakes :: Fd -> IO Bool
wakes fd = do
    w <- pipeAt fd
    done <- newEmptyMVar
    _ <- forkIO (threadWaitRead fd >> putMVar done ())
    threadDelay 200000
    _ <- fdWrite w "x"
    r <- timeout 3000000 (takeMVar done)
    putStrLn ("a wait on fd " <> show fd <> ": " <> maybe "NEVER WOKEN" (const "woken") r)
    pure (r /= Nothing)

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    _ <- pipeAt 77
    closeFd 77
    said "wait on the closed fd 77" (threadWaitRead 77)
    _ <- pipeAt 77
    said "close the next fd 77" (closeFdWith closeFd 77)
    oks <- mapM wakes [110, 109]
    unless (and oks) exitFailure
