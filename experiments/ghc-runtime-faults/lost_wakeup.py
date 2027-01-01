# python3 lost_wakeup.py 3000 > LostWakeup.hs : a program with 3000 string literals at the top level. Each is used
# once, because a literal is unpacked only once in a process.
import sys

n = int(sys.argv[1])
print('''{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -fno-omit-yields #-}
-- GHC #26324: threads that wait for a string literal another thread is unpacking, and are never woken.
module Main (main) where

import Control.Concurrent
import Control.Exception (evaluate)
import Control.Monad
import Data.IORef
import GHC.Exts (lazy)
import System.Exit
import System.IO
import System.Timeout (timeout)

threads :: Int
threads = 3

-- Use the literal under d small stack frames, so that at some depths the stack is full just there.
under :: Int -> String -> Int
under 0 s = case lazy s of { [] -> 0; (_ : _) -> 1 }
under d s = case under (d - 1) s of { r -> if r > 1000000 then 0 else r + 1 }
{-# NOINLINE under #-}

delay :: Int -> IO ()
delay 0 = pure ()
delay n = delay (n - 1)
{-# NOINLINE delay #-}

-- All threads use the same literal at almost the same time. Do they all come back?
oneLiteral :: Int -> String -> IO Bool
oneLiteral i s = do
    ready <- newIORef (0 :: Int)
    go <- newIORef False
    done <- newEmptyMVar
    forM_ [0 .. threads - 1] $ \\t -> forkOn (t + 1) $ do
        atomicModifyIORef' ready (\\n -> (n + 1, ()))
        let spin = readIORef go >>= \\g -> unless g spin
        spin
        delay (if t == 0 then 0 else (i * (t * 7919 + 31)) `mod` 1500)
        _ <- evaluate (under (i `mod` 100) s)
        putMVar done ()
    let wait = readIORef ready >>= \\n -> when (n < threads) (yield >> wait)
    wait
    writeIORef go True
    r <- timeout 2000000 (replicateM_ threads (takeMVar done))
    case r of
      Just () -> pure True
      Nothing -> do
        putStrLn ("HANG at literal " <> show i <> ": after 2 s not all threads that use it came back")
        pure False

main :: IO ()
main = hSetBuffering stdout LineBuffering >> loop 0 literals
  where
    loop :: Int -> [String] -> IO ()
    loop !i [] = putStrLn ("ok: " <> show i <> " literals, nothing hung")
    loop !i (s : ss) = do
        ok <- oneLiteral i s
        if ok then loop (i + 1) ss else exitWith (ExitFailure 1)
''')
for i in range(n):
    print(f's{i} :: String\ns{i} = "literal number {i}"\n{{-# NOINLINE s{i} #-}}')
print('literals :: [String]\nliterals = [' + ', '.join(f's{i}' for i in range(n)) + ']\n{-# NOINLINE literals #-}')
