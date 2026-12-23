-- | What the foreign-function layer costs: the same small actions as
-- | `salmon-purs-ref ffi` (`haskell-ref`), timed in a loop.
-- |
-- |   ffi call|spawn|read|nub|set N [PATH]
-- |
-- | `nub` and `set` are not foreign functions: two ways to drop duplicates
-- | from N two-field records, for what `Array.nub` costs under purust.
module Migrator.Bench (main) where

import Prelude

import Control.Monad.ST.Ref as STRef
import Control.Monad.ST as ST
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Effect (Effect, forE)
import Effect.Console (log)
import Effect.Exception (throw)
import Salmon.Builtin.Nodes.Binary (exec, proc)
import Salmon.Host as Host

main :: Effect Unit
main = do
  words <- Host.args
  case words of
    [ "call", n ] | Just k <- Int.fromString n -> timed "call" k $ inside \_ ->
      when (asciiCalls k /= k) (throw "wrong count")
    [ "spawn", n ] | Just k <- Int.fromString n -> timed "spawn" k $ forE 0 k \_ -> exec (proc "true" [])
    [ "nub", n ] | Just k <- Int.fromString n -> timed "nub" k $ inside \_ ->
      when (Array.length (Array.nub (map pair (Array.range 1 k))) /= k) (throw "wrong count")
    [ "set", n ] | Just k <- Int.fromString n -> timed "set" k $ inside \_ ->
      when (Array.length (Array.fromFoldable (Set.fromFoldable (map pair (Array.range 1 k)))) /= k) (throw "wrong count")
    [ "read", n, path ] | Just k <- Int.fromString n -> timed "read" k $ forE 0 k \_ -> do
      text <- Host.readText path
      when (text == "") (throw "empty")
    _ -> throw ("usage: call|spawn|read|nub|set N [PATH], not " <> show (Array.length words) <> " words")

-- | Compute while the action runs: an argument is evaluated before it.
inside :: (Unit -> Effect Unit) -> Effect Unit
inside f = Host.nowMs >>= \_ -> f unit

timed :: String -> Int -> Effect Unit -> Effect Unit
timed name n action = do
  a <- Host.nowMs
  action
  b <- Host.nowMs
  peak <- Host.residentPeakKb
  log (name <> "\tn=" <> show n <> "\tper_us=" <> show ((b - a) * 1000.0 / Int.toNumber n) <> "\tpeak_kb=" <> show peak)

pair :: Int -> { a :: Int, b :: Int }
pair i = { a: i, b: i }

asciiCalls :: Int -> Int
asciiCalls n = ST.run do
  hits <- STRef.new 0
  ST.for 0 n \i -> when (Host.isAscii (if i < 0 then "é" else "abcdefgh")) (void (STRef.modify (_ + 1) hits))
  STRef.read hits
