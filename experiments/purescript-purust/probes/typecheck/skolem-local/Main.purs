-- purs: EscapedSkolem? An inferred local function over the array of the ST
-- block around it: what the first DagCompact did (see also dagcompact-* in checks.sh).
module Main (main, total) where

import Prelude

import Effect (Effect)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array.ST as STArray

total :: Array Int -> Int
total xs = ST.run do
  cells <- STArray.thaw xs
  size <- STArray.length cells
  sum <- STRef.new 0
  addAll size cells sum
  STRef.read sum
  where
  addAll n cells sum = ST.for 0 n \i -> do
    x <- STArray.peek i cells
    void (STRef.modify (_ + plain x) sum)
  plain _ = 1

main :: Effect Unit
main = pure unit
