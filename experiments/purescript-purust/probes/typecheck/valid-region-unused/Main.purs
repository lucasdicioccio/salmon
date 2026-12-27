-- purs accepts, though the region leaves its ST.run: the name is never used
-- (skolem-let uses it, and is rejected).
module Main (main, zero') where

import Prelude

import Effect (Effect)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef

zero' :: Int -> Int
zero' n =
  let
    cell = ST.run (STRef.new n)
  in
    0

main :: Effect Unit
main = pure unit
