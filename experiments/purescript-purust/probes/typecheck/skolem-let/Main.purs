-- purs: TypesDoNotUnify. The same, through an inferred local name.
module Main (main, count) where

import Prelude

import Effect (Effect)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef

count :: Int -> Int
count n = ST.run do
  let cell = ST.run (STRef.new n)
  STRef.read cell

main :: Effect Unit
main = pure unit
