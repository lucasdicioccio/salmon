-- purs: EscapedSkolem. valid-region-unused, with the name given to a function that takes any region.
module Main (main, zero') where

import Prelude

import Effect (Effect)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef

ignore :: forall s. STRef.STRef s Int -> Int
ignore _ = 0

zero' :: Int -> Int
zero' n =
  let
    cell = ST.run (STRef.new n)
  in
    ignore cell

main :: Effect Unit
main = pure unit
