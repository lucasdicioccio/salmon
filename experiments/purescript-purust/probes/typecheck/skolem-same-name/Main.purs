-- purs: rejected. skolem-let, in a function whose own type variable is also
-- called r: the outer r must not make the inner one legal.
module Main (main, count) where

import Prelude

import Effect (Effect)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef

count :: forall r. r -> Int
count x = ST.run do
  let cell = ST.run (STRef.new (x :: r))
  _ <- STRef.read cell
  pure 0

main :: Effect Unit
main = pure unit
