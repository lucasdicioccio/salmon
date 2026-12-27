-- purs accepts, purust 1.2.0 does not: the signature's type variable has the
-- name (r) of the one in the type of the function called (ST.run's region).
module Main (main, pick) where

import Prelude

import Effect (Effect)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array

pick :: forall r. Array r -> Int
pick xs = ST.run do
  cell <- STRef.new (xs :: Array r)
  Array.length <$> STRef.read cell

main :: Effect Unit
main = pure unit
