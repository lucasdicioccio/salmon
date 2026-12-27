-- purs accepts: valid-same-name with the variable called a.
module Main (main, pick) where

import Prelude

import Effect (Effect)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array

pick :: forall a. Array a -> Int
pick xs = ST.run do
  cell <- STRef.new (xs :: Array a)
  Array.length <$> STRef.read cell

main :: Effect Unit
main = pure unit
