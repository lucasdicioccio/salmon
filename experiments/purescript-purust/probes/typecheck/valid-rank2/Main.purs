-- purs accepts: each region stays where it belongs.
module Main (main, total, swap) where

import Prelude

import Effect (Effect)
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef

bump :: forall r. STRef r Int -> ST r Unit
bump cell = void (STRef.modify (_ + 1) cell)

total :: Int -> Int
total n = ST.run do
  cell <- STRef.new 0
  let go = bump cell
  ST.for 0 n \_ -> go
  STRef.read cell

swap :: (forall a. a -> a) -> { a :: Int, b :: String }
swap f = { a: f 1, b: f "x" }

main :: Effect Unit
main = pure unit
