-- purs accepts this one, although the argument returns what it was given.
module Main (main, bad) where

import Prelude

import Effect (Effect)

with :: forall a. (forall b. b -> a) -> Int
with _ = 0

bad :: Int
bad = with (\x -> x)

main :: Effect Unit
main = pure unit
