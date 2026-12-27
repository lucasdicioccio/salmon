-- purs accepts: valid-same-name without a library.
module Main (main, pick) where

import Prelude

import Effect (Effect)

run :: forall a. (forall r. r -> a) -> Int
run _ = 0

pick :: forall r. r -> Int
pick x = run (\_ -> (x :: r))

main :: Effect Unit
main = pure unit
