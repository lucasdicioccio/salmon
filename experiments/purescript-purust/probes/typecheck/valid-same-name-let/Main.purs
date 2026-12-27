-- purs accepts: valid-same-name with the annotation on a local name.
module Main (main, pick) where

import Prelude

import Effect (Effect)

run :: forall a. (forall r. r -> a) -> Int
run _ = 0

pick :: forall r. r -> Int
pick x = run
  ( \_ ->
      let
        y :: r
        y = x
      in y
  )

main :: Effect Unit
main = pure unit
