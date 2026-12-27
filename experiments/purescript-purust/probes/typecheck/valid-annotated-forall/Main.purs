-- purs accepts: an annotation's own forall r hides the signature's r, and only inside it.
module Main (main, pick) where

import Prelude

import Effect (Effect)

run :: forall a. (forall r. r -> a) -> Int
run _ = 0

pick :: forall r. r -> r
pick x =
  let
    n = run ((\y -> const 0 (y :: r)) :: forall r. r -> Int)
  in
    if n == 0 then (x :: r) else x

main :: Effect Unit
main = pure unit
