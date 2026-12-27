-- purs: TypesDoNotUnify. The outer r where the callback's own r is wanted.
module Main (main, pick) where

import Prelude

import Effect (Effect)

run :: (forall r. r -> r) -> Int
run _ = 0

pick :: forall r. r -> Int
pick x = run (\_ -> (x :: r))

main :: Effect Unit
main = pure unit
