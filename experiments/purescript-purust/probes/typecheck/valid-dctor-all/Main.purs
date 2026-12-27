-- purs accepts: all the constructors of a type, by name.
module Main (main, Shape(Round, Square)) where

import Prelude

import Effect (Effect)

data Shape = Round | Square

main :: Effect Unit
main = pure unit
