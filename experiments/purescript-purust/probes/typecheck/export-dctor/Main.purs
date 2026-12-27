-- purs: TransitiveDctorExportError. Some of the constructors of a type.
module Main (main, Shape(Round)) where

import Prelude

import Effect (Effect)

data Shape = Round | Square

main :: Effect Unit
main = pure unit
