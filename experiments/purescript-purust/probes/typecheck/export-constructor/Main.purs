-- purs: TransitiveExportError. An exported constructor with a hidden argument.
module Main (main, Shown(..)) where

import Prelude

import Effect (Effect)

data Hidden = Hidden

data Shown = Shown Hidden

main :: Effect Unit
main = pure unit
