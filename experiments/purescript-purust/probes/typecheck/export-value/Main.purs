-- purs: TransitiveExportError. An exported value of a type that is not exported.
module Main (main, hidden) where

import Prelude

import Effect (Effect)

data Hidden = Hidden

hidden :: Hidden
hidden = Hidden

main :: Effect Unit
main = pure unit
