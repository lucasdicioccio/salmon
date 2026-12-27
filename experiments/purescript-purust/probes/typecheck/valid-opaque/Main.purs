-- purs accepts: a type exported without its constructors, which are over a hidden one.
module Main (main, Shown, make) where

import Prelude

import Effect (Effect)

data Hidden = Hidden

data Shown = Shown Hidden

make :: Shown
make = Shown Hidden

main :: Effect Unit
main = pure unit
