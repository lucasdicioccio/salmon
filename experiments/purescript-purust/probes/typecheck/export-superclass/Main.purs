-- purs: TransitiveExportError. An exported class with a hidden superclass.
module Main (main, class Shown, shown) where

import Prelude

import Effect (Effect)

class Hidden a where
  secret :: a -> Int

class Hidden a <= Shown a where
  shown :: a -> Int

main :: Effect Unit
main = pure unit
