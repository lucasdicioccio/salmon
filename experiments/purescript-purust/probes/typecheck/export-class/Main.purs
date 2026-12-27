-- purs: TransitiveExportError. An exported value constrained by a hidden class.
module Main (main, use) where

import Prelude

import Effect (Effect)

class Hidden a where
  secret :: a -> Int

instance Hidden Int where
  secret = identity

use :: forall a. Hidden a => a -> Int
use = secret

main :: Effect Unit
main = pure unit
