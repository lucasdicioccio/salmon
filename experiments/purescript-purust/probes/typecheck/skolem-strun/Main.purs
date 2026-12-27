-- purs: EscapedSkolem. The cell of a finished ST computation.
module Main (main, leaked) where

import Prelude

import Effect (Effect)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef

leaked = ST.run (STRef.new 0)

main :: Effect Unit
main = pure unit
