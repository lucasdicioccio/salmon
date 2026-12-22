-- | Port of `Salmon.FoldBranch` (salmon-core). Ported as is; the result is
-- | deferred cell by cell so it stays as lazy as its input.
module Salmon.FoldBranch (foldBranch) where

import Prelude

import Control.Comonad.Cofree (Cofree, deferCofree, head, tail)
import Data.Tuple (Tuple(..))

foldBranch :: forall t item accum. Functor t => (accum -> item -> accum) -> accum -> Cofree t item -> Cofree t accum
foldBranch f pfx c = deferCofree \_ ->
  let
    path = f pfx (head c)
  in
    Tuple path (map (foldBranch f path) (tail c))
