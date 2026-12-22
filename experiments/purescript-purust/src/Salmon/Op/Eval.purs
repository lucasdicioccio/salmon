-- | Port of `Salmon.Op.Eval` (salmon-core). **Redesigned**, because of
-- | laziness.
-- |
-- | In Haskell, `expand = unfoldM expandOne` in `Identity` gives a lazy
-- | `Cofree`: `Salmon.Op.Dag.foldDag` then forces only the occurrences it
-- | walks, which is what makes it per node instead of per path. PureScript is
-- | strict, so there are two functions here:
-- |
-- | * `expandLazy`, for graphs whose evaluation monad is `Lazy` (the pure
-- |   case), gives an `Expanded`: a node now, and what is below it when asked.
-- |   This is the one that behaves like the Haskell `expand` in `Identity`.
-- | * `expand`, for any monad: the effects have to run to know the
-- |   predecessors, so the whole expansion is built, per path, exactly as the
-- |   Haskell one is in a strict monad. Not stack-safe in the monad's bind for
-- |   deep graphs unless the monad is (no `MonadRec` here).
-- |
-- | `Expanded` is not PureScript's `Cofree`, on purpose. That `Cofree` is a
-- | lazy *pair* of a head and a tail: looking at the head of a cell computes
-- | its tail's first layer too. `foldDag` looks at the head of every
-- | predecessor of every node it walks (for their `Ref`s), so with `Cofree`
-- | each look allocated one cell per grand-predecessor: on a dense graph
-- | (32 dependencies per node) that was 17 times Haskell's memory at 161
-- | nodes, and out of memory at 481. In Haskell the head and the tail of a
-- | `Cofree` cell are separate thunks; `Expanded` says so in its type.
module Salmon.Op.Eval
  ( expand
  , Expanded
  , expandLazy
  , head
  , tail
  , toCofree
  ) where

import Prelude

import Control.Comonad.Cofree (Cofree, deferCofree, mkCofree)
import Data.Lazy (Lazy, force)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Salmon.Op.Graph (Graph)
import Salmon.Op.OpGraph (OpGraph, predecessors)

expand :: forall m n. Monad m => OpGraph m n -> m (Cofree Graph (OpGraph m n))
expand op = do
  preds <- predecessors op
  below <- traverse expand preds
  pure (mkCofree op below)

-- | An expansion whose lower layers are built when first asked for.
data Expanded a = Expanded a (Lazy (Graph (Expanded a)))

head :: forall a. Expanded a -> a
head (Expanded x _) = x

tail :: forall a. Expanded a -> Graph (Expanded a)
tail (Expanded _ below) = force below

expandLazy :: forall n. OpGraph Lazy n -> Expanded (OpGraph Lazy n)
expandLazy op = Expanded op (map (map expandLazy) (predecessors op))

-- | The same tree as a `Cofree`, still built on demand, for the folds of
-- | `Salmon.Op.GraphFold` and `Salmon.FoldBranch`.
toCofree :: forall a. Expanded a -> Cofree Graph a
toCofree e = deferCofree \_ -> Tuple (head e) (map toCofree (tail e))
