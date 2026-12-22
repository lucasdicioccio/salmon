-- | Port of `Salmon.Op.OpGraph` (salmon-core).
-- |
-- | Ported as is. The one thing that changes is not visible here: in Haskell
-- | the usual `meval` is `Identity` and laziness keeps `predecessors`
-- | unevaluated until somebody asks. PureScript is strict, so the pure
-- | evaluation monad has to be `Data.Lazy.Lazy` (see `Salmon.Op.Eval`), or
-- | building one node builds its whole closure, once per path.
module Salmon.Op.OpGraph
  ( OpGraph(..)
  , node
  , predecessors
  , inject
  , overlaid
  ) where

import Prelude

import Salmon.Op.Graph (Graph(..))

newtype OpGraph :: (Type -> Type) -> Type -> Type
newtype OpGraph meval n = OpGraph
  { predecessors :: meval (Graph (OpGraph meval n))
  , node :: n
  }

node :: forall m n. OpGraph m n -> n
node (OpGraph o) = o.node

predecessors :: forall m n. OpGraph m n -> m (Graph (OpGraph m n))
predecessors (OpGraph o) = o.predecessors

instance functorOpGraph :: Functor m => Functor (OpGraph m) where
  map f (OpGraph o) = OpGraph
    { predecessors: map (map (map f)) o.predecessors
    , node: f o.node
    }

instance showOpGraph :: Show n => Show (OpGraph m n) where
  show (OpGraph o) = show o.node

-- | `x` gains `y` as a `Connect`-ed predecessor (`y` must happen before).
inject :: forall m a. Applicative m => OpGraph m a -> OpGraph m a -> OpGraph m a
inject (OpGraph x) y =
  OpGraph x { predecessors = Connect <$> pure (Vertices [ y ]) <*> x.predecessors }

-- | `x` gains `y` as an `Overlay`-ed predecessor (co-occurring, unordered).
overlaid :: forall m a. Applicative m => OpGraph m a -> OpGraph m a -> OpGraph m a
overlaid (OpGraph x) y =
  OpGraph x { predecessors = Overlay <$> pure (Vertices [ y ]) <*> x.predecessors }
