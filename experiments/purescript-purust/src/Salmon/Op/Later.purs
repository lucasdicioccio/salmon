-- | The evaluation monads a pure graph can use.
-- |
-- | Round one used `Data.Lazy.Lazy` where Haskell uses `Identity`. `Lazy`
-- | memoises: once walked, every node keeps its built predecessors for as
-- | long as anybody holds the root, and the purust runtime counts references
-- | rather than tracing them, so "nobody needs that any more" is only noticed
-- | when the root goes. `Later` is a plain function: asking twice computes
-- | twice, and nothing is kept.
-- |
-- | A fold that visits a node once asks once per occurrence either way, so
-- | recomputing costs the same steps and the expansion is never resident.
module Salmon.Op.Later
  ( class Deferred
  , later
  , now
  , Later(..)
  ) where

import Prelude

import Data.Lazy (Lazy, defer, force)

newtype Later a = Later (Unit -> a)

instance functorLater :: Functor Later where
  map f (Later g) = Later \_ -> f (g unit)

instance applyLater :: Apply Later where
  apply (Later f) (Later g) = Later \_ -> (f unit) (g unit)

instance applicativeLater :: Applicative Later where
  pure x = Later \_ -> x

instance bindLater :: Bind Later where
  bind (Later g) f = Later \_ -> now (f (g unit))

instance monadLater :: Monad Later

class Applicative m <= Deferred m where
  later :: forall a. (Unit -> a) -> m a
  now :: forall a. m a -> a

instance deferredLazy :: Deferred Lazy where
  later = defer
  now = force

instance deferredLater :: Deferred Later where
  later = Later
  now (Later g) = g unit
