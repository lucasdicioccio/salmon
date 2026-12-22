-- | Port of `Salmon.Op.Track` (salmon-core).
-- |
-- | Ported as is: `Contravariant`/`Divisible` come from the pure PureScript
-- | package `contravariant` (`Divide` and `Divisible` are two classes there).
-- | Haskell tuples become `Tuple`; `using3`'s triple is a nested `Tuple`.
module Salmon.Op.Track
  ( Track(..)
  , run
  , (>*<)
  , tracking
  , Tracked(..)
  , pureTracked
  , trackedGraph
  , trackedObj
  , mapTracked
  , apTracked
  , bindTracked
  , using
  , using2
  , using3
  ) where

import Prelude

import Data.Divide (class Divide, divided)
import Data.Divisible (class Divisible)
import Data.Functor.Contravariant (class Contravariant)
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested (type (/\), (/\))
import Salmon.Op.Graph (Graph(..))
import Salmon.Op.OpGraph (OpGraph(..), inject, overlaid)

infixr 5 divided as >*<

-- | A promise to make an `OpGraph` by consuming a given item.
newtype Track :: (Type -> Type) -> Type -> Type -> Type
newtype Track m n a = Track (a -> OpGraph m n)

run :: forall m n a. Track m n a -> a -> OpGraph m n
run (Track f) = f

instance contravariantTrack :: Contravariant (Track m n) where
  cmap f s = Track (run s <<< f)

instance divideTrack :: (Applicative m, Monoid n) => Divide (Track m n) where
  divide f t1 t2 = Track \a ->
    let
      Tuple h k = f a
      x = run t1 h
      y = run t2 k
    in
      OpGraph { predecessors: pure (Vertices [ x, y ]), node: mempty }

instance divisibleTrack :: (Applicative m, Monoid n) => Divisible (Track m n) where
  conquer = Track (const (OpGraph { predecessors: pure (Vertices []), node: mempty }))

tracking
  :: forall m n z a b
   . Applicative m
  => Track m n z
  -> (a -> Tuple b z)
  -> a
  -> (b -> OpGraph m n)
  -> OpGraph m n
tracking t f arg use =
  let
    Tuple b z = f arg
  in
    use b `inject` run t z

data Tracked :: (Type -> Type) -> Type -> Type -> Type
data Tracked m n a = Tracked (Track m n a) a

pureTracked :: forall m n a. Track m n a -> a -> Tracked m n a
pureTracked = Tracked

trackedGraph :: forall m n a. Tracked m n a -> OpGraph m n
trackedGraph (Tracked t obj) = run t obj

trackedObj :: forall m n a. Tracked m n a -> a
trackedObj (Tracked _ obj) = obj

-- | A quasi-functor which records all dependencies at the point of mapping.
mapTracked :: forall m n a b. (a -> b) -> Tracked m n a -> Tracked m n b
mapTracked f t = Tracked (Track (const (trackedGraph t))) (f (trackedObj t))

apTracked :: forall m n a b. Applicative m => Tracked m n (a -> b) -> Tracked m n a -> Tracked m n b
apTracked tf ta =
  Tracked (Track (const (trackedGraph tf `overlaid` trackedGraph ta))) ((trackedObj tf) (trackedObj ta))

bindTracked :: forall m n a b. Applicative m => Tracked m n a -> (a -> Tracked m n b) -> Tracked m n b
bindTracked ta f =
  let
    tb = f (trackedObj ta)
  in
    Tracked (Track (const (trackedGraph tb `inject` trackedGraph ta))) (trackedObj tb)

using :: forall m n a. Applicative m => Tracked m n a -> (a -> OpGraph m n) -> OpGraph m n
using (Tracked t obj) use = tracking t (\a -> Tuple a a) obj use

using2
  :: forall m n a b
   . Applicative m
  => Tracked m n a
  -> Tracked m n b
  -> (Tuple a b -> OpGraph m n)
  -> OpGraph m n
using2 t1 t2 use =
  use (Tuple (trackedObj t1) (trackedObj t2)) `inject` (trackedGraph t1 `overlaid` trackedGraph t2)

using3
  :: forall m n a b c
   . Applicative m
  => Tracked m n a
  -> Tracked m n b
  -> Tracked m n c
  -> (a /\ b /\ c -> OpGraph m n)
  -> OpGraph m n
using3 t1 t2 t3 use =
  use (trackedObj t1 /\ trackedObj t2 /\ trackedObj t3)
    `inject` (trackedGraph t1 `overlaid` trackedGraph t2 `overlaid` trackedGraph t3)
