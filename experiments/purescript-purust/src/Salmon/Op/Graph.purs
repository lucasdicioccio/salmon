-- | Port of `Salmon.Op.Graph` (salmon-core).
-- |
-- | Ported as is, with one substitution: the Haskell `Vertices [a]` (a lazy
-- | linked list) is an `Array a` here, the idiomatic strict sequence.
-- | The `Show1` instance is replaced by `renderGraph`; the aeson instances are
-- | not ported (see the report).
module Salmon.Op.Graph
  ( Graph(..)
  , renderGraph
  ) where

import Prelude

import Data.Foldable (class Foldable, foldMap, foldl, foldr, intercalate)
import Data.Traversable (class Traversable, sequenceDefault, traverse)

data Graph a
  = Vertices (Array a)
  | Connect (Graph a) (Graph a)
  | Overlay (Graph a) (Graph a)

derive instance eqGraph :: Eq a => Eq (Graph a)
derive instance ordGraph :: Ord a => Ord (Graph a)
derive instance functorGraph :: Functor Graph

-- Written out rather than derived: deriving Foldable/Traversable needs
-- purs >= 0.15.5 and is one more thing to ask of a young frontend.
instance foldableGraph :: Foldable Graph where
  foldMap f = case _ of
    Vertices xs -> foldMap f xs
    Connect a b -> foldMap f a <> foldMap f b
    Overlay a b -> foldMap f a <> foldMap f b
  foldr f z = case _ of
    Vertices xs -> foldr f z xs
    Connect a b -> foldr f (foldr f z b) a
    Overlay a b -> foldr f (foldr f z b) a
  foldl f z = case _ of
    Vertices xs -> foldl f z xs
    Connect a b -> foldl f (foldl f z a) b
    Overlay a b -> foldl f (foldl f z a) b

instance traversableGraph :: Traversable Graph where
  traverse f = case _ of
    Vertices xs -> Vertices <$> traverse f xs
    Connect a b -> Connect <$> traverse f a <*> traverse f b
    Overlay a b -> Overlay <$> traverse f a <*> traverse f b
  sequence = sequenceDefault

instance showGraph :: Show a => Show (Graph a) where
  show = renderGraph show

-- | What the Haskell `Show1` instance prints: `(a->b)` for `Connect`,
-- | `{a,b}` for `Overlay`.
renderGraph :: forall a. (a -> String) -> Graph a -> String
renderGraph f = case _ of
  Vertices xs -> "[" <> intercalate "," (map f xs) <> "]"
  Connect a b -> "(" <> renderGraph f a <> "->" <> renderGraph f b <> ")"
  Overlay a b -> "{" <> renderGraph f a <> "," <> renderGraph f b <> "}"
