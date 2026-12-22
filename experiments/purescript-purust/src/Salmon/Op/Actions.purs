-- | Port of `Salmon.Op.Actions` (salmon-core). Ported as is; `Text` is `String`.
module Salmon.Op.Actions
  ( Actions(..)
  , Act
  , ShortHand
  ) where

import Prelude

type ShortHand = String

-- | A record rather than a data type: row polymorphism then replaces the
-- | `HasField "ref" ext Ref` constraint `Salmon.Op.Dag` uses in Haskell.
type Act extension =
  { shorthand :: ShortHand
  , extension :: extension
  }

data Actions e
  = Actionless
  | Actions (Act e)

instance functorActions :: Functor Actions where
  map _ Actionless = Actionless
  map f (Actions a) = Actions { shorthand: a.shorthand, extension: f a.extension }

instance semigroupActions :: Semigroup e => Semigroup (Actions e) where
  append Actionless b = b
  append a Actionless = a
  append (Actions a) (Actions b) = Actions
    { shorthand: a.shorthand <> "|" <> b.shorthand
    , extension: a.extension <> b.extension
    }

instance monoidActions :: Semigroup e => Monoid (Actions e) where
  mempty = Actionless
