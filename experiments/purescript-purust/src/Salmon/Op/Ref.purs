-- | Port of `Salmon.Op.Ref` (salmon-ops), reduced.
-- |
-- | **Redesigned**: the Haskell `mkRef` hashes a kind tag and a `Hashable`
-- | key with the `hashable` package, whose hash values are not specified
-- | across versions or platforms and are 64-bit. A port cannot reproduce them,
-- | and PureScript's `Int` is 32-bit. Here a `Ref` is the kind and the key's
-- | text, verbatim. A real port would need a specified hash (and would change
-- | every `Ref` salmon has ever printed).
module Salmon.Op.Ref
  ( Ref
  , unRef
  , mkRef
  ) where

import Prelude

newtype Ref = Ref String

derive newtype instance eqRef :: Eq Ref
derive newtype instance ordRef :: Ord Ref

instance showRef :: Show Ref where
  show (Ref r) = "(Ref " <> show r <> ")"

-- | As in Haskell, where it exists so that an extension can be a Semigroup.
instance semigroupRef :: Semigroup Ref where
  append (Ref a) (Ref b) = Ref (a <> b)

unRef :: Ref -> String
unRef (Ref r) = r

mkRef :: String -> String -> Ref
mkRef kind key = Ref (kind <> ":" <> key)
