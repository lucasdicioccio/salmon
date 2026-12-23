-- | Port of `Salmon.Op.Ref` (salmon-ops), reduced.
-- |
-- | **Redesigned**: the Haskell `mkRef` hashes a kind tag and a `Hashable`
-- | key with the `hashable` package, whose hash values are not specified
-- | across versions or platforms, so a port cannot reproduce them (and every
-- | `Ref` salmon has ever printed would change). Like Haskell's, a `Ref` here
-- | is the text of a 64-bit hash, of `kind`, a NUL, and `key`; the hash
-- | (FNV-1a, then the splitmix64 finaliser) is spelled out in `Ref.rs`.
-- |
-- | Round one used the kind and the key verbatim. The hash is 11 base64url
-- | characters, and a string of up to 15 bytes is stored inside a purust
-- | value: no allocation per `Ref`, where the verbatim text took two.
module Salmon.Op.Ref
  ( Ref
  , unRef
  , mkRef
  , bucketOf
  ) where

import Prelude

newtype Ref = Ref String

derive newtype instance eqRef :: Eq Ref
derive newtype instance ordRef :: Ord Ref

instance showRef :: Show Ref where
  show (Ref r) = "(Ref " <> show r <> ")"

-- | As in Haskell, where it exists so that an extension can be a Semigroup.
instance semigroupRef :: Semigroup Ref where
  append (Ref a) (Ref b) = mkRef a b

unRef :: Ref -> String
unRef (Ref r) = r

mkRef :: String -> String -> Ref
mkRef kind key = Ref (hashText kind key)

-- | A non-negative number of 30 bits for hash tables keyed by `Ref`.
bucketOf :: Ref -> Int
bucketOf (Ref r) = bucket r

foreign import hashText :: String -> String -> String
foreign import bucket :: String -> Int
