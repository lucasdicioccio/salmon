-- | The little decoding a directive needs, on `argonaut-core` alone.
module Salmon.Builtin.Json
  ( Decode
  , field
  , string
  , stringField
  , arrayOf
  , nullable
  ) where

import Prelude

import Data.Argonaut.Core (Json, isNull, toArray, toObject, toString)
import Data.Either (Either, note)
import Data.Bifunctor (lmap)
import Data.Maybe (Maybe(..))
import Data.Traversable (traverse)
import Foreign.Object as Object

type Decode a = Json -> Either String a

field :: forall a. String -> Decode a -> Decode a
field name decode json = do
  o <- note "expected an object" (toObject json)
  x <- note ("missing field " <> name) (Object.lookup name o)
  lmap (\e -> name <> ": " <> e) (decode x)

string :: Decode String
string = note "expected a string" <<< toString

stringField :: String -> Decode String
stringField name = field name string

arrayOf :: forall a. Decode a -> Decode (Array a)
arrayOf decode json = note "expected an array" (toArray json) >>= traverse decode

nullable :: forall a. Decode a -> Decode (Maybe a)
nullable decode json
  | isNull json = pure Nothing
  | otherwise = Just <$> decode json
