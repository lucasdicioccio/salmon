-- | Port of `Salmon.Builtin.Migrations`, of the migration graph of
-- | `SreBox.PostgresMigrations`, and of the JSON of `Salmon.Op.G`.
module Salmon.Builtin.Migrations
  ( Tree(..)
  , load
  , paths
  , migrate
  , encodeTree
  , decodeTree
  ) where

import Prelude

import Data.Argonaut.Core (Json, fromArray, fromObject, fromString)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (class Foldable, foldMap, foldlDefault, foldrDefault)
import Data.Maybe (maybe)
import Data.String as String
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object as Object
import Salmon.Builtin.Extension (Op, deps, op, realNoop)
import Salmon.Builtin.Json (Decode, arrayOf, field, stringField)
import Salmon.Builtin.Nodes.Filesystem ((</>))
import Salmon.Host as Host
import Salmon.Op.Graph (Graph(..))
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)

-- | `Cofree Graph a`.
data Tree a = Tree a (Graph (Tree a))

instance foldableTree :: Foldable Tree where
  foldMap f (Tree a g) = f a <> below g
    where
    below = case _ of
      Vertices xs -> foldMap (foldMap f) xs
      Connect x y -> below x <> below y
      Overlay x y -> below x <> below y
  foldl f = foldlDefault f
  foldr f = foldrDefault f

paths :: Tree String -> Array String
paths = foldMap Array.singleton

-- | A file and the files its `-- migrate.after: ` lines name, all under one
-- | root. As in Haskell a cycle is not detected and never ends.
load :: String -> String -> Effect (Tree String)
load root name = do
  let path = root </> name
  contents <- Host.readText path
  below <- traverse (load root) (Array.mapMaybe (String.stripPrefix (String.Pattern "-- migrate.after: ")) (String.split (String.Pattern "\n") contents))
  pure (Tree path (Vertices below))

-- | One node per file, each after the files it names.
migrate :: (String -> Op) -> Tree String -> Op
migrate script (Tree path below) = script path `inject` before "" below
  where
  before :: String -> Graph (Tree String) -> Op
  before lineage = case _ of
    Vertices [] -> realNoop
    Vertices xs -> group lineage \_ -> map (migrate script) xs
    Overlay a b -> group lineage \_ -> [ before ("l" <> lineage) a, before ("r" <> lineage) b ]
    Connect a b -> group lineage \_ -> [ before ("l" <> lineage) b `inject` before ("r" <> lineage) a ]
  group lineage xs = op "migrate:deps" (deps xs) _ { ref = mkRef "migration" (path <> "\n" <> lineage) }

encodeTree :: Tree String -> Json
encodeTree (Tree path below) = object
  [ Tuple "node" (object [ Tuple "path" (fromString path) ])
  , Tuple "preds" (graph below)
  ]
  where
  object = fromObject <<< Object.fromFoldable
  graph = case _ of
    Vertices xs -> tagged "Vertices" (fromArray (map encodeTree xs))
    Connect a b -> tagged "Connect" (fromArray [ graph a, graph b ])
    Overlay a b -> tagged "Overlay" (fromArray [ graph a, graph b ])
  tagged tag contents = object [ Tuple "tag" (fromString tag), Tuple "contents" contents ]

decodeTree :: Decode (Tree String)
decodeTree json = do
  path <- field "node" (stringField "path") json
  below <- field "preds" graph json
  pure (Tree path below)
  where
  graph :: Decode (Graph (Tree String))
  graph g = stringField "tag" g >>= case _ of
    "Vertices" -> Vertices <$> field "contents" (arrayOf decodeTree) g
    "Connect" -> pair Connect g
    "Overlay" -> pair Overlay g
    other -> Left ("not a graph: " <> other)
  pair make g = do
    xs <- field "contents" (arrayOf graph) g
    maybe (Left "expected two graphs") Right (make <$> Array.index xs 0 <*> Array.index xs 1)
