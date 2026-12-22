-- | The experiment's entry point. See the README for the commands.
module Main (main) where

import Prelude

import Control.Comonad.Cofree (Cofree, head, tail)
import Data.Array as Array
import Data.Divisible (conquer)
import Data.Foldable (foldl, for_, intercalate, length)
import Data.Functor.Contravariant (cmap)
import Data.Identity (Identity(..))
import Data.Int as Int
import Data.Lazy (Lazy)
import Data.List (List)
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Fixture (EdgeForm(..), Ext, Shape(..), colliderCount, counts, dagOf, generateWith, successors)
import Fixture.Host (args, nowMs)
import Salmon.FoldBranch (foldBranch)
import Salmon.Op.Actions (Actions(..))
import Salmon.Op.Dag (Dag, dagEdges, dagOrder, dependantsOf, dependenciesOf, foldDag, fromMagma, leaves, roots, stuck)
import Salmon.Op.Eval (expand, expandLazy, toCofree)
import Salmon.Op.Graph (Graph(..), renderGraph)
import Salmon.Op.GraphFold (Branch(..), Shape(..), foldWithContext) as GF
import Salmon.Op.OpGraph (OpGraph(..), inject, node, overlaid)
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track(..), bindTracked, mapTracked, pureTracked, trackedGraph, using, using2, (>*<))
import Salmon.Op.Track as Track

main :: Effect Unit
main = do
  argv <- args
  case argv of
    [ "demo" ] -> demo
    [ "fold", shape, size, seed, perMille, edges ] ->
      case parseShape shape, Int.fromString size, Int.fromString seed, Int.fromString perMille, parseEdges edges of
        Just sh, Just n, Just s, Just c, Just e -> fold shape sh n s c e
        _, _, _, _, _ -> usage
    [ "expand-strict", shape, size ] ->
      case parseShape shape, Int.fromString size of
        Just sh, Just n -> expandStrict shape sh n
        _, _ -> usage
    [ "int" ] -> ints
    _ -> usage

usage :: Effect Unit
usage = do
  log "usage: demo | fold SHAPE SIZE SEED COLLISIONS_PER_MILLE vertices|connect|overlay | expand-strict SHAPE SIZE | int"
  log "shapes: chain fan tree2 diamonds2 layered8x2 random8x3 dense32"

parseShape :: String -> Maybe Shape
parseShape = case _ of
  "chain" -> Just Chain
  "fan" -> Just Fan
  "tree2" -> Just (Tree 2)
  "diamonds2" -> Just (Diamonds 2)
  "layered8x2" -> Just (Layered 8 2)
  "random8x3" -> Just (RandomLayered 8 3)
  "dense32" -> Just (Layered 32 32)
  _ -> Nothing

parseEdges :: String -> Maybe EdgeForm
parseEdges = case _ of
  "vertices" -> Just AsVertices
  "connect" -> Just AsConnect
  "overlay" -> Just AsOverlay
  _ -> Nothing

-------------------------------------------------------------------------------
-- Checksums that stay below 2^31 at every step, so they mean the same with
-- 32-bit and 64-bit integers.

type Sum = { a :: Int, b :: Int }

zero' :: Sum
zero' = { a: 7, b: 11 }

feed :: Sum -> Int -> Sum
feed s x =
  { a: (s.a * 1009 + (x `mod` 999983)) `mod` 999983
  , b: (s.b * 2003 + (x `mod` 1000003)) `mod` 1000003
  }

showSum :: Sum -> String
showSum s = show s.a <> "-" <> show s.b

numOf :: Dag Ext -> Ref -> Int
numOf dag r = case Map.lookup r dag.nodes of
  Just act -> act.extension.num
  Nothing -> -1

adjacencySum :: Dag Ext -> (Dag Ext -> Ref -> List Ref) -> Sum
adjacencySum dag side =
  foldl (\s r -> feed (foldl (\s' d -> feed s' (numOf dag d + 1)) (feed s (numOf dag r + 1)) (side dag r)) 0) zero' (dagOrder dag)

describe :: Dag Ext -> String
describe dag =
  intercalate " "
    [ "nodes=" <> show (Map.size dag.nodes)
    , "edges=" <> show (foldl (\k ds -> k + List.length ds) 0 dag.dependencies)
    , "roots=" <> show (List.length (roots dag))
    , "leaves=" <> show (List.length (leaves dag))
    , "order=" <> showSum (foldl (\s r -> feed s (numOf dag r)) zero' (dagOrder dag))
    , "deps=" <> showSum (adjacencySum dag dependenciesOf)
    , "dependants=" <> showSum (adjacencySum dag dependantsOf)
    ]

-- | Enough to have the whole `Dag` built: every key, every edge list.
weigh :: forall ext. Dag ext -> String
weigh dag =
  "nodes=" <> show (Map.size dag.nodes)
    <> " edges="
    <> show (foldl (\k ds -> k + List.length ds) 0 dag.dependencies)
    <> " back="
    <> show (foldl (\k ds -> k + List.length ds) 0 dag.dependants)
    <> " order="
    <> show (List.length dag.orderRev)

sameAct :: forall r. { shorthand :: String, extension :: { help :: String | r } } -> { shorthand :: String, extension :: { help :: String | r } } -> Boolean
sameAct x y = x.shorthand == y.shorthand && x.extension.help == y.extension.help

ms :: Number -> String
ms t = show (Int.round (t * 1000.0)) <> "us"

-- | Expand lazily and fold, then check the result three ways: against the
-- | closed-form counts, against `dagOf` (no shared code), and by rebuilding
-- | it with `fromMagma`.
fold :: String -> Shape -> Int -> Int -> Int -> EdgeForm -> Effect Unit
fold name shape size seed perMille edges = do
  let opts = { edges, collisionsPerMille: perMille }
  let root = generateWith opts shape size seed
  t0 <- nowMs
  let dag = foldDag sameAct (expandLazy root)
  log ("folded: " <> weigh dag)
  t1 <- nowMs
  let line = describe dag
  log ("shape=" <> name <> " size=" <> show size <> " seed=" <> show seed <> " " <> line)
  t1' <- nowMs
  t2a <- nowMs
  let reference = dagOf root
  log ("dagOf: " <> weigh reference)
  t2 <- nowMs
  log ("dagOf=" <> verdict (perMille /= 0 || describe reference == line))
  t2' <- nowMs
  let stuckUp = Set.size (stuck dependenciesOf dag)
  log ("stuck=" <> show stuckUp)
  t3 <- nowMs
  let again = fromMagma dag.nodes (dagEdges dag)
  let againEdges = Set.size (dagEdges again)
  let expected = counts shape size
  log ("fromMagma=" <> verdict (againEdges == expected.edges && Map.size again.nodes == expected.nodes))
  t4 <- nowMs
  let
    conflictSum = foldl
      (\s c -> feed (feed s c.kept.extension.num) (if c.kept.extension.help == "graph fixture node" then 1 else 2))
      zero'
      dag.conflicts
  log ("conflicts=" <> show (List.length dag.conflicts) <> " conflictsum=" <> showSum conflictSum)
  log
    ( "counts=" <> verdict (expected.nodes == Map.size dag.nodes && expected.edges == Set.size (dagEdges dag))
        <> " colliders="
        <> verdict (colliderCount opts shape size == List.length dag.conflicts)
    )
  log
    ( "time: fold=" <> ms (t1 - t0) <> " sums=" <> ms (t1' - t1) <> " dagOf=" <> ms (t2 - t2a) <> " stuck=" <> ms (t3 - t2') <> " fromMagma=" <> ms (t4 - t3)
    )
  where
  verdict ok = if ok then "ok" else "MISMATCH"

-- | The strict, monadic `expand` in `Identity`: builds every occurrence.
expandStrict :: String -> Shape -> Int -> Effect Unit
expandStrict name shape size = do
  let next = successors shape size 0
  let
    strict :: Int -> OpGraph Identity Int
    strict i = OpGraph { predecessors: Identity (Vertices (map strict (next i))), node: i }
  t0 <- nowMs
  let tree = unwrap (expand (strict 0))
  let occurrences = GF.foldWithContext unit (\_ _ _ -> [ 1 ]) (\_ _ _ -> unit) tree
  let k = (length occurrences) :: Int
  log ("shape=" <> name <> " size=" <> show size <> " occurrences=" <> show k)
  t1 <- nowMs
  log ("time: expand-strict=" <> ms (t1 - t0))

-- | What `Int` is: PureScript specifies 32-bit wrapping arithmetic.
ints :: Effect Unit
ints = do
  argv <- args
  let one = Array.length argv
  log ("2147483647+1=" <> show (2147483646 + one + 1))
  log ("65536*65536=" <> show ((65535 + one) * 65536))
  log ("46341*46341=" <> show ((46340 + one) * 46341))

-------------------------------------------------------------------------------
-- A small graph built with every combinator of salmon-core, printed the same
-- way by the Haskell reference.

type DExt = { ref :: Ref, help :: String }

type DOp = OpGraph Lazy (Actions DExt)

leaf :: String -> DOp
leaf name = OpGraph
  { predecessors: pure (Vertices [])
  , node: Actions { shorthand: name, extension: { ref: mkRef "demo" name, help: "demo node " <> name } }
  }

nameOf :: DOp -> String
nameOf o = case node o of
  Actionless -> "_"
  Actions act -> act.shorthand

renderTree :: Cofree Graph DOp -> String
renderTree c = nameOf (head c) <> renderGraph renderTree (tail c)

demo :: Effect Unit
demo = do
  let
    base = leaf "base"
    disk = leaf "disk" `inject` base
    database :: Track Lazy (Actions DExt) String
    database = Track \db -> leaf ("db-" <> db) `inject` disk
    user :: Track Lazy (Actions DExt) String
    user = Track \who -> leaf ("user-" <> who) `overlaid` base
    both :: Track Lazy (Actions DExt) (Tuple String String)
    both = database >*< user
    pair = pureTracked both (Tuple "main" "alice")
    port = mapTracked (const 5432) pair
    url = bindTracked port \p -> pureTracked (cmap show (Track \s -> leaf ("listen-" <> s) `inject` base)) p
    app = using url \p -> leaf ("app-" <> show p)
    migrate = using2 pair url \(Tuple (Tuple db _) p) -> leaf ("migrate-" <> db <> "-" <> show p)
    nothing = Track.run (conquer :: Track Lazy (Actions DExt) Unit) unit
    top = leaf "top" `inject` app `overlaid` migrate `inject` nothing `inject` trackedGraph pair
    expanded = expandLazy top
    tree = toCofree expanded
    dag = foldDag sameAct expanded
    name r = case Map.lookup r dag.nodes of
      Just act -> act.shorthand
      Nothing -> "?"
  log ("tree: " <> renderTree tree)
  log ("order: " <> intercalate " " (map name (dagOrder dag)))
  for_ (dagOrder dag) \r ->
    log ("  " <> name r <> " <- " <> intercalate "," (map name (dependenciesOf dag r)) <> " | -> " <> intercalate "," (map name (dependantsOf dag r)))
  log ("roots: " <> intercalate " " (map name (roots dag)))
  log ("leaves: " <> intercalate " " (map name (leaves dag)))
  log ("conflicts: " <> show (List.length dag.conflicts))
  let
    shapes = GF.foldWithContext 0
      (\depth shape o -> [ show depth <> shapeName shape <> nameOf o ])
      (\depth branch _ -> depth + branchWeight branch)
      tree
  log ("contexts: " <> intercalate " " shapes)
  let paths = foldBranch (\pfx o -> pfx <> "/" <> nameOf o) "" tree
  log ("paths: " <> intercalate " " (GF.foldWithContext unit (\_ _ p -> [ p ]) (\_ _ _ -> unit) paths))
  where
  shapeName = case _ of
    GF.SVertices -> "v:"
    GF.SOverlay -> "o:"
    GF.SConnect -> "c:"
  branchWeight = case _ of
    GF.FromVertices -> 1
    GF.FromOverlayL -> 10
    GF.FromOverlayR -> 100
    GF.FromConnectL -> 1000
    GF.FromConnectR -> 10000
