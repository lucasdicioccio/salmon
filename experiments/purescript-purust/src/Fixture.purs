-- | Port of `Test.GraphFixture` (salmon-ops-recipes, test tree): the same
-- | unfold, so the same graphs, for comparing the two folds.
-- |
-- | Differences from the Haskell module:
-- |
-- | * nodes carry `{ ref, num, help }` instead of a salmon `Extension`;
-- | * the evaluation monad is `Lazy` or `Later` where Haskell uses `Identity`;
-- | * the seed is an `Int` (non-negative) and the 64-bit draws are foreign
-- |   (`Fixture.Mix`);
-- | * `optCollisions` is a per-mille `Int` instead of a `Rational`;
-- | * `counts` gives nodes and edges only (the occurrence counts outgrow
-- |   every fixed-width integer, and Haskell's `Integer` has no counterpart
-- |   in the packages used here).
module Fixture
  ( Shape(..)
  , EdgeForm(..)
  , Options
  , Ext
  , Op
  , defaultOptions
  , counts
  , colliderCount
  , successors
  , generateWith
  , dagOf
  , nodeRef
  , nodeName
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, foldr)
import Data.List (List(..), (:))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Fixture.Mix (drawSalted, drawT, mulAddMod)
import Salmon.Op.Actions (Act, Actions(..))
import Salmon.Op.Dag (Dag)
import Salmon.Op.Graph (Graph(..))
import Salmon.Op.Later (class Deferred, later, now)
import Salmon.Op.OpGraph (OpGraph(..), node, predecessors)
import Salmon.Op.Ref (Ref, mkRef)

data Shape
  = Chain
  | Fan
  | Tree Int
  | Diamonds Int
  | Layered Int Int
  | RandomLayered Int Int

data Layout
  = LChain Int
  | LFan Int
  | LTree Int Int
  | LDiamonds Int Int
  | LLayered Boolean Int Int Int

layout :: Shape -> Int -> Layout
layout shape size =
  case shape of
    Chain -> LChain n
    Fan -> LFan n
    Tree b -> LTree (max 1 b) n
    Diamonds w ->
      let
        w' = max 1 w
      in
        LDiamonds ((n - 1) / (w' + 1)) w'
    Layered w k -> layered false w k
    RandomLayered w k -> layered true w k
  where
  n = max 1 size
  layered random w k =
    let
      w' = max 1 w
    in
      LLayered random ((n - 1) / w') w' (max 1 (min w' k))

-- | Distinct nodes and distinct edges, in closed form.
counts :: Shape -> Int -> { nodes :: Int, edges :: Int }
counts shape size =
  case layout shape size of
    LChain n -> { nodes: n, edges: n - 1 }
    LFan n -> { nodes: n, edges: n - 1 }
    LTree _ n -> { nodes: n, edges: n - 1 }
    LDiamonds k w -> { nodes: 1 + k * (w + 1), edges: 2 * k * w }
    LLayered _ 0 _ _ -> { nodes: 1, edges: 0 }
    LLayered _ l w k -> { nodes: 1 + l * w, edges: w + (l - 1) * w * k }

-- | `a .. b`, empty when `b < a` (`Array.range` counts down instead).
fromTo :: Int -> Int -> Array Int
fromTo a b = if b < a then [] else Array.range a b

successors :: Shape -> Int -> Int -> Int -> Array Int
successors shape size seed =
  case layout shape size of
    LChain n -> \i -> if i >= 0 && i + 1 < n then [ i + 1 ] else []
    LFan n -> \i -> if i == 0 then fromTo 1 (n - 1) else []
    LTree b n -> \i -> if i < 0 then [] else Array.takeWhile (_ < n) (fromTo (b * i + 1) (b * i + b))
    LDiamonds k w -> \i ->
      let
        q = i / (w + 1)
        r = i `mod` (w + 1)
      in
        if i < 0 || q > k || (q == k && r /= 0) then []
        else if r == 0 then (if q < k then fromTo (i + 1) (i + w) else [])
        else [ (q + 1) * (w + 1) ]
    LLayered random l w k -> \i ->
      if i == 0 then (if l > 0 then fromTo 1 w else [])
      else
        let
          layer = (i - 1) / w
          p = (i - 1) `mod` w
          below q = 1 + (layer + 1) * w + q
        in
          if i < 0 || layer + 1 >= l then []
          else map below
            ( if random then drawn seed w k layer p
              else map (\j -> (p + j) `mod` w) (fromTo 0 (k - 1))
            )

drawn :: Int -> Int -> Int -> Int -> Int -> Array Int
drawn seed w k layer p = Array.cons p (map (\o -> (p + o) `mod` w) (Set.toUnfoldable offsets))
  where
  n = w - 1
  offsets = foldl pick Set.empty (fromTo (n - (k - 1) + 1) n)
  pick acc j =
    let
      t = drawT seed layer p j
    in
      if Set.member t acc then Set.insert j acc else Set.insert t acc

data EdgeForm = AsVertices | AsConnect | AsOverlay

type Options =
  { edges :: EdgeForm
  , collisionsPerMille :: Int
  }

defaultOptions :: Options
defaultOptions = { edges: AsVertices, collisionsPerMille: 0 }

type Ext = { ref :: Ref, num :: Int, help :: String }

type Op m = OpGraph m (Actions Ext)

nodeRef :: Int -> Ref
nodeRef i = mkRef "graph-fixture" (show i)

nodeName :: Int -> String
nodeName i = "n" <> show i

colliderCount :: Options -> Shape -> Int -> Int
colliderCount opts shape size =
  -- at most 1 000 000 * 1000, which fits in 32 bits
  (max 0 (min 1000 opts.collisionsPerMille) * ((counts shape size).nodes - 1)) / 1000

isCollider :: Options -> Shape -> Int -> Int -> Int -> Boolean
isCollider opts shape size seed =
  if wanted <= 0 then const false
  else \i -> i >= 1 && i <= others && mulAddMod a (i - 1) b others < wanted
  where
  others = (counts shape size).nodes - 1
  wanted = colliderCount opts shape size
  b = drawSalted seed 0 others
  a = coprimeFrom (max 1 (drawSalted seed 1 others))
  coprimeFrom c = if gcd c others == 1 then c else coprimeFrom (c + 1)

generateWith :: forall m. Deferred m => Options -> Shape -> Int -> Int -> Op m
generateWith opts shape size seed = declared 0
  where
  next = successors shape size seed
  collides = isCollider opts shape size seed

  declared :: Int -> Op m
  declared i = OpGraph
    { predecessors: later \_ -> written (Array.concatMap declarations (next i))
    , node: Actions { shorthand: nodeName i, extension: { ref: nodeRef i, num: i, help: "graph fixture node" } }
    }

  declarations j = if collides j then [ declared j, impostor j ] else [ declared j ]

  impostor :: Int -> Op m
  impostor j = OpGraph
    { predecessors: pure (Vertices [])
    , node: Actions { shorthand: nodeName j, extension: { ref: nodeRef j, num: j, help: "graph fixture node (colliding declaration)" } }
    }

  written :: Array (Op m) -> Graph (Op m)
  written xs = case opts.edges of
    AsVertices -> Vertices xs
    AsConnect -> foldr (\x acc -> Connect (Vertices [ x ]) acc) (Vertices []) xs
    AsOverlay -> foldr (\x acc -> Overlay (Vertices [ x ]) acc) (Vertices []) xs

-- | The `Dag` folding a graph gives, built by visiting each node once from
-- | the unexpanded graph: shares no code with `Salmon.Op.Dag.foldDag`, which
-- | it is compared against. First declaration wins and no conflicts are
-- | recorded, as in Haskell.
dagOf :: forall m. Deferred m => Op m -> Dag Ext
dagOf root =
  { nodes: Map.fromFoldable (map (\e -> Tuple e.ref e.act) entriesRev)
  , dependencies: Map.fromFoldable (map (\e -> Tuple e.ref e.deps) entriesRev)
  , dependants:
      Map.union
        (foldl (\m e -> foldl (\m' d -> Map.alter (\old -> Just (e.ref : fromMaybe Nil old)) d m') m e.deps) Map.empty entriesRev)
        (Map.fromFoldable (map (\e -> Tuple e.ref Nil) entriesRev))
  , orderRev: map _.ref entriesRev
  , conflicts: Nil
  }
  where
  entriesRev :: List { ref :: Ref, act :: Act Ext, deps :: List Ref }
  entriesRev = (visit { seen: Set.empty, done: Nil } root).done

  visit acc o =
    case node o of
      Actionless -> foldl visit acc (effective o)
      Actions act ->
        if Set.member act.extension.ref acc.seen then acc
        else
          let
            kids = effective o
            ds = List.nub (List.mapMaybe refOfOp kids)
          in
            foldl visit { seen: Set.insert act.extension.ref acc.seen, done: { ref: act.extension.ref, act, deps: ds } : acc.done } kids

  refOfOp o = case node o of
    Actions act -> Just act.extension.ref
    Actionless -> Nothing

  effective :: Op m -> List (Op m)
  effective o = foldr (\k acc -> pick k <> acc) Nil (now (predecessors o))
    where
    pick k = case node k of
      Actions _ -> k : Nil
      Actionless -> effective k
