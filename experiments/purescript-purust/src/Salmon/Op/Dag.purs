-- | Port of the core of `Salmon.Op.Dag` (salmon-ops): the `Dag`, the per-node
-- | `foldDag` (forward walk, `meet`, `lastWriters`), `record` over a
-- | `Building`, `fromMagma`, `dagEdges`, `roots`, `leaves` and `stuck`.
-- |
-- | Not ported: `mergeDag`, `collapseInto`, `addEdge`, `transposeOf`,
-- | `Representative`/`sameRepresentative` (they need `Extension` and
-- | `Dynamic`; the conflict test is an argument here, as in Haskell).
-- |
-- | What changed in the port:
-- |
-- | * `HasField "ref" ext Ref` is a row constraint: `{ ref :: Ref | r }`.
-- | * Haskell lists are `Data.List.List` (strict, so nothing here relies on
-- |   a list being produced lazily).
-- | * `stuck` used `runSTUArray` and a recursive `drain`; here it is
-- |   `Data.Array.ST` with an explicit `while` loop, since monadic recursion
-- |   in `ST` is not a loop in PureScript.
-- | * The walk is recursive to the depth of the graph, as in Haskell. GHC's
-- |   stack grows on the heap; here the depth that survives is whatever the
-- |   backend's stack allows (measured in the report).
module Salmon.Op.Dag
  ( Dag
  , Conflict
  , Tree
  , emptyDag
  , dagOrder
  , dependenciesOf
  , dependantsOf
  , dagEdges
  , representativeOf
  , roots
  , leaves
  , stuck
  , foldDag
  , fromMagma
  , record
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Foldable (elem, foldl, foldr)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.FunctorWithIndex (mapWithIndex)
import Data.List (List(..), (:))
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..), fst, snd)
import Salmon.Op.Actions (Act, Actions(..))
import Salmon.Op.Eval (Expanded, head, tail)
import Salmon.Op.Graph (Graph)
import Salmon.Op.OpGraph (OpGraph, node)
import Salmon.Op.Ref (Ref)

type Dag ext =
  { nodes :: Map Ref (Act ext)
  , dependencies :: Map Ref (List Ref)
  , dependants :: Map Ref (List Ref)
  , orderRev :: List Ref
  , conflicts :: List (Conflict ext)
  }

type Conflict ext =
  { ref :: Ref
  , kept :: Act ext
  , replaced :: Act ext
  }

-- | An expanded graph, as `Salmon.Op.Eval.expandLazy` builds it (Haskell:
-- | `Cofree Graph (OpGraph m (Actions ext))`; see `Expanded` for why not here).
type Tree m ext = Expanded (OpGraph m (Actions ext))

emptyDag :: forall ext. Dag ext
emptyDag = { nodes: Map.empty, dependencies: Map.empty, dependants: Map.empty, orderRev: Nil, conflicts: Nil }

dagOrder :: forall ext. Dag ext -> List Ref
dagOrder dag = List.reverse dag.orderRev

dependenciesOf :: forall ext. Dag ext -> Ref -> List Ref
dependenciesOf dag r = fromMaybe Nil (Map.lookup r dag.dependencies)

dependantsOf :: forall ext. Dag ext -> Ref -> List Ref
dependantsOf dag r = fromMaybe Nil (Map.lookup r dag.dependants)

dagEdges :: forall ext. Dag ext -> Set (Tuple Ref Ref)
dagEdges dag =
  foldlWithIndex (\r acc ds -> foldl (\acc' d -> Set.insert (Tuple d r) acc') acc ds) Set.empty dag.dependencies

representativeOf :: forall ext. Dag ext -> Ref -> Maybe (Act ext)
representativeOf dag r = Map.lookup r dag.nodes

roots :: forall ext. Dag ext -> List Ref
roots dag = List.filter (\r -> List.null (dependantsOf dag r)) (dagOrder dag)

leaves :: forall ext. Dag ext -> List Ref
leaves dag = List.filter (\r -> List.null (dependenciesOf dag r)) (dagOrder dag)

-- | The nodes that can never become ready (Kahn's algorithm, one pass).
stuck :: forall ext. (Dag ext -> Ref -> List Ref) -> Dag ext -> Set Ref
stuck waitsOn dag =
  Set.fromFoldable (Array.mapMaybe identity (Array.zipWith (\r k -> if k > 0 then Just r else Nothing) keys outstanding))
  where
  keys :: Array Ref
  keys = Set.toUnfoldable (Map.keys dag.nodes)

  n :: Int
  n = Array.length keys

  index :: Map Ref Int
  index = Map.fromFoldable (Array.mapWithIndex (\i r -> Tuple r i) keys)

  waits :: Array (Array Int)
  waits = map (\r -> Array.nub (Array.mapMaybe (\w -> Map.lookup w index) (Array.fromFoldable (waitsOn dag r)))) keys

  outstanding :: Array Int
  outstanding = ST.run do
    releases <- STArray.thaw (Array.replicate n (Nil :: List Int))
    ST.for 0 n \i ->
      ST.foreach (fromMaybe [] (Array.index waits i)) \j ->
        void (STArray.modify j (Cons i) releases)
    counts <- STArray.thaw (map Array.length waits)
    queue <- STRef.new (List.fromFoldable (Array.mapMaybe identity (Array.mapWithIndex (\i ws -> if Array.null ws then Just i else Nothing) waits)))
    going <- STRef.new true
    ST.while (STRef.read going) do
      q <- STRef.read queue
      case q of
        Nil -> void (STRef.write false going)
        Cons i rest -> do
          _ <- STRef.write rest queue
          waiters <- STArray.peek i releases
          ST.foreach (Array.fromFoldable (fromMaybe Nil waiters)) \waiter -> do
            k <- fromMaybe 0 <$> STArray.peek waiter counts
            _ <- STArray.poke waiter (k - 1) counts
            when (k == 1) (void (STRef.modify (Cons waiter) queue))
    STArray.unsafeFreeze counts

-------------------------------------------------------------------------------

type Walk ext =
  { dag :: Building ext
  , met :: Map Ref (List (Tuple (Act ext) (List (List Ref))))
  }

-- | Collapse an expanded graph, visiting each node once. See the Haskell
-- | module for what "once" means (one visit per distinct top) and for the
-- | coherence precondition.
foldDag
  :: forall m r
   . (Act { ref :: Ref | r } -> Act { ref :: Ref | r } -> Boolean)
  -> Tree m { ref :: Ref | r }
  -> Dag { ref :: Ref | r }
foldDag same root =
  if Map.isEmpty contested then folded
  else
    folded
      { nodes = foldlWithIndex (\r nodes v -> Map.insert r (fst v) nodes) folded.nodes verdicts
      , conflicts =
          -- Newest first, as Haskell's reversed comprehension gives. Written
          -- as a fold: the same thing in the List monad (a do block over
          -- dagOrder) was quadratic once compiled by purust (see the study).
          foldl
            ( \acc r -> case Map.lookup r verdicts of
                Nothing -> acc
                Just (Tuple winner losers) -> foldl (\acc' loser -> { ref: r, kept: winner, replaced: loser } : acc') acc losers
            )
            Nil
            (dagOrder folded)
      }
  where
  walked :: Walk { ref :: Ref | r }
  walked = forward { dag: building emptyDag, met: Map.empty } root

  folded = built walked.dag

  variants = map (map fst) walked.met

  contested = Map.filter (\declared -> List.length declared > 1) variants

  verdicts = Map.intersectionWith verdict contested (lastWriters same variants contested root)

  verdict declared winner =
    Tuple
      (fromMaybe' declared (List.index declared winner))
      (map snd (List.filter (\(Tuple i _) -> i /= winner) (mapWithIndex Tuple declared)))

  -- `declared` is never empty: it is a value of `contested`.
  fromMaybe' declared = case _ of
    Just x -> x
    Nothing -> case declared of
      Cons x _ -> x
      Nil -> fromMaybe' declared Nothing

  forward w c =
    case node (head c) of
      Actionless -> foldl forward w (effPreds (tail c))
      Actions act ->
        let
          aref = act.extension.ref
          preds = effPreds (tail c)
          predRefs = List.nub (List.mapMaybe refOf preds)
        in
          case meet same act predRefs (fromMaybe Nil (Map.lookup aref w.met)) of
            Nothing -> w
            Just met ->
              foldl forward
                { dag: recordInto (\_ _ -> true) aref act predRefs w.dag
                , met: Map.insert aref met w.met
                }
                preds

meet
  :: forall ext
   . (Act ext -> Act ext -> Boolean)
  -> Act ext
  -> List Ref
  -> List (Tuple (Act ext) (List (List Ref)))
  -> Maybe (List (Tuple (Act ext) (List (List Ref))))
meet same act predRefs = go
  where
  go Nil = Just ((Tuple act (predRefs : Nil)) : Nil)
  go (Cons (Tuple v walked) rest)
    | same v act = if predRefs `elem` walked then Nothing else Just (Tuple v (predRefs : walked) : rest)
    | otherwise = map (Cons (Tuple v walked)) (go rest)

type Top = Tuple Ref (Tuple Int (List Ref))

variantOf :: forall ext. (Act ext -> Act ext -> Boolean) -> List (Act ext) -> Act ext -> Maybe Int
variantOf same known act = List.findIndex (\v -> same v act) known

lastWriters
  :: forall m r a
   . (Act { ref :: Ref | r } -> Act { ref :: Ref | r } -> Boolean)
  -> Map Ref (List (Act { ref :: Ref | r }))
  -> Map Ref a
  -> Tree m { ref :: Ref | r }
  -> Map Ref Int
lastWriters same variants contested root = snd (backward (Tuple Set.empty Map.empty) root)
  where
  wanted = Map.size contested

  backward :: Tuple (Set Top) (Map Ref Int) -> Tree m { ref :: Ref | r } -> Tuple (Set Top) (Map Ref Int)
  backward acc@(Tuple tops found) c
    | Map.size found == wanted = acc
    | otherwise =
        case node (head c) of
          Actionless -> foldl backward acc (List.reverse (effPreds (tail c)))
          Actions act ->
            let
              aref = act.extension.ref
              preds = effPreds (tail c)
              predRefs = List.nub (List.mapMaybe refOf preds)
              variant = fromMaybe 0 (variantOf same (fromMaybe Nil (Map.lookup aref variants)) act)
              top = Tuple aref (Tuple variant predRefs)
            in
              if Set.member top tops then acc
              else
                let
                  Tuple tops' found' = foldl backward (Tuple tops found) (List.reverse preds)
                  found''
                    | Map.member aref contested = if Map.member aref found' then found' else Map.insert aref variant found'
                    | otherwise = found'
                in
                  Tuple (Set.insert top tops') found''

-- | The nearest `Ref`-carrying subtrees below a node, through `Actionless` glue.
effPreds :: forall m ext. Graph (Tree m ext) -> List (Tree m ext)
effPreds g = foldr (\c acc -> pick c <> acc) Nil g
  where
  pick c = case node (head c) of
    Actions _ -> c : Nil
    Actionless -> effPreds (tail c)

refOf :: forall m r. Tree m { ref :: Ref | r } -> Maybe Ref
refOf c = case node (head c) of
  Actions act -> Just act.extension.ref
  Actionless -> Nothing

-------------------------------------------------------------------------------

record :: forall ext. (Act ext -> Act ext -> Boolean) -> Ref -> Act ext -> List Ref -> Dag ext -> Dag ext
record same aref act predRefs dag = built (recordInto same aref act predRefs (building dag))

type Building ext =
  { dag :: Dag ext
  , dependencies :: Map Ref Edges
  , dependants :: Map Ref Edges
  }

-- | One edge list while building: its members, and the list itself reversed.
type Edges = { members :: Set Ref, rev :: List Ref }

noEdges :: Edges
noEdges = { members: Set.empty, rev: Nil }

edgesFromList :: List Ref -> Edges
edgesFromList xs = { members: Set.fromFoldable xs, rev: List.reverse xs }

edgesToList :: Edges -> List Ref
edgesToList e = List.reverse e.rev

snocEdge :: Ref -> Edges -> Edges
snocEdge r e
  | Set.member r e.members = e
  | otherwise = { members: Set.insert r e.members, rev: r : e.rev }

building :: forall ext. Dag ext -> Building ext
building dag = { dag, dependencies: Map.empty, dependants: Map.empty }

built :: forall ext. Building ext -> Dag ext
built b =
  b.dag
    { dependencies = settle b.dependencies b.dag.dependencies
    , dependants = settle b.dependants b.dag.dependants
    }
  where
  settle overlay base
    | Map.isEmpty overlay = base
    | otherwise = Map.union (map edgesToList overlay) base

edgesAt :: Map Ref Edges -> Map Ref (List Ref) -> Ref -> Edges
edgesAt overlay base r =
  case Map.lookup r overlay of
    Just e -> e
    Nothing -> case Map.lookup r base of
      Nothing -> noEdges
      Just xs -> edgesFromList xs

ensureKey :: Map Ref (List Ref) -> Ref -> Map Ref Edges -> Map Ref Edges
ensureKey base r overlay
  | Map.member r overlay || Map.member r base = overlay
  | otherwise = Map.insert r noEdges overlay

recordInto :: forall ext. (Act ext -> Act ext -> Boolean) -> Ref -> Act ext -> List Ref -> Building ext -> Building ext
recordInto same aref act predRefs b =
  { dag: dag { nodes = Map.insert aref act dag.nodes, orderRev = order', conflicts = conflicts' }
  , dependencies: deps'
  , dependants: dependants'
  }
  where
  dag = b.dag
  baseDeps = dag.dependencies
  baseDependants = dag.dependants
  previous = Map.lookup aref dag.nodes

  conflicts' = case previous of
    Just old | not (same old act) -> { ref: aref, kept: act, replaced: old } : dag.conflicts
    _ -> dag.conflicts

  order' = case previous of
    Just _ -> dag.orderRev
    Nothing -> aref : dag.orderRev

  deps' =
    let
      withKeys = foldl (\m r -> ensureKey baseDeps r m) b.dependencies predRefs
      own = foldl (\e r -> snocEdge r e) (edgesAt withKeys baseDeps aref) predRefs
    in
      Map.insert aref own withKeys

  dependants' =
    foldl
      (\m d -> Map.insert d (snocEdge aref (edgesAt m baseDependants d)) m)
      (ensureKey baseDependants aref b.dependants)
      predRefs

-- | Rebuild a `Dag` from a magma and a flat `(dependency, dependant)` edge set.
fromMagma :: forall ext. Map Ref (Act ext) -> Set (Tuple Ref Ref) -> Dag ext
fromMagma magma edges = built (foldlWithIndex (\r b act -> recordInto (\_ _ -> true) r act (deps r) b) (building emptyDag) magma)
  where
  deps r = fromMaybe Nil (Map.lookup r incoming)

  incoming :: Map Ref (List Ref)
  incoming =
    map List.reverse
      ( foldl
          ( \m (Tuple dependency dependant) ->
              if Map.member dependency magma && Map.member dependant magma then Map.alter (\old -> Just (dependency : fromMaybe Nil old)) dependant m
              else m
          )
          Map.empty
          (Set.toUnfoldable edges :: List (Tuple Ref Ref))
      )
