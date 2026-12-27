-- | `Salmon.Op.Dag` again, over data structures chosen for what they cost in
-- | purust. Same results as the round-one port, which is a transcription of
-- | the Haskell module; see `specs/purescript-purust-round-two.md`.
-- |
-- | What round one paid for, per purust 1.0.0's representation: a value is 24
-- | bytes, a `List` cell 48, a `Map` or `Set` node 112 with its header, and a
-- | graph with N nodes and E edges held about five maps of N, two sets per
-- | node and four lists of E. An `Array Int` is a flat buffer of 32-bit
-- | integers. So:
-- |
-- | * every `Ref` is given a number, and everything else is by number. The
-- |   table from `Ref` to number is an open-addressing one in an `Array Int`;
-- | * adjacency is two flat arrays (offsets and targets), each way;
-- | * the walk asks the graph itself for predecessors, one node at a time, so
-- |   the expanded tree is never built (with `Later`; with `Lazy` the root
-- |   keeps what it computed);
-- | * the walk keeps its own stack, on the heap. No graph is too deep.
module Salmon.Op.DagCompact
  ( Dag
  , Adjacency
  , Conflict
  , foldDag
  , idOf
  , nodeCount
  , edgeCount
  , dependenciesOf
  , dependantsOf
  , roots
  , leaves
  , stuck
  , fromEdges
  , fromNodes
  , edgeList
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Foldable (for_, traverse_)
import Data.List (List(..), (:))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Salmon.Op.Actions (Act, Actions(..))
import Salmon.Op.Graph (Graph(..))
import Salmon.Op.Later (class Deferred, now)
import Salmon.Op.OpGraph (OpGraph, node, predecessors)
import Salmon.Op.Ref (Ref, bucketOf)

-- | Nodes are `0 .. nodeCount - 1`. `order` is the order they were first
-- | walked in. The neighbours of `i` are `to[at[i]] .. to[at[i + 1] - 1]`.
type Dag ext =
  { refs :: Array Ref
  , acts :: Array (Act ext)
  , order :: Array Int
  , dependencies :: Adjacency
  , dependants :: Adjacency
  , index :: Array Int
  , conflicts :: List (Conflict ext)
  }

type Adjacency = { at :: Array Int, to :: Array Int }

type Conflict ext =
  { ref :: Ref
  , kept :: Act ext
  , replaced :: Act ext
  }

nodeCount :: forall ext. Dag ext -> Int
nodeCount dag = Array.length dag.refs

edgeCount :: forall ext. Dag ext -> Int
edgeCount dag = Array.length dag.dependencies.to

neighbours :: Adjacency -> Int -> Array Int
neighbours adj i = Array.slice (at adj.at i) (at adj.at (i + 1)) adj.to

dependenciesOf :: forall ext. Dag ext -> Int -> Array Int
dependenciesOf dag = neighbours dag.dependencies

dependantsOf :: forall ext. Dag ext -> Int -> Array Int
dependantsOf dag = neighbours dag.dependants

degreeOf :: Adjacency -> Int -> Int
degreeOf adj i = at adj.at (i + 1) - at adj.at i

roots :: forall ext. Dag ext -> Array Int
roots dag = Array.filter (\i -> degreeOf dag.dependants i == 0) dag.order

leaves :: forall ext. Dag ext -> Array Int
leaves dag = Array.filter (\i -> degreeOf dag.dependencies i == 0) dag.order

-- | Every index used in this module is in range by construction.
at :: Array Int -> Int -> Int
at xs i = fromMaybe 0 (Array.index xs i)

-------------------------------------------------------------------------------
-- The table from `Ref` to number: slots hold a number plus one, 0 is empty.

idOf :: forall ext. Dag ext -> Ref -> Maybe Int
idOf dag r = go (bucketOf r `mod` size)
  where
  size = Array.length dag.index
  go slot = case at dag.index slot of
    0 -> Nothing
    k
      | Array.index dag.refs (k - 1) == Just r -> Just (k - 1)
      | otherwise -> go (if slot + 1 == size then 0 else slot + 1)

type Table r =
  { slots :: STRef r (STArray r Int)
  , size :: STRef r Int
  , refs :: STArray r Ref
  }

newTable :: forall r. ST r (Table r)
newTable = do
  slots <- STRef.new =<< STArray.thaw (Array.replicate 64 0)
  size <- STRef.new 64
  refs <- STArray.new
  pure { slots, size, refs }

peekInt :: forall r. Int -> STArray r Int -> ST r Int
peekInt i xs = fromMaybe 0 <$> STArray.peek i xs

-- | The number of this `Ref`, a new one if it has none.
intern :: forall r. Table r -> Ref -> ST r Int
intern t ref = do
  slots <- STRef.read t.slots
  size <- STRef.read t.size
  slot <- STRef.new (bucketOf ref `mod` size)
  found <- STRef.new (-1)
  ST.while ((_ < 0) <$> STRef.read found) do
    s <- STRef.read slot
    k <- peekInt s slots
    if k == 0 then do
      fresh <- STArray.length t.refs
      _ <- STArray.push ref t.refs
      _ <- STArray.poke s (fresh + 1) slots
      _ <- STRef.write fresh found
      when ((fresh + 1) * 3 > size * 2) (grow t)
    else do
      known <- STArray.peek (k - 1) t.refs
      if known == Just ref then void (STRef.write (k - 1) found)
      else void (STRef.write (if s + 1 == size then 0 else s + 1) slot)
  STRef.read found

grow :: forall r. Table r -> ST r Unit
grow t = do
  old <- STRef.read t.size
  n <- STArray.length t.refs
  let size = old * 2
  slots <- STArray.thaw (Array.replicate size 0)
  ST.for 0 n \i -> do
    r <- STArray.peek i t.refs
    for_ r \ref -> do
      slot <- STRef.new (bucketOf ref `mod` size)
      ST.while (map (_ /= 0) (STRef.read slot >>= \s -> peekInt s slots)) do
        s <- STRef.read slot
        STRef.write (if s + 1 == size then 0 else s + 1) slot
      s <- STRef.read slot
      void (STArray.poke s (i + 1) slots)
  _ <- STRef.write slots t.slots
  void (STRef.write size t.size)

-------------------------------------------------------------------------------
-- The fold.

-- | One entry per distinct (`Ref`, declaration, predecessor `Ref`s) met: what
-- | `Salmon.Op.Dag.foldDag` calls a top. Nearly always one per node. The
-- | entries of one node are chained through `next`; `preds` is flat.
type Visits r =
  { node :: STArray r Int
  , variant :: STArray r Int
  , next :: STArray r Int
  , start :: STArray r Int
  , preds :: STArray r Int
  , first :: STArray r Int
  , mark :: STArray r Int
  , stamp :: STRef r Int
  }

-- | Collapse a graph to one representative per `Ref`, visiting each node once
-- | (once per distinct declaration of it). The rules, and which declaration
-- | wins, are those of the Haskell `foldDag`. The row is `e` and not `r`:
-- | purust 1.2.0 confuses an `r` here with the region of `ST.run`.
foldDag
  :: forall m e
   . Deferred m
  => (Act { ref :: Ref | e } -> Act { ref :: Ref | e } -> Boolean)
  -> OpGraph m (Actions { ref :: Ref | e })
  -> Dag { ref :: Ref | e }
foldDag same root = ST.run do
  table <- newTable
  acts <- STArray.new
  order <- STArray.new
  v <- newVisits
  -- the other declarations of a node declared in more than one way
  others <- STRef.new (Map.empty :: Map Int (Array (Act { ref :: Ref | e })))
  pending <- STArray.new
  _ <- STArray.push root pending
  -- depth first, predecessors in order, as the recursive walk goes
  whileJust (STArray.pop pending) \o -> do
    let preds = effective o
    case node o of
      Actionless -> pushReversed preds pending
      Actions act -> do
        me <- intern table act.extension.ref
        top <- STArray.length v.preds
        pushPreds table v preds
        extra <- STRef.read others
        growTo v.first acts act table
        seen <- peekInt me v.first
        variant <-
          if seen == 0 then do
            _ <- STArray.poke me act acts
            _ <- STArray.push me order
            pure 0
          else do
            kept <- STArray.peek me acts
            let more = fromMaybe [] (Map.lookup me extra)
            if (same act <$> kept) == Just true then pure 0
            else case Array.findIndex (same act) more of
              Just i -> pure (i + 1)
              Nothing -> do
                _ <- STRef.write (Map.insert me (Array.snoc more act) extra) others
                pure (Array.length more + 1)
        met <- alreadyMet v me variant top
        if met >= 0 then truncate top v.preds
        else do
          _ <- STArray.push me v.node
          _ <- STArray.push variant v.variant
          _ <- STArray.push seen v.next
          _ <- STArray.push top v.start
          k <- STArray.length v.node
          _ <- STArray.poke me k v.first
          pushReversed preds pending

  -- one more offset, so visit `i` is start[i] .. start[i + 1] - 1
  STArray.length v.preds >>= \end -> void (STArray.push end v.start)
  contested <- STRef.read others
  refs <- STArray.unsafeFreeze table.refs
  slots <- STRef.read table.slots
  index <- STArray.unsafeFreeze slots
  { dependencies, dependants } <- adjacency (Array.length refs) v
  orderF <- STArray.unsafeFreeze order
  if Map.isEmpty contested then do
    actsF <- STArray.unsafeFreeze acts
    pure { refs, acts: actsF, order: orderF, dependencies, dependants, index, conflicts: Nil }
  else do
    winners <- lastWriters same table acts contested v root
    conflicts <- STRef.new Nil
    ST.foreach orderF \i -> for_ (Map.lookup i contested) \more -> do
      firstAct <- STArray.peek i acts
      let
        declared = maybeToArray firstAct <> more
        w = fromMaybe 0 (Map.lookup i winners)
      for_ (Array.index declared w) \kept -> do
        _ <- STArray.poke i kept acts
        ST.foreach (Array.range 0 (Array.length declared - 1)) \j ->
          when (j /= w) $ for_ (Array.index declared j) \replaced ->
            for_ (Array.index refs i) \ref ->
              void (STRef.modify (\cs -> { ref, kept, replaced } : cs) conflicts)
    actsF <- STArray.unsafeFreeze acts
    cs <- STRef.read conflicts
    pure { refs, acts: actsF, order: orderF, dependencies, dependants, index, conflicts: cs }
  where
  maybeToArray = case _ of
    Just x -> [ x ]
    Nothing -> []

  -- `acts` and `first` cover every number given out. A node named as a
  -- predecessor and not walked yet holds its successor's act until it is
  -- (every predecessor is walked: it was pushed).
  growTo :: forall h. STArray h Int -> STArray h (Act { ref :: Ref | e }) -> Act { ref :: Ref | e } -> Table h -> ST h Unit
  growTo first acts act table = do
    n <- STArray.length table.refs
    have <- STArray.length first
    ST.for have n \_ -> do
      _ <- STArray.push 0 first
      STArray.push act acts

newVisits :: forall r. ST r (Visits r)
newVisits = do
  node <- STArray.new
  variant <- STArray.new
  next <- STArray.new
  start <- STArray.new
  preds <- STArray.new
  first <- STArray.new
  mark <- STArray.new
  stamp <- STRef.new 0
  pure { node, variant, next, start, preds, first, mark, stamp }

-- | The visit of this node with this variant and exactly the predecessors
-- | at the end of `preds` (from `top`), or -1.
alreadyMet :: forall r. Visits r -> Int -> Int -> Int -> ST r Int
alreadyMet v me variant top = do
  end <- STArray.length v.preds
  recorded <- STArray.length v.start
  cursor <- STRef.new =<< peekInt me v.first
  found <- STRef.new (-1)
  ST.while (going <$> STRef.read cursor <*> STRef.read found) do
    c <- STRef.read cursor
    let i = c - 1
    var <- peekInt i v.variant
    from <- peekInt i v.start
    to <- if i + 1 < recorded then peekInt (i + 1) v.start else pure top
    equal <-
      if var /= variant || to - from /= end - top then pure false
      else equalSlices from top (end - top) v.preds
    if equal then void (STRef.write i found)
    else void (peekInt i v.next >>= \n -> STRef.write n cursor)
  STRef.read found
  where
  going c f = c > 0 && f < 0

equalSlices :: forall r. Int -> Int -> Int -> STArray r Int -> ST r Boolean
equalSlices a b len xs = do
  k <- STRef.new 0
  ST.while
    ( do
        i <- STRef.read k
        if i >= len then pure false
        else do
          x <- peekInt (a + i) xs
          y <- peekInt (b + i) xs
          pure (x == y)
    )
    (STRef.modify (_ + 1) k)
  i <- STRef.read k
  pure (i >= len)

-- | The numbers of these nodes, each once, at the end of `v.preds`. `mark`
-- | holds, per number, the last call that pushed it.
pushPreds
  :: forall r m e
   . Table r
  -> Visits r
  -> Array (OpGraph m (Actions { ref :: Ref | e }))
  -> ST r Unit
pushPreds table v ps = do
  stamp <- STRef.modify (_ + 1) v.stamp
  ST.foreach ps \p -> case node p of
    Actionless -> pure unit
    Actions a -> do
      d <- intern table a.extension.ref
      marks <- STArray.length v.mark
      ST.for marks (d + 1) \_ -> STArray.push 0 v.mark
      last <- peekInt d v.mark
      when (last /= stamp) do
        _ <- STArray.poke d stamp v.mark
        void (STArray.push d v.preds)

truncate :: forall r a. Int -> STArray r a -> ST r Unit
truncate size xs = do
  n <- STArray.length xs
  ST.for size n \_ -> STArray.pop xs

whileJust :: forall r a. ST r (Maybe a) -> (a -> ST r Unit) -> ST r Unit
whileJust next body = do
  going <- STRef.new true
  ST.while (STRef.read going) do
    x <- next
    case x of
      Nothing -> void (STRef.write false going)
      Just a -> body a

pushReversed :: forall r a. Array a -> STArray r a -> ST r Unit
pushReversed xs stack = do
  let n = Array.length xs
  ST.for 0 n \i -> traverse_ (\x -> STArray.push x stack) (Array.index xs (n - 1 - i))

-- | Both adjacencies, from the visits. An edge met again in a later visit of
-- | the same node is not added again; the order is that of first meeting.
adjacency :: forall r. Int -> Visits r -> ST r { dependencies :: Adjacency, dependants :: Adjacency }
adjacency n v = do
  visits <- STArray.length v.node
  let
    eachEdge :: (Int -> Int -> ST r Unit) -> ST r Unit
    eachEdge use = ST.for 0 visits \i -> do
      me <- peekInt i v.node
      from <- peekInt i v.start
      to <- peekInt (i + 1) v.start
      earlier <- peekInt i v.next
      ST.for from to \k -> do
        d <- peekInt k v.preds
        known <- if earlier == 0 then pure false else among earlier d
        unless known (use me d)

    among :: Int -> Int -> ST r Boolean
    among c0 d = do
      cursor <- STRef.new c0
      found <- STRef.new false
      ST.while ((\c f -> c > 0 && not f) <$> STRef.read cursor <*> STRef.read found) do
        c <- STRef.read cursor
        from <- peekInt (c - 1) v.start
        to <- peekInt c v.start
        ST.for from to \k -> do
          x <- peekInt k v.preds
          when (x == d) (void (STRef.write true found))
        n' <- peekInt (c - 1) v.next
        STRef.write n' cursor
      STRef.read found

    pack :: ((Int -> Int -> ST r Unit) -> ST r Unit) -> ST r Adjacency
    pack each = do
      offsets <- STArray.thaw (Array.replicate (n + 1) 0)
      each \key _ -> do
        c <- peekInt (key + 1) offsets
        void (STArray.poke (key + 1) (c + 1) offsets)
      ST.for 0 n \i -> do
        a <- peekInt i offsets
        b <- peekInt (i + 1) offsets
        STArray.poke (i + 1) (a + b) offsets
      total <- peekInt n offsets
      targets <- STArray.thaw (Array.replicate total 0)
      -- fill by advancing each offset, then shift them back by one place
      each \key value -> do
        p <- peekInt key offsets
        _ <- STArray.poke p value targets
        void (STArray.poke key (p + 1) offsets)
      ST.for 0 n \i -> do
        prev <- peekInt (n - 1 - i) offsets
        STArray.poke (n - i) prev offsets
      _ <- STArray.poke 0 0 offsets
      { at: _, to: _ } <$> STArray.unsafeFreeze offsets <*> STArray.unsafeFreeze targets

  dependencies <- pack eachEdge
  dependants <- pack \use -> eachEdge \me d -> use d me
  pure { dependencies, dependants }

data Step o
  = Enter o
  | Leave Int Int

-- | Which declaration of each contested node was written last: the backward
-- | walk of the Haskell `lastWriters`, stopping once every one is known.
lastWriters
  :: forall m r s
   . Deferred m
  => (Act { ref :: Ref | r } -> Act { ref :: Ref | r } -> Boolean)
  -> Table s
  -> STArray s (Act { ref :: Ref | r })
  -> Map Int (Array (Act { ref :: Ref | r }))
  -> Visits s
  -> OpGraph m (Actions { ref :: Ref | r })
  -> ST s (Map Int Int)
lastWriters same table acts contested v root = do
  let wanted = Map.size contested
  visits <- STArray.length v.node
  passed <- STArray.thaw (Array.replicate visits 0)
  found <- STRef.new Map.empty
  steps <- STArray.new
  _ <- STArray.push (Enter root) steps
  whileJust (STArray.pop steps) \step -> do
    have <- STRef.read found
    if Map.size have == wanted then truncate 0 steps
    else case step of
      Leave me variant ->
        when (isJust (Map.lookup me contested) && not (isJust (Map.lookup me have)))
          (void (STRef.write (Map.insert me variant have) found))
      Enter o -> do
        let preds = effective o
        case node o of
          Actionless -> ST.foreach preds \p -> void (STArray.push (Enter p) steps)
          Actions act -> do
            me <- intern table act.extension.ref
            first <- STArray.peek me acts
            let
              variant =
                if (same act <$> first) == Just true then 0
                else maybeIndex (Array.findIndex (same act) (fromMaybe [] (Map.lookup me contested)))
            top <- STArray.length v.preds
            pushPreds table v preds
            visit <- alreadyMet v me variant top
            truncate top v.preds
            gone <- if visit < 0 then pure 0 else peekInt visit passed
            when (gone == 0) do
              _ <- STArray.poke visit 1 passed
              _ <- STArray.push (Leave me variant) steps
              ST.foreach preds \p -> void (STArray.push (Enter p) steps)
  STRef.read found
  where
  maybeIndex = case _ of
    Just i -> i + 1
    Nothing -> 0

-- | The nearest `Ref`-carrying nodes below a node, through `Actionless` glue.
effective :: forall m ext. Deferred m => OpGraph m (Actions ext) -> Array (OpGraph m (Actions ext))
effective o = flat (now (predecessors o))
  where
  flat g = case g of
    Vertices xs
      | Array.all acting xs -> xs
      | otherwise -> Array.concatMap pick xs
    Connect a b -> flat a <> flat b
    Overlay a b -> flat a <> flat b
  acting k = case node k of
    Actions _ -> true
    Actionless -> false
  pick k = if acting k then [ k ] else effective k

-------------------------------------------------------------------------------

-- | The nodes that can never become ready (Kahn's algorithm, one pass), given
-- | which adjacency a node waits on and which it releases.
stuck :: forall ext. (Dag ext -> Adjacency) -> (Dag ext -> Adjacency) -> Dag ext -> Array Int
stuck waitsOn releases dag = Array.filter (\i -> at left i > 0) dag.order
  where
  n = nodeCount dag
  waits = waitsOn dag
  frees = releases dag
  left :: Array Int
  left = ST.run do
    counts <- STArray.new
    queue <- STArray.new
    ST.for 0 n \i -> do
      let k = degreeOf waits i
      _ <- STArray.push k counts
      when (k == 0) (void (STArray.push i queue))
    whileJust (STArray.pop queue) \i ->
      ST.for (at frees.at i) (at frees.at (i + 1)) \e -> do
        let d = at frees.to e
        k <- peekInt d counts
        _ <- STArray.poke d (k - 1) counts
        when (k == 1) (void (STArray.push d queue))
    STArray.unsafeFreeze counts

-- | Every edge as `(dependency, dependant)`, two flat arrays.
edgeList :: forall ext. Dag ext -> { dependency :: Array Int, dependant :: Array Int }
edgeList dag =
  { dependency: dag.dependencies.to
  , dependant: ST.run do
      out <- STArray.new
      ST.for 0 (nodeCount dag) \i ->
        ST.for 0 (degreeOf dag.dependencies i) \_ -> void (STArray.push i out)
      STArray.unsafeFreeze out
  }

-- | Rebuild a `Dag` from its nodes and a flat edge list (`fromMagma`).
fromEdges
  :: forall ext
   . { refs :: Array Ref, acts :: Array (Act ext), index :: Array Int }
  -> { dependency :: Array Int, dependant :: Array Int }
  -> Dag ext
fromEdges magma edges =
  { refs: magma.refs
  , acts: magma.acts
  , index: magma.index
  , order: if n == 0 then [] else Array.range 0 (n - 1)
  , dependencies: packed edges.dependant edges.dependency
  , dependants: packed edges.dependency edges.dependant
  , conflicts: Nil
  }
  where
  n = Array.length magma.refs
  packed keys values = ST.run do
    offsets <- STArray.thaw (Array.replicate (n + 1) 0)
    ST.for 0 (Array.length keys) \e -> do
      let k = at keys e + 1
      c <- peekInt k offsets
      STArray.poke k (c + 1) offsets
    ST.for 0 n \i -> do
      a <- peekInt i offsets
      b <- peekInt (i + 1) offsets
      STArray.poke (i + 1) (a + b) offsets
    targets <- STArray.thaw (Array.replicate (Array.length keys) 0)
    ST.for 0 (Array.length keys) \e -> do
      let k = at keys e
      p <- peekInt k offsets
      _ <- STArray.poke p (at values e) targets
      STArray.poke k (p + 1) offsets
    ST.for 0 n \i -> do
      prev <- peekInt (n - 1 - i) offsets
      STArray.poke (n - i) prev offsets
    _ <- STArray.poke 0 0 offsets
    { at: _, to: _ } <$> STArray.unsafeFreeze offsets <*> STArray.unsafeFreeze targets

-- | A `Dag` from its nodes (each `Ref` once) and an edge list over their
-- | positions: what a rewrite of a folded graph produces.
fromNodes
  :: forall r
   . Array (Act { ref :: Ref | r })
  -> List (Conflict { ref :: Ref | r })
  -> { dependency :: Array Int, dependant :: Array Int }
  -> Dag { ref :: Ref | r }
fromNodes acts conflicts edges = (fromEdges { refs, acts, index } edges) { conflicts = conflicts }
  where
  refs = map (\act -> act.extension.ref) acts
  index = ST.run do
    table <- newTable
    ST.foreach refs \r -> void (intern table r)
    STRef.read table.slots >>= STArray.unsafeFreeze
