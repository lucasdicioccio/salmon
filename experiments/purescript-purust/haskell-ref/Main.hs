{-# LANGUAGE TypeApplications #-}

{- | The Haskell reference for @experiments/purescript-purust@: the same
commands and the same output lines as the PureScript @Main@, computed with
salmon's own code ("Salmon.Op.*", "Test.GraphFixture").
-}
module Main (main) where

import Control.Comonad.Cofree (Cofree (..))
import Control.Exception (evaluate)
import Control.Monad (replicateM_)
import Control.Monad.Identity (Identity (..))
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (foldl', for_)
import Data.Functor.Contravariant (contramap)
import Data.Functor.Contravariant.Divisible (conquer)
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import qualified Data.Text.Read as Text.Read
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import System.Environment (getArgs)
import System.Process (proc)
import System.Mem (performMajorGC)
import System.IO (hFlush, stdout)

import Salmon.Builtin.Extension (Extension (..), evalDeps)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.FoldBranch (foldBranch)
import Salmon.Op.Actions (Act (..), Actions (..))
import Salmon.Op.Dag (Conflict (..), Dag (..), dagEdges, dagOrder, dependantsOf, dependenciesOf, foldDag, fromMagma, leaves, roots, sameRepresentative, stuck)
import Salmon.Op.Eval (expand)
import Salmon.Op.Graph (Graph (..))
import qualified Salmon.Op.GraphFold as GF
import Salmon.Op.OpGraph (OpGraph (..), inject, overlaid)
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track (..), bindTracked, mapTracked, pureTracked, trackedGraph, using, using2, (>*<))
import qualified Salmon.Op.Track as Track
import Salmon.Reporter (silent)
import Test.GraphFixture (EdgeForm (..), Options (..), Shape (..), colliderCount, counts, countEdges, countNodes, dagOf, defaultOptions, generateWith, successors)

main :: IO ()
main = do
    argv <- getArgs
    case argv of
        ["demo"] -> demo
        ["fold", shape, size, seed, perMille, edges]
            | Just sh <- parseShape shape, Just e <- parseEdges edges ->
                fold shape sh (read size) (read seed) (read perMille) e
        ["mem", shape, size, seed, perMille, edges]
            | Just sh <- parseShape shape, Just e <- parseEdges edges ->
                memory shape sh (read size) (read seed) (read perMille) e
        ["expand-strict", shape, size]
            | Just sh <- parseShape shape -> expandStrict shape sh (read size)
        ["ffi", "spawn", n] -> timedLoop "spawn" (read n) $
            Binary.untrackedExec (Binary.Command (\() -> proc "true" [])) () "" silent
        ["ffi", "read", n, path] -> timedLoop "read" (read n) $ do
            contents <- Text.IO.readFile path
            if Text.null contents then fail "empty" else pure ()
        ["dedup", how, size, rounds] -> dedup how (read size) (read rounds)
        ["int"] -> ints (length argv)
        _ -> putStrLn "usage: demo | fold SHAPE SIZE SEED COLLISIONS_PER_MILLE vertices|connect|overlay | expand-strict SHAPE SIZE | mem SHAPE SIZE SEED COLLISIONS_PER_MILLE vertices|connect|overlay | ffi spawn N | ffi read N PATH | dedup nub|set N ROUNDS | int"

-- | The counterpart of the port's @Migrator.Bench@.
timedLoop :: String -> Int -> IO () -> IO ()
timedLoop name n action = do
    a <- getMonotonicTimeNSec
    replicateM_ n action
    b <- getMonotonicTimeNSec
    peak <- statusKb "VmHWM:"
    putStrLn (name <> "\tn=" <> show n <> "\tper_us=" <> show (fromIntegral (b - a) / 1000 / fromIntegral n :: Double) <> "\tpeak_kb=" <> show peak)

data Pair = Pair {pairA :: !Int, pairB :: !Int}
    deriving (Eq, Ord)

{- | Drop the duplicates of @n@ two-field records, @rounds@ times: with 'nubOrd'
(what the port's @Array.nub@ is) or through a 'Set.Set'.
-}
dedup :: String -> Int -> Int -> IO ()
dedup how n rounds = do
    t0 <- getMonotonicTimeNSec
    total <- go 0 0
    putStrLn ("kept=" <> show total)
    hFlush stdout
    t1 <- getMonotonicTimeNSec
    putStrLn ("mem: dedup-" <> how <> " " <> show n <> " fold=" <> show (fromIntegral (t1 - t0) `div` 1000 `div` rounds) <> "us peak=0")
  where
    go :: Int -> Int -> IO Int
    go i total
        | i == rounds = pure total
        | otherwise = do
            k <- evaluate (kept [Pair (i + j) j | j <- [1 .. n]])
            go (i + 1) (total + k)
    kept xs = case how of
        "set" -> length (Set.toList (Set.fromList xs))
        _ -> length (nubOrd xs)

parseShape :: String -> Maybe Shape
parseShape s = case s of
    "chain" -> Just Chain
    "fan" -> Just Fan
    "tree2" -> Just (Tree 2)
    "diamonds2" -> Just (Diamonds 2)
    "layered8x2" -> Just (Layered 8 2)
    "random8x3" -> Just (RandomLayered 8 3)
    "dense32" -> Just (Layered 32 32)
    _ -> Nothing

parseEdges :: String -> Maybe EdgeForm
parseEdges s = case s of
    "vertices" -> Just AsVertices
    "connect" -> Just AsConnect
    "overlay" -> Just AsOverlay
    _ -> Nothing

-------------------------------------------------------------------------------

data Sum = Sum !Int !Int

zero' :: Sum
zero' = Sum 7 11

feed :: Sum -> Int -> Sum
feed (Sum a b) x =
    Sum
        ((a * 1009 + (x `mod` 999983)) `mod` 999983)
        ((b * 2003 + (x `mod` 1000003)) `mod` 1000003)

showSum :: Sum -> String
showSum (Sum a b) = show a <> "-" <> show b

-- | The fixture names node @i@ @n<i>@.
numOfAct :: Act Extension -> Int
numOfAct act = either (const (-1)) fst (Text.Read.decimal (Text.drop 1 act.shorthand))

-- | Enough to have the whole 'Dag' built: every key, every edge list.
weigh :: Dag Extension -> String
weigh dag =
    "nodes="
        <> show (Map.size (dagNodes dag))
        <> " edges="
        <> show (sum (fmap length (dagDependencies dag)))
        <> " back="
        <> show (sum (fmap length (dagDependants dag)))
        <> " order="
        <> show (length (dagOrderRev dag))

numOf :: Dag Extension -> Ref -> Int
numOf dag r = maybe (-1) numOfAct (Map.lookup r (dagNodes dag))

adjacencySum :: Dag Extension -> (Dag Extension -> Ref -> [Ref]) -> Sum
adjacencySum dag side =
    foldl' (\s r -> feed (foldl' (\s' d -> feed s' (numOf dag d + 1)) (feed s (numOf dag r + 1)) (side dag r)) 0) zero' (dagOrder dag)

describe :: Dag Extension -> String
describe dag =
    unwords
        [ "nodes=" <> show (Map.size (dagNodes dag))
        , "edges=" <> show (sum (fmap length (dagDependencies dag)))
        , "roots=" <> show (length (roots dag))
        , "leaves=" <> show (length (leaves dag))
        , "order=" <> showSum (foldl' (\s r -> feed s (numOf dag r)) zero' (dagOrder dag))
        , "deps=" <> showSum (adjacencySum dag dependenciesOf)
        , "dependants=" <> showSum (adjacencySum dag dependantsOf)
        ]

us :: Integer -> String
us ns = show ((ns + 500) `div` 1000) <> "us"

now :: IO Integer
now = hFlush stdout >> fmap fromIntegral getMonotonicTimeNSec

verdict :: Bool -> String
verdict ok = if ok then "ok" else "MISMATCH"

fold :: String -> Shape -> Int -> Int -> Int -> EdgeForm -> IO ()
fold name shape size seed perMille edges = do
    let opts = defaultOptions{optEdges = edges, optCollisions = fromIntegral perMille / 1000}
    let root = generateWith opts shape size (fromIntegral seed)
    t0 <- now
    let dag = foldDag sameRepresentative (evalDeps root)
    putStrLn ("folded: " <> weigh dag)
    t1 <- now
    let line = describe dag
    putStrLn ("shape=" <> name <> " size=" <> show size <> " seed=" <> show seed <> " " <> line)
    t1' <- now
    let reference = dagOf root
    t2a <- now
    putStrLn ("dagOf: " <> weigh reference)
    t2 <- now
    putStrLn ("dagOf=" <> verdict (perMille /= 0 || describe reference == line))
    t2' <- now
    let stuckUp = Set.size (stuck dependenciesOf dag)
    putStrLn ("stuck=" <> show stuckUp)
    t3 <- now
    let again = fromMagma (dagNodes dag) (dagEdges dag)
    let againEdges = Set.size (dagEdges again)
    let expected = counts shape size
    putStrLn ("fromMagma=" <> verdict (fromIntegral againEdges == countEdges expected && fromIntegral (Map.size (dagNodes again)) == countNodes expected))
    t4 <- now
    let conflictSum =
            foldl'
                (\s c -> feed (feed s (numOfAct c.conflictKept)) (if c.conflictKept.extension.help == "graph fixture node" then 1 else 2))
                zero'
                (dagConflicts dag)
    putStrLn ("conflicts=" <> show (length (dagConflicts dag)) <> " conflictsum=" <> showSum conflictSum)
    putStrLn
        ( "counts="
            <> verdict (countNodes expected == fromIntegral (Map.size (dagNodes dag)) && countEdges expected == fromIntegral (Set.size (dagEdges dag)))
            <> " colliders="
            <> verdict (colliderCount opts shape size == fromIntegral (length (dagConflicts dag)))
        )
    putStrLn ("time: fold=" <> us (t1 - t0) <> " sums=" <> us (t1' - t1) <> " dagOf=" <> us (t2 - t2a) <> " stuck=" <> us (t3 - t2') <> " fromMagma=" <> us (t4 - t3))

{- | The fold alone, and what the process occupied: @peak@ (@VmHWM@) when it
was done, @held@ (@VmRSS@) then, and @live@, what GHC's last major collection
found reachable. @live@ is what the data takes; @peak@ is what a copying
collector needs to hold it.
-}
memory :: String -> Shape -> Int -> Int -> Int -> EdgeForm -> IO ()
memory name shape size seed perMille edges = do
    let opts = defaultOptions{optEdges = edges, optCollisions = fromIntegral perMille / 1000}
    base <- statusKb "VmHWM:"
    t0 <- now
    let dag = foldDag sameRepresentative (evalDeps (generateWith opts shape size (fromIntegral seed)))
    putStrLn ("folded: " <> weigh dag)
    t1 <- now
    peak <- statusKb "VmHWM:"
    held <- statusKb "VmRSS:"
    performMajorGC
    live <- gcdetails_live_bytes . gc <$> getRTSStats
    putStrLn ("mem: haskell " <> name <> " " <> show size <> " fold=" <> us (t1 - t0) <> " base=" <> show base <> " peak=" <> show peak <> " held=" <> show held <> " live=" <> show (live `div` 1024))
    putStrLn (describe dag <> " conflicts=" <> show (length (dagConflicts dag)))

statusKb :: String -> IO Int
statusKb name = do
    text <- readFile "/proc/self/status"
    -- read now: a lazy read would report a later moment
    evaluate (case [read v | l <- lines text, (n : v : _) <- [words l], n == name] of (k : _) -> k; [] -> 0)

-- | For symmetry with the PureScript command. In Haskell the expansion in
-- 'Identity' is lazy, so it is the count that visits every occurrence.
expandStrict :: String -> Shape -> Int -> IO ()
expandStrict name shape size = do
    let next = successors shape size 0
    let strict :: Int -> OpGraph Identity Int
        strict i = OpGraph (Identity (Vertices (fmap strict (next i)))) i
    t0 <- now
    let tree = runIdentity (expand (strict 0))
    let k = length (GF.foldWithContext () (\_ _ _ -> [1 :: Int]) (\_ _ _ -> ()) tree)
    putStrLn ("shape=" <> name <> " size=" <> show size <> " occurrences=" <> show k)
    t1 <- now
    putStrLn ("time: expand-strict=" <> us (t1 - t0))

ints :: Int -> IO ()
ints one = do
    putStrLn ("2147483647+1=" <> show (2147483646 + one + 1))
    putStrLn ("65536*65536=" <> show ((65535 + one) * 65536))
    putStrLn ("46341*46341=" <> show ((46340 + one) * 46341))

-------------------------------------------------------------------------------

data DExt = DExt {ref :: Ref, help :: Text}

instance Semigroup DExt where
    a <> b = DExt (a.ref <> b.ref) (a.help <> b.help)

type DOp = OpGraph Identity (Actions DExt)

leaf :: Text -> DOp
leaf name = OpGraph (pure (Vertices [])) (Actions (Act name (DExt (mkRef "demo" name) ("demo node " <> name))))

nameOf :: DOp -> String
nameOf o = case o.node of
    Actionless -> "_"
    Actions act -> Text.unpack act.shorthand

renderGraph :: (a -> String) -> Graph a -> String
renderGraph f g = case g of
    Vertices xs -> "[" <> intercalate "," (fmap f xs) <> "]"
    Connect a b -> "(" <> renderGraph f a <> "->" <> renderGraph f b <> ")"
    Overlay a b -> "{" <> renderGraph f a <> "," <> renderGraph f b <> "}"

renderTree :: Cofree Graph DOp -> String
renderTree (x :< g) = nameOf x <> renderGraph renderTree g

tshow :: Int -> Text
tshow = Text.pack . show

demo :: IO ()
demo = do
    let base = leaf "base"
        disk = leaf "disk" `inject` base
        database :: Track Identity (Actions DExt) Text
        database = Track $ \db -> leaf ("db-" <> db) `inject` disk
        user :: Track Identity (Actions DExt) Text
        user = Track $ \who -> leaf ("user-" <> who) `overlaid` base
        both :: Track Identity (Actions DExt) (Text, Text)
        both = database >*< user
        pair = pureTracked both ("main", "alice")
        port = mapTracked (const (5432 :: Int)) pair
        url = bindTracked port $ \p -> pureTracked (contramap tshow (Track $ \s -> leaf ("listen-" <> s) `inject` base)) p
        app = using url $ \p -> leaf ("app-" <> tshow p)
        migrate = using2 pair url $ \((db, _), p) -> leaf ("migrate-" <> db <> "-" <> tshow p)
        nothing = Track.run (conquer :: Track Identity (Actions DExt) ()) ()
        top = leaf "top" `inject` app `overlaid` migrate `inject` nothing `inject` trackedGraph pair
        tree = runIdentity (expand top)
        dag = foldDag (\a b -> a.shorthand == b.shorthand && a.extension.help == b.extension.help) tree
        name r = maybe "?" (\act -> Text.unpack act.shorthand) (Map.lookup r (dagNodes dag))
    putStrLn ("tree: " <> renderTree tree)
    putStrLn ("order: " <> unwords (fmap name (dagOrder dag)))
    for_ (dagOrder dag) $ \r ->
        putStrLn ("  " <> name r <> " <- " <> intercalate "," (fmap name (dependenciesOf dag r)) <> " | -> " <> intercalate "," (fmap name (dependantsOf dag r)))
    putStrLn ("roots: " <> unwords (fmap name (roots dag)))
    putStrLn ("leaves: " <> unwords (fmap name (leaves dag)))
    putStrLn ("conflicts: " <> show (length (dagConflicts dag)))
    let shapes =
            GF.foldWithContext
                (0 :: Int)
                (\depth shape o -> [show depth <> shapeName shape <> nameOf o])
                (\depth branch _ -> depth + branchWeight branch)
                tree
    putStrLn ("contexts: " <> unwords shapes)
    let paths = foldBranch (\pfx o -> pfx <> "/" <> nameOf o) "" tree
    putStrLn ("paths: " <> unwords (GF.foldWithContext () (\_ _ p -> [p]) (\_ _ _ -> ()) paths))
  where
    shapeName s = case s of
        GF.SVertices -> "v:"
        GF.SOverlay -> "o:"
        GF.SConnect -> "c:"
    branchWeight b = case b of
        GF.FromVertices -> 1
        GF.FromOverlayL -> 10
        GF.FromOverlayR -> 100
        GF.FromConnectL -> 1000
        GF.FromConnectR -> 10000
