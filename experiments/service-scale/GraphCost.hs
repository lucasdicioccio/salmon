{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What salmon itself spends on a declaration of @salmon-sites@, with every
node's action and check taken out: time, bytes allocated and memory held to
check the declaration, to build and fold its graph and to walk it. Run once
per measure (graph-cost.sh), as "GraphProfiles" does, so that no measure
pays for the one before.
-}
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad.Identity (runIdentity)
import qualified Data.Aeson as Aeson
import Data.Foldable (foldl')
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import System.Environment (getArgs)
import System.Mem (performMajorGC)
import Text.Printf (printf)

import qualified Salmon.Actions.Concurrent as Concurrent
import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Actions.UpDown as UpDown
import qualified Salmon.Actions.Upkeep as Upkeep
import Salmon.Builtin.Extension (Extension (..), Op)
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Status (Direction (..))
import Salmon.Reporter (silent)
import SreBox.PublicSites (Directive (..), SitesSpec, problems, sitesOp)

main :: IO ()
main = do
    [what, path] <- getArgs
    spec <- either fail pure =<< Aeson.eitherDecodeFileStrict path
    _ <- evaluate (length (show (spec :: SitesSpec)))
    let folded = UpDown.expandDag silent (pure . runIdentity) (inert (sitesOp silent (Apply spec)))
    let overDag act = do
            dag <- folded
            _ <- evaluate (weigh dag)
            timed what (const (nodesOf dag)) (act dag)
    case what of
        "problems" -> timed what (const "") (evaluate (length (problems spec)))
        "fold" -> timed what nodesOf (folded >>= \dag -> dag <$ evaluate (weigh dag))
        "up" -> overDag (UpDown.upDag UpDown.alwaysRequired silent)
        "up-concurrent" -> overDag (Concurrent.upDagConcurrent UpDown.alwaysRequired silent Concurrent.noMailboxes Nothing)
        "tend" -> overDag (Upkeep.startUpkeep silent Upkeep.noKept (const (Just (Upkeep.Tend TurnUp Upkeep.Settled))))
        _ -> fail "problems, fold, up, up-concurrent or tend"

-- | The declaration's graph, with nothing left to run.
inert :: Op -> Op
inert = fmap (fmap (\x -> x{up = pure (), down = pure (), check = pure Immaterial}))

weigh :: Dag.Dag Extension -> Int
weigh dag = foldl' (\acc a -> acc + Text.length a.extension.help + sum (map Text.length a.extension.notes)) (Set.size (Dag.dagEdges dag)) (Map.elems (Dag.dagNodes dag))

nodesOf :: Dag.Dag Extension -> String
nodesOf dag = show (Map.size (Dag.dagNodes dag)) <> " nodes"

timed :: String -> (a -> String) -> IO a -> IO ()
timed what said act = do
    performMajorGC
    before <- getRTSStats
    t0 <- getMonotonicTimeNSec
    !done <- act
    t1 <- getMonotonicTimeNSec
    after <- getRTSStats
    let mb = (/ 1e6) . fromIntegral :: Integral i => i -> Double
    printf "%s\t%s\t%.3f s\t%.0f MB allocated\t%.0f MB peak\t%.0f MB live before\n" what (said done) (fromIntegral (t1 - t0) / 1e9 :: Double) (mb (allocated_bytes after - allocated_bytes before)) (mb (max_mem_in_use_bytes after)) (mb (gcdetails_live_bytes (gc before)))
