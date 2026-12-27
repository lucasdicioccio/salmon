{-# LANGUAGE FlexibleContexts #-}

{- | Doing the like things of many declarations together: every node that
'Prepares' something settles before any node that 'Uses' it starts.

= Why

A service's start needs systemd to have read its unit file, and one
@daemon-reload@ reads all of them. Walked in dependency order alone, a pass
writes one file, reloads, starts one service, and begins again: a reload
each, and a reload costs more the more units there are
(@resources\/service-scale.md@). With all the files written first, the first
start's reload does for the others, which find that they need none.

Which files there are is knowledge no declaration has, so this is a
"Salmon.Op.Rewrite" phase.

= Order, and nothing else

What 'gather' adds is a 'Dag.Gathering' and not an edge: an edge says "is
needed by", and a file that could not be written would then block every
service of the machine. Here it blocks its own service, as before, and the
others start.

It adds no node and changes none, so nothing is shown, recorded or gated
differently. And being an order only, it is never what makes a node right: a
service still asks systemd whether it holds its unit as written, whoever
wrote it and in whatever order.

= Which nodes are gathered

All, unless an edge says otherwise: a file that stands on a running service
(its 'Salmon.Op.Track.Track' has it) cannot be written before that service
starts. So each node has a /place/, never less than those of what it stands
on: files are at even places and starts at odd ones, and the starts at place
@2k + 1@ wait for the files at place @2k@. An edge never goes down in place
and a gathering always goes up, so the two together have no cycle, whatever
names there are. A node on or behind a cycle of the declared graph is left
out: it never settles.
-}
module Salmon.Op.Gather (
    gather,
    gatherings,
    places,
) where

import Data.Dynamic (Dynamic)
import qualified Data.Map.Lazy as LazyMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import GHC.Records (HasField (..))

import Salmon.Op.Actions (Act (..))
import Salmon.Op.Dag (Dag (..), Gathering (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.PassHint (PassHint (..), passHintsOf)
import Salmon.Op.Ref (Ref)
import Salmon.Op.Rewrite (Phase (..), Rewrite, Rewritten (..))

{- | The rewrite: 'gatherings' among the nodes the pass wants up and was not
told to leave alone. Last of the rewrites, so that it sees their edges.
-}
gather :: (HasField "dynamics" ext [Dynamic]) => Rewrite ext
gather phase r = r{computedDag = dag{dagGatherings = gatherings wanted dag}}
  where
    dag = computedDag r
    wanted = phaseDesired phase `Set.difference` phaseIgnored phase

-- | One gathering per name and place that has both sides, among the given nodes.
gatherings :: (HasField "dynamics" ext [Dynamic]) => Set Ref -> Dag ext -> [Gathering]
gatherings wanted dag
    | Map.null sides = []
    | otherwise = [Gathering first next | (first, next) <- Map.elems sides, not (Set.null first), not (Set.null next)]
  where
    hinted :: Map Ref [PassHint]
    hinted = hintsOf wanted dag

    -- by name and half the place, rounded down: what is prepared, who uses it
    sides :: Map (Text, Int) (Set Ref, Set Ref)
    sides =
        Map.fromListWith
            (<>)
            [ ((name, place `div` 2), side)
            | (aref, hints) <- Map.toList hinted
            , Just place <- [Map.lookup aref (places hinted dag)]
            , (name, side) <- concatMap (sideOf aref) hints
            ]

    sideOf aref (Prepares name) = [(name, (Set.singleton aref, Set.empty))]
    sideOf aref (Uses name) = [(name, (Set.empty, Set.singleton aref))]
    sideOf _ StandsAside = []

hintsOf :: (HasField "dynamics" ext [Dynamic]) => Set Ref -> Dag ext -> Map Ref [PassHint]
hintsOf wanted dag =
    Map.filter (any (/= StandsAside)) $
        Map.map (\act -> passHintsOf (getField @"dynamics" act.extension)) $
            Map.restrictKeys (dagNodes dag) wanted

{- | The place of every node that can settle: the highest among what it stands
on, raised to the next even one for a node that prepares and to the next odd
one for a node that uses (a node that does both counts as one that uses).
-}
places :: Map Ref [PassHint] -> Dag ext -> Map Ref Int
places hinted dag = found
  where
    -- lazy in the values: each looks its dependencies' up in the map itself,
    -- which ends because no node of it is on a cycle
    found = LazyMap.fromSet place (Map.keysSet (dagNodes dag) `Set.difference` Dag.stuck Dag.dependenciesOf dag)
    place aref =
        let below = maximum (0 : [p | d <- Dag.dependenciesOf dag aref, Just p <- [LazyMap.lookup d found]])
            hints = Map.findWithDefault [] aref hinted
         in case () of
                _
                    | or [True | Uses _ <- hints] -> if odd below then below else below + 1
                    | or [True | Prepares _ <- hints] -> if even below then below else below + 1
                    | otherwise -> below
