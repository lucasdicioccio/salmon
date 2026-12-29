{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Two identical passes over the graph of a service that watches files, with
the real driver and a model of the machine: which files are written when the
unit file takes their digest, and how often the service is restarted.

For the declarations whose unit goes to a fixed place under @\/etc@, where a
test cannot let them write. Their own nodes, edges and order are used; only what
each node does is replaced. (What a real pass and a real systemd do with such a
graph is in "Test.SystemdSpec" and "Test.HaproxySpec".)

The same file is in the tests of @salmon-ops-recipes-experimental@;
@scripts\/remote-build-test.sh@ compares them.
-}
module Test.ServiceOrder (Watching (..), secondPassRestartsNothing) where

import Data.Functor.Identity (runIdentity)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import System.FilePath ((</>))
import Test.QuickCheck (Property, conjoin, counterexample, elements, forAll, ioProperty, vectorOf, (.&&.), (===))

import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension (Extension (..), Op, evalDeps)
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..), Actions (..))
import qualified Salmon.Op.Dag as Dag
import qualified Salmon.Op.Gather as Gather
import Salmon.Op.Ref (Ref, mkRef)
import qualified Salmon.Op.Rewrite as Rewrite
import Salmon.Reporter (silent)

-- | A service, and the files it watches with the nodes that write them.
data Watching = Watching
    { watching_unit :: Systemd.Config
    , watching_files :: [(FilePath, Ref)]
    }

-- | What a file holds: nothing, what somebody else left, what is declared.
data Holds = Nothing' | Leftover | Declared
    deriving (Eq, Ord, Show)

data Machine = Machine
    { files :: Map.Map FilePath Holds
    , unit :: Maybe [(FilePath, Holds)]
    -- ^ the digest in the unit file
    , started :: [(Maybe [(FilePath, Holds)], [(FilePath, Holds)])]
    -- ^ each start: the unit file and the files as they were, the last one first
    }

{- | Whatever was there before: the unit file and the service stand on every
watched file, the first pass starts the service once with all of them written
and their digest in the unit, and the second one starts nothing.
-}
secondPassRestartsNothing :: Watching -> Op -> Property
secondPassRestartsNothing w graph =
    conjoin [counterexample (path <> " is not written by the graph") (ref `Map.member` nodes) | (path, ref) <- w.watching_files]
        .&&. counterexample "the unit file or the service is not in the graph" (all (`Map.member` nodes) [unitFile, service])
        .&&. conjoin [counterexample (name <> " does not wait for " <> path) (ref `Set.member` below (Set.singleton of_)) | (name, of_) <- [("the unit file", unitFile), ("the service", service)], (path, ref) <- w.watching_files]
        .&&. forAll (vectorOf (length w.watching_files) (elements [Nothing', Leftover])) passes
  where
    dag = Dag.foldDag Dag.sameRepresentative (evalDeps graph)
    nodes = Dag.dagNodes dag
    below from =
        let next = Set.union from (Set.fromList (concatMap (Dag.dependenciesOf dag) from))
         in if next == from then from else below next

    unitFile = mkRef "file-contents" (w.watching_unit.config_unit_dir </> Text.unpack w.watching_unit.config_target)
    service = mkRef "systemd-unit" w.watching_unit.config_target

    passes before = conjoin [counterexample how (ioProperty (twice run before)) | (how, run) <- [("run up", UpDown.upTree silent nat), ("run up, unit files gathered", gathered)]]
    twice run before = do
        machine <- newIORef (Machine (Map.fromList (zip (map fst w.watching_files) before)) Nothing [])
        ok1 <- run (modelled machine)
        first <- readIORef machine
        ok2 <- run (modelled machine)
        second <- readIORef machine
        let declared = [(path, Declared) | (path, _) <- Map.toList first.files]
        pure $
            counterexample "a pass failed" (ok1 && ok2)
                .&&. counterexample "the first pass" (first.started === [(Just declared, declared)])
                .&&. counterexample "the second identical pass started the service again" (length second.started === 1)

    nat = pure . runIdentity
    gathered :: Op -> IO Bool
    gathered o = do
        d <- UpDown.expandDag silent nat o
        UpDown.upDag UpDown.alwaysRequired silent (Rewrite.computedDag (Rewrite.rewrite [Gather.gather] (Rewrite.wholeGraph d) d))

    -- an fmap over an Op reaches every node of it
    modelled machine = fmap acting graph
      where
        acting Actionless = Actionless
        acting (Actions act) = let e = act.extension in Actions act{extension = e{check = pure UpDown.Immaterial, up = does e.ref}}
        does ref
            | ref == unitFile = modifyIORef' machine (\m -> m{unit = Just (Map.toList m.files)})
            | ref == service = modifyIORef' machine (\m -> if map fst (take 1 m.started) == [m.unit] then m else m{started = (m.unit, Map.toList m.files) : m.started})
            | otherwise = modifyIORef' machine (\m -> m{files = foldr (\path -> Map.insert path Declared) m.files [path | (path, r) <- w.watching_files, r == ref]})
