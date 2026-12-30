{-# LANGUAGE OverloadedStrings #-}

{- | What @run up --plan@ makes of a 'Query.Plan': which nodes of the graph it
runs, which it leaves alone, and when it must not start at all. The decisions
are pure, so that they can be tested without a command line;
"Salmon.Builtin.CommandLine" prints what they say and walks the graph.

Two sets of names are in play. A plan speaks of /declared/ nodes. What is
walked is the graph after the rewrites ("Salmon.Op.Rewrite"), where one node
may stand for several declared ones. 'leftAlone' is asked before the rewrites,
in declared terms; 'choose' after them, and answers in terms of the nodes that
are walked.

Why a plan may name nodes and skip what they stand on is argued in
@specs\/advance-querying.md@, "Why @--only@ is allowed to skip a real
dependency".
-}
module Salmon.Actions.PlanRun (
    -- * Before the rewrites
    leftAlone,

    -- * After the rewrites
    excludedAbsent,
    Chosen (..),
    choose,
    within,

    -- * While walking
    lookingAtOutside,
) where

import Control.Monad (when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.List.NonEmpty as NEList
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text

import Salmon.Actions.Query (Only (..), Plan (..))
import Salmon.Actions.UpDown (CheckResult (..), Gate, Requirement (..), runCheck)
import Salmon.Builtin.Extension (Extension (..))
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Dag (Dag)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, shortRef, unRef)
import Salmon.Op.Rewrite (Rewritten (..))
import qualified Salmon.Op.Rewrite as Rewrite

{- | The declared nodes the pass will not touch, which is what the rewrites are
told ('Salmon.Op.Rewrite.phaseIgnored'): the excluded ones, or, for a plan
with roots, all nodes of this graph but the roots. Taken from the graph at
hand, so a node the plan has never heard of is left alone too.
-}
leftAlone :: Dag Extension -> Plan -> Set Ref
leftAlone declared plan = case plan.planOnly of
    Nothing -> Set.fromList plan.planExcludedRefs
    Just only -> declaredRefs declared `Set.difference` rootsOf only

declaredRefs :: Dag ext -> Set Ref
declaredRefs = Map.keysSet . Dag.dagNodes

rootsOf :: Only -> Set Ref
rootsOf = Set.fromList . NEList.toList . (.onlyRoots)

{- | One line for each node the plan excludes that is neither in the declared
graph nor in the rewritten one, and one with the patterns, for whoever reads
them. A warning: such an exclusion has no effect, and the node it was meant
for may be in the graph under another ref.
-}
excludedAbsent :: Dag Extension -> Rewritten Extension -> Plan -> [Text]
excludedAbsent declared computed plan
    | null absent = []
    | otherwise =
        ["warning: this plan excludes a node that doesn't exist in this graph: " <> naming r | r <- absent]
            <> ["the plan's exclude patterns were: " <> Text.intercalate ", " plan.planExcludedPatterns | not (null plan.planExcludedPatterns)]
  where
    present = declaredRefs declared `Set.union` declaredRefs computed.computedDag
    absent = filter (`Set.notMember` present) plan.planExcludedRefs

-- | Both forms a @#@ selector takes.
naming :: Ref -> Text
naming r = "#" <> shortRef r <> " (" <> unRef r <> ")"

-- | What a plan with roots comes to on one graph. Both are nodes of the
-- rewritten graph.
data Chosen = Chosen
    { chosenRuns :: Set Ref
    -- ^ The nodes to apply, if their own check does not say it is done.
    , chosenStandsOn :: Set Ref
    -- ^ The nodes left out that one of those stands on, directly or not:
    -- never applied, but asked how they are. Without the excluded ones,
    -- which are not even asked.
    }
    deriving (Show, Eq)

{- | 'Nothing' for a plan without roots. 'Left' says why nothing must run:

* a root is not in the graph. The others could run, but the pass would then
  report success for something it did not do;
* a rewrite put roots and other nodes into one node. Running it applies what
  nobody named, and not running it leaves a root out. The rewrites are told
  what to leave alone, so this is one that did not listen.
-}
choose :: Dag Extension -> Rewritten Extension -> Plan -> Either [Text] (Maybe Chosen)
choose declared computed plan = case plan.planOnly of
    Nothing -> Right Nothing
    Just only
        | not (null gone) ->
            Left $
                ["this plan names a node that doesn't exist in this graph: " <> naming r | r <- gone]
                    <> ["the plan's patterns were: " <> Text.intercalate ", " only.onlyPatterns | not (null only.onlyPatterns)]
        | not (null mixed) ->
            Left
                [ "a rewrite made one node of selected and other nodes: " <> act.shorthand <> " " <> naming r
                | (r, act) <- mixed
                ]
        | Set.null runs -> Left ["no node of this graph stands for what the plan names"]
        | otherwise -> Right (Just (standing computed plan runs))
      where
        roots = rootsOf only
        gone = Set.toList (roots `Set.difference` declaredRefs declared)
        nodes = Map.toList (Dag.dagNodes computed.computedDag)
        members = Rewrite.membersOf computed
        isRoot = (`Set.member` roots)
        mixed = [(r, act) | (r, act) <- nodes, any isRoot (members r), not (all isRoot (members r))]
        runs = Set.fromList [r | (r, _) <- nodes, all isRoot (members r)]

{- | A selection cut to the nodes another restriction lets run (@--phase
build@). 'Nothing' when no node is left, which must not pass for a success.
-}
within :: Rewritten Extension -> Plan -> Set Ref -> Chosen -> Maybe Chosen
within computed plan allowed chosen
    | Set.null runs = Nothing
    | otherwise = Just (standing computed plan runs)
  where
    runs = chosen.chosenRuns `Set.intersection` allowed

standing :: Rewritten Extension -> Plan -> Set Ref -> Chosen
standing computed plan runs =
    Chosen
        { chosenRuns = runs
        , chosenStandsOn = Set.filter mayAsk (below Set.empty (Set.toList runs) `Set.difference` runs)
        }
  where
    excluded = Set.fromList plan.planExcludedRefs
    mayAsk = not . any (`Set.member` excluded) . Rewrite.membersOf computed
    below seen [] = seen
    below seen (r : rest)
        | Set.member r seen = below seen rest
        | otherwise = below (Set.insert r seen) (Dag.dependenciesOf computed.computedDag r <> rest)

{- | The gate that wants the chosen nodes only. At the turn of a node one of
them stands on, it asks that node's own @check@ and says so when the answer is
not good; whatever it is, the node is skipped. The second action, for the end
of the pass, says how many of them have no check to ask.
-}
lookingAtOutside :: (Text -> IO ()) -> Chosen -> IO (Gate Extension, IO ())
lookingAtOutside say chosen = do
    silentOnes <- newIORef (0 :: Int)
    let gate :: Gate Extension
        gate act
            | Set.member r chosen.chosenRuns = pure Required
            | Set.member r chosen.chosenStandsOn = do
                answer <- runCheck act
                case answer of
                    Failure why -> say (outside <> "says it is not in place: " <> firstLine why)
                    Unknown -> say (outside <> "could not tell whether it is in place")
                    Immaterial -> modifyIORef' silentOnes (+ 1)
                    Success -> pure ()
                    Completed -> pure ()
                    Skipped -> pure ()
                pure Skippable
            | otherwise = pure Skippable
          where
            r = act.extension.ref
            outside = act.shorthand <> " #" <> shortRef r <> ": a selected node stands on it, it is not selected, and its own check "
        done = do
            n <- readIORef silentOnes
            when (n > 0) $
                say (Text.pack (show n) <> " more node(s) the selected ones stand on have no check to ask")
    pure (gate, done)
  where
    firstLine = Text.strip . Text.takeWhile (/= '\n') . Text.strip
