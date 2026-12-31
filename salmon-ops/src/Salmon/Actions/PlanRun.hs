{-# LANGUAGE OverloadedStrings #-}

{- | What @run up --plan@ and @run down --plan@ make of a 'Query.Plan': which
nodes of the graph they run, which they leave alone, and when they must not
start at all. The decisions are pure, so that they can be tested without a
command line; "Salmon.Builtin.CommandLine" prints what they say and walks the
graph.

Two sets of names are in play. A plan speaks of /declared/ nodes. What is
walked is the graph after the rewrites ("Salmon.Op.Rewrite"), where one node
may stand for several declared ones. 'leftAlone' is asked before the rewrites,
in declared terms; 'choose' after them, and answers in terms of the nodes that
are walked.

Why a plan may name nodes and skip what they stand on is argued in
@specs\/advance-querying.md@, "Why @--only@ is allowed to skip a real
dependency"; what a plan means for a teardown, under "Going down".
-}
module Salmon.Actions.PlanRun (
    -- * Before anything
    followable,

    -- * Before the rewrites
    leftAlone,

    -- * After the rewrites
    excludedAbsent,
    Chosen (..),
    choose,
    within,

    -- * While walking
    lookingAtOutside,

    -- * Going down
    leftStanding,
    Teardown (..),
    chooseDown,
    tearDown,
) where

import Control.Monad (forM_, unless, when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.List.NonEmpty as NEList
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text

import Salmon.Actions.Query (Only (..), Plan (..))
import Salmon.Actions.UpDown (CheckResult (..), Gate, Report (..), Requirement (..), downDag, runCheck)
import Salmon.Builtin.Extension (Extension (..))
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Dag (Dag)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, shortRef, unRef)
import Salmon.Op.Rewrite (Rewritten (..))
import qualified Salmon.Op.Rewrite as Rewrite
import Salmon.Op.Status (Direction (..))
import Salmon.Reporter (Reporter, ReporterM (..), reportBoth)

{- | Whether to follow a plan in this direction, given @--force-stale-plan@ and
the digest of the directive at hand. 'Left' is why not; 'Right' may come with a
warning.

A plan made for another directive is followed only when forced, and one with
exclusions is never followed going down: it says what to leave alone, so a node
it has never heard of would be taken down. A plan file from before
'Salmon.Actions.Query.planOnly' is of that kind. A plan with roots /and/
exclusions leaves unknown nodes alone, but somebody has named nodes to keep, so
it is refused too.
-}
followable :: Direction -> Bool -> Text -> Plan -> Either Text (Maybe Text)
followable direction forced actual plan
    | actual == expected = Right Nothing
    | TurnDown <- direction, Just why <- neverForced = Left (stale <> why <> remedy)
    | forced =
        Right . Just $
            "warning: plan digest mismatch (plan expects "
                <> expected
                <> ", this directive hashes to "
                <> actual
                <> "); proceeding due to --force-stale-plan"
    | otherwise = Left stale
  where
    expected = plan.planDirectiveDigest
    stale = "refusing to run stale plan: plan expects digest " <> expected <> ", but this directive hashes to " <> actual
    neverForced = case plan.planOnly of
        Nothing -> Just ". This plan says what to leave alone (--exclude), so nodes it has never heard of would be taken down"
        Just _
            | null plan.planExcludedRefs && null plan.planExcludedPatterns -> Nothing
            | otherwise -> Just ". This plan was made with --exclude, and the nodes to keep may have changed"
    remedy = "; --force-stale-plan does not allow that for run down. Make the plan again with `query plan`, from this directive"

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
excludedAbsent declared computed plan = exclusionsGone "warning: " plan (filter (`Set.notMember` present) plan.planExcludedRefs)
  where
    present = declaredRefs declared `Set.union` declaredRefs computed.computedDag

exclusionsGone :: Text -> Plan -> [Ref] -> [Text]
exclusionsGone _ _ [] = []
exclusionsGone prefix plan gone =
    [prefix <> "this plan excludes a node that doesn't exist in this graph: " <> naming r | r <- gone]
        <> ["the plan's exclude patterns were: " <> Text.intercalate ", " plan.planExcludedPatterns | not (null plan.planExcludedPatterns)]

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
            Left (rootsGone only gone)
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

rootsGone :: Only -> [Ref] -> [Text]
rootsGone only gone =
    ["this plan names a node that doesn't exist in this graph: " <> naming r | r <- gone]
        <> ["the plan's patterns were: " <> Text.intercalate ", " only.onlyPatterns | not (null only.onlyPatterns)]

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
        , chosenStandsOn = Set.filter mayAsk (withAllBelow computed.computedDag runs `Set.difference` runs)
        }
  where
    excluded = Set.fromList plan.planExcludedRefs
    mayAsk = not . any (`Set.member` excluded) . Rewrite.membersOf computed

-- | These nodes and all they stand on, directly or not.
withAllBelow :: Dag ext -> Set Ref -> Set Ref
withAllBelow dag = go Set.empty . Set.toList
  where
    go seen [] = seen
    go seen (r : rest)
        | Set.member r seen = go seen rest
        | otherwise = go (Set.insert r seen) (Dag.dependenciesOf dag r <> rest)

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

-------------------------------------------------------------------------------
-- Going down

-- | Whether the plan says not to touch this declared node.
untouched :: Plan -> Ref -> Bool
untouched plan = case plan.planOnly of
    Nothing -> isExcluded
    Just only -> let roots = rootsOf only in \r -> Set.notMember r roots || isExcluded r
  where
    excluded = Set.fromList plan.planExcludedRefs
    isExcluded = (`Set.member` excluded)

{- | The declared nodes a teardown with this plan leaves standing whatever
happens: those the plan says not to touch, and all that those stand on. It is
what the rewrites are told to leave alone, so that a batch never takes one of
them down; and it is read off the declared graph, so that an edge a rewrite
drops still protects.
-}
leftStanding :: Dag Extension -> Plan -> Set Ref
leftStanding declared plan =
    withAllBelow declared (Set.filter (untouched plan) (declaredRefs declared))

{- | What a plan comes to on one graph, going down. The three sets are nodes of
the rewritten graph, and each of its nodes is in exactly one.
-}
data Teardown = Teardown
    { downGoes :: Set Ref
    -- ^ The nodes to take down. All that stands on one of them is here too.
    , downHeld :: Set Ref
    -- ^ Selected, but they stay: a node of 'downAlone' stands on them,
    -- directly or not.
    , downAlone :: Set Ref
    -- ^ The nodes the plan says not to touch.
    }
    deriving (Show, Eq)

{- | 'Left' says why nothing must be taken down. Beside the reasons of
'choose', which hold for both kinds of plan here:

* an excluded node is not in the graph. Going up this is a warning. Going
  down, the node the operator wanted to keep may well be there under another
  ref, and would be destroyed;
* the plan leaves nothing out. A teardown of everything does not need a plan,
  so something was meant that the file does not say.
-}
chooseDown :: Dag Extension -> Rewritten Extension -> Plan -> Either [Text] Teardown
chooseDown declared computed plan
    | not (null wrong) = Left wrong
    | not (null mixed) =
        Left
            [ "a rewrite made one node of nodes to take down and nodes to leave alone: " <> act.shorthand <> " " <> naming r
            | (r, act) <- mixed
            ]
    | otherwise =
        Right
            Teardown
                { downGoes = nodes `Set.difference` staying
                , downHeld = staying `Set.difference` alone
                , downAlone = alone
                }
  where
    wrong = case plan.planOnly of
        Just only
            | gone@(_ : _) <- Set.toList (rootsOf only `Set.difference` declaredRefs declared) -> rootsGone only gone
            | otherwise -> []
        Nothing
            | null plan.planExcludedRefs -> ["this plan leaves nothing out; to take everything down, run it without --plan"]
            -- a node of the rewritten graph that is not declared counts only
            -- if the exclusion has an effect on it
            | otherwise -> exclusionsGone "" plan (filter (\r -> Set.notMember r (declaredRefs declared) && Set.notMember r alone) plan.planExcludedRefs)
    nodes = declaredRefs computed.computedDag
    members = Set.toList . Rewrite.membersOf computed
    spared = untouched plan
    mixed = [(r, act) | (r, act) <- Map.toList (Dag.dagNodes computed.computedDag), any spared (members r), not (all spared (members r))]
    alone = Set.filter (any spared . members) nodes
    kept = leftStanding declared plan
    staying = withAllBelow computed.computedDag (Set.filter (\r -> Set.member r alone || any (`Set.member` kept) (members r)) nodes)

{- | Takes the nodes of 'downGoes' down, as a teardown without a plan would:
what stands on a node before the node, and nothing below one that failed.

A held node is reported 'Blocked', as below a node whose teardown failed, and
one the plan leaves alone 'Skip', wherever it is. 'True' iff every selected
node went down; if not, or if nodes were left alone, the lines for the end of
the pass say what stayed and why.
-}
tearDown :: Reporter (Report Extension) -> (Text -> IO ()) -> Rewritten Extension -> Teardown -> IO Bool
tearDown r say computed teardown = do
    downRef <- newIORef Set.empty
    failedRef <- newIORef Set.empty
    let watch, named :: Reporter (Report Extension)
        watch = ReporterM $ \rep -> case rep of
            Done act -> modifyIORef' downRef (Set.insert act.extension.ref)
            Failed act _ -> modifyIORef' failedRef (Set.insert act.extension.ref)
            _ -> pure ()
        named = ReporterM $ \rep -> runReporter r $ case rep of
            Skip act | Set.member act.extension.ref teardown.downHeld -> Blocked act
            Blocked act | Set.member act.extension.ref teardown.downAlone -> Skip act
            _ -> rep
    -- its verdict counts nodes nobody asked for (on a cycle, say), and does
    -- not count the held ones
    _ <- downDag gate (reportBoth named watch) dag
    down <- readIORef downRef
    failed <- readIORef failedRef
    let stayed = [ref | ref <- Dag.dagOrder dag, Set.notMember ref teardown.downAlone, Set.notMember ref down]
        why ref
            | Set.member ref failed = "its teardown failed"
            | Just above <- listToMaybe (filter (`Set.member` teardown.downAlone) standsOn) = nameOf above <> " stands on it, and the plan leaves that alone"
            | Just above <- listToMaybe standsOn = nameOf above <> " stands on it, and stays"
            | otherwise = "a node that the plan leaves alone stands on it"
          where
            standsOn = filter (`Set.notMember` down) (Dag.dependantsOf dag ref)
    unless (Set.null teardown.downAlone) $
        say (count teardown.downAlone <> " node(s) left alone, as the plan says")
    unless (null stayed) $
        say (Text.pack (show (length stayed)) <> " node(s) that the plan selects are still up:")
    forM_ stayed $ \ref -> say ("  " <> nameOf ref <> ": " <> why ref)
    pure (null stayed)
  where
    dag = computed.computedDag
    count = Text.pack . show . Set.size
    gate :: Gate Extension
    gate act = pure (if Set.member act.extension.ref teardown.downGoes then Required else Skippable)
    nameOf ref = maybe "" (\act -> act.shorthand <> " ") (Dag.representativeOf dag ref) <> "#" <> shortRef ref
