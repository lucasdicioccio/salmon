{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

{- | @query plan --only@ and @run up --plan@ with a plan that names its nodes
("Salmon.Actions.PlanRun"), and the warning about an excluded node that is
not in the graph. The argument these tests stand for is the section "Why
@--only@ is allowed to skip a real dependency" of
@specs\/advance-querying.md@.

Layer 0: properties over "Test.GraphFixture" graphs, driving the functions the
command line uses and the real 'UpDown.upDag', and cases for the patterns, the
plan file and the rewrites. Layer 1: @salmon-ops-plan-fixture@, a real binary,
over graphs written in its directive.
-}
module Test.PlanOnlySpec (
    tests,

    -- * For "Test.PlanDownSpec"
    Selection (..),
    genSelection,
    graphOf,
    foldOf,
    only,
    excluding,
    belowIn,
    pkg,
    pkgRef,
    packages,
    Ran (..),
    Fixture,
    withFixture,
    graphJson,
    diamond,
    larger,
    ok,
    refused,
    says,
    saysNot,
    planTo,
    genOldPlan,
    fromOld,
    genOnlyPlan,
) where

import Control.Monad (forM_, unless, when)
import Control.Monad.Identity (runIdentity)
import Data.Aeson (FromJSON, ToJSON, eitherDecode, encode)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.ByteString.Lazy.Char8 as LC8
import Data.Either (isLeft)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (elemIndex, isInfixOf, nub, sort)
import qualified Data.List.NonEmpty as NEList
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (addUTCTime, defaultTimeLocale, formatTime, getCurrentTime)
import GHC.Generics (Generic)
import System.Directory (doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (proc)
import qualified System.Process as Process
import qualified System.Process.ByteString.Lazy as ProcessBytes
import Test.QuickCheck (Gen, Property, Testable, choose, conjoin, counterexample, cover, elements, forAll, frequency, ioProperty, listOf, oneof, sublistOf, (===), (==>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.PlanRun as PlanRun
import qualified Salmon.Actions.Query as Query
import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension (Extension (..), Op, deps, op)
import qualified Salmon.Builtin.Nodes.Debian.Package as Debian
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Dag (Dag)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Eval (expand)
import Salmon.Op.Ref (Ref, mkRef, shortRef, unRef)
import Salmon.Op.Rewrite (Phase (..), Rewrite, Rewritten)
import qualified Salmon.Op.Rewrite as Rewrite
import Salmon.Reporter (silent)

import Test.GraphFixture (Shape (..), generate, nodeRef)
import Test.Harness (capture, withTempDir)

tests :: TestTree
tests =
    testGroup
        "query plan --only"
        [ testGroup
            "Layer 0: running a selection"
            [ testProperty "only selected nodes are applied, and with nothing in the way all of them, once" prop_onlySelected
            , testProperty "a selected node is applied after every selected node below it, also through outside ones" prop_order
            , testProperty "a selected node does not run over a selected one below it that failed" prop_containment
            , testProperty "everything selected: the reports of a plain run" prop_everythingIsPlain
            , testProperty "the same reports as excluding all the others" prop_sameAsExcludingTheRest
            , testProperty "what is asked without being applied: the nodes the selection stands on, less the excluded" prop_asked
            , testProperty "an outside node that is not in place is told, and the pass and its verdict do not change" prop_toldNotJudged
            , testProperty "a node the plan has never heard of is left alone" prop_newNodesLeftAlone
            , testProperty "a root that is gone: refused, naming it" prop_rootGone
            , testProperty "cut to a phase: the nodes in both, or nothing at all" prop_within
            , testCase "a package batch holds the selected packages only" batchOfSelected
            , testCase "a rewrite that mixes selected and other nodes is refused" mixedBatchRefused
            ]
        , testGroup
            "Layer 0: patterns"
            [ testProperty "the roots are what --select would match, less the exclusions" prop_rootsAreMatches
            , testProperty "one pattern that matches nothing, on either side, is an error naming it" prop_noMatchIsAnError
            , testCase "a node alone, a node and what it stands on, a #ref, a batch by its ref" patternExamples
            , testCase "nothing left, no pattern, a bare #: errors" emptySelections
            ]
        , testGroup
            "Layer 0: the plan file"
            [ testProperty "a plan reads back as itself" prop_roundTrip
            , testProperty "without --only: the bytes an older binary writes, and it reads them" prop_oldBytes
            , testProperty "an older binary's plan is read as it was" prop_oldPlansRead
            , testProperty "with --only: an older binary refuses the file" prop_oldBinaryRefuses
            , testCase "a plan without --only, byte for byte" goldenOldPlan
            , testCase "a plan with --only, byte for byte" goldenOnlyPlan
            , testCase "no roots, null roots, roots beside top-level exclusions: not a plan" malformedPlans
            ]
        , testGroup
            "Layer 0: an excluded node that is not in the graph"
            [ testProperty "one warning for each, and none for the others" prop_absentExcluded
            , testCase "a package that went into a batch is in the graph, and so is the batch" batchedIsPresent
            ]
        , testGroup
            "Layer 1: the command line (salmon-ops-plan-fixture)"
            [ testCase "one node: only it is applied, and what it stands on is looked at and told" cliOneNode
            , testCase "a node and what it stands on, in order" cliSubtree
            , testCase "order and failures go through an outside node" cliThroughOutside
            , testCase "--exclude beside --only: neither applied nor asked" cliExcludedNotAsked
            , testCase "everything selected prints what a plain run prints" cliEverything
            , testCase "bad selections: exit 1, no plan" cliBadSelections
            , testCase "a plan without --only: the old bytes, and the old run" cliOldPlan
            , testCase "query plan --select says that it is not read" cliSelectNotRead
            , testCase "a stale plan: refused, or forced on the roots alone" cliStale
            , testCase "a root that is gone: refused, also when forced, and nothing runs" cliRootGone
            , testCase "an excluded node that is gone: a warning, and the pass goes on" cliExcludedGone
            , testCase "a batch: the selected nodes only; one that takes others too is refused" cliBatch
            , testCase "a maintenance window holds a selected node, and says nothing of the others" cliWindow
            , testCase "--phase build with a plan: the nodes in both, or refused" cliPhase
            , testCase "a guarded node still asks its preconditions" cliGuarded
            , testCase "--json keeps standard output for the reports" cliJson
            , testCase "--embed-directive and extract-directive with --only" cliEmbedded
            ]
        ]

-------------------------------------------------------------------------------
-- Graphs and passes

data Case = Case
    { caseShape :: Shape
    , caseSize :: Int
    , caseSeed :: Int
    }
    deriving (Show)

genCase :: Gen Case
genCase =
    Case
        <$> elements [Chain, Fan, Tree 2, Tree 3, Diamonds 2, Diamonds 3, Layered 3 2, RandomLayered 4 2]
        <*> choose (1, 25)
        <*> choose (0, 1000)

graphOf :: Case -> Op
graphOf c = generate c.caseShape c.caseSize (fromIntegral c.caseSeed)

foldOf :: Op -> Dag Extension
foldOf = Dag.foldDag Dag.sameRepresentative . runIdentity . expand

refsOf :: Op -> Set Ref
refsOf = Map.keysSet . Dag.dagNodes . foldOf

-- | A graph, some of its nodes to run, some to exclude.
data Selection = Selection
    { selCase :: Case
    , selRoots :: [Ref]
    , selExcluded :: [Ref]
    }
    deriving (Show)

genSelection :: Gen Selection
genSelection = do
    c <- genCase
    let refs = Set.toList (refsOf (graphOf c))
    one <- elements refs
    more <- frequency [(1, pure []), (4, sublistOf refs)]
    let roots = nub (one : more)
    excluded <- frequency [(2, pure []), (1, sublistOf (filter (`notElem` roots) refs))]
    pure (Selection c roots excluded)

only :: [Ref] -> [Ref] -> Query.Plan
only roots excluded =
    Query.Plan "digest" excluded [] Nothing ((`Query.Only` []) <$> NEList.nonEmpty roots)

excluding :: [Ref] -> Query.Plan
excluding excluded = Query.Plan "digest" excluded [] Nothing Nothing

-- | How the nodes of a pass behave.
data World = World
    { worldVerdict :: Ref -> CheckResult
    , worldFails :: Ref -> Bool
    }

calm :: World
calm = World (const Immaterial) (const False)

genWorld :: Set Ref -> Gen World
genWorld refs = do
    verdicts <- Map.fromList <$> traverse (\r -> (,) r <$> elements [Success, Completed, Immaterial, Unknown, Failure "not there"]) (Set.toList refs)
    failing <- frequency [(1, pure []), (2, sublistOf (Set.toList refs))]
    pure (World (\r -> Map.findWithDefault Immaterial r verdicts) (`elem` failing))

data Pass = Pass
    { applied :: [Ref]
    , asked :: [Ref]
    , reports :: [(Text, Ref)]
    , said :: [Text]
    , converged :: Bool
    }
    deriving (Show)

{- | What the command line does with a plan ('Salmon.Builtin.CommandLine'),
without it: a pass over the graph with these rewrites, 'Left' when refused.
Without a plan, a plain run.
-}
passWith :: [Rewrite Extension] -> World -> Maybe Query.Plan -> Op -> IO (Either [Text] Pass)
passWith rewrites world plan graph = do
    ran <- newIORef []
    askedRef <- newIORef []
    saidRef <- newIORef []
    (reporter, readBack) <- capture
    let watched = fmap (fmap (watch ran askedRef)) graph
    dag <- UpDown.expandDag silent (pure . runIdentity) watched
    let computed = rewritten rewrites plan dag
    case traverse (PlanRun.choose dag computed) plan of
        Left whys -> pure (Left whys)
        Right chosen -> do
            (gate, done) <- case chosen of
                Just (Just c) -> PlanRun.lookingAtOutside (\t -> modifyIORef' saidRef (t :)) c
                _ -> pure (maybe UpDown.alwaysRequired excludingGate plan, pure ())
            ok <- UpDown.upDag gate reporter (Rewrite.computedDag computed)
            done
            Right <$> (Pass <$> readRev ran <*> readRev askedRef <*> (mapMaybe outcome <$> readBack) <*> readRev saidRef <*> pure ok)
  where
    readRev ref = reverse <$> readIORef ref
    excludingGate :: Query.Plan -> UpDown.Gate Extension
    excludingGate p act = pure (if act.extension.ref `elem` Query.planExcludedRefs p then UpDown.Skippable else UpDown.Required)
    watch ran askedRef x =
        x
            { up = do
                when (world.worldFails x.ref) $ ioError (userError "told to fail")
                modifyIORef' ran (x.ref :)
            , check = modifyIORef' askedRef (x.ref :) >> pure (world.worldVerdict x.ref)
            }
    outcome :: UpDown.Report Extension -> Maybe (Text, Ref)
    outcome rep = case rep of
        UpDown.Skip act -> Just ("skip", act.extension.ref)
        UpDown.Eval act -> Just ("eval", act.extension.ref)
        UpDown.Done act -> Just ("done", act.extension.ref)
        UpDown.Failed act _ -> Just ("failed", act.extension.ref)
        UpDown.Blocked act -> Just ("blocked", act.extension.ref)
        _ -> Nothing

rewritten :: [Rewrite Extension] -> Maybe Query.Plan -> Dag Extension -> Rewritten Extension
rewritten rewrites plan dag =
    Rewrite.rewrite rewrites (Phase (Set.fromList (Dag.dagOrder dag)) (maybe Set.empty (PlanRun.leftAlone dag) plan)) dag

passed :: Either [Text] Pass -> IO Pass
passed = either (\whys -> assertFailure ("refused: " <> show whys)) pure

-- | Every node below this one.
belowIn :: Dag Extension -> Ref -> Set Ref
belowIn dag start = go Set.empty (Dag.dependenciesOf dag start)
  where
    go seen [] = seen
    go seen (r : rest)
        | Set.member r seen = go seen rest
        | otherwise = go (Set.insert r seen) (Dag.dependenciesOf dag r <> rest)

-- | A selection and how the nodes behave.
onSelection :: (Testable p) => (Selection -> World -> Dag Extension -> IO p) -> Property
onSelection prop = forAll genSelection $ \sel ->
    let dag = foldOf (graphOf sel.selCase)
     in forAllBlind (genWorld (Map.keysSet (Dag.dagNodes dag))) $ \world ->
            counterexample (describe dag world) $ ioProperty (prop sel world dag)
  where
    forAllBlind gen f = forAll (Blind <$> gen) (\(Blind w) -> f w)
    describe dag world = unlines [show (r, world.worldVerdict r, world.worldFails r) | r <- Dag.dagOrder dag]

newtype Blind a = Blind a

instance Show (Blind a) where
    show _ = "(a world)"

planOfSelection :: Selection -> Maybe Query.Plan
planOfSelection sel = Just (only sel.selRoots sel.selExcluded)

-------------------------------------------------------------------------------
-- Running a selection

prop_onlySelected :: Property
prop_onlySelected = onSelection $ \sel world _ -> do
    rough <- passed =<< passWith [] world (planOfSelection sel) (graphOf sel.selCase)
    easy <- passed =<< passWith [] calm (planOfSelection sel) (graphOf sel.selCase)
    pure . conjoin $
        [ counterexample "applied a node that was not selected" (filter (`notElem` sel.selRoots) rough.applied === [])
        , counterexample "calm: all of them, once" (sort easy.applied === sort sel.selRoots)
        , counterexample "the others are skipped" (sort [r | ("skip", r) <- easy.reports] === sort [r | r <- Set.toList (refsOf (graphOf sel.selCase)), r `notElem` sel.selRoots])
        ]

prop_order :: Property
prop_order = onSelection $ \sel world dag -> do
    p <- passed =<< passWith [] world (planOfSelection sel) (graphOf sel.selCase)
    let early = [(r, b) | r <- p.applied, b <- p.applied, Set.member b (belowIn dag r), elemIndex b p.applied > elemIndex r p.applied]
        through = [r | r <- p.applied, any (`elem` p.applied) (Set.toList (belowIn dag r)), not (any (`elem` sel.selRoots) (Dag.dependenciesOf dag r))]
    pure (cover 5 (not (null through)) "through an outside node" (early === []))

prop_containment :: Property
prop_containment = onSelection $ \sel world dag -> do
    p <- passed =<< passWith [] world (planOfSelection sel) (graphOf sel.selCase)
    let failed = Set.fromList [r | ("failed", r) <- p.reports]
        over = [r | r <- p.applied, not (Set.disjoint failed (belowIn dag r))]
    pure $
        cover 10 (not (Set.null failed)) "a node failed" $
            conjoin [over === [], counterexample "the verdict" (p.converged === Set.null failed)]

prop_everythingIsPlain :: Property
prop_everythingIsPlain = onSelection $ \sel world dag -> do
    let graph = graphOf sel.selCase
    p <- passed =<< passWith [] world (Just (only (Dag.dagOrder dag) [])) graph
    q <- passed =<< passWith [] world Nothing graph
    pure (conjoin [p.reports === q.reports, p.applied === q.applied, p.asked === q.asked, p.converged === q.converged, p.said === []])

prop_sameAsExcludingTheRest :: Property
prop_sameAsExcludingTheRest = onSelection $ \sel world dag -> do
    let graph = graphOf sel.selCase
    p <- passed =<< passWith [] world (planOfSelection sel) graph
    q <- passed =<< passWith [] world (Just (excluding (filter (`notElem` sel.selRoots) (Dag.dagOrder dag)))) graph
    pure (conjoin [p.reports === q.reports, p.applied === q.applied, p.converged === q.converged])

prop_asked :: Property
prop_asked = onSelection $ \sel _ dag -> do
    p <- passed =<< passWith [] calm (planOfSelection sel) (graphOf sel.selCase)
    let stoodOn = Set.unions (map (belowIn dag) sel.selRoots) `Set.difference` Set.fromList (sel.selRoots <> sel.selExcluded)
    pure $
        cover 20 (not (Set.null stoodOn)) "stands on something outside" $
            sort p.asked === sort (sel.selRoots <> Set.toList stoodOn)

prop_toldNotJudged :: Property
prop_toldNotJudged = onSelection $ \sel world _ -> do
    let outsideOnly = world{worldFails = const False}
        good = World (\r -> if r `elem` sel.selRoots then world.worldVerdict r else Success) (const False)
    p <- passed =<< passWith [] outsideOnly (planOfSelection sel) (graphOf sel.selCase)
    q <- passed =<< passWith [] good (planOfSelection sel) (graphOf sel.selCase)
    let bad = [r | r <- p.asked, r `notElem` sel.selRoots, world.worldVerdict r `elem` [Failure "not there", Unknown]]
        mute = length [r | r <- p.asked, r `notElem` sel.selRoots, world.worldVerdict r == Immaterial]
        lineOf r = [l | l <- p.said, ("#" <> shortRef r) `Text.isInfixOf` l]
    pure . conjoin $
        [ counterexample (show p.said) (length p.said === length bad + (if mute > 0 then 1 else 0))
        , counterexample ("not told: " <> show p.said) (filter (null . lineOf) bad === [])
        , p.reports === q.reports
        , p.applied === q.applied
        , p.converged === True
        , q.said === []
        ]

-- | The plan is made on a graph, and used on a larger one that has all its
-- nodes under the same names.
prop_newNodesLeftAlone :: Property
prop_newNodesLeftAlone =
    forAll (elements [Chain, Fan, Tree 2]) $ \shape ->
        forAll (choose (1, 15)) $ \n ->
            forAll (choose (1, 10)) $ \more ->
                forAll (sublistOf [0 .. n - 1]) $ \picked ->
                    not (null picked) ==> ioProperty $ do
                        let roots = map nodeRef picked
                            large = generate shape (n + more) 0
                        p <- passed =<< passWith [] calm (Just (only roots [])) large
                        pure (sort p.applied === sort roots)

prop_rootGone :: Property
prop_rootGone = onSelection $ \sel world _ -> do
    let gone = nodeRef 1000
    r <- passWith [] world (Just (only (sel.selRoots <> [gone]) sel.selExcluded)) (graphOf sel.selCase)
    pure $ case r of
        Right p -> counterexample ("ran: " <> show p.applied) False
        Left whys -> counterexample (show whys) (length [w | w <- whys, unRef gone `Text.isInfixOf` w] == 1 && length whys == 1)

prop_within :: Property
prop_within = forAll genSelection $ \sel ->
    let graph = graphOf sel.selCase
        dag = foldOf graph
        plan = only sel.selRoots sel.selExcluded
        computed = rewritten [] (Just plan) dag
     in forAll (sublistOf (Dag.dagOrder dag)) $ \allowed ->
            case PlanRun.choose dag computed plan of
                Right (Just chosen) ->
                    let both = filter (`elem` allowed) sel.selRoots
                        smaller = PlanRun.choose dag computed (only both sel.selExcluded)
                     in case PlanRun.within computed plan (Set.fromList allowed) chosen of
                            Nothing -> both === []
                            Just c -> counterexample "as if only those had been selected" (Right (Just c) === smaller)
                other -> counterexample (show other) False

pkg :: Text -> Op
pkg = Debian.deb . Debian.Package

pkgRef :: Text -> Ref
pkgRef name = mkRef "debian-deb" name

packages :: Op
packages = op "root" (deps (map pkg ["curl", "git", "vim"])) $ \x -> x{ref = mkRef "root" ()}

batchOfSelected :: Assertion
batchOfSelected = do
    let dag = foldOf packages
        plan = only [pkgRef "curl", pkgRef "vim"] []
        computed = rewritten [Debian.batchPackages silent] (Just plan) dag
        packageBatches = [r | (r, ms) <- Map.toList (Rewrite.computedMembers computed), ms == Set.fromList [pkgRef "curl", pkgRef "vim"]]
    assertEqual "one batch, of those two" 1 (length packageBatches)
    case PlanRun.choose dag computed plan of
        Right (Just c) -> do
            assertEqual "the batch is all that runs" (Set.fromList packageBatches) c.chosenRuns
            assertBool "git is not looked at: nothing selected stands on it" (Set.notMember (pkgRef "git") c.chosenStandsOn)
        other -> assertFailure (show other)

-- | A rewrite that collects every package whatever the phase says.
greedy :: Rewrite Extension
greedy phase = Debian.batchPackages silent phase{phaseIgnored = Set.empty}

mixedBatchRefused :: Assertion
mixedBatchRefused = do
    let dag = foldOf packages
        try' plan = PlanRun.choose dag (rewritten [greedy] (Just plan) dag) plan
    case try' (only [pkgRef "curl"] []) of
        Left whys -> assertBool (show whys) (any ("a rewrite made one node" `Text.isPrefixOf`) whys)
        Right c -> assertFailure ("not refused: " <> show c)
    case try' (only (map pkgRef ["curl", "git", "vim"]) []) of
        Right (Just _) -> pure ()
        other -> assertFailure ("all of its members are selected: " <> show other)

-------------------------------------------------------------------------------
-- Patterns

resolve :: [Rewrite Extension] -> Op -> [Text] -> [Text] -> Either [Text] (Set Ref, Set Ref)
resolve rewrites graph = Query.resolveOnly (runIdentity (expand graph)) (rewritten rewrites Nothing (foldOf graph))

genPattern :: Gen Text
genPattern =
    oneof
        [ (\i -> "/**/n" <> Text.pack (show (i :: Int))) <$> choose (0, 30)
        , (\i -> "/**/n" <> Text.pack (show (i :: Int)) <> "/**") <$> choose (0, 30)
        , (\i -> "#" <> unRef (nodeRef i)) <$> choose (0, 30)
        , elements ["/n0", "/*/*", "/**", "/nothing", "/n0/*/**"]
        ]

prop_rootsAreMatches :: Property
prop_rootsAreMatches = forAll genCase $ \c ->
    forAll (listOf genPattern) $ \pats -> forAll (listOf genPattern) $ \excs ->
        let graph = graphOf c
            cograph = runIdentity (expand graph)
            computed = rewritten [] Nothing (foldOf graph)
            (selected, excluded) = Query.resolveRewrittenSelectors cograph computed pats excs
         in case resolve [] graph pats excs of
                Right got -> conjoin [counterexample "no pattern is not everything" (not (null pats)), got === (selected, excluded)]
                Left whys -> counterexample (show whys) (not (null whys))

prop_noMatchIsAnError :: Property
prop_noMatchIsAnError = forAll genCase $ \c ->
    forAll (listOf genPattern) $ \pats -> forAll (elements [True, False]) $ \onExclude ->
        let bad = "/not/there"
            graph = graphOf c
            answer = if onExclude then resolve [] graph ("/**" : pats) [bad] else resolve [] graph (pats <> [bad]) []
         in case answer of
                Right got -> counterexample ("accepted: " <> show got) False
                Left whys -> counterexample (show whys) (any ((bad <> " matches no node") `Text.isSuffixOf`) whys)

patternExamples :: Assertion
patternExamples = do
    let r :: Text -> Ref
        r = mkRef "example"
        node name ds = op name (deps ds) (\x -> x{ref = r name})
        dir = node "dir" []
        graph = node "app" [node "conf" [dir], node "data" [dir]]
        roots rewrites g pats excs = fst <$> resolve rewrites g pats excs
    assertEqual "the node alone" (Right (Set.singleton (r "conf"))) (roots [] graph ["/app/conf"] [])
    assertEqual "and what it stands on" (Right (Set.fromList [r "conf", r "dir"])) (roots [] graph ["/app/conf/**"] [])
    assertEqual "less an exclusion, by any of its paths" (Right (Set.singleton (r "conf"))) (roots [] graph ["/app/conf/**"] ["/app/data/dir"])
    assertEqual "by ref" (Right (Set.singleton (r "data"))) (roots [] graph ["#" <> unRef (r "data")] [])
    let computed = rewritten [Debian.batchPackages silent] Nothing (foldOf packages)
    case [b | (b, ms) <- Map.toList (Rewrite.computedMembers computed), pkgRef "curl" `Set.member` ms] of
        [b] -> assertEqual "a batch by its ref is its members" (Right (Set.fromList (map pkgRef ["curl", "git", "vim"]))) (roots [Debian.batchPackages silent] packages ["#" <> unRef b] [])
        bs -> assertFailure ("expected one batch: " <> show bs)

emptySelections :: Assertion
emptySelections = do
    let graph = generate Chain 5 0
    assertBool "no pattern" (isLeft (resolve [] graph [] []))
    assertBool "a bare #" (isLeft (resolve [] graph ["#"] []))
    assertBool "a bare # to exclude" (isLeft (resolve [] graph ["/n0"] ["#"]))
    assertBool "an empty pattern" (isLeft (resolve [] graph [""] []))
    assertEqual "nothing left" (Left ["nothing is left to run: --exclude leaves out all that --only names"]) (resolve [] graph ["/n0"] ["/**"])

-------------------------------------------------------------------------------
-- The plan file

-- | 'Query.Plan' and its instances as they were before 'Query.planOnly': what
-- an older binary writes, and all it can read.
data OldPlan = OldPlan
    { planDirectiveDigest :: Text
    , planExcludedRefs :: [Ref]
    , planExcludedPatterns :: [Text]
    , planDirective :: Maybe Text
    }
    deriving (Show, Eq, Generic)

instance ToJSON OldPlan
instance FromJSON OldPlan

genText :: Gen Text
genText = Text.pack <$> listOf (elements "ab/*#\"\\\233 {}")

genRefs :: Gen [Ref]
genRefs = map nodeRef <$> listOf (choose (0, 50))

genOldPlan :: Gen OldPlan
genOldPlan = OldPlan <$> genText <*> genRefs <*> listOf genText <*> oneof [pure Nothing, Just <$> genText]

fromOld :: OldPlan -> Query.Plan
fromOld (OldPlan digest refs pats dir) = Query.Plan digest refs pats dir Nothing

genOnly :: Gen Query.Only
genOnly = (\r rs -> Query.Only (nodeRef r NEList.:| rs)) <$> choose (0, 50) <*> genRefs <*> listOf genText

genOnlyPlan :: Gen Query.Plan
genOnlyPlan = (\old o -> (fromOld old){Query.planOnly = Just o}) <$> genOldPlan <*> genOnly

prop_roundTrip :: Property
prop_roundTrip = forAll (oneof [fromOld <$> genOldPlan, genOnlyPlan]) $ \plan -> eitherDecode (encode plan) === Right plan

prop_oldBytes :: Property
prop_oldBytes = forAll genOldPlan $ \old ->
    conjoin [encode (fromOld old) === encode old, eitherDecode (encode (fromOld old)) === Right old]

prop_oldPlansRead :: Property
prop_oldPlansRead = forAll genOldPlan $ \old -> eitherDecode (encode old) === Right (fromOld old)

prop_oldBinaryRefuses :: Property
prop_oldBinaryRefuses = forAll genOnlyPlan $ \plan -> case eitherDecode (encode plan) :: Either String OldPlan of
    Left why -> counterexample why ("planExcludedRefs" `isInfixOf` why)
    Right old -> counterexample ("read as " <> show old) False

goldenOldPlan :: Assertion
goldenOldPlan =
    assertEqual
        ""
        "{\"planDirective\":null,\"planDirectiveDigest\":\"d\",\"planExcludedPatterns\":[\"/a/**\"],\"planExcludedRefs\":[\"17\"]}"
        (encode (Query.Plan "d" (refText "17") ["/a/**"] Nothing Nothing))

goldenOnlyPlan :: Assertion
goldenOnlyPlan =
    assertEqual
        ""
        "{\"planDirective\":null,\"planDirectiveDigest\":\"d\",\"planOnly\":{\"excludedPatterns\":[\"/a/c\"],\"excludedRefs\":[\"17\"],\"patterns\":[\"/a/*\"],\"roots\":[\"18\"]}}"
        (encode (Query.Plan "d" (refText "17") ["/a/c"] Nothing ((`Query.Only` ["/a/*"]) <$> NEList.nonEmpty (refText "18"))))

-- | A ref as a plan file spells it.
refText :: Text -> [Ref]
refText t = either error (: []) (eitherDecode (encode t))

malformedPlans :: Assertion
malformedPlans =
    forM_
        [ ("no roots", "{\"planDirectiveDigest\":\"d\",\"planOnly\":{\"roots\":[],\"patterns\":[],\"excludedRefs\":[],\"excludedPatterns\":[]}}")
        , ("null", "{\"planDirectiveDigest\":\"d\",\"planOnly\":null}")
        , ("null beside exclusions", "{\"planDirectiveDigest\":\"d\",\"planOnly\":null,\"planExcludedRefs\":[],\"planExcludedPatterns\":[]}")
        , ("both", "{\"planDirectiveDigest\":\"d\",\"planExcludedRefs\":[],\"planExcludedPatterns\":[],\"planOnly\":{\"roots\":[\"1\"],\"patterns\":[],\"excludedRefs\":[],\"excludedPatterns\":[]}}")
        ]
        $ \(what, bytes) -> assertBool what (isLeft (eitherDecode bytes :: Either String Query.Plan))

-------------------------------------------------------------------------------
-- Excluded nodes that are not there

prop_absentExcluded :: Property
prop_absentExcluded = forAll genSelection $ \sel ->
    forAll (sublistOf [nodeRef i | i <- [100 .. 110]]) $ \strangers ->
        forAll (elements [True, False]) $ \rooted ->
            let plan = if rooted then only sel.selRoots else excluding
                dag = foldOf (graphOf sel.selCase)
                p = plan (sel.selExcluded <> strangers)
                warnings = PlanRun.excludedAbsent dag (rewritten [] (Just p) dag) p
             in conjoin
                    [ warnings === ["warning: this plan excludes a node that doesn't exist in this graph: #" <> shortRef r <> " (" <> unRef r <> ")" | r <- strangers]
                    , counterexample "and nothing else changes" (PlanRun.choose dag (rewritten [] (Just p) dag) p === PlanRun.choose dag (rewritten [] (Just (plan sel.selExcluded)) dag) (plan sel.selExcluded))
                    ]

batchedIsPresent :: Assertion
batchedIsPresent = do
    let dag = foldOf packages
        computed = rewritten [Debian.batchPackages silent] Nothing dag
        batches = Map.keys (Rewrite.computedMembers computed)
        warned refs = PlanRun.excludedAbsent dag computed (excluding refs)
    assertBool "there is a batch" (not (null batches))
    assertEqual "the package" [] (warned [pkgRef "curl"])
    assertEqual "the batch" [] (warned batches)
    assertEqual "a package that is not there, with the patterns" 2 (length (PlanRun.excludedAbsent dag computed (excluding [pkgRef "emacs"]){Query.planExcludedPatterns = ["/root/deb"]}))

-------------------------------------------------------------------------------
-- The command line

data Ran = Ran
    { code :: ExitCode
    , out :: LByteString.ByteString
    , err :: String
    }

-- | A directory with the fixture run in it.
type Fixture = [String] -> LByteString.ByteString -> IO Ran

withFixture :: (FilePath -> Fixture -> Assertion) -> Assertion
withFixture k = do
    found <- findExecutable "salmon-ops-plan-fixture"
    case found of
        Nothing -> hPutStrLn stderr "SKIPPED: `salmon-ops-plan-fixture` not on PATH (cabal test puts it there)"
        Just bin -> withTempDir $ \dir -> k dir $ \args input -> do
            (c, o, e) <- ProcessBytes.readCreateProcessWithExitCode (proc bin args){Process.cwd = Just dir} input
            pure (Ran c o (Text.unpack (Text.decodeUtf8 (LByteString.toStrict e))))

-- | A directive: each node with what it needs and its marks.
graphJson :: [(Text, [Text], [Text])] -> LByteString.ByteString
graphJson ns =
    encode (Aeson.object ["nodes" Aeson..= [Aeson.object ["name" Aeson..= n, "needs" Aeson..= d, "marks" Aeson..= m] | (n, d, m) <- ns]])

-- | @app@ over @conf@ and @data@, both over @dir@.
diamond :: LByteString.ByteString
diamond = graphJson [("app", ["conf", "data"], []), ("conf", ["dir"], []), ("data", ["dir"], []), ("dir", [], [])]

ok :: String -> Ran -> Assertion
ok what r = assertEqual (what <> ": " <> LC8.unpack r.out <> r.err) ExitSuccess r.code

refused :: String -> Ran -> Assertion
refused what r = assertEqual (what <> ": " <> LC8.unpack r.out <> r.err) (ExitFailure 1) r.code

says :: Ran -> String -> Assertion
says r text = assertBool ("stderr has " <> show text <> ": " <> r.err) (text `isInfixOf` r.err)

saysNot :: Ran -> String -> Assertion
saysNot r text = assertBool ("stderr has no " <> show text <> ": " <> r.err) (not (text `isInfixOf` r.err))

-- | What was applied so far, in order.
appliedIn :: FilePath -> IO [String]
appliedIn dir = do
    there <- doesFileExist (dir </> "applied.log")
    if there then lines <$> readFile (dir </> "applied.log") else pure []

planTo :: FilePath -> Fixture -> [String] -> LByteString.ByteString -> IO ()
planTo dir run args directive = do
    r <- run (["query", "plan"] <> args) directive
    ok "query plan" r
    LByteString.writeFile (dir </> "plan.json") r.out

runPlan :: Fixture -> [String] -> LByteString.ByteString -> IO Ran
runPlan run more = run (["run", "up", "--plan", "plan.json"] <> more)

cliOneNode :: Assertion
cliOneNode = withFixture $ \dir run -> do
    planTo dir run ["--only", "/app/conf"] diamond
    r <- runPlan run [] diamond
    ok "run up --plan" r
    appliedIn dir >>= assertEqual "applied" ["conf"]
    assertEqual "the three others are skipped" 3 (length [l | l <- LC8.lines r.out, "skip " `LC8.isPrefixOf` l])
    r `says` "this plan names what to run: 1 of 4 nodes"
    r `says` "says it is not in place: there is no dir"
    r `saysNot` "there is no data"

cliSubtree :: Assertion
cliSubtree = withFixture $ \dir run -> do
    planTo dir run ["--only", "/app/conf/**"] diamond
    r <- runPlan run [] diamond
    ok "run up --plan" r
    appliedIn dir >>= assertEqual "applied, dependencies first" ["dir", "conf"]
    r `saysNot` "not in place"

-- | @app@ needs @conf@ needs @dir@, and only the ends are selected.
cliThroughOutside :: Assertion
cliThroughOutside = do
    let chain marks = graphJson [("app", ["conf"], []), ("conf", ["dir"], []), ("dir", [], marks)]
        ends = ["--only", "/app", "--only", "/app/conf/dir"]
    withFixture $ \dir run -> do
        planTo dir run ends (chain [])
        runPlan run [] (chain []) >>= ok "run up --plan"
        appliedIn dir >>= assertEqual "in order" ["dir", "app"]
    withFixture $ \dir run -> do
        planTo dir run ends (chain ["fails"])
        runPlan run [] (chain ["fails"]) >>= refused "dir fails"
        appliedIn dir >>= assertEqual "app is not run over it" []

cliExcludedNotAsked :: Assertion
cliExcludedNotAsked = withFixture $ \dir run -> do
    planTo dir run ["--only", "/app/**", "--exclude", "/app/conf/dir"] diamond
    r <- runPlan run [] diamond
    ok "run up --plan" r
    appliedIn dir >>= assertEqual "applied" ["app", "conf", "data"] . sort
    r `saysNot` "there is no dir"

cliEverything :: Assertion
cliEverything = do
    let directive = graphJson [("app", ["conf", "data"], ["disruptive"]), ("conf", ["dir"], ["batch"]), ("data", ["dir"], ["batch"]), ("dir", [], ["unchecked"])]
    withFixture $ \plainDir plain -> withFixture $ \dir run -> do
        p <- plain ["run", "up"] directive
        ok "run up" p
        planTo dir run ["--only", "/**"] directive
        r <- runPlan run [] directive
        ok "run up --plan" r
        assertEqual "the same reports" p.out r.out
        a <- appliedIn plainDir
        b <- appliedIn dir
        assertEqual "the same nodes, in the same order" a b
        assertEqual "all of them" 4 (length b)

cliBadSelections :: Assertion
cliBadSelections = withFixture $ \dir run -> do
    let bad args why = do
            r <- run (["query", "plan"] <> args) diamond
            refused (unwords args) r
            assertEqual (unwords args <> ": nothing on standard output") "" r.out
            r `says` why
    bad ["--only", "/app/cnof"] "--only /app/cnof matches no node"
    bad ["--only", "/app/conf", "--only", "/nope"] "--only /nope matches no node"
    bad ["--only", "/app/**", "--exclude", "/nope"] "--exclude /nope matches no node"
    bad ["--exclude", "/nope", "--only", "/app/**"] "--exclude /nope matches no node"
    bad ["--only", "#"] "a ref is missing after the #"
    bad ["--only", ""] "matches no node"
    bad ["--only", "/app", "--exclude", "/**"] "nothing is left to run"
    bad ["--only", "/app", "--select", "/app"] "--only and --select do not go together"
    -- what a shell leaves of `query plan ... > plan.json` that failed
    LByteString.writeFile (dir </> "plan.json") ""
    runPlan run [] diamond >>= refused "an empty plan file"
    appliedIn dir >>= assertEqual "nothing applied" []

cliOldPlan :: Assertion
cliOldPlan = withFixture $ \dir run -> do
    planTo dir run ["--exclude", "/app/conf/**"] diamond
    bytes <- LByteString.readFile (dir </> "plan.json")
    let excluded = map (mkRef "plan-fixture") ["conf", "dir" :: Text]
    assertEqual "the bytes" (encode (OldPlan (Query.digestBytes diamond) (sort excluded) ["/app/conf/**"] Nothing)) bytes
    r <- runPlan run [] diamond
    ok "run up --plan" r
    appliedIn dir >>= assertEqual "applied" ["data", "app"]
    assertEqual "nothing said" "" r.err

cliSelectNotRead :: Assertion
cliSelectNotRead = withFixture $ \_ run -> do
    r <- run ["query", "plan", "--select", "/app/conf"] diamond
    ok "query plan --select" r
    assertEqual "the plan it always wrote" (encode (OldPlan (Query.digestBytes diamond) [] [] Nothing)) r.out
    r `says` "query plan does not read --select"

-- | The directive a plan was made for, changed: @extra@ is new.
larger :: LByteString.ByteString
larger = graphJson [("app", ["conf", "data", "extra"], []), ("conf", ["dir"], []), ("data", ["dir"], []), ("dir", [], []), ("extra", [], [])]

cliStale :: Assertion
cliStale = withFixture $ \dir run -> do
    planTo dir run ["--only", "/app/conf/**"] diamond
    runPlan run [] larger >>= refused "another directive"
    appliedIn dir >>= assertEqual "nothing applied" []
    runPlan run ["--force-stale-plan"] larger >>= ok "forced"
    appliedIn dir >>= assertEqual "the roots alone, not the new node" ["dir", "conf"]

cliRootGone :: Assertion
cliRootGone = withFixture $ \dir run -> do
    planTo dir run ["--only", "/app/extra", "--only", "/app/conf"] larger
    runPlan run [] diamond >>= refused "not forced"
    r <- runPlan run ["--force-stale-plan"] diamond
    refused "forced" r
    r `says` "refusing to run: this plan names a node that doesn't exist in this graph: #"
    r `says` "/app/extra"
    appliedIn dir >>= assertEqual "nothing applied" []

cliExcludedGone :: Assertion
cliExcludedGone = withFixture $ \dir run -> do
    planTo dir run ["--exclude", "/app/extra", "--exclude", "/app/data"] larger
    same <- runPlan run [] larger
    ok "the graph it was made for" same
    same `saysNot` "doesn't exist"
    r <- runPlan run ["--force-stale-plan"] diamond
    ok "forced on a graph without extra" r
    assertEqual "one warning" 1 (length [l | l <- lines r.err, "this plan excludes a node that doesn't exist in this graph" `isInfixOf` l])

cliBatch :: Assertion
cliBatch = do
    let batched mark = graphJson [("app", ["a", "b", "c"], []), ("a", [], [mark]), ("b", [], [mark]), ("c", [], [mark])]
        two = ["--only", "/app/a", "--only", "/app/c"]
    withFixture $ \dir run -> do
        planTo dir run two (batched "batch")
        r <- runPlan run [] (batched "batch")
        ok "run up --plan" r
        appliedIn dir >>= assertEqual "applied" ["a", "c"] . sort
        assertBool ("by one batch: " <> LC8.unpack r.out) (any (\l -> "done " `LC8.isPrefixOf` l && "batch: creates 2 files" `LC8.isSuffixOf` l) (LC8.lines r.out))
    withFixture $ \dir run -> do
        planTo dir run two (batched "greedy")
        r <- runPlan run [] (batched "greedy")
        refused "a batch with b in it" r
        r `says` "a rewrite made one node of selected and other nodes: batch #"
        appliedIn dir >>= assertEqual "nothing applied" []

cliWindow :: Assertion
cliWindow = withFixture $ \dir run -> do
    now <- getCurrentTime
    let at hours = formatTime defaultTimeLocale "%H:%M" (addUTCTime (hours * 3600) now)
        closed = ["--maintenance-window", at 6 <> "-" <> at 8]
        directive = graphJson [("app", ["db", "web"], []), ("db", [], ["disruptive"]), ("web", [], ["disruptive"])]
    planTo dir run ["--only", "/app/web"] directive
    r <- runPlan run closed directive
    ok "held" r
    appliedIn dir >>= assertEqual "held, so nothing" []
    assertEqual ("only web is mentioned: " <> r.err) ["\"web\""] [last (words l) | l <- lines r.err, "held by maintenance window" `isInfixOf` l]
    runPlan run (closed <> ["--override-window"]) directive >>= ok "overridden"
    appliedIn dir >>= assertEqual "web alone" ["web"]

cliPhase :: Assertion
cliPhase = withFixture $ \dir run -> do
    let directive = graphJson [("app", ["image", "other", "push"], []), ("image", [], ["build"]), ("other", [], ["build"]), ("push", [], ["deploy"])]
    planTo dir run ["--only", "/app/push"] directive
    r <- runPlan run ["--phase", "build"] directive
    refused "no build node selected" r
    r `says` "refusing --phase build: the plan names no node of the build phase"
    planTo dir run ["--only", "/app/push", "--only", "/app/image"] directive
    runPlan run ["--phase", "build"] directive >>= ok "one of each"
    appliedIn dir >>= assertEqual "the build node" ["image"]
    whole <- runPlan run [] directive
    ok "both phases" whole
    appliedIn dir >>= assertEqual "then the other" ["image", "push"]
    whole `says` "says it is not in place: there is no other"

cliGuarded :: Assertion
cliGuarded = withFixture $ \dir run -> do
    let directive = graphJson [("app", ["upgrade"], []), ("upgrade", [], ["guarded"])]
    planTo dir run ["--only", "/app/**"] directive
    runPlan run [] directive >>= refused "its precondition is not met"
    appliedIn dir >>= assertEqual "neither it nor what stands on it" []
    writeFile (dir </> "go") ""
    runPlan run [] directive >>= ok "met"
    appliedIn dir >>= assertEqual "both" ["upgrade", "app"]

cliJson :: Assertion
cliJson = withFixture $ \dir run -> do
    planTo dir run ["--only", "/app/conf"] diamond
    r <- runPlan run ["--json"] diamond
    ok "run up --json" r
    let decoded = [Aeson.decode l :: Maybe Aeson.Value | l <- LC8.lines r.out]
    assertBool "some reports" (not (null decoded))
    unless (all (/= Nothing) decoded) $ assertFailure (LC8.unpack r.out)
    r `says` "there is no dir"

cliEmbedded :: Assertion
cliEmbedded = withFixture $ \dir run -> do
    planTo dir run ["--only", "/app/conf", "--embed-directive"] diamond
    r <- run ["query", "extract-directive", "plan.json"] ""
    ok "extract-directive" r
    assertEqual "the directive" diamond r.out
