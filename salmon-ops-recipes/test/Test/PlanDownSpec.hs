{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}

{- | @run down --plan@ ("Salmon.Actions.PlanRun", the part about going down).
What a plan means for a teardown is in @specs\/advance-querying.md@, "Going
down"; the two things that matter most are that nothing the plan does not
select is ever taken down, and that nothing is taken away from under a node
that stays.

Layer 0: properties over "Test.GraphFixture" graphs, driving the functions the
command line uses and the real 'UpDown.downDag'. Layer 1:
@salmon-ops-plan-fixture@, a real binary, over graphs written in its
directive.
-}
module Test.PlanDownSpec (tests) where

import Control.Monad (forM_, when)
import Control.Monad.Identity (runIdentity)
import Data.Aeson (eitherDecode)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.ByteString.Lazy.Char8 as LC8
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (elemIndex, isInfixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Test.QuickCheck (Gen, Property, Testable, choose, conjoin, counterexample, cover, elements, forAll, frequency, ioProperty, sublistOf, withMaxSuccess, (===), (==>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.PlanRun as PlanRun
import qualified Salmon.Actions.Query as Query
import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension (Extension (..), Op, nodeps, op, opAct)
import qualified Salmon.Builtin.Nodes.Debian.Package as Debian
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Dag (Dag)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Eval (expand)
import Salmon.Op.Ref (Ref, mkRef, shortRef, unRef)
import Salmon.Op.Rewrite (Phase (..), Rewrite)
import qualified Salmon.Op.Rewrite as Rewrite
import Salmon.Op.Status (Direction (..))
import Salmon.Reporter (silent)

import Test.GraphFixture (Shape (..), generate, nodeRef)
import Test.Harness (capture)
import Test.PlanOnlySpec hiding (tests)

tests :: TestTree
tests =
    testGroup
        "run down --plan"
        [ testGroup
            "Layer 0: taking part of a graph down"
            [ testProperty "nothing that is not selected is ever taken down" prop_onlySelected
            , testProperty "a node goes only after all that stands on it went" prop_nothingPulledFromUnder
            , testProperty "with nothing in the way: every selected node that no other node stands on, once" prop_allThatCan
            , testProperty "the verdict is whether all selected nodes went, and the last lines name those that did not" prop_verdictAndLines
            , testProperty "each node is reported: left alone is skip, held is blocked" prop_reports
            , testProperty "everything selected: the reports of a plain teardown" prop_everythingIsPlain
            , testProperty "naming nodes is the same as excluding all the others" prop_sameAsExcludingTheRest
            , testProperty "nodes the plan has never heard of stay, and hold what they stand on" prop_newNodesLeftAlone
            , testProperty "no check is asked" prop_noCheckAsked
            ]
        , testGroup
            "Layer 0: refusals"
            [ testProperty "a root that is gone, naming it" prop_rootGone
            , testProperty "an excluded node that is gone, naming it" prop_excludedGone
            , testCase "a plan that leaves nothing out" nothingLeftOut
            , testCase "a batch of selected and other nodes, for both kinds of plan" mixedBatchRefused
            , testProperty "the patterns that match nothing are found" prop_idlePatterns
            ]
        , testGroup
            "Layer 0: an outdated plan"
            [ testProperty "one made with --exclude never takes a node down, forced or not" prop_staleExcludeTakesNothing
            , testProperty "its refusal names both digests and says what to do" prop_staleExcludeSays
            , testProperty "everything else is answered as before: any fresh plan, --only, all of run up" prop_followedAsBefore
            ]
        , testGroup
            "Layer 0: rewrites"
            [ testProperty "a rewrite that batches takes down no node that stays, nor one under it" prop_batches
            , testProperty "one that does not heed the plan is refused, or does no harm" prop_greedyBatches
            , testProperty "an edge that a rewrite drops still protects" prop_droppedEdges
            , testProperty "an edge that a rewrite adds protects too" prop_addedEdge
            , testCase "a removal of packages has the ones that go only" removalBatch
            ]
        , testGroup
            "Layer 1: the command line (salmon-ops-plan-fixture)"
            [ testCase "without a plan: the reports, the order and the exit code it always had" cliPlain
            , testCase "without a plan, a failure: likewise" cliPlainFailure
            , testCase "--only: a node and what stands on it" cliOnly
            , testCase "--only on a node that others stand on: nothing goes, and it says why" cliHeld
            , testCase "--exclude: the node stays, and so does what it shares with the others" cliExclude
            , testCase "a selected node whose teardown fails: what it stands on stays" cliFailure
            , testCase "a stale plan: refused, nothing taken down" cliStale
            , testCase "--force-stale-plan with --only: the digest is not looked at, all the rest is" cliForced
            , testCase "a stale plan made with --exclude: refused, also when forced or in an older file" cliForcedExclude
            , testProperty "whatever the graph, what is excluded and what changed: likewise" prop_cliStaleExclude
            , testCase "a fresh plan made with --exclude: --force-stale-plan changes nothing" cliForcedFresh
            , testCase "--force-stale-plan without a plan is refused" cliForceAlone
            , testCase "a root or an excluded node that is gone: refused, also when forced" cliGone
            , testCase "a plan that leaves nothing out, or not what it was told to: refused" cliIdlePlans
            , testCase "a plan file that is missing, empty or something else: refused" cliBadFiles
            , testCase "a batch: the nodes that go only; one that takes others too is refused" cliBatch
            , testCase "one plan, both ways" cliBothWays
            , testCase "--json keeps standard output for the reports, also when forced" cliJson
            ]
        ]

-------------------------------------------------------------------------------
-- Graphs and passes

data Pass = Pass
    { taken :: [Ref]
    , asked :: [Ref]
    , reports :: [(Text, Ref)]
    , said :: [Text]
    , converged :: Bool
    }
    deriving (Show)

{- | What the command line does ('Salmon.Builtin.CommandLine'), without it: a
teardown of the graph with these rewrites, 'Left' when refused. 'Nothing' is
a plain @run down@. The first set is the nodes whose @down@ throws.
-}
downWith :: [Rewrite Extension] -> Set Ref -> Maybe Query.Plan -> Op -> IO (Either [Text] Pass)
downWith rewrites failing plan graph = do
    takenRef <- newIORef []
    askedRef <- newIORef []
    saidRef <- newIORef []
    (reporter, readBack) <- capture
    dag <- UpDown.expandDag silent (pure . runIdentity) (fmap (fmap (watch takenRef askedRef)) graph)
    let stays = maybe Set.empty (PlanRun.leftStanding dag) plan
        computed = Rewrite.rewrite rewrites (Phase stays stays) dag
        finish ok' = Pass <$> readRev takenRef <*> readRev askedRef <*> (mapMaybe outcome <$> readBack) <*> readRev saidRef <*> pure ok'
    case traverse (PlanRun.chooseDown dag computed) plan of
        Left whys -> pure (Left whys)
        Right Nothing -> Right <$> (finish =<< UpDown.downDag UpDown.alwaysRequired reporter (Rewrite.computedDag computed))
        Right (Just teardown) -> Right <$> (finish =<< PlanRun.tearDown reporter (\t -> modifyIORef' saidRef (t :)) computed teardown)
  where
    readRev ref = reverse <$> readIORef ref
    watch takenRef askedRef x =
        x
            { down = do
                when (Set.member x.ref failing) $ ioError (userError "told to stay")
                modifyIORef' takenRef (x.ref :)
            , check = modifyIORef' askedRef (x.ref :) >> pure Success
            }
    outcome :: UpDown.Report Extension -> Maybe (Text, Ref)
    outcome rep = case rep of
        UpDown.Skip act -> Just ("skip", act.extension.ref)
        UpDown.Eval act -> Just ("eval", act.extension.ref)
        UpDown.Done act -> Just ("done", act.extension.ref)
        UpDown.Failed act _ -> Just ("failed", act.extension.ref)
        UpDown.Blocked act -> Just ("blocked", act.extension.ref)
        _ -> Nothing

passed :: Either [Text] Pass -> IO Pass
passed = either (\whys -> assertFailure ("refused: " <> show whys)) pure

-- | Every node that stands on this one, directly or not.
aboveIn :: Dag Extension -> Ref -> Set Ref
aboveIn dag r = Set.fromList [a | a <- Dag.dagOrder dag, Set.member r (belowIn dag a)]

-- | A graph, a plan of either kind, what it selects, and what fails.
data Situation = Situation
    { sitSelection :: Selection
    , sitPlan :: Query.Plan
    , sitSelected :: Set Ref
    , sitFailing :: Set Ref
    }
    deriving (Show)

genSituation :: Gen Situation
genSituation = do
    sel <- genSelection
    let refs = Map.keysSet (Dag.dagNodes (foldOf (graphOf sel.selCase)))
        roots = Set.fromList sel.selRoots
    failing <- frequency [(1, pure []), (2, sublistOf (Set.toList refs))]
    (plan, selected) <-
        elements
            [ (only sel.selRoots sel.selExcluded, roots)
            , (excluding sel.selRoots, refs `Set.difference` roots)
            ]
    pure (Situation sel plan selected (Set.fromList failing))

onSituation :: (Testable p) => (Situation -> Op -> Dag Extension -> IO p) -> Property
onSituation prop = forAll genSituation $ \s ->
    let graph = graphOf s.sitSelection.selCase
     in ioProperty (prop s graph (foldOf graph))

-- | The selected nodes that a node which is not selected stands on.
heldIn :: Dag Extension -> Set Ref -> Set Ref
heldIn dag selected = Set.filter (\r -> not (aboveIn dag r `Set.isSubsetOf` selected)) selected

-- | That nothing went that had to stay: the promise, for any rewrite.
harmless :: Dag Extension -> Set Ref -> Pass -> Property
harmless dag selected p =
    conjoin
        [ counterexample "taken down, and not selected" (filter (`Set.notMember` selected) p.taken === [])
        , counterexample "taken down from under a node that is not selected" (filter (`Set.member` heldIn dag selected) p.taken === [])
        ]

-------------------------------------------------------------------------------
-- Taking part of a graph down

prop_onlySelected :: Property
prop_onlySelected = onSituation $ \s graph dag -> do
    p <- passed =<< downWith [] s.sitFailing (Just s.sitPlan) graph
    pure $
        cover 20 (not (null p.taken)) "something goes" $
            cover 20 (not (Set.null (heldIn dag s.sitSelected))) "something is held" $
                filter (`Set.notMember` s.sitSelected) p.taken === []

prop_nothingPulledFromUnder :: Property
prop_nothingPulledFromUnder = onSituation $ \s graph dag -> do
    p <- passed =<< downWith [] s.sitFailing (Just s.sitPlan) graph
    let early = [(r, a) | r <- p.taken, a <- Set.toList (aboveIn dag r), maybe True (\i -> Just i > elemIndex r p.taken) (elemIndex a p.taken)]
    pure (cover 10 (length p.taken > 1) "several go" (early === []))

prop_allThatCan :: Property
prop_allThatCan = onSituation $ \s graph dag -> do
    p <- passed =<< downWith [] Set.empty (Just s.sitPlan) graph
    let held = heldIn dag s.sitSelected
    pure (conjoin [sort p.taken === Set.toList (s.sitSelected `Set.difference` held), p.converged === Set.null held])

prop_verdictAndLines :: Property
prop_verdictAndLines = onSituation $ \s graph dag -> do
    p <- passed =<< downWith [] s.sitFailing (Just s.sitPlan) graph
    let stayed = s.sitSelected `Set.difference` Set.fromList p.taken
        alone = Set.size (Map.keysSet (Dag.dagNodes dag) `Set.difference` s.sitSelected)
        lineOf r = [l | l <- p.said, ("#" <> shortRef r <> ": ") `Text.isInfixOf` l, "  " `Text.isPrefixOf` l]
        failed = [r | ("failed", r) <- p.reports]
    pure . counterexample (show p.said) . conjoin $
        [ p.converged === Set.null stayed
        , counterexample "one line each" ([length (lineOf r) | r <- Set.toList stayed] === [1 | _ <- Set.toList stayed])
        , counterexample "the failures say so" (filter (not . any ("its teardown failed" `Text.isInfixOf`) . lineOf) failed === [])
        , counterexample "and nothing more" (length p.said === Set.size stayed + (if Set.null stayed then 0 else 1) + (if alone > 0 then 1 else 0))
        ]

prop_reports :: Property
prop_reports = onSituation $ \s graph dag -> do
    p <- passed =<< downWith [] s.sitFailing (Just s.sitPlan) graph
    let ofKind k = Set.fromList [r | (k', r) <- p.reports, k' == k]
        refs = Map.keysSet (Dag.dagNodes dag)
    pure . conjoin $
        [ counterexample "skip" (ofKind "skip" === refs `Set.difference` s.sitSelected)
        , counterexample "held" (Set.toList (heldIn dag s.sitSelected `Set.difference` ofKind "blocked") === [])
        , counterexample "one end each" (sort [r | (k, r) <- p.reports, k /= "eval"] === Set.toList refs)
        ]

prop_everythingIsPlain :: Property
prop_everythingIsPlain = onSituation $ \s graph dag -> do
    p <- passed =<< downWith [] s.sitFailing (Just (only (Dag.dagOrder dag) [])) graph
    q <- passed =<< downWith [] s.sitFailing Nothing graph
    pure (conjoin [p.reports === q.reports, p.taken === q.taken, p.converged === q.converged])

prop_sameAsExcludingTheRest :: Property
prop_sameAsExcludingTheRest = onSituation $ \s graph dag -> do
    let roots = s.sitSelection.selRoots
        others = filter (`notElem` roots) (Dag.dagOrder dag)
    p <- downWith [] s.sitFailing (Just (only roots [])) graph
    q <- downWith [] s.sitFailing (Just (excluding others)) graph
    pure $ case (p, q) of
        (Right a, Left _) | null others -> counterexample "all of them" (Set.fromList a.taken === Set.fromList [r | ("done", r) <- a.reports])
        (Right a, Right b) -> conjoin [a.reports === b.reports, a.taken === b.taken, a.said === b.said, a.converged === b.converged]
        _ -> counterexample (show (p, q)) False

-- | The plan is made on a graph, and used on a larger one that has all its
-- nodes under the same names.
prop_newNodesLeftAlone :: Property
prop_newNodesLeftAlone =
    forAll (elements [Chain, Fan, Tree 2, Layered 3 2]) $ \shape ->
        forAll ((,) <$> choose (1, 15) <*> choose (1, 10)) $ \(n, more) ->
            -- the nodes that are there: a layered graph rounds its size down
            forAll (sublistOf (Dag.dagOrder (foldOf (generate shape n 0)))) $ \roots ->
                not (null roots) ==> ioProperty $ do
                    let large = generate shape (n + more) 0
                        selected = Set.fromList roots
                    p <- passed =<< downWith [] Set.empty (Just (only roots [])) large
                    pure (sort p.taken === Set.toList (selected `Set.difference` heldIn (foldOf large) selected))

prop_noCheckAsked :: Property
prop_noCheckAsked = onSituation $ \s graph _ -> do
    p <- passed =<< downWith [] s.sitFailing (Just s.sitPlan) graph
    pure (p.asked === [])

-------------------------------------------------------------------------------
-- Refusals

namesAlone :: Ref -> Either [Text] Pass -> Property
namesAlone r answer = case answer of
    Right p -> counterexample ("ran: " <> show p.taken) False
    Left whys -> counterexample (show whys) (length whys == 1 && all (unRef r `Text.isInfixOf`) whys)

prop_rootGone :: Property
prop_rootGone = onSituation $ \s graph _ ->
    namesAlone (nodeRef 1000) <$> downWith [] Set.empty (Just (only (s.sitSelection.selRoots <> [nodeRef 1000]) [])) graph

prop_excludedGone :: Property
prop_excludedGone = onSituation $ \s graph _ ->
    namesAlone (nodeRef 1000) <$> downWith [] Set.empty (Just (excluding (nodeRef 1000 : s.sitSelection.selRoots))) graph

nothingLeftOut :: Assertion
nothingLeftOut = do
    r <- downWith [] Set.empty (Just (excluding [])) (generate Chain 3 0)
    case r of
        Left [why] -> assertBool (show why) ("leaves nothing out" `Text.isInfixOf` why)
        other -> assertFailure (show other)

mixedBatchRefused :: Assertion
mixedBatchRefused = do
    let names = ["curl", "git", "vim"]
        greedily = batching False (map pkgRef names)
    forM_ [only [mkRef "root" (), pkgRef "curl"] [], excluding [pkgRef "git"]] $ \plan -> do
        r <- downWith [greedily] Set.empty (Just plan) packages
        case r of
            Left whys -> assertBool (show whys) (any ("a rewrite made one node" `Text.isPrefixOf`) whys)
            Right p -> assertFailure ("not refused: " <> show p)
    whole <- passed =<< downWith [greedily] Set.empty (Just (only (mkRef "root" () : map pkgRef names) [])) packages
    assertBool "all of its members are selected" whole.converged

prop_idlePatterns :: Property
prop_idlePatterns = onSituation $ \_ graph dag -> do
    let computed = Rewrite.rewrite [] (Rewrite.wholeGraph dag) dag
        good = ["/n0", "/**", "#" <> unRef (nodeRef 0)]
        bad = ["/not/there", "", "#" <> unRef (nodeRef 1000)]
    pure (Query.idlePatterns (runIdentity (expand graph)) computed (good <> bad) === bad)

-------------------------------------------------------------------------------
-- An outdated plan

-- | A plan with exclusions, made on one graph and used on another. The refs
-- are numbered alike in all graphs, so many of the excluded nodes are in both.
data Outdated = Outdated
    { outPlan :: Query.Plan
    , outGraph :: Selection
    , outForced :: Bool
    }
    deriving (Show)

genOutdated :: Gen Outdated
genOutdated = do
    made <- genSelection
    now <- genSelection
    let refs = Dag.dagOrder (foldOf (graphOf made.selCase))
    excluded <- frequency [(2, (: []) <$> elements refs), (1, pure made.selRoots)]
    let others = filter (`notElem` excluded) refs
        withRoots = [only others excluded | not (null others)]
    plan <- frequency ((3, pure (excluding excluded)) : [(1, pure p) | p <- withRoots])
    Outdated plan{Query.planDirectiveDigest = "made for " <> digestOf made} now <$> elements [True, True, False]

digestOf :: Selection -> Text
digestOf = Query.digestBytes . LC8.pack . show . (.selCase)

prop_staleExcludeTakesNothing :: Property
prop_staleExcludeTakesNothing = forAll genOutdated $ \o -> ioProperty $ do
    let graph = graphOf o.outGraph.selCase
        run = downWith [] Set.empty (Just o.outPlan) graph
    p <- either (pure . Left . pure) (const run) (PlanRun.followable TurnDown o.outForced (digestOf o.outGraph) o.outPlan)
    unchecked <- run
    pure
        . cover 15 (o.outForced && either (const False) (not . null . (.taken)) unchecked) "forced, and nothing else would stop it"
        $ counterexample (show p) (either (const True) (null . (.taken)) p)

prop_staleExcludeSays :: Property
prop_staleExcludeSays = forAll genOutdated $ \o ->
    case PlanRun.followable TurnDown o.outForced (digestOf o.outGraph) o.outPlan of
        Right w -> counterexample ("followed: " <> show w) False
        Left why ->
            counterexample (show why) . conjoin $
                [t `Text.isInfixOf` why | t <- ["refusing to run stale plan", o.outPlan.planDirectiveDigest, digestOf o.outGraph, "--exclude", "Make the plan again"]]

prop_followedAsBefore :: Property
prop_followedAsBefore =
    forAll (frequency [(1, fromOld <$> genOldPlan), (1, genOnlyPlan), (4, (\p -> p{Query.planExcludedRefs = [], Query.planExcludedPatterns = []}) <$> genOnlyPlan)]) $ \plan ->
        forAll ((,,) <$> elements [TurnUp, TurnDown] <*> elements [True, False] <*> elements [plan.planDirectiveDigest, "another"]) $ \(direction, forced, actual) ->
            let excludes = null plan.planOnly || not (null plan.planExcludedRefs && null plan.planExcludedPatterns)
                refusedNow = direction == TurnDown && excludes && actual /= plan.planDirectiveDigest
             in cover 5 (direction == TurnDown && not excludes && forced && actual /= plan.planDirectiveDigest) "--only, outdated, forced" $
                    not refusedNow ==> PlanRun.followable direction forced actual plan === before forced actual plan
  where
    -- what the command line did for both directions, to the letter
    before :: Bool -> Text -> Query.Plan -> Either Text (Maybe Text)
    before forced actual plan
        | actual == plan.planDirectiveDigest = Right Nothing
        | forced = Right (Just ("warning: plan digest mismatch (plan expects " <> plan.planDirectiveDigest <> ", this directive hashes to " <> actual <> "); proceeding due to --force-stale-plan"))
        | otherwise = Left ("refusing to run stale plan: plan expects digest " <> plan.planDirectiveDigest <> ", but this directive hashes to " <> actual)

-------------------------------------------------------------------------------
-- Rewrites

-- | Collects these nodes into one that takes them all down; the first
-- argument is whether it heeds what a pass leaves alone.
batching :: Bool -> [Ref] -> Rewrite Extension
batching heeds picked phase computed = case opAct batch of
    Just act | not (null members) -> Rewrite.introduce act (Set.fromList (map fst members)) computed
    _ -> computed
  where
    members = [(r, act) | r <- picked, not heeds || Set.notMember r phase.phaseIgnored, Just act <- [Dag.representativeOf (Rewrite.computedDag computed) r]]
    batch :: Op
    batch = op "batch" nodeps $ \x -> x{ref = mkRef "batch" (), down = mapM_ (\(_, act) -> act.extension.down) members}

onBatch :: Bool -> (Dag Extension -> Situation -> Either [Text] Pass -> Property) -> Property
onBatch heeds k = forAll genSituation $ \s ->
    let graph = graphOf s.sitSelection.selCase
        dag = foldOf graph
     in forAll (sublistOf (Dag.dagOrder dag)) $ \picked ->
            ioProperty (k dag s <$> downWith [batching heeds picked] s.sitFailing (Just s.sitPlan) graph)

prop_batches :: Property
prop_batches = onBatch True $ \dag s answer -> case answer of
    Left whys -> counterexample ("refused: " <> show whys) False
    Right p -> cover 10 (not (null p.taken)) "something goes" (harmless dag s.sitSelected p)

prop_greedyBatches :: Property
prop_greedyBatches = onBatch False $ \dag s answer ->
    cover 10 (either (const True) (const False) answer) "refused" $
        cover 10 (either (const False) (const True) answer) "followed" $
            either (const (counterexample "" True)) (harmless dag s.sitSelected) answer

prop_droppedEdges :: Property
prop_droppedEdges = onSituation $ \s graph dag -> do
    let dropping _ computed =
            let d = Rewrite.computedDag computed
             in computed{Rewrite.computedDag = d{Dag.dagDependencies = [] <$ Dag.dagDependencies d, Dag.dagDependants = [] <$ Dag.dagDependants d}}
    p <- passed =<< downWith [dropping] Set.empty (Just s.sitPlan) graph
    pure (conjoin [harmless dag s.sitSelected p, p.converged === Set.null (heldIn dag s.sitSelected)])

-- | A node that is left alone is made to stand on a selected leaf.
prop_addedEdge :: Property
prop_addedEdge = onSituation $ \s graph dag -> do
    let alone = filter (`Set.notMember` s.sitSelected) (Dag.dagOrder dag)
        ends = filter (`Set.member` s.sitSelected) (Dag.leaves dag)
        edge = (,) <$> take 1 ends <*> take 1 alone
        adding _ computed = computed{Rewrite.computedDag = foldr Dag.addEdge (Rewrite.computedDag computed) edge}
    p <- passed =<< downWith [adding] Set.empty (Just s.sitPlan) graph
    pure (cover 15 (not (null edge)) "an edge" (filter (`elem` map fst edge) p.taken === []))

removable :: Op
removable = Debian.packagesRemovedOnDown packages

removalBatch :: Assertion
removalBatch = do
    let plan = excluding [pkgRef "git"]
    dag <- UpDown.expandDag silent (pure . runIdentity) removable
    let stays = PlanRun.leftStanding dag plan
        computed = Rewrite.rewrite [Debian.batchPackages silent] (Phase stays stays) dag
    assertEqual "one batch, of the two others" [Set.fromList (map pkgRef ["curl", "vim"])] (Map.elems (Rewrite.computedMembers computed))
    case PlanRun.chooseDown dag computed plan of
        Right t -> do
            assertBool "the batch and the root go" (Set.fromList (mkRef "root" () : Map.keys (Rewrite.computedMembers computed)) `Set.isSubsetOf` t.downGoes)
            assertEqual "nothing that git stands on does" Set.empty (Set.intersection t.downGoes (belowIn (Rewrite.computedDag computed) (pkgRef "git")))
            assertEqual "git is left alone" (Set.singleton (pkgRef "git")) t.downAlone
        other -> assertFailure (show other)

-------------------------------------------------------------------------------
-- The command line

-- | What was taken down so far, in order.
removedIn :: FilePath -> IO [String]
removedIn dir = do
    there <- doesFileExist (dir </> "removed.log")
    if there then lines <$> readFile (dir </> "removed.log") else pure []

-- | Which of these files are there.
standingIn :: FilePath -> [String] -> IO [String]
standingIn dir names = map snd . filter fst <$> mapM (\n -> (\t -> (t, n)) <$> doesFileExist (dir </> n)) names

-- | A fixture with this directive already up.
withUp :: LByteString.ByteString -> (FilePath -> Fixture -> Assertion) -> Assertion
withUp directive k = withFixture $ \dir run -> do
    run ["run", "up"] directive >>= ok "run up"
    k dir run

downPlan :: Fixture -> [String] -> LByteString.ByteString -> IO Ran
downPlan run more = run (["run", "down", "--plan", "plan.json"] <> more)

-- | The lines of 'Salmon.Reporter.UpDownText' for these reports.
reportLines :: [(String, Text)] -> LByteString.ByteString
reportLines rs = LC8.unlines [LC8.pack (take 8 (k <> repeat ' ') <> "#" <> Text.unpack (shortRef (fixtureRef n) <> " " <> n <> ": creates " <> n)) | (k, n) <- rs]

fixtureRef :: Text -> Ref
fixtureRef = mkRef "plan-fixture"

nodeIs :: Text -> String
nodeIs n = Text.unpack (n <> " #" <> shortRef (fixtureRef n))

cliPlain :: Assertion
cliPlain = withUp diamond $ \dir run -> do
    r <- run ["run", "down"] diamond
    ok "run down" r
    assertEqual "standard output" (reportLines (concat [[("eval", n), ("done", n)] | n <- ["app", "conf", "data", "dir"]])) r.out
    assertEqual "standard error" "" r.err
    removedIn dir >>= assertEqual "all of it" ["app", "conf", "data", "dir"]

cliPlainFailure :: Assertion
cliPlainFailure = do
    let directive = graphJson [("app", ["conf", "data"], []), ("conf", ["dir"], ["stays"]), ("data", ["dir"], []), ("dir", [], [])]
    withUp directive $ \dir run -> do
        r <- run ["run", "down"] directive
        refused "run down" r
        assertEqual "standard error" "" r.err
        assertEqual "the last report" [reportLines [("blocked", "dir")]] [l <> "\n" | l <- drop 6 (LC8.lines r.out)]
        removedIn dir >>= assertEqual "all but conf and dir" ["app", "data"]

cliOnly :: Assertion
cliOnly = withUp diamond $ \dir run -> do
    planTo dir run ["--only", "/app", "--only", "/app/conf"] diamond
    r <- downPlan run [] diamond
    ok "run down --plan" r
    removedIn dir >>= assertEqual "what stands on it first" ["app", "conf"]
    standingIn dir ["data", "dir"] >>= assertEqual "the others" ["data", "dir"]
    r `says` "run down: this plan takes down 2 of 4 nodes"
    r `says` "run down: 2 node(s) left alone, as the plan says"
    r `saysNot` "still up"

cliHeld :: Assertion
cliHeld = withUp diamond $ \dir run -> do
    planTo dir run ["--only", "/app/conf/**"] diamond
    r <- downPlan run [] diamond
    refused "app stands on conf" r
    removedIn dir >>= assertEqual "nothing" []
    assertEqual "reports" (reportLines [("skip", "app"), ("blocked", "conf"), ("skip", "data"), ("blocked", "dir")]) r.out
    r `says` "run down: 2 node(s) that the plan selects are still up:"
    r `says` (nodeIs "conf" <> ": " <> nodeIs "app" <> " stands on it, and the plan leaves that alone")
    r `says` (nodeIs "dir" <> ": " <> nodeIs "data" <> " stands on it, and the plan leaves that alone")

cliExclude :: Assertion
cliExclude = withUp diamond $ \dir run -> do
    planTo dir run ["--exclude", "/app/data"] diamond
    r <- downPlan run [] diamond
    refused "dir stays" r
    removedIn dir >>= assertEqual "the two others" ["app", "conf"]
    standingIn dir ["app", "conf", "data", "dir"] >>= assertEqual "data, and the directory under it" ["data", "dir"]
    assertEqual "reports" (reportLines [("eval", "app"), ("done", "app"), ("eval", "conf"), ("done", "conf"), ("skip", "data"), ("blocked", "dir")]) r.out
    r `says` (nodeIs "dir" <> ": " <> nodeIs "data" <> " stands on it, and the plan leaves that alone")

cliFailure :: Assertion
cliFailure = do
    let directive = graphJson [("app", ["conf", "data"], []), ("conf", ["dir"], ["stays"]), ("data", ["dir"], []), ("dir", ["disk"], []), ("disk", [], [])]
    withUp directive $ \dir run -> do
        planTo dir run ["--exclude", "/app/conf/dir/disk"] directive
        r <- downPlan run [] directive
        refused "conf fails" r
        removedIn dir >>= assertEqual "neither conf nor what is under it" ["app", "data"]
        r `says` "run down: 2 node(s) that the plan selects are still up:"
        r `says` (nodeIs "conf" <> ": its teardown failed")
        r `says` (nodeIs "dir" <> ": " <> nodeIs "conf" <> " stands on it, and stays")

cliStale :: Assertion
cliStale = forM_ [["--only", "/app/**"], ["--exclude", "/app/conf"]] $ \args ->
    withUp larger $ \dir run -> do
        planTo dir run args diamond
        r <- downPlan run [] larger
        refused "another directive" r
        r `says` "refusing to run stale plan"
        assertEqual "no report" "" r.out
        removedIn dir >>= assertEqual "nothing" []

-- | @top@ is new, and stands on @conf@.
topped :: LByteString.ByteString
topped = graphJson [("top", ["app", "conf"], []), ("app", ["conf", "data"], []), ("conf", ["dir"], []), ("data", ["dir"], []), ("dir", [], [])]

cliForced :: Assertion
cliForced = do
    withUp larger $ \dir run -> do
        planTo dir run ["--only", "/app/**"] diamond
        r <- downPlan run ["--force-stale-plan"] larger
        ok "forced" r
        r `says` "warning: plan digest mismatch"
        removedIn dir >>= assertEqual "the roots alone" ["app", "conf", "data", "dir"]
        standingIn dir ["extra"] >>= assertEqual "the new node stays" ["extra"]
    withUp topped $ \dir run -> do
        planTo dir run ["--only", "/app/conf", "--only", "/app"] diamond
        refused "a new node stands on them" =<< downPlan run ["--force-stale-plan"] topped
        removedIn dir >>= assertEqual "nothing" []

-- | Refused for its age, and nothing of @directive@, which is up, went.
refusedAsStale :: FilePath -> Ran -> LByteString.ByteString -> LByteString.ByteString -> Assertion
refusedAsStale dir r madeFor directive = do
    refused "a stale plan with exclusions" r
    forM_ ["refusing to run stale plan", Text.unpack (Query.digestBytes madeFor), Text.unpack (Query.digestBytes directive), "Make the plan again"] (r `says`)
    assertEqual "no report" "" r.out
    removedIn dir >>= assertEqual "nothing" []

cliForcedExclude :: Assertion
cliForcedExclude = withUp larger $ \dir run -> do
    let bothRefused = forM_ [[], ["--force-stale-plan"]] $ \force -> do
            r <- downPlan run force larger
            refusedAsStale dir r diamond larger
    forM_ [["--exclude", "/app/data"], ["--only", "/app", "--only", "/app/conf", "--exclude", "/app/data"], []] $ \args -> do
        planTo dir run args diamond
        bothRefused
    -- as a binary from before --only and --embed-directive wrote it
    LByteString.writeFile (dir </> "plan.json") . Aeson.encode $
        Aeson.object
            [ "planDirectiveDigest" Aeson..= Query.digestBytes diamond
            , "planExcludedRefs" Aeson..= [fixtureRef "data"]
            , "planExcludedPatterns" Aeson..= ["/app/data" :: Text]
            ]
    bothRefused

{- | A graph of the fixture in which the first node stands on all others, one of
them to exclude, and where a new node is put for the graph to be another.
-}
genDirectives :: Gen ([(Int, [Int])], Int, Int)
genDirectives = do
    n <- choose (1, 7)
    needs <- mapM (\i -> (,) i <$> sublistOf [i + 1 .. n - 1]) [0 .. n - 1]
    parents <- mapM (\i -> (,) i <$> choose (0, i - 1)) [1 .. n - 1]
    let linked = [(i, Set.toList (Set.fromList (ds <> [c | (c, p) <- parents, p == i]))) | (i, ds) <- needs]
    (,,) linked <$> choose (0, n - 1) <*> choose (0, n - 1)

-- | Three processes each, so not many.
prop_cliStaleExclude :: Property
prop_cliStaleExclude = withMaxSuccess 25 . forAll ((,) <$> genDirectives <*> elements [True, False]) $ \((g, excluded, under), force) ->
    let name i = "n" <> Text.pack (show i)
        nodesOf extra = [(name i, map name ds <> [e | i == under, e <- extra], []) | (i, ds) <- g]
        madeFor = graphJson (nodesOf [])
        now = graphJson (nodesOf ["new"] <> [("new", [], [])])
     in ioProperty . withUp now $ \dir run -> do
            planTo dir run ["--exclude", "#" <> Text.unpack (unRef (fixtureRef (name excluded)))] madeFor
            r <- downPlan run ["--force-stale-plan" | force] now
            refusedAsStale dir r madeFor now

cliForcedFresh :: Assertion
cliForcedFresh = withUp diamond $ \dir run -> do
    planTo dir run ["--exclude", "/app/data"] diamond
    r <- downPlan run ["--force-stale-plan"] diamond
    refused "dir stays" r
    r `saysNot` "stale"
    removedIn dir >>= assertEqual "the two others" ["app", "conf"]

cliForceAlone :: Assertion
cliForceAlone = withUp diamond $ \dir run -> do
    r <- run ["run", "down", "--force-stale-plan"] diamond
    refused "no plan" r
    r `says` "--force-stale-plan without --plan"
    removedIn dir >>= assertEqual "nothing" []

cliGone :: Assertion
cliGone = do
    withUp diamond $ \dir run -> do
        planTo dir run ["--only", "/app/extra", "--only", "/app"] larger
        refused "not forced" =<< downPlan run [] diamond
        r <- downPlan run ["--force-stale-plan"] diamond
        r `says` "doesn't exist in this graph"
        gone dir r
    withUp diamond $ \dir run -> do
        planTo dir run ["--exclude", "/app/extra", "--exclude", "/app/data"] larger
        -- the same directive and another graph, as another binary makes of it
        written <- LByteString.readFile (dir </> "plan.json")
        plan <- either assertFailure pure (eitherDecode written)
        LByteString.length written `seq` LByteString.writeFile (dir </> "plan.json") (Aeson.encode plan{Query.planDirectiveDigest = Query.digestBytes diamond})
        gone dir =<< downPlan run [] diamond
        gone dir =<< downPlan run ["--force-stale-plan"] diamond
  where
    gone dir r = do
        refused "a node that is gone" r
        r `says` "refusing to run: "
        assertEqual "no report" "" r.out
        removedIn dir >>= assertEqual "nothing" []

cliIdlePlans :: Assertion
cliIdlePlans = withUp diamond $ \dir run -> do
    let bad args why = do
            planTo dir run args diamond
            r <- downPlan run [] diamond
            refused (unwords args) r
            r `says` why
            removedIn dir >>= assertEqual (unwords args) []
    bad [] "refusing to run: this plan leaves nothing out"
    -- `query plan` warns that it does not read --select, and writes this
    bad ["--select", "/app"] "refusing to run: this plan leaves nothing out"
    bad ["--exclude", "/app/dta"] "refusing to run: the plan's --exclude /app/dta matches no node"
    bad ["--exclude", "/app/dta", "--exclude", "/app/conf"] "refusing to run: the plan's --exclude /app/dta matches no node"

cliBadFiles :: Assertion
cliBadFiles = withUp diamond $ \dir run -> do
    refused "missing" =<< downPlan run [] diamond
    forM_ ["", "{}", "[]", diamond] $ \bytes -> do
        LByteString.writeFile (dir </> "plan.json") bytes
        refused (LC8.unpack bytes) =<< downPlan run ["--force-stale-plan"] diamond
    removedIn dir >>= assertEqual "nothing" []

cliBatch :: Assertion
cliBatch = do
    let batched mark = graphJson [("app", ["a", "b", "c"], []), ("a", [], [mark]), ("b", [], [mark]), ("c", [], [mark])]
        two = [["--only", "/app", "--only", "/app/a", "--only", "/app/c"], ["--exclude", "/app/b"]]
    forM_ two $ \args -> do
        withUp (batched "batch") $ \dir run -> do
            planTo dir run args (batched "batch")
            r <- downPlan run [] (batched "batch")
            ok "run down --plan" r
            removedIn dir >>= assertEqual "all but b" ["a", "app", "c"] . sort
            assertBool ("by one batch: " <> LC8.unpack r.out) ("batch: creates 2 files" `isInfixOf` LC8.unpack r.out)
        withUp (batched "greedy") $ \dir run -> do
            planTo dir run args (batched "greedy")
            r <- downPlan run [] (batched "greedy")
            refused "a batch with b in it" r
            r `says` "a rewrite made one node of nodes to take down and nodes to leave alone: batch #"
            removedIn dir >>= assertEqual "nothing" []

cliBothWays :: Assertion
cliBothWays = withFixture $ \dir run -> do
    planTo dir run ["--exclude", "/app/data"] diamond
    run ["run", "up", "--plan", "plan.json"] diamond >>= ok "run up --plan"
    standingIn dir ["app", "conf", "data", "dir"] >>= assertEqual "up" ["app", "conf", "dir"]
    refused "data is left alone, so dir is held" =<< downPlan run [] diamond
    standingIn dir ["app", "conf", "data", "dir"] >>= assertEqual "down" ["dir"]

cliJson :: Assertion
cliJson = withUp larger $ \dir run -> do
    planTo dir run ["--only", "/app/data"] diamond
    r <- downPlan run ["--json", "--force-stale-plan"] larger
    refused "app stands on it" r
    let decoded = [eitherDecode l :: Either String Aeson.Value | l <- LC8.lines r.out]
    assertEqual "a line for each node" 5 (length decoded)
    assertEqual "all JSON" [] [e | Left e <- decoded]
