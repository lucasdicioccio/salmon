{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "Salmon.Op.Rewrite" and the one rewrite that ships
with it, 'Salmon.Builtin.Nodes.Debian.Package.batchPackages'.

Nothing here runs @apt-get@: what is under test is the /shape/ of the
computed graph — which nodes a batch swallowed, which way round the batches
are ordered, what the edges into a swallowed node were redirected onto, and
that the membership bookkeeping keeps a batch legible in terms of the nodes
an operator actually declared.
-}
module Test.RewriteSpec (tests) where

import qualified Data.List.NonEmpty as NEList
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Text (Text)
import Test.QuickCheck (Property, conjoin, elements, forAll, listOf1, resize, sublistOf, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension, Op, deps, dynamics, evalDeps, help, nodeps, notes, op, opAct, ref)
import qualified Salmon.Builtin.Nodes.Debian.Package as Debian
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Exclusive (exclusive, exclusiveNames)
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Rewrite (Phase (..))
import qualified Salmon.Op.Rewrite as Rewrite
import Salmon.Reporter (silent)

tests :: TestTree
tests =
    testGroup
        "Salmon.Op.Rewrite"
        [ testCase "a run-up phase batches every package into one install node" allInstalled
        , testCase "a run-down phase batches every package into one removal node" allRemoved
        , testCase "a run-down phase of a graph that did not opt in removes nothing: no removal batch" noRemovalByDefault
        , testCase "a mixed phase splits by direction, removals first" splitByDirection
        , testCase "still-wanted wins: one live declaration protects a package" conservativePartition
        , testCase "edges into a batched node are redirected onto the batch" edgesRedirect
        , testCase "an ignored node is left out of the batch" ignoredIsLeftAlone
        , testCase "a batch stands in for its members, other nodes for themselves" membership
        , testCase "no packages means no rewrite at all" noPackagesNoOp
        , testCase "a deb node depends on an apt index node for its package" debDependsOnIndex
        , testCase "the index nodes of wanted packages become one, under the install batch" indexBatched
        , testCase "index nodes are left as declared on the way down" indexNotBatchedDown
        , testProperty "a batch needs to itself what its members needed, and is as declared when they needed nothing" propNamesKept
        ]

-------------------------------------------------------------------------------

pkg :: Text -> Op
pkg = Debian.deb . Debian.Package

pkgRef :: Text -> Ref
pkgRef name = mkRef "debian-deb" name

-- | A consumer that depends on a package, the way a recipe would.
consumer :: Text -> [Op] -> Op
consumer name ds = op name (deps ds) $ \x -> x{ref = mkRef "consumer" name}

computeWith :: Phase -> Op -> Rewrite.Rewritten Extension
computeWith phase o =
    Rewrite.rewrite [Debian.batchPackages silent] phase (Dag.foldDag Dag.sameRepresentative (evalDeps o))

-- | Every node of the computed graph, by shorthand.
shorthands :: Rewrite.Rewritten Extension -> [Text]
shorthands c = [act.shorthand | act <- Map.elems (Dag.dagNodes (Rewrite.computedDag c))]

-- | Only rewrites record membership, so these are exactly the nodes a
-- rewrite introduced -- less the collected apt index node ('indexBatches'),
-- which rides along with every install batch and has tests of its own.
batchRefs :: Rewrite.Rewritten Extension -> [Ref]
batchRefs c = filter (`notElem` indexBatches c) (Map.keys (Rewrite.computedMembers c))

-- | The introduced nodes that stand in for apt index nodes.
indexBatches :: Rewrite.Rewritten Extension -> [Ref]
indexBatches c =
    [ r
    | r <- Map.keys (Rewrite.computedMembers c)
    , fmap (\act -> act.shorthand) (Dag.representativeOf (Rewrite.computedDag c) r) == Just "apt-index"
    ]

indexRef :: Text -> Ref
indexRef name = mkRef "debian-apt-index" [name]

-- | The one batch this graph produced; fails the test rather than throwing
-- if a rewrite produced none or several.
onlyBatch :: Rewrite.Rewritten Extension -> IO Ref
onlyBatch c =
    case batchRefs c of
        [r] -> pure r
        rs -> assertFailure ("expected exactly one batch, got " <> show (length rs))

helpOf :: Rewrite.Rewritten Extension -> Ref -> Text
helpOf c r = maybe "" (\act -> act.extension.help) (Dag.representativeOf (Rewrite.computedDag c) r)

-------------------------------------------------------------------------------

-- | Opted in to removal ('Debian.packagesRemovedOnDown'): since escalation
-- @adaf4623@ (option C) a package node is kept on @down@ by default, and a
-- kept node is never put in a removal batch ('keptRoot3').
root3 :: Op
root3 = Debian.packagesRemovedOnDown keptRoot3

-- | The same graph as declared by default: its packages are kept on @down@.
keptRoot3 :: Op
keptRoot3 = op "root" (deps [pkg "curl", pkg "git", pkg "jq"]) $ \x -> x{ref = mkRef "root" ()}

-- | A default graph's @run down@ (escalation @adaf4623@, option C): no
-- removal batch, every package node left as declared.
noRemovalByDefault :: IO ()
noRemovalByDefault = do
    let c = computeWith (Phase Set.empty Set.empty) keptRoot3
    assertEqual "no batch" [] (batchRefs c)
    assertEqual "the three deb nodes stay" 3 (length (filter (== "deb") (shorthands c)))

allRefs :: Op -> Set Ref
allRefs = Set.fromList . Dag.dagOrder . Dag.foldDag Dag.sameRepresentative . evalDeps

allInstalled :: IO ()
allInstalled = do
    let c = computeWith (Phase (allRefs root3) Set.empty) root3
    assertEqual "three deb nodes became one" 1 (length (filter (== "debs") (shorthands c)))
    assertEqual "and no deb node survives" 0 (length (filter (== "deb") (shorthands c)))
    batch <- onlyBatch c
    assertEqual
        "which stands in for all three"
        (Set.fromList (map pkgRef ["curl", "git", "jq"]))
        (Rewrite.membersOf c batch)

allRemoved :: IO ()
allRemoved = do
    -- `run down`: nothing is desired, so the same registered phase emits a
    -- teardown batch instead of an install batch.
    let c = computeWith (Phase Set.empty Set.empty) root3
    batch <- onlyBatch c
    assertEqual
        "described as a removal, not an install"
        "removes 3 packages in one apt-get"
        (helpOf c batch)
    assertEqual
        "still standing in for all three"
        (Set.fromList (map pkgRef ["curl", "git", "jq"]))
        (Rewrite.membersOf c batch)

{- | The case nothing before the fold can express: some packages on their way
in, others on their way out, in one graph. Two batches, and a precedence edge
putting the removal first because both want the dpkg lock.
-}
splitByDirection :: IO ()
splitByDirection = do
    let desired = Set.fromList [pkgRef "curl", indexRef "curl", mkRef "root" ()]
        c = computeWith (Phase desired Set.empty) root3
    assertEqual "two batches" 2 (length (batchRefs c))
    let [(installRef, _)] = [(r, m) | (r, m) <- Map.toList (Rewrite.computedMembers c), m == Set.singleton (pkgRef "curl")]
        [(removeRef, _)] = [(r, m) | (r, m) <- Map.toList (Rewrite.computedMembers c), m == Set.fromList [pkgRef "git", pkgRef "jq"]]
    [indexBatch] <- pure (indexBatches c)
    assertEqual
        "the install batch waits on the removal batch, and on the index of what it installs"
        (Set.fromList [removeRef, indexBatch])
        (Set.fromList (Dag.dependenciesOf (Rewrite.computedDag c) installRef))
    assertEqual
        "that index asks after the wanted package only"
        (Set.singleton (indexRef "curl"))
        (Rewrite.membersOf c indexBatch)

{- | Two declarations disagree about @curl@ — one is being retracted, the
other still wants it. The ledger already answered that by union, and the
rewrite inherits the answer rather than deriving its own: @curl@ must not end
up in a removal batch, or the retraction would uninstall it out from under
the declaration still standing on it.
-}
conservativePartition :: IO ()
conservativePartition = do
    let c = computeWith (Phase (Set.singleton (pkgRef "curl")) Set.empty) root3
    let inRemoval = Set.unions [m | (_, m) <- Map.toList (Rewrite.computedMembers c), Set.notMember (pkgRef "curl") m]
    assertBool "curl is not swept into the removal batch" (Set.notMember (pkgRef "curl") inRemoval)
    assertEqual "the other two are" (Set.fromList [pkgRef "git", pkgRef "jq"]) inRemoval

{- | The old @removeSinglePackages@ blanked the per-package nodes and injected
the batch under the root, which only worked because the batch depended on
nothing. A rewrite redirects the actual edges, so a node that depended on
@deb curl@ now depends on whatever installs curl.
-}
edgesRedirect :: IO ()
edgesRedirect = do
    let one = pkg "curl"
        user = consumer "needs-curl" [one]
        root = op "root" (deps [user]) $ \x -> x{ref = mkRef "root" ()}
        c = computeWith (Phase (allRefs root) Set.empty) root
    batch <- onlyBatch c
    assertEqual
        "the consumer now waits on the batch"
        [batch]
        (Dag.dependenciesOf (Rewrite.computedDag c) (mkRef "consumer" ("needs-curl" :: Text)))
    assertEqual
        "and the batch knows who waits on it"
        [mkRef "consumer" ("needs-curl" :: Text)]
        (Dag.dependantsOf (Rewrite.computedDag c) batch)

{- | A plan's excluded refs, or a @converge --select@'s complement. Batching
one of those would run the work the operator asked to skip, under another
node's name.
-}
ignoredIsLeftAlone :: IO ()
ignoredIsLeftAlone = do
    let c = computeWith (Phase (allRefs root3) (Set.singleton (pkgRef "jq"))) root3
    assertEqual "jq survives as its own node" 1 (length (filter (== "deb") (shorthands c)))
    assertBool
        "and is in no batch"
        (all (Set.notMember (pkgRef "jq")) (Map.elems (Rewrite.computedMembers c)))
    assertEqual
        "jq stands in for itself"
        (Set.singleton (pkgRef "jq"))
        (Rewrite.membersOf c (pkgRef "jq"))

membership :: IO ()
membership = do
    let c = computeWith (Phase (allRefs root3) Set.empty) root3
    assertEqual
        "a node no rewrite touched stands in for itself"
        (Set.singleton (mkRef "root" ()))
        (Rewrite.membersOf c (mkRef "root" ()))

debDependsOnIndex :: IO ()
debDependsOnIndex = do
    let dag = Dag.foldDag Dag.sameRepresentative (evalDeps (pkg "curl"))
    assertEqual
        "unrewritten, deb curl waits on the index for curl"
        [indexRef "curl"]
        (Dag.dependenciesOf dag (pkgRef "curl"))
    assertEqual
        "and debs waits on one index node for its whole set"
        1
        ( length
            ( filter
                (== "apt-index")
                [ act.shorthand
                | act <-
                    Map.elems
                        ( Dag.dagNodes
                            ( Dag.foldDag
                                Dag.sameRepresentative
                                (evalDeps (Debian.debs (Debian.Package "curl" NEList.:| [Debian.Package "git", Debian.Package "curl"])))
                            )
                        )
                ]
            )
        )

indexBatched :: IO ()
indexBatched = do
    let c = computeWith (Phase (allRefs root3) Set.empty) root3
    assertEqual "three index nodes became one" 1 (length (filter (== "apt-index") (shorthands c)))
    [indexBatch] <- pure (indexBatches c)
    batch <- onlyBatch c
    assertEqual
        "standing in for all three"
        (Set.fromList (map indexRef ["curl", "git", "jq"]))
        (Rewrite.membersOf c indexBatch)
    assertEqual
        "one refresh, before the one install"
        [indexBatch]
        (Dag.dependenciesOf (Rewrite.computedDag c) batch)
    assertEqual
        "and it names every package it asks after"
        (Just ["curl", "git", "jq"])
        (fmap (\act -> act.extension.notes) (Dag.representativeOf (Rewrite.computedDag c) indexBatch))

indexNotBatchedDown :: IO ()
indexNotBatchedDown = do
    let c = computeWith (Phase Set.empty Set.empty) root3
    assertEqual "no index batch" [] (indexBatches c)
    assertEqual "the three declared index nodes survive" 3 (length (filter (== "apt-index") (shorthands c)))

noPackagesNoOp :: IO ()
noPackagesNoOp = do
    let root = op "root" (deps [consumer "a" []]) $ \x -> x{ref = mkRef "root" ()}
        dag = Dag.foldDag Dag.sameRepresentative (evalDeps root)
        c = computeWith (Phase (allRefs root) Set.empty) root
    assertEqual "no batch introduced" [] (batchRefs c)
    assertEqual "same nodes as declared" (Dag.dagOrder dag) (Dag.dagOrder (Rewrite.computedDag c))

{- | Some nodes of a graph, with the names they declare ("Salmon.Op.Exclusive"),
collapsed into a node that declares names of its own.
-}
propNamesKept :: Property
propNamesKept =
    forAll (resize 6 (listOf1 ((,) <$> elements [True, False] <*> names))) $ \nodes -> forAll names $ \own ->
        let one i ns = op "member" nodeps $ \x -> x{ref = mkRef "member" (i :: Int), dynamics = [exclusive ns | not (null ns)]}
            dag = Dag.foldDag Dag.sameRepresentative (evalDeps (op "root" (deps [one i ns | (i, (_, ns)) <- zip [0 ..] nodes]) $ \x -> x{ref = mkRef "root" ()}))
            members = Set.fromList [mkRef "member" (i :: Int) | (i, (True, _)) <- zip [0 ..] nodes]
            batch = opAct (op "batch" nodeps $ \x -> x{ref = mkRef "batch" (), dynamics = [exclusive own | not (null own)]})
            into act = Dag.representativeOf (Rewrite.computedDag (Rewrite.introduce act members (Rewrite.Rewritten dag Map.empty))) (mkRef "batch" ())
            needed = Set.fromList (concat [ns | (True, ns) <- nodes])
         in case (batch, batch >>= into) of
                (Just declared, Just made) ->
                    conjoin
                        [ exclusiveNames made.extension === Set.union needed (Set.fromList own)
                        , Dag.sameRepresentative declared made === Set.isSubsetOf needed (Set.fromList own)
                        ]
                (_, made) -> (length made, members) === (0, Set.empty)
  where
    names = sublistOf ["a", "b", "c" :: Text]
