{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0: chained infix 'inject'.

'Salmon.Op.OpGraph.inject' has no fixity declaration, so it is @infixl 9@:
@a \`inject\` b \`inject\` c@ is @(a \`inject\` b) \`inject\` c@, which makes
@b@ and @c@ both predecessors of @a@ and unordered between themselves, not
a chain. The first test pins that parse (it is what every chained call site
relies on today, see "inject fixity" in @resources/module-notes.md@); the
others name a call site that meant a chain and now says so with
parentheses. Graph shape only: nothing here runs a node.
-}
module Test.InjectChainSpec (tests) where

import Control.Comonad.Cofree (Cofree (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Builtin.Extension (Extension (..), Op, evalDeps, noop, nodeps, op)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Graph (Graph (..))
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (Ref, mkRef)
import qualified SreBox.PostgresMigrations as PGMigrate

tests :: TestTree
tests =
    testGroup
        "chained infix inject (Layer 0)"
        [ testCase "a `inject` b `inject` c: b and c are siblings under a, not a chain" parsePinned
        , testCase "Filesystem.replaceDirectory: tgt goes to the trash before src moves onto it, the delete last" replaceDirectoryOrder
        , testCase "PostgresMigrations.remoteMigrationWalk: every upload waits for the preparation, the apply for all" migrationWalkOrder
        ]

dagOf :: Op -> Dag.Dag Extension
dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps

refByHelp :: Dag.Dag Extension -> Text -> IO Ref
refByHelp dag h =
    case [rf | (rf, a) <- Map.toList (Dag.dagNodes dag), help a.extension == h] of
        [rf] -> pure rf
        rs -> assertFailure ("expected one node with help " <> show h <> ", got " <> show (length rs))

refByShort :: Dag.Dag Extension -> Text -> IO Ref
refByShort dag s =
    case [rf | (rf, a) <- Map.toList (Dag.dagNodes dag), a.shorthand == s] of
        [rf] -> pure rf
        rs -> assertFailure ("expected one node " <> show s <> ", got " <> show (length rs))

-- | Everything a node waits for, however far down.
below :: Dag.Dag Extension -> Ref -> Set.Set Ref
below dag = go Set.empty . Dag.dependenciesOf dag
  where
    go seen [] = seen
    go seen (r : rest)
        | r `Set.member` seen = go seen rest
        | otherwise = go (Set.insert r seen) (Dag.dependenciesOf dag r <> rest)

parsePinned :: IO ()
parsePinned = do
    let dag = dagOf (noop "a" `inject` noop "b" `inject` noop "c")
    a <- refByShort dag "a"
    b <- refByShort dag "b"
    c <- refByShort dag "c"
    assertEqual "a waits for b and c directly" (Set.fromList [b, c]) (Set.fromList (Dag.dependenciesOf dag a))
    assertEqual "b waits for nothing" [] (Dag.dependenciesOf dag b)
    assertEqual "c waits for nothing" [] (Dag.dependenciesOf dag c)

replaceDirectoryOrder :: IO ()
replaceDirectoryOrder = do
    let dag = dagOf (FS.replaceDirectory "w/src" "w/tgt" "w/trash")
    moveAway <- refByHelp dag (Text.pack "moves w/tgt w/trash")
    moveIn <- refByHelp dag (Text.pack "moves w/src w/tgt")
    delete <- refByHelp dag (Text.pack "recursively trashes w/trash")
    assertBool "the move onto tgt waits for tgt's move to the trash" (moveAway `Set.member` below dag moveIn)
    assertBool "the delete waits for the move onto tgt" (moveIn `Set.member` below dag delete)
    assertBool "the delete waits for tgt's move to the trash" (moveAway `Set.member` below dag delete)
    assertBool "tgt's move to the trash does not wait for the move onto tgt" (not (moveIn `Set.member` below dag moveAway))
    assertEqual "no declaration collides with another" 0 (length (Dag.dagConflicts dag))

{- | Stand-ins for the preparation, the uploads and the apply (the real ones
are remote calls and rsyncs); what is under test is how the walk wires them.
-}
migrationWalkOrder :: IO ()
migrationWalkOrder = do
    let file p = PGMigrate.MigrationFile p
        migrations =
            file "m/3.sql"
                :< Vertices
                    [ file "m/2.sql" :< Vertices [file "m/1.sql" :< Vertices []]
                    , file "n/2b.sql" :< Vertices []
                    ]
        upload :: PGMigrate.MigrationFile -> Op
        upload (PGMigrate.MigrationFile p) =
            op "upload" nodeps $ \a ->
                a{help = Text.pack ("upload " <> p), ref = mkRef "upload" p}
        dag = dagOf (PGMigrate.remoteMigrationWalk (noop "prepare") upload (noop "apply") migrations)
    prepare <- refByShort dag "prepare"
    apply <- refByShort dag "apply"
    uploads <- mapM (refByHelp dag . Text.pack . ("upload " <>)) ["m/3.sql", "m/2.sql", "m/1.sql", "n/2b.sql"]
    mapM_ (\u -> assertBool ("upload waits for the preparation: " <> show u) (prepare `Set.member` below dag u)) uploads
    mapM_ (\u -> assertBool ("the apply waits for the upload: " <> show u) (u `Set.member` below dag apply)) uploads
    assertBool "the apply waits for the preparation" (prepare `Set.member` below dag apply)
    assertEqual "no declaration collides with another" 0 (length (Dag.dagConflicts dag))
