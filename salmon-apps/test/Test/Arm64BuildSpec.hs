{- | What @salmon-arm64-build@ declares: that building does not touch the
machine's kernel settings unless it is asked to.
-}
module Test.Arm64BuildSpec (tests) where

import qualified Data.Aeson as Aeson
import qualified Data.Map.Strict as Map
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

-- `Dag.foldDag` needs the selectors in scope (GHC solves `HasField` only then).
import Salmon.Builtin.Extension (Extension (..), evalDeps)
import Salmon.Builtin.Nodes.Arm64Emulation (registrationName)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))

import Arm64Build

tests :: TestTree
tests =
    testGroup
        "salmon-arm64-build"
        [ testCase "the emulation is declared by its own command and by --emulation, and not otherwise" $
            assertEqual "" [True, True, False] (fmap emulates [Emulation, build True, build False])
        , testCase "nothing collides" $
            assertBool "" (null (Dag.dagConflicts (dagOf (build True))))
        , testCase "the directive survives JSON" $
            mapM_ (\s -> assertEqual "" (Just s) (Aeson.decode (Aeson.encode s))) [Emulation, build True, build False]
        ]

build :: Bool -> Spec
build emulation = Build (BuildSpec "/src/salmon" "salmon-migrator" "/srv/salmon-migrator" "/srv/work" emulation)

dagOf :: Spec -> Dag.Dag Extension
dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps . run program

emulates :: Spec -> Bool
emulates = Map.member (mkRef "arm64-emulation" registrationName) . Dag.dagNodes . dagOf
