{- | Layer 0: the directives of @salmon-minimal-image@. What it builds is
tested in salmon-ops-recipes ("Test.MinimalImageSpec", "Test.MinimalImageVmSpec").
-}
module Test.MinimalImageAppSpec (tests) where

import Control.Exception (IOException, try)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Text as Text
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import MinimalImage
import Salmon.Op.Configure (Configure (..))
import SreBox.MinimalImage (Build (..), Machine (..), decl_files, file_from, problems, programsDir)

tests :: TestTree
tests =
    testGroup
        "salmon-minimal-image"
        [ testCase "the stand-in's directive survives JSON, with absolute paths" standInDirective
        , testCase "a machine's directive names the secret's file and has no byte of it" machineDirective
        , testCase "the directive of a machine that salmon runs names the program, and survives JSON" salmonDirective
        , testCase "the programs' directive survives JSON, with absolute paths" programsDirective
        , testCase "a wrong declaration, address or checkout is refused before there is a directive" refused
        ]

standInDirective :: IO ()
standInDirective = do
    spec <- gen configure (SeedImage (Just "..") "out" Nothing Nothing)
    assertEqual "JSON" (Just spec) (Aeson.decode (Aeson.encode spec))
    case spec of
        Image _ d -> do
            assertEqual "no problem" [] (problems d)
            assertBool "absolute" (all ((== "/") . take 1 . file_from) (decl_files d))
        _ -> assertFailure "not an image"

salmonDirective :: IO ()
salmonDirective = do
    spec <- gen configure (SeedImage (Just "..") "out" Nothing (Just "salmon-machine"))
    assertEqual "JSON" (Just spec) (Aeson.decode (Aeson.encode spec))
    case spec of
        ImageRunBySalmon _ _ f -> assertBool "absolute" (take 1 f == "/")
        _ -> assertFailure "not run by salmon"

-- | Names one node, the programs' build: no kernel, no disk.
programsDirective :: IO ()
programsDirective = do
    spec <- gen configure (SeedPrograms (Just "..") "out")
    assertEqual "JSON" (Just spec) (Aeson.decode (Aeson.encode spec))
    case spec of
        Programs b -> do
            assertBool "absolute" (all ((== "/") . take 1) [b.build_source, b.build_out])
            assertEqual "where salmon-init will be" (b.build_out </> "programs") (programsDir b)
        _ -> assertFailure "not the programs"

machineDirective :: IO ()
machineDirective = withSystemTempDirectory "minimal" $ \dir -> do
    ByteString.writeFile (dir </> "token") "do-not-show"
    spec <- gen configure (SeedMachine (dir </> "one.img") "10.0.2.15/24" (Just "10.0.2.2") ["token=" <> Text.pack (dir </> "token")] [])
    assertEqual "JSON" (Just spec) (Aeson.decode (Aeson.encode spec))
    assertEqual "what it says" (MachineDisk (dir </> "one.img") (Machine "10.0.2.15/24" (Just "10.0.2.2") [("token", dir </> "token")] [])) spec
    assertBool "the secret" (not ("do-not-show" `ByteString.isInfixOf` LByteString.toStrict (Aeson.encode spec)))

refused :: IO ()
refused = withSystemTempDirectory "minimal" $ \dir -> do
    writeFile (dir </> "d.json") "{}"
    mapM_
        fails
        [ SeedImage (Just dir) "out" Nothing Nothing
        , SeedImage (Just "..") "out" (Just (dir </> "d.json")) Nothing
        , SeedPrograms (Just dir) "out"
        , SeedMachine "one.img" "10.0.2.15" Nothing [] []
        , SeedMachine "one.img" "10.0.2.15/24" Nothing ["token"] []
        , SeedMachine "one.img" "10.0.2.15/24" Nothing [] ["ns.example"]
        ]
  where
    fails seed =
        (try (gen configure seed) :: IO (Either IOException Spec)) >>= either (const (pure ())) (assertFailure . show)
