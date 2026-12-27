{-# LANGUAGE OverloadedStrings #-}

{- | A @run@ or @query@ verb handed something that is not a directive fails:
@config ... | run up@ must not read as a success when @config@ wrote nothing.
A real binary is run ("salmon-ops"'s self-upload fixture).
-}
module Test.DirectiveStdinSpec (tests) where

import qualified Data.ByteString.Char8 as C8
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.Process (proc)
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.IO (hPutStrLn, stderr)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

tests :: TestTree
tests =
    testGroup
        "a directive that does not parse"
        [ testCase (unwords verb <> ", given " <> what) (refused verb input)
        | verb <-
            [ ["run", "up"]
            , ["run", "up", "--json"]
            , ["run", "down"]
            , ["run", "tree"]
            , ["run", "dag"]
            , ["run", "questions"]
            , ["query", "show"]
            ]
        , (what, input) <- [("nothing", ""), ("no JSON", "no such file\n"), ("other JSON", "42")]
        ]

refused :: [String] -> C8.ByteString -> IO ()
refused verb input = do
    found <- findExecutable fixture
    case found of
        Nothing -> hPutStrLn stderr ("SKIPPED: `" <> fixture <> "` not on PATH (cabal test puts it there)")
        Just bin -> do
            (code, out, err) <- readCreateProcessWithExitCode (proc bin verb) input
            assertEqual "exit code" (ExitFailure 1) code
            assertEqual "standard output" "" out
            assertBool ("it says why: " <> C8.unpack err) (any (`C8.isInfixOf` err) ["failed to json-parse graph", "no directive on standard input"])
  where
    fixture = "salmon-ops-self-upload-fixture"
