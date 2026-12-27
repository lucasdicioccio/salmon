{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

{- | With @SALMON_TEST_NAMED_RUNS=1@, every test writes a line to stderr when
it starts and one when it ends, with its full name:

> @@test begin salmon-ops-recipes.Harness.some case
> @@test end ok salmon-ops-recipes.Harness.some case

(or @end fail@, then @\@\@test why@ with the start of the message.)

What it is for: a test that lacks a tool prints @SKIPPED: why@ and passes, and
tasty runs tests in parallel, so in an ordinary log that line sits beside
whichever test the console was printing. Between these two lines, and with
one test at a time (@TASTY_NUM_THREADS=1@, which the caller must set), it
belongs to the test named. Read stderr apart from stdout: the console writes
there at the same time, and the two mix within a line. (So a test must say
@SKIPPED@ on stderr.) @scripts/remote-build.sh@ reads these lines to list by
name what a run left out. Without the variable the tree is returned as given.

@salmon-apps/test@ holds a copy of this file (the self-test of the script
compares them): the two suites share no library.
-}
module Test.NamedRuns (withNamedRuns) where

import Control.Exception (SomeException, catch, displayException, throwIO)
import Data.Coerce (coerce)
import Data.List (intercalate)
import System.Environment (lookupEnv)
import System.IO (hPutStr, stderr)
import Test.Tasty.Providers (IsTest (..), TestName, TestTree)
import Test.Tasty.Runners (Result (resultDescription), TestTree (..), resultSuccessful)

withNamedRuns :: TestTree -> IO TestTree
withNamedRuns tree = do
    wanted <- lookupEnv "SALMON_TEST_NAMED_RUNS"
    pure (if wanted == Just "1" then named [] tree else tree)

-- | The path so far is kept innermost first.
named :: [TestName] -> TestTree -> TestTree
named path tree = case tree of
    SingleTest name t -> SingleTest name (Named (intercalate "." (reverse (name : path))) t)
    TestGroup name ts -> TestGroup name (map (named (name : path)) ts)
    PlusTestOptions f t -> PlusTestOptions f (named path t)
    WithResource spec k -> WithResource spec (named path . k)
    AskOptions k -> AskOptions (named path . k)
    After dep expr t -> After dep expr (named path t)

data Named t = Named String t

instance (IsTest t) => IsTest (Named t) where
    testOptions = coerce (testOptions @t)
    run opts (Named name t) progress = do
        say "begin"
        -- an exception here is a broken test or its time limit, never a pass
        result <- run opts t progress `catch` \(e :: SomeException) -> failed (displayException e) >> throwIO e
        if resultSuccessful result then say "end ok" else failed (resultDescription result)
        pure result
      where
        failed why = say "end fail" >> hPutStr stderr ("@@test why " <> take 300 (map oneLine why) <> "\n")
        -- on a line of its own even after a test that ended none
        say what = hPutStr stderr ("\n@@test " <> what <> " " <> map oneLine name <> "\n")
        oneLine c = if c == '\n' then ' ' else c
