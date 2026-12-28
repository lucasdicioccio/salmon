{-# LANGUAGE OverloadedStrings #-}

-- | Layer 0 for @salmon-throwaway-vms config@: the declaration it makes from a checkout.
module Test.ThrowawayVmsAppSpec (tests) where

import Control.Exception (IOException, try)
import qualified Data.Text.IO as Text
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Salmon.Op.Configure (Configure (..))
import SreBox.ThrowawayVms
import ThrowawayVms

tests :: TestTree
tests =
    testGroup
        "salmon-throwaway-vms"
        [ testCase "the scripts are the checkout's" $ do
            h <- gen configure (SeedHost ".." bare)
            run <- Text.readFile (".." </> "scripts" </> "throwaway-vm" </> "run-machine.sh")
            agent <- Text.readFile (".." </> "scripts" </> "throwaway-vm" </> "guest-agent.sh")
            assertEqual "" (Scripts run agent) h.vmh_scripts
            assertEqual "" [] (problems h)
        , testCase "a declaration that cannot be applied is refused at once" $ do
            r <- try (gen configure (SeedHost ".." bare{vmh_machines = 5})) :: IO (Either IOException VmHost)
            assertBool "" (either (const True) (const False) r)
        ]
  where
    bare = defaultVmHost "builder" (Scripts "" "")
