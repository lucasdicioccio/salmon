{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for "SreBox.Gcp.BucketteGate": the gate's verdict for each phase
against a fake Buckette transport (routes, bodies and answers are checked;
nothing is called over the network).
-}
module Test.BucketteGateSpec (tests) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import System.Exit (ExitCode (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import SreBox.Gcp.BucketteGate
import SreBox.Gcp.TrainingRun (GatePhase (..), GateRequest (..))

tests :: TestTree
tests =
    testGroup
        "Buckette budget gate (Layer 0)"
        [ testCase "the holds are listed by the run's metadata, URL-encoded" $
            assertEqual "" "/buckets/b1/reservations?status=active&metadata=salmon-training%3Ar1" (holdsPath cfg "r1")
        , testCase "admit with no hold reserves the estimate, Strict, with the run's metadata and transaction id" $ do
            (calls, transport) <- fake [(holds, ok "[]"), (reserve, ok "{\"tag\":\"ReserveSuccess\",\"rsReservation\":{\"rvId\":\"h1\"}}")]
            v <- decide cfg t0 transport admit
            assertAllow v
            cs <- readIORef calls
            case [b | ("POST", p, Just b) <- cs, p == reserve] of
                [Object o] -> do
                    assertEqual "" (Just (object ["money" .= (90 :: Int)])) (KeyMap.lookup "rrvAmounts" o)
                    assertEqual "" (Just (object ["tag" .= ("Strict" :: Text)])) (KeyMap.lookup "rrvMode" o)
                    assertEqual "" (Just (object ["salmon-training" .= ("r1" :: Text)])) (KeyMap.lookup "rrvMetadata" o)
                    assertEqual "" (Just (String "salmon-training:r1:admit")) (KeyMap.lookup "rrvTransactionId" o)
                    -- 3600 s of training plus the 3600 s margin
                    assertEqual "" (Just (Aeson.toJSON (UTCTime (fromGregorian 2026 12 21) 7200))) (KeyMap.lookup "rrvExpiresAt" o)
                    assertEqual "no class unless configured" Nothing (KeyMap.lookup "rrvClass" o)
                other -> assertFailure (show other)
        , testCase "admit with the run's hold already active is yes without reserving again" $ do
            (calls, transport) <- fake [(holds, ok held)]
            assertAllow =<< decide cfg t0 transport admit
            cs <- readIORef calls
            assertEqual "" 1 (length cs)
        , testCase "admit refused: a shortfall, a depleted bucket, a transaction id seen before" $ do
            mapM_
                ( \answer -> do
                    (_, transport) <- fake [(holds, ok "[]"), (reserve, answer)]
                    assertDeny =<< decide cfg t0 transport admit
                )
                [ ok "{\"tag\":\"ReserveShortfall\",\"roShortfall\":{\"money\":40}}"
                , Right (Response 422 "{\"errCode\":\"depleted\",\"errMessage\":\"x\"}")
                , Right (Response 409 "{\"errCode\":\"transaction_id_used\"}")
                ]
        , testCase "admit undetermined: unreachable, a 401, a server error, an unreadable list" $ do
            mapM_
                ( \(listAnswer, reserveAnswer) -> do
                    (_, transport) <- fake [(holds, listAnswer), (reserve, reserveAnswer)]
                    assertUndetermined =<< decide cfg t0 transport admit
                )
                [ (Left "connection failed", ok "{}")
                , (ok "[]", Right (Response 401 "{\"errCode\":\"unauthorized\"}"))
                , (ok "[]", Right (Response 503 ""))
                , (ok "not json", ok "{}")
                ]
        , testCase "a 401's text is the status and code, not the body" $ do
            (_, transport) <- fake [(holds, ok "[]"), (reserve, Right (Response 401 "{\"errCode\":\"unauthorized\",\"errMessage\":\"key rpk_secret is revoked\"}"))]
            v <- decide cfg t0 transport admit
            assertBool (show v) (not ("rpk_secret" `Text.isInfixOf` renderVerdict v))
        , testCase "continue refreshes the hold to the rest of the run plus the margin" $ do
            (calls, transport) <- fake [(holds, ok held), (refresh, ok "{}")]
            assertAllow =<< decide cfg t0 transport admit{reqPhase = GateContinue, reqElapsedSeconds = 600, reqSpentMinor = 10}
            cs <- readIORef calls
            case [b | ("POST", p, Just b) <- cs, p == refresh] of
                [Object o] -> assertEqual "" (Just (Aeson.toJSON (UTCTime (fromGregorian 2026 12 21) (3000 + 3600)))) (KeyMap.lookup "rfrExpiresAt" o)
                other -> assertFailure (show other)
        , testCase "continue says no: no hold, spending past it, a lapsed refresh" $ do
            (_, t1) <- fake [(holds, ok "[]")]
            assertDeny =<< decide cfg t0 t1 admit{reqPhase = GateContinue}
            (_, t2) <- fake [(holds, ok held), (refresh, ok "{}")]
            assertDeny =<< decide cfg t0 t2 admit{reqPhase = GateContinue, reqSpentMinor = 91}
            (_, t3) <- fake [(holds, ok held), (refresh, Right (Response 404 "{\"errCode\":\"not_found\"}"))]
            assertDeny =<< decide cfg t0 t3 admit{reqPhase = GateContinue}
        , testCase "continue undetermined when Buckette cannot be asked" $ do
            (_, transport) <- fake [(holds, Left "timeout")]
            assertUndetermined =<< decide cfg t0 transport admit{reqPhase = GateContinue}
        , testCase "finish commits what was spent, never more than the hold; no hold is nothing to do" $ do
            (calls, transport) <- fake [(holds, ok held), (commit, ok "{}")]
            assertAllow =<< decide cfg t0 transport admit{reqPhase = GateFinish, reqSpentMinor = 120}
            cs <- readIORef calls
            case [b | ("POST", p, Just b) <- cs, p == commit] of
                [Object o] -> assertEqual "" (Just (object ["money" .= (90 :: Int)])) (KeyMap.lookup "crqAmounts" o)
                other -> assertFailure (show other)
            (calls', transport') <- fake [(holds, ok "[]")]
            assertAllow =<< decide cfg t0 transport' admit{reqPhase = GateFinish}
            assertEqual "" 1 . length =<< readIORef calls'
        , testCase "exit codes: 0 yes, 1 no, 2 undetermined" $ do
            assertEqual "" ExitSuccess (verdictExitCode (Allow ""))
            assertEqual "" (ExitFailure 1) (verdictExitCode (Deny ""))
            assertEqual "" (ExitFailure 2) (verdictExitCode (Undetermined ""))
        ]
  where
    holds = holdsPath cfg "r1"
    reserve = "/buckets/b1/reservations"
    refresh = "/buckets/b1/reservations/h1/refresh"
    commit = "/buckets/b1/reservations/h1/commit"
    held = "[{\"rvId\":\"h1\",\"rvAmounts\":{\"money\":90},\"rvExpiresAt\":null}]"

cfg :: Config
cfg = Config "https://buckette.invalid" "b1" "/nonexistent/key" "money" Nothing 3600

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 21) 0

admit :: GateRequest
admit = GateRequest GateAdmit "r1" 90 0 "USD" 0 3600

ok :: LByteString.ByteString -> Either Text Response
ok = Right . Response 200

-- | Answers by path; records every call. An unexpected path is a 599.
fake :: [(Text, Either Text Response)] -> IO (IORef [(ByteString.ByteString, Text, Maybe Value)], Transport)
fake answers = do
    calls <- newIORef []
    let t method path body = do
            modifyIORef' calls (<> [(method, path, body)])
            pure (maybe (Right (Response 599 "")) id (lookup path answers))
    pure (calls, t)

assertAllow, assertDeny, assertUndetermined :: Verdict -> IO ()
assertAllow v = case v of Allow _ -> pure (); other -> assertFailure (show other)
assertDeny v = case v of Deny _ -> pure (); other -> assertFailure (show other)
assertUndetermined v = case v of Undetermined _ -> pure (); other -> assertFailure (show other)
