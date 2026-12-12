{-# LANGUAGE ScopedTypeVariables #-}

{- | "SreBox.KitchenSinkRefresh": the rendered @curl@ configuration, the
token checks, and calls over the real @curl@ to a small warp server that
answers what kitchen-sink's refresh hook answers (kitchen-sink PR 61,
@KitchenSink.Engine.RefreshHook@: 202 to a @POST@ with the right bearer
token, 401 otherwise, 405 to another method). Loopback only. Skipped, loudly,
without @curl@.
-}
module Test.KitchenSinkRefreshSpec (tests) where

import Control.Exception (SomeException, displayException, try)
import qualified Data.ByteString.Char8 as C8
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.Text as Text
import qualified Network.HTTP.Types as HTTP
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.Process (CmdSpec (..), cmdspec)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Reporter (ReporterM (..))
import SreBox.KitchenSinkRefresh
import Test.Harness (requireExecutable, withTempDir)

secret :: String
secret = "s3cr3t-\"token\"\\x"

tests :: TestTree
tests =
    testGroup
        "SreBox.KitchenSinkRefresh"
        [ testCase "the token is in the stdin configuration, argv holds only the URL" $ do
            let h = RefreshHook "https://site.example/_kitchen-sink/refresh" "/run/secrets/ks-refresh-token" Nothing
                Binary.Command mk = refreshCurl
            assertEqual "" ["-K", "-", "https://site.example/_kitchen-sink/refresh"] (argsOf (mk h))
            assertEqual
                ""
                ( Text.unlines
                    [ "silent"
                    , "show-error"
                    , "fail"
                    , "request = POST"
                    , "max-time = 30"
                    , "header = \"Authorization: Bearer a\\\"b\\\\c\""
                    ]
                )
                (refreshCurlConfig h "a\"b\\c")
        , testCase "a CA bundle is passed when given" $
            assertBool
                ""
                ( "cacert = \"/etc/ca.pem\"\n"
                    `Text.isInfixOf` refreshCurlConfig (RefreshHook "https://x/" "/t" (Just "/etc/ca.pem")) "t"
                )
        , testCase "notes name the URL and the token's path, not the token" $
            assertEqual
                ""
                "refresh hook: POST https://x/_kitchen-sink/refresh (bearer token from /run/t)"
                (refreshHookNote (RefreshHook ("https://x" <> defaultRefreshPath) "/run/t" Nothing))
        , testCase "token: first line, trimmed; empty and control characters refused" $ do
            assertEqual "" (Right "abc") (validRefreshToken "/t" "  abc \nignored\n")
            assertEqual "" (Left (RefreshTokenEmpty "/t")) (validRefreshToken "/t" "\n")
            assertEqual "" (Left (RefreshTokenControlCharacter "/t")) (validRefreshToken "/t" "ab\rc\n")
            assertEqual "" (Left (RefreshTokenControlCharacter "/t")) (validRefreshToken "/t" "a\tb")
            assertEqual "the refusal does not say the token" "the refresh token in /t holds a control character" (show (RefreshTokenControlCharacter "/t"))
        , testCase "against a fake hook, over the real curl: called only when pending, a refusal fails and keeps it pending" fakeHook
        ]
  where
    argsOf p = case cmdspec p of
        RawCommand _ as -> as
        ShellCommand _ -> []

-- | kitchen-sink's hook, as read in its source: counts the accepted calls.
fakeApp :: IORef Int -> Wai.Application
fakeApp calls req respond =
    case (Wai.requestMethod req, Wai.pathInfo req) of
        (m, ["_kitchen-sink", "refresh"])
            | m /= "POST" -> respond (Wai.responseLBS HTTP.status405 [("Allow", "POST")] "use POST")
            | lookup "Authorization" (Wai.requestHeaders req) == Just (C8.pack ("Bearer " <> secret)) -> do
                atomicModifyIORef' calls (\n -> (n + 1, ()))
                respond (Wai.responseLBS HTTP.status202 [] "refresh scheduled")
            | otherwise -> respond (Wai.responseLBS HTTP.status401 [("WWW-Authenticate", "Bearer")] "unauthorized")
        _ -> respond (Wai.responseLBS HTTP.status404 [] "no")

fakeHook :: IO ()
fakeHook = requireExecutable "curl" $ withTempDir $ \tmp -> do
    calls <- newIORef (0 :: Int)
    reports <- newIORef []
    let tokenFile = tmp </> "token"
        pending = tmp </> "site.refresh-pending"
        r = ReporterM (\rep -> atomicModifyIORef' reports (\xs -> (show (rep :: Binary.Report) : xs, ())))
    writeFile tokenFile (secret <> "\n")
    Warp.testWithApplication (pure (fakeApp calls)) $ \port -> do
        let url = Text.pack ("http://127.0.0.1:" <> show port) <> defaultRefreshPath
            hook = RefreshHook url tokenFile Nothing
            fire = firePendingRefresh r pending [hook]
        assertEqual "nothing pending, nothing called" False =<< fire
        assertEqual "no call" 0 =<< readIORef calls
        markRefreshPending pending "abc"
        assertEqual "pending: called" True =<< fire
        assertEqual "one call" 1 =<< readIORef calls
        assertEqual "the marker is gone" False =<< doesFileExist pending
        assertEqual "not twice" False =<< fire
        assertEqual "no hooks: nothing called, marker left" False =<< (markRefreshPending pending "def" >> firePendingRefresh r pending [])
        assertEqual "still pending" True =<< doesFileExist pending

        writeFile tokenFile "a-wrong-token\n"
        refused <- try fire
        case refused of
            Left (e :: SomeException) -> assertBool "the failure does not carry the token" (not ("wrong-token" `isInfixOf` displayException e))
            Right _ -> assertBool "a 401 must fail" False
        assertEqual "kept pending after a refusal" True =<< doesFileExist pending
        assertEqual "the refused call was not counted" 1 =<< readIORef calls

        writeFile tokenFile (secret <> "\n")
        assertEqual "the next pass calls it again" True =<< fire
        assertEqual "two calls" 2 =<< readIORef calls

        writeFile tokenFile "\n"
        markRefreshPending pending "ghi"
        emptyTok <- try fire :: IO (Either RefreshTokenProblem Bool)
        assertEqual "an empty token file is refused before any call" (Left (RefreshTokenEmpty tokenFile)) emptyTok
        assertEqual "no third call" 2 =<< readIORef calls
    seen <- readIORef reports
    assertBool "some reports" (not (null seen))
    assertBool "no report carries the token" (not (any (\s -> "s3cr3t" `isInfixOf` s || "wrong-token" `isInfixOf` s) seen))
