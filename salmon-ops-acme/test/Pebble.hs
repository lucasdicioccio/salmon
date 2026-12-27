{- | @salmon-acme-example run serve@ as a real process, ordering from pebble
in a rootless podman container on the host's loopback: nothing binds a port
under 1024 and nothing leaves the machine. Pebble is told the ports it asks
for the proofs, signs for five minutes at a time, and knows the name from
its own @\/etc\/hosts@. The clients are @curl@ (checking the chain up to
pebble's root) and @openssl@.
-}
module Pebble (tests, pebbleImage) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, finally)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson (Value (..), eitherDecodeStrict)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bits ((.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import Data.Foldable (toList)
import Data.List (isInfixOf)
import Data.Maybe (isNothing, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Network.Socket (AddrInfo (..), SockAddr (..), SocketType (..), bind, close, defaultHints, getAddrInfo, getSocketName, openSocket)
import System.Directory (findExecutable)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (Handle, IOMode (..), hClose, hFlush, hPutStrLn, openFile, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, getProcessExitCode, proc, readProcess, readProcessWithExitCode, terminateProcess, waitForProcess)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

import Salmon.Actions.Serve.Acme (Places (..), certificateFile, keyFile, placesFor)

pebbleImage :: String
pebbleImage = "ghcr.io/letsencrypt/pebble:2.10.3"

tests :: TestTree
tests =
    testGroup
        "run serve against pebble (Layer 2)"
        [ testCase "http-01: first certificate, renewal, restart without an order, an authority that is gone" (against "http-01")
        , testCase "tls-alpn-01: the same" (against "tls-alpn-01")
        ]

name :: String
name = "salmon.example.org"

-- | A certificate's life here, in seconds: renewed after 200.
life :: Int
life = 300

against :: String -> Assertion
against challenge = do
    missing <- filterMissing ["podman", "curl", "openssl", "salmon-acme-example"]
    image <- maybe pebbleImage id <$> lookupEnv "SALMON_TEST_PEBBLE_IMAGE"
    here <- if null missing then (\(c, _, _) -> c == ExitSuccess) <$> readProcessWithExitCode "podman" ["image", "exists", image] "" else pure False
    case (missing, here) of
        ([], True) -> withSystemTempDirectory "salmon-acme-pebble" (scenario challenge image)
        ([], False) -> hPutStrLn stderr ("SKIPPED: " <> image <> " is not pulled; this Layer 2 test needs it to run for real")
        _ -> hPutStrLn stderr ("SKIPPED: not on PATH: " <> unwords missing)
  where
    filterMissing exes = concat <$> mapM (\e -> (\f -> [e | isNothing f]) <$> findExecutable e) exes

data World = World
    { wDir :: FilePath
    , wDirectory :: String
    , wAcme :: Int
    , wAdmin :: Int
    , wPlain :: Int
    -- ^ what pebble takes for port 80
    , wTls :: Int
    -- ^ what pebble takes for port 443, and where the server listens
    , wContainer :: String
    }

scenario :: String -> String -> FilePath -> Assertion
scenario challenge image dir = do
    ports <- freePorts 4
    (acme, admin, plain, tls) <- case ports of
        [a, b, c, d] -> pure (a, b, c, d)
        _ -> assertFailure "no free ports"
    let w = World dir ("https://localhost:" <> show acme <> "/dir") acme admin plain tls ("salmon-acme-test-" <> show acme)
        token = "correct-horse-battery-staple"
        log1 = dir </> "first.log"
        log2 = dir </> "second.log"
        kept = dir </> "kept.txt"
        places = placesFor (dir </> "state") (Text.pack w.wDirectory)
        secrets = [places.placeAccount, keyFile places (Text.pack name)]
        api = curl w ["-H", "Authorization: Bearer " <> token]
        orders = (\(_, o, e) -> length (filter ("Added order" `isInfixOf`) (lines (o <> e)))) <$> readProcessWithExitCode "podman" ["logs", w.wContainer] ""
    writeFile (dir </> "token") token
    setFileMode (dir </> "token") 0o600
    withPebble image w $ do
        (old, renewed) <- withServe challenge w log1 $ \typed ph -> do
            hPutStrLn typed ("up --file " <> kept <> " --text hello") >> hFlush typed
            within 90 "a first certificate" ((== 200) . fst <$> api "/status")
            (_, status) <- api "/status"
            assertEqual "the status says it" [("serving", True)] (certificatesIn status)
            assertEqual "the declared file" "hello" =<< readFile kept
            old <- serialShown w
            assertEqual "one order" 1 =<< orders
            forM_ secrets $ \f -> assertEqual f 0o600 =<< modeOf f

            -- nothing without the token, on any listener
            assertEqual "TLS without the token" 401 . fst =<< curl w [] "/status"
            when (challenge == "http-01") $
                forM_ ["/", "/status", "/dag", "/events", "/auth", "/.well-known/acme-challenge/unknown"] $ \path ->
                    assertEqual ("over HTTP: " <> path) (404, "not found\n") =<< plainly w ["-H", "Authorization: Bearer " <> token] path
            -- a proof is shown while an order asks for it, and not else
            (_, shown, _) <- readProcessWithExitCode "openssl" ["s_client", "-connect", "127.0.0.1:" <> show w.wTls, "-servername", name, "-alpn", "acme-tls/1"] ""
            when (challenge == "tls-alpn-01") $ assertBool "no certificate for acme-tls/1 without an order" (not ("BEGIN CERTIFICATE" `isInfixOf` shown))

            -- a stream opened now is still open when the certificate changes
            bracket (streaming w token (dir </> "events")) (\s -> terminateProcess s >> void (waitForProcess s)) $ \stream -> do
                within life "a renewal" ((/= old) <$> serialShown w)
                assertEqual "two orders" 2 =<< orders
                within 10 "the change on the stream" ((\e -> length (filter ("\"state\":\"serving\"" `isInfixOf`) (lines e)) >= 2) <$> readNow (dir </> "events"))
                assertEqual "the stream is open" True . isNothing =<< getProcessExitCode stream
            assertEqual "the server never stopped" True . isNothing =<< getProcessExitCode ph
            assertEqual "and serves" 200 . fst =<< api "/status"
            assertEqual "the declared file is still kept" "hello" =<< readFile kept
            renewed <- serialShown w
            hPutStrLn typed "quit" >> hFlush typed
            ended <- timeout 20000000 (waitForProcess ph)
            assertEqual "quit ends it" (Just ExitSuccess) ended
            pure (old, renewed)

        withServe challenge w log2 $ \_ ph -> do
            within 30 "the stored certificate" ((== 200) . fst <$> api "/status")
            assertEqual "is the renewed one" renewed =<< serialShown w
            assertBool "not the first" (renewed /= old)
            assertEqual "a restart orders nothing" 2 =<< orders

            -- the authority goes away before the next renewal
            _ <- readProcess "podman" ["stop", "-t", "1", w.wContainer] ""
            within life "a failure that is said" ((\s -> map fst (certificatesIn s) == ["failed"]) . snd <$> api "/status")
            (code, status) <- api "/status"
            assertEqual "the old certificate is in use" (200, [("failed", True)]) (code, certificatesIn status)
            assertEqual "the same one" renewed =<< serialShown w
            assertEqual "the server runs" True . isNothing =<< getProcessExitCode ph

    said <- (<>) <$> readFile log1 <*> readFile log2
    putStrLn (unlines (filter ("certificate" `isInfixOf`) (lines said)))
    key <- ByteString.readFile (keyFile places (Text.pack name))
    account <- ByteString.readFile places.placeAccount
    assertBool "the failure is in the log" ("the last order failed" `isInfixOf` said)
    assertBool "a certificate on disk" . ("BEGIN CERTIFICATE" `ByteString.isInfixOf`) =<< ByteString.readFile (certificateFile places (Text.pack name))
    -- no line of the key, and no member of the account's
    let private = filter ((> 40) . length) (lines (Char8.unpack key)) <> [Text.unpack v | Right (Object o) <- [eitherDecodeStrict account], k <- ["d", "p", "q"], Just (String v) <- [KeyMap.lookup k o]]
    assertBool "there is something to look for" (length private > 10)
    forM_ private $ \p -> assertBool "no key in the log" (not (p `isInfixOf` said))
    assertBool "nor the token" (not (token `isInfixOf` said))

certificatesIn :: Value -> [(Text, Bool)]
certificatesIn (Object o)
    | Just (Array cs) <- KeyMap.lookup "certificates" o =
        [(st, KeyMap.lookup "valid_until" c /= Just Null) | Object c <- toList cs, Just (String st) <- [KeyMap.lookup (Key.fromText "state") c]]
certificatesIn _ = []

-------------------------------------------------------------------------------

withPebble :: String -> World -> IO a -> IO a
withPebble image w act = do
    writeFile (w.wDir </> "pebble.json") $
        unlines
            [ "{\"pebble\": {"
            , "  \"listenAddress\": \"127.0.0.1:" <> show w.wAcme <> "\","
            , "  \"managementListenAddress\": \"127.0.0.1:" <> show w.wAdmin <> "\","
            , "  \"certificate\": \"test/certs/localhost/cert.pem\","
            , "  \"privateKey\": \"test/certs/localhost/key.pem\","
            , "  \"httpPort\": " <> show w.wPlain <> ", \"tlsPort\": " <> show w.wTls <> ", \"ocspResponderURL\": \"\","
            , "  \"externalAccountBindingRequired\": false,"
            , "  \"profiles\": {\"default\": {\"description\": \"short\", \"validityPeriod\": " <> show life <> "}}"
            , "}}"
            ]
    let up = do
            _ <-
                readProcess
                    "podman"
                    ( ["run", "-d", "--name", w.wContainer, "--network", "host", "--add-host", name <> ":127.0.0.1"]
                        <> ["-e", "PEBBLE_VA_NOSLEEP=1", "-e", "PEBBLE_AUTHZREUSE=0"]
                        <> ["-v", (w.wDir </> "pebble.json") <> ":/test/config/salmon.json:ro,Z", image, "-config", "/test/config/salmon.json"]
                    )
                    ""
            _ <- readProcess "podman" ["cp", w.wContainer <> ":/test/certs/pebble.minica.pem", w.wDir </> "minica.pem"] ""
            within 30 "pebble" $ do
                (code, root, _) <- readProcessWithExitCode "curl" ["-sf", "--cacert", w.wDir </> "minica.pem", "https://localhost:" <> show w.wAdmin <> "/roots/0"] ""
                when (code == ExitSuccess) $ writeFile (w.wDir </> "root.pem") root
                pure (code == ExitSuccess)
        down = void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", w.wContainer] "")
    (up >> act) `finally` down

-- | The example binary, its input a pipe and everything it says in a file.
withServe :: String -> World -> FilePath -> (Handle -> ProcessHandle -> IO a) -> IO a
withServe challenge w logFile act = do
    env0 <- getEnvironment
    out <- openFile logFile WriteMode
    bracket
        ( createProcess
            (proc "salmon-acme-example" args)
                { std_in = CreatePipe
                , std_out = UseHandle out
                , std_err = UseHandle out
                , close_fds = True
                , -- pebble's own certificate is signed by an authority of its own
                  env = Just (("SYSTEM_CERTIFICATE_PATH", w.wDir </> "minica.pem") : filter ((/= "SYSTEM_CERTIFICATE_PATH") . fst) env0)
                }
        )
        (\(i, _, _, ph) -> mapM_ hClose i >> terminateProcess ph >> void (waitForProcess ph))
        ( \(i, _, _, ph) -> case i of
            Just typed -> act typed ph
            Nothing -> assertFailure "no input"
        )
  where
    args =
        ["run", "serve", "--http-tcp", "127.0.0.1:" <> show w.wTls, "--token-file", w.wDir </> "token"]
            <> ["--acme-domain", name, "--acme-contact", "ops@example.org", "--acme-directory", w.wDirectory, "--acme-state-dir", w.wDir </> "state", "--acme-challenge", challenge]
            <> (if challenge == "http-01" then ["--acme-http", "127.0.0.1:" <> show w.wPlain] else [])

-- | A read over TLS: its status, 0 when there was no answer, and its JSON.
curl :: World -> [String] -> String -> IO (Int, Value)
curl w extra path = do
    (_, out, _) <- readProcessWithExitCode "curl" (tlsArgs w <> extra <> ["-m", "10", "-w", "\n%{http_code}", "https://" <> name <> ":" <> show w.wTls <> path]) ""
    let (code, body) = splitCode out
    pure (code, either (const Null) id (eitherDecodeStrict (Char8.pack body)))

plainly :: World -> [String] -> String -> IO (Int, String)
plainly w extra path = do
    (_, out, _) <- readProcessWithExitCode "curl" (["-s", "-m", "10"] <> extra <> ["-w", "\n%{http_code}", "http://127.0.0.1:" <> show w.wPlain <> path]) ""
    pure (splitCode out)

splitCode :: String -> (Int, String)
splitCode out =
    let (codeRev, rest) = break (== '\n') (reverse out)
     in (maybe 0 fst (listToMaybe (reads (reverse codeRev))), reverse (drop 1 rest))

tlsArgs :: World -> [String]
tlsArgs w = ["-s", "--cacert", w.wDir </> "root.pem", "--resolve", name <> ":" <> show w.wTls <> ":127.0.0.1"]

streaming :: World -> String -> FilePath -> IO ProcessHandle
streaming w token file = do
    out <- openFile file WriteMode
    (_, _, _, ph) <- createProcess (proc "curl" (tlsArgs w <> ["-N", "-H", "Authorization: Bearer " <> token, "https://" <> name <> ":" <> show w.wTls <> "/events?since=0"])){std_in = NoStream, std_out = UseHandle out, close_fds = True}
    pure ph

readNow :: FilePath -> IO String
readNow file = Char8.unpack <$> ByteString.readFile file

-- | The serial number of the certificate a new connection is shown.
serialShown :: World -> IO String
serialShown w = do
    (_, out, _) <- readProcessWithExitCode "openssl" ["s_client", "-connect", "127.0.0.1:" <> show w.wTls, "-servername", name] ""
    (code, s, _) <- readProcessWithExitCode "openssl" ["x509", "-noout", "-serial"] out
    unless (code == ExitSuccess) $ assertFailure "no certificate shown"
    pure s

modeOf :: FilePath -> IO Int
modeOf p = (\st -> fromIntegral (fileMode st .&. 0o777)) <$> getFileStatus p

within :: Int -> String -> IO Bool -> IO ()
within seconds what ok = go (seconds * 2)
  where
    go n = do
        yes <- ok
        unless yes $
            if n <= 0 then assertFailure ("not within " <> show seconds <> "s: " <> what) else threadDelay 500000 >> go (n - 1 :: Int)

-- | Ports nothing listens on now, all different.
freePorts :: Int -> IO [Int]
freePorts n = do
    addrs <- getAddrInfo (Just defaultHints{addrSocketType = Stream}) (Just "127.0.0.1") (Just "0")
    case addrs of
        [] -> pure []
        (a : _) -> bracket (mapM (const (openSocket a >>= \s -> s <$ bind s (addrAddress a))) [1 .. n]) (mapM_ close) (mapM (fmap portOf . getSocketName))
  where
    portOf (SockAddrInet p _) = fromIntegral p
    portOf _ = 0
