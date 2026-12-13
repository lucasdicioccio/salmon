{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 2: ACME DNS-01 orders through @acme-not-a-joke@ against a local
ACME CA (Let's Encrypt's @pebble@, in a disposable rootless podman
container) whose DNS-01 lookups go to a local @microdns@ process. F2 of
specs/self-hosted-tunnel.md: can the edge get a wildcard certificate this
way, and if not, does one certificate per route name work.

What it shows (see the spec's 4.4.1 and the module notes, "ACME over
microdns, tested against pebble"):

* @*.<apex>@ alone, one identifier, through "SreBox.CertSigning"'s
  'acmeSignWith' (the recipe, with the salmon nodes of
  "Salmon.Builtin.Nodes.Acme") and a CSR with a @subjectAltName@: issued.
  With 'acmeSign''s CN-only CSR, the challenge passes and pebble refuses the
  CSR at finalize.
* @*.<apex>@ and @<apex>@ in one order: two authorizations, two TXT values
  at the same @_acme-challenge.<apex>@; microdns's API keeps only the last
  one posted, so the first authorization fails and so does the order. The
  salmon node orders one identifier only, so this case drives
  @acme-not-a-joke@'s dance directly, with a CSR naming both.
* The per-route-name fallback: one 'acmeSignWith' per route, each posting
  its own @_acme-challenge.<route>@: issued.
* A failed order fails 'up' (it used to return normally).

Nothing here talks to a public CA: the directory is pebble's, on loopback.

Needs, else every case is skipped loudly (reported as passing):

* @podman@ on the PATH, and pebble's image already pulled
  ('pebbleImage', or @SALMON_TEST_PEBBLE_IMAGE@): the test never pulls;
* a @microdns@ binary: @SALMON_TEST_MICRODNS@, else @microdns@ on the PATH
  (built from https://github.com/lucasdicioccio/microdns, as
  @SreBox.CabalBuilding.microDNS@ does);
* @openssl@ on the PATH.

Pebble runs with @--network host@ (so that it reaches microdns on loopback)
and listens on loopback only; @PEBBLE_VA_NOSLEEP@, no nonce rejection and no
authorization reuse, so every order validates its own challenges.

One shim stands between @acme-not-a-joke-0.2@ and pebble, about the
directory only ('directoryShim'): the library fetches @<base>directory@ (Let's
Encrypt's layout; pebble serves @/dir@), and its 'Acme.NotAJoke.Api.Meta.Meta'
requires @meta.website@, @meta.caaIdentities@ and @meta.termsOfService@, all
optional in RFC 8555 (pebble 2.10.3 omits @website@, 2.9.0 also
@caaIdentities@; the library fails with @key "website" not found@ against
pebble as is). The shim serves pebble's own directory with the missing ones
added; every other request goes to pebble at the URLs that directory lists.

The image is pebble 2.9.0, not the latest 2.10.3: 2.10 offers a
@dns-persist-01@ challenge in every authorization, a draft type with no
@token@, and @acme-not-a-joke-0.2@ reads every challenge of an authorization
with a required @token@, so the whole authorization is unreadable ("could not
read authorization") and no order goes through. 2.9.0 offers
@dns-account-01@ (also a draft type, but with a token), which the library
reads as an unknown type and skips.
-}
module Test.AcmeMicrodnsSpec (tests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM, unless, void, when)
import Data.Aeson (Value (..), decode, encode)
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.Functor.Identity (runIdentity)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Maybe (fromJust, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.TLS as HTTPS
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Process (getProcessID)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, proc, readProcessWithExitCode, terminateProcess, waitForProcess)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Acme.NotAJoke.Api.Authorization (AuthorizationIdentifier (..), AuthorizationInspected (..))
import Acme.NotAJoke.Api.CSR (CSR (..))
import Acme.NotAJoke.Api.Order (OrderIdentifier (..), OrderInspected (..), OrderType (..), createOrder)
import Acme.NotAJoke.Api.Account (fetchAccount)
import Acme.NotAJoke.CertManagement (loadDER)
import Acme.NotAJoke.Client (AcmeAuthorization (..), dns01RecordName)
import Acme.NotAJoke.Dancer (AcmeDancer (..), DanceStep (..), runAcmeDance_dns01, showProof)
import Acme.NotAJoke.KeyManagement (loadJWKFile)

import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import Salmon.Op.Actions (Actions (..))
import Salmon.Op.OpGraph (OpGraph (..))
import qualified Salmon.Builtin.Nodes.Acme as Acme
import qualified Salmon.Builtin.Nodes.Certificates as Certs
import qualified Salmon.Builtin.Nodes.Keys as Keys
import Salmon.Reporter (ReporterM (..), silent)
import SreBox.CertSigning (AcmeConfig (..), CsrNames (..), acmeSignWith)
import SreBox.MicroDNS (MicroDNSConfig (..))
import qualified SreBox.MicroDNS as MicroDNS

-- | The image the test expects to be pulled already. Not 2.10: see the module header.
pebbleImage :: String
pebbleImage = "ghcr.io/letsencrypt/pebble:2.9.0"

-- | The zone microdns serves; the DNS-01 names sit under it.
apex :: Text
apex = "tun.example.test"

data Env = Env
    { envBaseUrl :: Text
    , envMicrodnsWeb :: Int
    , envSecret :: ByteString.ByteString
    , envWork :: FilePath
    }

tests :: TestTree
tests =
    withResource acquire release $ \getEnv ->
        testGroup
            "ACME DNS-01 over microdns, against pebble (Layer 2)"
            [ testCase "a wildcard alone (*.apex, one identifier, a SAN CSR) is issued through acmeSignWith" $
                withEnv getEnv wildcardAlone
            , testCase "acmeSign's CN-only CSR: the challenge passes, pebble refuses the CSR" $
                withEnv getEnv commonNameOnly
            , testCase "a wildcard with its apex fails: microdns keeps one TXT value per name" $
                withEnv getEnv wildcardWithApex
            , testCase "the per-route-name fallback: one order per route name, each issued" $
                withEnv getEnv perRouteNames
            , testCase "a failed order fails up" $
                withEnv getEnv failedOrderFailsUp
            ]

-------------------------------------------------------------------------------
-- set-up

{- | Either the running pebble and microdns, or why they could not be
started (then every case prints SKIPPED). The work directory lives as long as
the group: 'withResource' cannot bracket a 'withSystemTempDirectory'.
-}
type Resource = Either String (Env, IO ())

acquire :: IO Resource
acquire = do
    missing <- prerequisites
    case missing of
        Left why -> pure (Left why)
        Right (image, microdns) -> do
            (tmpdir, cleanTmp) <- tempDir
            base <- pickPortBase
            let dnsPort = base
                webPort = base + 1
                acmePort = base + 2
                mgmtPort = base + 3
                secretPath = tmpdir </> "hmac.secret"
                zonePath = tmpdir </> "zone.mzone"
                configPath = tmpdir </> "pebble-config.json"
                minicaPath = tmpdir </> "pebble.minica.pem"
                cname = "salmon-test-pebble-" <> show base
            ByteString.writeFile secretPath "f2-throwaway-hmac-secret"
            writeFile zonePath $
                unlines
                    [ "A " <> Text.unpack apex <> ". 127.0.0.1"
                    , "A ns." <> Text.unpack apex <> ". 127.0.0.1"
                    ]
            writeFile configPath (pebbleConfig acmePort mgmtPort)
            mdns <- startMicrodns microdns tmpdir dnsPort webPort secretPath zonePath
            started <-
                try $ do
                    podman
                        [ "run"
                        , "-d"
                        , "--rm"
                        , "--name"
                        , cname
                        , "--network"
                        , "host"
                        , "-e"
                        , "PEBBLE_VA_NOSLEEP=1"
                        , "-e"
                        , "PEBBLE_WFE_NONCEREJECT=0"
                        , "-e"
                        , "PEBBLE_AUTHZREUSE=0"
                        , "-v"
                        , configPath <> ":/test/config/salmon-f2.json:ro,Z"
                        , image
                        , "-config"
                        , "/test/config/salmon-f2.json"
                        , "-dnsserver"
                        , "127.0.0.1:" <> show dnsPort
                        ]
                    podman ["cp", cname <> ":/test/certs/pebble.minica.pem", minicaPath]
                    manager <- MicroDNS.makeTlsManagerForSelfSigned "localhost" minicaPath
                    case manager of
                        Nothing -> ioError (userError "could not read pebble's minica certificate")
                        Just m -> HTTPS.setGlobalManager m
                    waitFor "pebble's directory" $ httpOk ("https://localhost:" <> show acmePort <> "/dir")
                    waitFor "microdns's web API" $ httpOk ("http://127.0.0.1:" <> show webPort <> "/registrations")
                    directoryShim ("https://localhost:" <> show acmePort <> "/dir")
            let stop = do
                    either (const $ pure ()) snd started
                    void $ readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", cname] ""
                    stopProcess mdns
                    cleanTmp
            case started of
                Left (e :: SomeException) -> do
                    logs <- readProcessWithExitCode "podman" ["logs", cname] ""
                    stop
                    ioError (userError $ "starting pebble/microdns failed: " <> show e <> "\n" <> show logs)
                Right (shimPort, _) ->
                    pure $
                        Right
                            ( Env
                                { envBaseUrl = Text.pack ("http://127.0.0.1:" <> show shimPort <> "/")
                                , envMicrodnsWeb = webPort
                                , envSecret = "f2-throwaway-hmac-secret"
                                , envWork = tmpdir
                                }
                            , stop
                            )

release :: Resource -> IO ()
release (Left _) = pure ()
release (Right (_, stop)) = stop

withEnv :: IO Resource -> (Env -> IO ()) -> IO ()
withEnv getEnv act = do
    r <- getEnv
    case r of
        Left why -> hPutStrLn stderr $ "SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real"
        Right (env, _) -> act env

prerequisites :: IO (Either String (String, FilePath))
prerequisites = do
    hasPodman <- isJust <$> findExecutable "podman"
    hasOpenssl <- isJust <$> findExecutable "openssl"
    image <- maybe pebbleImage id <$> lookupEnv "SALMON_TEST_PEBBLE_IMAGE"
    microdnsEnv <- lookupEnv "SALMON_TEST_MICRODNS"
    microdns <- maybe (findExecutable "microdns") (pure . Just) microdnsEnv
    if not hasPodman
        then pure (Left "`podman` not found on PATH")
        else
            if not hasOpenssl
                then pure (Left "`openssl` not found on PATH")
                else do
                    (code, _, _) <- readProcessWithExitCode "podman" ["image", "exists", image] ""
                    case (code, microdns) of
                        (ExitFailure _, _) -> pure (Left $ "pebble's image " <> image <> " is not pulled (podman pull " <> image <> ")")
                        (_, Nothing) -> pure (Left "no microdns binary (SALMON_TEST_MICRODNS or `microdns` on PATH)")
                        (ExitSuccess, Just bin) -> do
                            ok <- doesFileExist bin
                            pure $ if ok then Right (image, bin) else Left ("SALMON_TEST_MICRODNS=" <> bin <> " does not exist")

tempDir :: IO (FilePath, IO ())
tempDir = do
    (code, out, err) <- readProcessWithExitCode "mktemp" ["-d", "-t", "salmon-acme-f2.XXXXXX"] ""
    unless (code == ExitSuccess) $ ioError (userError $ "mktemp: " <> err)
    let dir = takeWhile (/= '\n') out
    pure (dir, void $ readProcessWithExitCode "rm" ["-rf", dir] "")

-- | Four consecutive ports, picked from the pid and the clock.
pickPortBase :: IO Int
pickPortBase = do
    pid <- getProcessID
    t <- getPOSIXTime
    pure $ 20000 + 4 * ((fromIntegral pid * 7919 + floor (t * 1000)) `mod` 10000)

{- | Serves pebble's directory, with the @meta@ fields it lacks added, at
@http://127.0.0.1:<port>/directory@ (any path, in fact): returns the port and
how to stop. See the module header for why.
-}
directoryShim :: String -> IO (Int, IO ())
directoryShim pebbleDir = do
    m <- HTTPS.getGlobalManager
    req <- HTTP.parseRequest pebbleDir
    rsp <- HTTP.httpLbs req{HTTP.requestHeaders = [("User-Agent", "salmon-test")]} m
    body <- case decode (HTTP.responseBody rsp) of
        Just (Object dir) ->
            pure $ encode $ Object $ maybe dir (\meta -> KeyMap.insert "meta" (addRequired meta) dir) (KeyMap.lookup "meta" dir)
        _ -> ioError (userError $ "pebble's directory is not an object: " <> LBS8.unpack (HTTP.responseBody rsp))
    let reply =
            LBS.toStrict $
                "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nConnection: close\r\nContent-Length: "
                    <> LBS8.pack (show (LBS.length body))
                    <> "\r\n\r\n"
                    <> body
    sock <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
    Socket.withFdSocket sock Socket.setCloseOnExecIfNeeded
    Socket.setSocketOption sock Socket.ReuseAddr 1
    Socket.bind sock (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    Socket.listen sock 16
    port <- Socket.socketPort sock
    let serve = do
            (conn, _) <- Socket.accept sock
            Socket.withFdSocket conn Socket.setCloseOnExecIfNeeded
            void $ forkIO $ (void (SocketBS.recv conn 65536) >> SocketBS.sendAll conn reply) `finally` Socket.close conn
            serve
    tid <- forkIO serve
    pure (fromIntegral port, killThread tid >> Socket.close sock)
  where
    -- only the fields acme-not-a-joke-0.2 requires and pebble may omit
    addRequired (Object meta) =
        Object $
            KeyMap.unionWith
                const
                meta
                ( KeyMap.fromList
                    [ ("website", String "https://github.com/letsencrypt/pebble")
                    , ("caaIdentities", Array mempty)
                    , ("termsOfService", String "data:text/plain,none")
                    ]
                )
    addRequired other = other

pebbleConfig :: Int -> Int -> String
pebbleConfig acmePort mgmtPort =
    unlines
        [ "{\"pebble\": {"
        , "  \"listenAddress\": \"127.0.0.1:" <> show acmePort <> "\","
        , "  \"managementListenAddress\": \"127.0.0.1:" <> show mgmtPort <> "\","
        , "  \"certificate\": \"test/certs/localhost/cert.pem\","
        , "  \"privateKey\": \"test/certs/localhost/key.pem\","
        , "  \"httpPort\": 5002, \"tlsPort\": 5001, \"ocspResponderURL\": \"\","
        , "  \"externalAccountBindingRequired\": false"
        , "}}"
        ]

{- | microdns as a child with no stdin (the shell redirects its output, so
this process opens no file a concurrent child could inherit).
-}
startMicrodns :: FilePath -> FilePath -> Int -> Int -> FilePath -> FilePath -> IO ProcessHandle
startMicrodns bin dir dnsPort webPort secretPath zonePath = do
    let script = "exec \"$0\" plain --dnsPort \"$1\" --dnsApex \"$2\" --webHmacSecretFile \"$3\" --webPort \"$4\" --zoneFile \"$5\" >\"$6\" 2>&1"
    (_, _, _, ph) <-
        createProcess
            (proc "sh" ["-c", script, bin, show dnsPort, Text.unpack apex <> ".", secretPath, show webPort, zonePath, dir </> "microdns.log"])
                { std_in = NoStream
                }
    pure ph

stopProcess :: ProcessHandle -> IO ()
stopProcess ph = terminateProcess ph >> void (waitForProcess ph)

podman :: [String] -> IO ()
podman args = do
    (code, out, err) <- readProcessWithExitCode "podman" args ""
    unless (code == ExitSuccess) $
        ioError (userError $ "podman " <> unwords args <> ": " <> out <> err)

httpOk :: String -> IO Bool
httpOk url = do
    m <- HTTPS.getGlobalManager
    req <- HTTP.parseRequest url
    r <- try (HTTP.httpLbs req m) :: IO (Either SomeException (HTTP.Response LBS.ByteString))
    pure $ case r of
        -- any answer will do: the server is listening
        Right _ -> True
        Left _ -> False

waitFor :: String -> IO Bool -> IO ()
waitFor what probe = go (60 :: Int)
  where
    go 0 = ioError (userError $ what <> " did not answer within 30s")
    go n = do
        ok <- probe
        unless ok $ threadDelay 500000 >> go (n - 1)

-------------------------------------------------------------------------------
-- microdns's TXT API, as microdns_cfg_postTxt

{- | Posts a TXT value at a leaf under the apex: what an edge's
'microdns_cfg_postTxt' does (over TLS there; microdns runs @plain@ here).
-}
postTxt :: Env -> Text -> Text -> IO ()
postTxt env leaf value = do
    m <- HTTP.newManager HTTP.defaultManagerSettings
    req0 <- HTTP.parseRequest $ "http://127.0.0.1:" <> show env.envMicrodnsWeb <> "/register/txt/" <> Text.unpack leaf <> "/" <> Text.unpack value
    let req = req0{HTTP.method = "POST", HTTP.requestHeaders = [MicroDNS.hmacHeader env.envSecret leaf]}
    rsp <- HTTP.httpLbs req m
    unless (HTTP.responseStatus rsp == toEnum 200) $
        ioError (userError $ "microdns refused the TXT at " <> Text.unpack leaf <> ": " <> show (HTTP.responseStatus rsp))

-------------------------------------------------------------------------------
-- the salmon side

accountFor :: Env -> FilePath -> Acme.Account
accountFor env dir =
    Acme.Account
        { Acme.accountBaseUrl = env.envBaseUrl
        , Acme.accountKey = Keys.JWKKeyPair Keys.RSA2048 (dir </> "account") "account.jwk"
        , Acme.accountEmail = Acme.Email "ops@tun.example.test"
        }

{- | "SreBox.CertSigning"'s config, with only what 'acmeSignWith' reads
filled for real: the account, the paths, and microdns's 'postTxt' (the rest of
'MicroDNSConfig' is the edge's microdns install, a no-op track here).
-}
acmeConfig :: Env -> FilePath -> (Text -> Text -> IO ()) -> AcmeConfig
acmeConfig env dir post =
    AcmeConfig
        { acme_cfg_account = accountFor env dir
        , acme_cfg_pemPath = \d -> dir </> "certs" </> safe d </> "cert.pem"
        , acme_cfg_csr = \d ->
            Certs.SigningRequest
                { Certs.certDomain = d
                , Certs.certKey = Certs.Key Certs.RSA2048 (dir </> "keys" </> safe d) "cert.key"
                , Certs.certCSRDir = dir </> "csr" </> safe d
                , Certs.certCSRName = "cert.csr"
                }
        , acme_cfg_dns =
            MicroDNSConfig
                { microdns_cfg_domainName = apex
                , microdns_cfg_apex = apex
                , microdns_cfg_portnum = 0
                , microdns_cfg_postTxt = post
                , microdns_cfg_key = Certs.Key Certs.RSA2048 dir "unused.key"
                , microdns_cfg_pemPath = dir </> "unused.pem"
                , microdns_cfg_secretPath = dir </> "unused.secret"
                , microdns_cfg_selfCsr = Certs.SigningRequest (Certs.Domain apex) (Certs.Key Certs.RSA2048 dir "unused.key") dir "unused.csr"
                , microdns_cfg_zonefileContents = ""
                }
        , acme_cfg_renewal = Acme.defaultRenewalWindow
        }
  where
    safe (Certs.Domain d) = Text.unpack (Text.replace "*" "wildcard" d)

sign :: CsrNames -> Env -> FilePath -> (Text -> Text -> IO ()) -> [(Text, Text)] -> Op
sign csrNames env dir post names =
    OpGraph (deps [acmeSignWith silent ignoreTrack csrNames (acmeConfig env dir post) ignoreTrack (Certs.Domain d, leaf) | (d, leaf) <- names]) Actionless

-- | 'UpDown.upTree', printing why a node failed (the test's record of it).
runUp :: Op -> IO Bool
runUp = UpDown.upTree failures (pure . runIdentity)
  where
    failures = ReporterM $ \r -> case r of
        UpDown.Failed _ e -> hPutStrLn stderr $ "F2 node failed: " <> take 1500 (show e)
        _ -> pure ()

-- | The DNS names of a PEM certificate, from openssl.
subjectAltNames :: FilePath -> IO String
subjectAltNames pem = do
    (_, out, err) <- readProcessWithExitCode "openssl" ["x509", "-in", pem, "-noout", "-ext", "subjectAltName", "-issuer"] ""
    pure (out <> err)

freshDir :: Env -> String -> IO FilePath
freshDir env name = do
    let d = env.envWork </> name
    createDirectoryIfMissing True d
    pure d

-------------------------------------------------------------------------------
-- the cases

wildcardAlone :: Env -> IO ()
wildcardAlone env = do
    dir <- freshDir env "wildcard-alone"
    ok <- runUp (sign CommonNameAndSAN env dir (postTxt env) [("*." <> apex, "_acme-challenge")])
    assertBool "acmeSign for *.apex succeeded" ok
    let pem = dir </> "certs" </> ("wildcard." <> Text.unpack apex) </> "cert.pem"
    sans <- subjectAltNames pem
    hPutStrLn stderr $ "F2 wildcard alone: " <> sans
    assertBool ("the certificate names *.apex: " <> sans) (("DNS:*." <> Text.unpack apex) `isInfixOf` sans)
    assertBool ("pebble issued it: " <> sans) ("Pebble" `isInfixOf` sans)

{- | What 'acmeSign' renders (a CN-only CSR): the DNS-01 challenge passes, and
pebble refuses the CSR at finalize. Recorded, not a goal.
-}
commonNameOnly :: Env -> IO ()
commonNameOnly env = do
    dir <- freshDir env "cn-only"
    ok <- runUp (sign CommonNameOnly env dir (postTxt env) [("*." <> apex, "_acme-challenge")])
    assertBool "pebble refused the CN-only CSR, and up says so" (not ok)
    exists <- doesFileExist (dir </> "certs" </> ("wildcard." <> Text.unpack apex) </> "cert.pem")
    assertBool "no certificate on disk" (not exists)

{- | The order @acmeChallenge_dns01@ cannot express: two identifiers. Driven
through @acme-not-a-joke@'s dance with a step handler posting each proof to
microdns as it comes (the handler "adds" a record, as the dance asks; microdns
replaces it).
-}
wildcardWithApex :: Env -> IO ()
wildcardWithApex env = do
    dir <- freshDir env "wildcard-with-apex"
    ok <- runUp (Acme.acmeAccount (accountFor env dir))
    assertBool "account created" ok
    let key = dir </> "cert.key"
        der = dir </> "cert.csr.der"
    openssl ["genrsa", "-out", key, "2048"]
    openssl
        [ "req"
        , "-new"
        , "-key"
        , key
        , "-subj"
        , "/CN=*." <> Text.unpack apex
        , "-addext"
        , "subjectAltName=DNS:*." <> Text.unpack apex <> ",DNS:" <> Text.unpack apex
        , "-outform"
        , "DER"
        , "-out"
        , der
        ]
    jwk <- fromJust <$> loadJWKFile (Keys.jwkfilepath (accountFor env dir).accountKey)
    csr <- CSR <$> loadDER der
    authzs <- newIORef []
    current <- newIORef Nothing
    ending <- newIORef Nothing
    let handler step = case step of
            Authorizing authz -> do
                modifyIORef' authzs (authz :)
                modifyIORef' current (const (Just authz))
            Validation (_, _, proof) -> do
                Just authz <- readIORef current
                let name = dns01RecordName authz.authIdentifier
                    leaf = maybe name id (Text.stripSuffix ("." <> apex) name)
                postTxt env leaf (showProof proof)
            WaitingForValidation _ -> threadDelay 500000
            InvalidOrder (OrderInspected rsp) -> modifyIORef' ending (const (Just ("invalid", HTTP.responseBody rsp)))
            Done _ _ -> modifyIORef' ending (const (Just ("done", "")))
            AcmeFailure err -> modifyIORef' ending (const (Just ("acme-failure", LBS8.pack (show err))))
            OtherError t -> modifyIORef' ending (const (Just ("other", LBS8.pack (Text.unpack t))))
            _ -> pure ()
    runAcmeDance_dns01 $
        AcmeDancer
            env.envBaseUrl
            jwk
            (fetchAccount ["mailto:ops@tun.example.test"])
            csr
            (createOrder (Nothing, Nothing) [OrderIdentifier DNSOrder ("*." <> apex), OrderIdentifier DNSOrder apex])
            handler
    ended <- readIORef ending
    announced <- reverse <$> readIORef authzs
    statuses <- forM announced $ \authz -> do
        r <- authz.fetchAuthorization
        let st = case r of
                Right (AuthorizationInspected rsp) -> statusAndError (HTTP.responseBody rsp)
                Left err -> "fetch failed: " <> show err
        pure ((if authz.authWildcard then "*." else "") <> Text.unpack authz.authIdentifier.value, st)
    hPutStrLn stderr $ "F2 wildcard+apex: ended " <> show (fmap fst ended) <> "; authorizations in the order announced: " <> show statuses
    assertEqual "two authorizations, one TXT name" 2 (length announced)
    assertEqual "the order ends invalid" (Just "invalid") (fmap fst ended)
    case statuses of
        ((_, first) : _) -> assertBool ("the first-posted proof was replaced, so its authorization is invalid: " <> first) ("invalid" `isInfixOf` first)
        [] -> assertFailure "no authorization"

-- | "status" and the challenge error's "detail" of an authorization's body.
statusAndError :: LBS.ByteString -> String
statusAndError body =
    case decode body of
        Just (Object o) ->
            show (KeyMap.lookup "status" o)
                <> " "
                <> concat [show (details c) | Just (Array cs) <- [KeyMap.lookup "challenges" o], Object c <- foldr (:) [] cs]
        _ -> LBS8.unpack body
  where
    details c = (KeyMap.lookup "type" c, KeyMap.lookup "status" c, KeyMap.lookup "error" c >>= detail)
    detail (Object e) = KeyMap.lookup "detail" e
    detail _ = Nothing

perRouteNames :: Env -> IO ()
perRouteNames env = do
    dir <- freshDir env "per-route"
    let routes = ["blog", "api"]
    ok <- runUp (sign CommonNameAndSAN env dir (postTxt env) [(r <> "." <> apex, "_acme-challenge." <> r) | r <- routes])
    assertBool "one acmeSign per route name succeeded" ok
    sequence_
        [ do
            let pem = dir </> "certs" </> Text.unpack (r <> "." <> apex) </> "cert.pem"
            sans <- subjectAltNames pem
            hPutStrLn stderr $ "F2 per-route " <> Text.unpack r <> ": " <> sans
            assertBool ("the certificate names " <> Text.unpack r <> ": " <> sans) (("DNS:" <> Text.unpack (r <> "." <> apex)) `isInfixOf` sans)
        | r <- routes
        ]

-- | The proof posted at a name the CA does not look at: the order fails, and so must 'up'.
failedOrderFailsUp :: Env -> IO ()
failedOrderFailsUp env = do
    dir <- freshDir env "failed-order"
    ok <- runUp (sign CommonNameAndSAN env dir (postTxt env) [("wrong." <> apex, "_acme-challenge.elsewhere")])
    assertBool "up reports the failed order" (not ok)
    exists <- doesFileExist (dir </> "certs" </> ("wrong." <> Text.unpack apex) </> "cert.pem")
    assertBool "no certificate on disk" (not exists)

openssl :: [String] -> IO ()
openssl args = do
    (code, out, err) <- readProcessWithExitCode "openssl" args ""
    when (code /= ExitSuccess) $ ioError (userError $ "openssl " <> unwords args <> ": " <> out <> err)
