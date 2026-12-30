{- | @run serve@ with a certificate it orders itself
("Salmon.Actions.Serve.Certificate"), as far as @salmon-ops@ goes: there is
no ACME client in this suite's plan, so whoever orders is a stand-in here
('Certificate.Certificates' made by hand). The provider itself, and an
authority to order from, are @salmon-ops-acme@'s own tests.

Pure, with properties: what the @--acme-*@ flags mean alone and together,
that nothing changes without them, and which requests the port 80 side
answers. Over real sockets on loopback: that side has nothing of the server
behind it; the TLS listener takes a new certificate without dropping a
connection, and still wants the token; and the command line's own path, from
the flags to @status@.
-}
module Test.ServeCertificateSpec (tests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Concurrent.STM (readTVarIO)
import Control.Exception (SomeException, fromException, try)
import Control.Monad (forM_, unless, void)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (Value (..), eitherDecode, encode, toJSON)
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy.Char8 as LChar8
import Data.Either (isLeft, isRight)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (intercalate, isInfixOf, isPrefixOf, nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.X509.CertificateStore as X509
import qualified Network.Connection as Connection
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.TLS as HTTPS
import qualified Network.HTTP.Types as HTTP
import qualified Network.Socket as Socket
import qualified Network.TLS as TLS
import qualified Options.Applicative as Opt
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import System.Timeout (timeout)
import Test.QuickCheck (Gen, Property, conjoin, counterexample, elements, forAll, listOf, listOf1, oneof, sublistOf, (===), (==>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.Serve as Serve
import Salmon.Actions.Serve.Certificate (AcmeOptions (..), CertificateState (..), CertificateStatus (..), Certificates (..), Wanted (..))
import qualified Salmon.Actions.Serve.Certificate as Certificate
import qualified Salmon.Actions.Serve.Events as Events
import qualified Salmon.Actions.Serve.Http as Http
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension (ignoreTrack, nodeps, op)
import qualified Salmon.Builtin.Nodes.Certificates as Certs
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (ReporterM (..), silent)
import qualified Salmon.Reporter.Tagged as Tagged

import Test.Harness (requireExecutable, runUp, withSocketDir, withTempDir)
import qualified Test.ServeApi as Api

tests :: TestTree
tests =
    testGroup
        "Salmon.Actions.Serve.Certificate (--acme-*)"
        [ testGroup
            "the options"
            [ testProperty "without an --acme-* flag, the network options mean exactly what they did" withoutFlags
            , testProperty "every set of flags: accepted when complete and alone, else each missing one is named" combinations
            , testProperty "what is accepted is lower case, without repeats, and in order" acceptedNames
            , testProperty "a name that is accepted is one path segment" namesAreSegments
            , testCase "names, directories and contacts that are refused, and why" refusals
            , testCase "the address of --acme-http is spelled, and is not --http-tcp's" addresses
            , testCase "the parser: nothing by default, every flag read" parsing
            , testCase "the help of every other option of run serve is what it was" helpUnchanged
            ]
        , testGroup
            "the port 80 side"
            [ testProperty "only GET for a token at the well-known path is a challenge" onlyChallenges
            , testCase "over the wire: the proof of an order under way, and one same 404 for all the rest" challengeListener
            ]
        , testGroup
            "the certificates in use"
            [ testCase "none yet: no handshake; then the one there is; a new one without dropping a connection; the token all along" $
                requireExecutable "openssl" liveCertificates
            ]
        , testGroup
            "what is said"
            [ testCase "text, JSON and the documents of the API" statusRendered
            ]
        , testGroup
            "run serve"
            [ testCase "a binary with nobody to order with refuses, and so does a provider that cannot start" refusedStarts
            , testCase "renewals run beside the loop, a failure ends nothing, `status` says it, and `quit` does not wait for an order" alongTheLoop
            ]
        ]

-------------------------------------------------------------------------------
-- the options

complete :: AcmeOptions
complete = AcmeOptions ["salmon.example.org"] ["ops@example.org"] (Just "https://acme.example.org/dir") (Just "/var/lib/salmon-acme") (Just "http-01") (Just "0.0.0.0:80")

network :: CLI.TcpOptions
network = CLI.noTcp{CLI.tcpBind = Just "0.0.0.0:443", CLI.tcpTokenFile = Just "/t"}

withoutFlags :: Property
withoutFlags = forAll someTcp $ \o ->
    CLI.validateNetworkOptions o Certificate.noAcme === (fmap Left <$> CLI.validateTcpOptions o)

someTcp :: Gen CLI.TcpOptions
someTcp =
    CLI.TcpOptions
        <$> perhaps ["127.0.0.1:8443", "[::1]:0", ":1", "x", "h:99999"]
        <*> perhaps ["/c.pem"]
        <*> perhaps ["/k.pem"]
        <*> perhaps ["/t"]
        <*> perhaps [0, 5, -1]
        <*> perhaps [0, 5, -1]
  where
    perhaps :: [a] -> Gen (Maybe a)
    perhaps xs = elements (Nothing : map Just xs)

-- | Any subset of the flags, each with a good value.
combinations :: Property
combinations =
    forAll (sublistOf ["--acme-domain", "--acme-contact", "--acme-directory", "--acme-state-dir", "--acme-http"]) $ \acmeFlags ->
        forAll (elements [Nothing, Just "http-01", Just "tls-alpn-01"]) $ \challenge ->
            forAll (sublistOf ["--http-tcp", "--token-file", "--tls-cert", "--tls-key"]) $ \tcpFlags ->
                let has = (`elem` (acmeFlags <> tcpFlags))
                    only :: Text -> Maybe a -> Maybe a
                    only f v = if has f then v else Nothing
                    acme =
                        AcmeOptions
                            [d | has "--acme-domain", d <- complete.acmeDomains]
                            [c | has "--acme-contact", c <- complete.acmeContacts]
                            (only "--acme-directory" complete.acmeDirectory)
                            (only "--acme-state-dir" complete.acmeStateDir)
                            challenge
                            (only "--acme-http" complete.acmeHttp)
                    tcp = CLI.TcpOptions (only "--http-tcp" (Just "0.0.0.0:443")) (only "--tls-cert" (Just "/c")) (only "--tls-key" (Just "/k")) (only "--token-file" (Just "/t")) Nothing Nothing
                    alpn = challenge == Just "tls-alpn-01"
                    asked = not (null acmeFlags) || isJust challenge
                    files = filter has ["--tls-cert", "--tls-key"]
                    missing = filter (not . has) (["--http-tcp", "--token-file", "--acme-domain", "--acme-directory", "--acme-state-dir"] <> ["--acme-http" | not alpn])
                    -- what the sentence says is needed, without the flags it repeats
                    names flag err = flag `elem` Text.words (Text.map (\c -> if c == ',' then ' ' else c) (snd (Text.breakOn "also needs" err)))
                 in asked ==> case CLI.validateNetworkOptions tcp acme of
                        Right (Just (Right l)) ->
                            counterexample "accepted" $
                                conjoin
                                    [ files === []
                                    , missing === []
                                    , (alpn && has "--acme-http") === False
                                    , (l.acmeWanted.wantedChallenge == Certificate.TlsAlpn01) === alpn
                                    ]
                        Right other -> counterexample ("neither: " <> show other) False
                        Left err
                            | not (null files) -> counterexample (Text.unpack err) (conjoin [Text.isInfixOf f err === True | f <- files])
                            | not (null missing) -> counterexample (Text.unpack err) (filter (`names` err) allFlags === filter (`elem` missing) allFlags)
                            | otherwise -> counterexample (Text.unpack err) (alpn && has "--acme-http")
  where
    allFlags = ["--http-tcp", "--token-file", "--acme-domain", "--acme-directory", "--acme-state-dir", "--acme-http"]

hostName :: Gen Text
hostName = do
    labels <- listOf1 (Text.pack <$> listOf1 (elements "abcXYZ09"))
    pure (Text.intercalate "." (map (Text.take 20) (take 5 labels) <> ["Example", "org"]))

acceptedNames :: Property
acceptedNames = forAll (take 8 <$> listOf1 hostName) $ \typed ->
    let names = typed <> take 2 typed
     in case Certificate.validateAcmeOptions complete{acmeDomains = names} of
            Right (Just w) | first :| others <- w.wantedDomains -> (first : others) === nub (map Text.toLower names)
            other -> counterexample (show other) False

namesAreSegments :: Property
namesAreSegments = forAll (oneof [hostName, Text.pack <$> listOf (elements "ab.-/\\ \n*%:é0"), elements ["..", ".", "a..b", "../x.org", "a.org/../b"]]) $ \typed ->
    case Certificate.validateDomain typed of
        Left _ -> counterexample "refused" True
        Right name -> counterexample (show name) $ Text.all (`notElem` ("/\\ \n%*:" :: String)) name && not (".." `Text.isInfixOf` name) && not ("." `Text.isPrefixOf` name)

refusals :: Assertion
refusals = do
    forM_ ["*.example.org", "example", "", "a_b.example.org", "-a.example.org", "192.0.2.1", "a.example.org.", "bücher.example", "a.example.org:443", Text.replicate 64 "a" <> ".org"] $ \d ->
        assertBool ("refused: " <> show d) (isLeft (Certificate.validateDomain d))
    forM_ ["http://acme.example.org/dir", "acme.example.org", "https://", "https:///dir", "https://user:secret@acme.example.org/dir", "https://a b/", "https://" <> Text.replicate 200 "a", "production"] $ \u ->
        assertBool ("refused: " <> show u) (isLeft (Certificate.validateDirectory u))
    case Certificate.validateDirectory "https://user:hunter2@acme.example.org/dir" of
        Left err -> assertBool "the refusal does not repeat the password" (not ("hunter2" `Text.isInfixOf` err))
        Right _ -> assertFailure "accepted"
    assertEqual "a name for the real one" (Right "https://acme-v02.api.letsencrypt.org/directory") (Certificate.validateDirectory "letsencrypt")
    assertBool "and for the test one" (isRight (Certificate.validateDirectory "letsencrypt-staging"))
    assertEqual "a contact is a mailto:" (Right "mailto:ops@example.org") (Certificate.validateContact "ops@example.org")
    assertEqual "once" (Right "mailto:ops@example.org") (Certificate.validateContact "mailto:ops@example.org")
    forM_ ["ops", "a@b,c@d", "a b@example.org", "@example.org", "https://example.org"] $ \c ->
        assertBool ("refused: " <> show c) (isLeft (Certificate.validateContact c))
    refusedFor "a relative state directory" "--acme-state-dir" complete{acmeStateDir = Just "state"}
    refusedFor "an unknown challenge" "--acme-challenge" complete{acmeChallenge = Just "dns-01"}
    refusedFor "port 80 for a challenge that does not use it" "--acme-http" complete{acmeChallenge = Just "tls-alpn-01"}
  where
    refusedFor what flag o = case CLI.validateNetworkOptions network o of
        Left err -> assertBool (what <> ": " <> Text.unpack err) (flag `Text.isInfixOf` err)
        Right r -> assertFailure (what <> " was accepted: " <> show r)

addresses :: Assertion
addresses = do
    forM_ [":80", "80", "0.0.0.0:http"] $ \a -> case CLI.validateNetworkOptions network complete{acmeHttp = Just a} of
        Left err -> assertBool (Text.unpack err) ("--acme-http: " `Text.isPrefixOf` err)
        Right r -> assertFailure ("accepted: " <> show r)
    assertBool "one address for both" (isLeft (CLI.validateNetworkOptions network complete{acmeHttp = Just "0.0.0.0:443"}))
    assertBool "a bad --http-tcp still is one" (isLeft (CLI.validateNetworkOptions network{CLI.tcpBind = Just ":443"} complete))
    assertEqual
        "IPv6"
        (Right (Just (Certificate.Http01 "::" 80)))
        (fmap (fmap (.wantedChallenge)) (Certificate.validateAcmeOptions complete{acmeHttp = Just "[::]:80"}))

parseServe :: [String] -> IO AcmeOptions
parseServe args = case Opt.execParserPure Opt.defaultPrefs (Opt.info CLI.runCommandParser mempty) ("serve" : args) of
    Opt.Success (CLI.RunServe _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ acme) -> pure acme
    Opt.Failure f -> assertFailure (fst (Opt.renderFailure f "salmon"))
    _ -> assertFailure "not a serve command"

parsing :: Assertion
parsing = do
    assertEqual "nothing" Certificate.noAcme =<< parseServe []
    assertEqual "nothing, with files" Certificate.noAcme =<< parseServe ["--http-tcp", "127.0.0.1:1", "--tls-cert", "c", "--tls-key", "k", "--token-file", "t"]
    assertEqual "all of them" complete{acmeDomains = ["a.example.org", "b.example.org"]}
        =<< parseServe
            ["--acme-domain", "a.example.org", "--acme-domain", "b.example.org", "--acme-contact", "ops@example.org", "--acme-directory", "https://acme.example.org/dir", "--acme-state-dir", "/var/lib/salmon-acme", "--acme-challenge", "http-01", "--acme-http", "0.0.0.0:80"]

{- | The descriptions of @run serve --help@ without the @--acme-*@ entries, by
hash; and without @--journal@, which came later. The text is that of the
version before them (its help options are not touched by the changes that
added these). Another option's text changing is a reason to change
the hash here; one of these entries is not.
-}
helpUnchanged :: Assertion
helpUnchanged = case Opt.execParserPure Opt.defaultPrefs (Opt.info (CLI.runCommandParser Opt.<**> Opt.helper) mempty) ["serve", "--help"] of
    Opt.Failure f -> do
        let described = dropWhile (/= "Available options:") (lines (fst (Opt.renderFailure f "salmon")))
            others = dropAcme described
        assertBool "the entries are there" ("--acme-domain NAME" `isInfixOf` unlines described)
        assertBool "and only they are left out" (not ("acme" `isInfixOf` unlines others) && "--tls-cert FILE" `isInfixOf` unlines others)
        assertEqual (unlines others) helpHash (Char8.unpack (Base16.encode (SHA256.hash (Text.encodeUtf8 (Text.pack (unlines others))))))
    _ -> assertFailure "no help"
  where
    dropAcme (l : ls)
        | any (`isPrefixOf` l) ["  --acme-", "  --journal "] = dropAcme (dropWhile ("     " `isPrefixOf`) ls)
        | otherwise = l : dropAcme ls
    dropAcme [] = []
    helpHash = "b07d35b98d3118f46eeba3247c03480396278dac3aa8fb8175228537c83853c7"

-------------------------------------------------------------------------------
-- the port 80 side

onlyChallenges :: Property
onlyChallenges =
    forAll (elements ["GET", "HEAD", "POST", "PUT", "OPTIONS", "get"]) $ \method ->
        forAll (oneof [pure [".well-known", "acme-challenge"], pure [".well-known"], listOf (elements [".well-known", "acme-challenge", "status", "", ".."])]) $ \prefix ->
            forAll (oneof [listOf1 (elements "abzAZ09-_"), listOf (elements "a/.%? \n+=")]) $ \token ->
                let path = prefix <> [Text.pack token]
                    good = method == "GET" && prefix == [".well-known", "acme-challenge"] && not (null token) && all (`elem` (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "-_")) token
                 in Certificate.challengeToken method path === (if good then Just (Text.pack token) else Nothing)

challengeListener :: Assertion
challengeListener =
    withServer [Http.BindChallenges (Http.ChallengeBind "127.0.0.1" 0 answer)] $ \server -> do
        port <- boundPort 0 server
        manager <- HTTP.newManager HTTP.defaultManagerSettings
        let ask method path = do
                req <- HTTP.parseRequest ("http://127.0.0.1:" <> show port <> path)
                resp <- HTTP.httpLbs req{HTTP.method = method, HTTP.redirectCount = 0} manager
                pure (HTTP.statusCode (HTTP.responseStatus resp), LChar8.unpack (HTTP.responseBody resp), map fst (HTTP.responseHeaders resp))
        (code, body, _) <- ask "GET" "/.well-known/acme-challenge/tok-1"
        assertEqual "the proof" (200, "tok-1.thumbprint") (code, body)
        unknown@(_, _, headers) <- ask "GET" "/.well-known/acme-challenge/tok-2"
        assertEqual "an unknown token" (404, "not found\n") (let (c, b, _) = unknown in (c, b))
        assertBool "the program does not name itself" ("Server" `notElem` headers)
        forM_
            [(m, p) | m <- ["GET", "POST"], p <- ["/", "/status", "/dag", "/history", "/events", "/command", "/auth", "/auth/session", "/access", "/openapi.json", "/ui/ui.js", "/help/seed", "/.well-known/acme-challenge/", "/.well-known/acme-challenge/tok-1/x", "/.well-known/acme-challenge/..%2f..%2fstatus"]]
            $ \(m, p) -> do
                got <- ask m p
                assertEqual (Char8.unpack m <> " " <> p) unknown got
        (posted, _, _) <- ask "POST" "/.well-known/acme-challenge/tok-1"
        assertEqual "not a GET" 404 posted
  where
    answer t = pure (if t == "tok-1" then Just "tok-1.thumbprint" else Nothing)

withServer :: [Http.Bind] -> (Http.Server -> IO a) -> IO a
withServer binds act = do
    r <- timeout (60 * 1000000) (Http.withHttpServerOn Events.defaultConfig binds "usage\n" (pure Serve.Interactive) act)
    maybe (assertFailure "did not end within 60s") pure r

boundPort :: Int -> Http.Server -> IO Int
boundPort n server = do
    bound <- readTVarIO (Http.serverBoundTcp server)
    case drop n bound of
        (Socket.SockAddrInet p _ : _) -> pure (fromIntegral p)
        other -> assertFailure ("not an IPv4 address: " <> show other)

-------------------------------------------------------------------------------
-- the certificates in use

mint :: FilePath -> IO (FilePath, TLS.Credential)
mint dir = do
    let key = Certs.Key Certs.RSA2048 dir "server.key"
        ca = Certs.CertificateAuthority key (dir </> "server.pem") (Certs.Domain "localhost") 30
    ok <- runUp (Certs.certificateAuthority silent ignoreTrack ca)
    unless ok (assertFailure "the certificate nodes did not come up")
    cred <- either assertFailure pure =<< TLS.credentialLoadX509 ca.caCertPath (Certs.keyPath key)
    pure (ca.caCertPath, cred)

-- | Trusts exactly this certificate; the counter counts the connections made.
pinned :: FilePath -> IO (IORef Int, HTTP.Manager)
pinned certFile = do
    store <- maybe (assertFailure "no certificate read") pure =<< X509.readCertificateStore certFile
    made <- newIORef 0
    let base = TLS.defaultParamsClient "localhost" ""
        params = base{TLS.clientShared = base.clientShared{TLS.sharedCAStore = store}}
        settings = HTTPS.mkManagerSettings (Connection.TLSSettings params) Nothing
    manager <-
        HTTP.newManager
            settings
                { HTTP.managerTlsConnection = do
                    connect <- HTTP.managerTlsConnection settings
                    pure (\a h p -> atomicModifyIORef' made (\n -> (n + 1, ())) >> connect a h p)
                }
    pure (made, manager)

liveCertificates :: Assertion
liveCertificates = withTempDir $ \dir -> do
    (certA, credA) <- mint (dir </> "a")
    (certB, credB) <- mint (dir </> "b")
    current <- newIORef Nothing
    let hooks h = h{TLS.onServerNameIndication = const (TLS.Credentials . maybe [] pure <$> readIORef current)}
    withServer [Http.BindLiveTls (Http.LiveTlsBind "127.0.0.1" 0 hooks "the-token" Http.defaultSessionPolicy)] $ \server -> do
        port <- boundPort 0 server
        (madeA, trustA) <- pinned certA
        (_, trustB) <- pinned certB
        let ask manager auth = do
                req <- HTTP.parseRequest ("https://localhost:" <> show port <> "/access")
                r <- timeout (10 * 1000000) (try (HTTP.httpLbs req{HTTP.requestHeaders = [(HTTP.hAuthorization, "Bearer " <> auth)]} manager))
                case r of
                    Nothing -> assertFailure "no answer within 10s"
                    Just (Left (_ :: HTTP.HttpException)) -> pure Nothing
                    Just (Right resp) -> pure (Just (HTTP.statusCode (HTTP.responseStatus resp)))
        assertEqual "nothing to show: the handshake fails" Nothing =<< ask trustA "the-token"
        writeIORef current (Just credA)
        assertEqual "the first one, and the server was there all along" (Just 200) =<< ask trustA "the-token"
        assertEqual "the token is still wanted" (Just 401) =<< ask trustA "another"
        before <- readIORef madeA
        writeIORef current (Just credB)
        assertEqual "an open connection goes on" (Just 200) =<< ask trustA "the-token"
        assertEqual "on the connection it had" before =<< readIORef madeA
        assertEqual "a new one gets the new certificate" (Just 200) =<< ask trustB "the-token"

-------------------------------------------------------------------------------
-- what is said

failed :: CertificateStatus
failed = CertificateStatus "salmon.example.org" CertificateFailed (Just (read "2027-01-31 10:00:00 UTC")) (Just (read "2027-01-01 10:02:00 UTC")) (Just "refused")

statusRendered :: Assertion
statusRendered = do
    assertEqual
        "an order that failed, the old certificate in use"
        ["serve: certificate salmon.example.org: the last order failed, the one in use ends at 2027-01-31T10:00:00Z, next attempt at 2027-01-01T10:02:00Z", "refused"]
        (Serve.renderReport (Serve.CertificateReport failed))
    assertEqual
        "one in use"
        ["serve: certificate salmon.example.org: in use until 2027-01-31T10:00:00Z, renewed from 2027-01-01T10:02:00Z"]
        (Serve.renderReport (Serve.CertificateReport failed{certificateState = CertificateServing, certificateWhy = Nothing}))
    assertEqual
        "the first order"
        ["serve: certificate salmon.example.org: being ordered, none in use"]
        (Serve.renderReport (Serve.CertificateReport (CertificateStatus "salmon.example.org" CertificateOrdering Nothing Nothing Nothing)))
    forM_ [minBound .. maxBound] $ \st -> do
        let report = toJSON (Tagged.FromServe (Serve.CertificateReport failed{certificateState = st}))
        assertEqual ("documented: " <> show st) [] (Api.validateEventData (withSeq report))
    withServer [] $ \server -> do
        Http.serverCertificates server (pure [failed])
        assertEqual "the document of an element" [] (Api.validateAs True "Certificate" (Tagged.certificateValue failed))
  where
    withSeq (Object o) = Object (KeyMap.insert "seq" (Number 1) o)
    withSeq v = v

-------------------------------------------------------------------------------
-- run serve

serveWith :: CLI.ServeHooks -> ReporterM IO Serve.Report -> [String] -> IO (Either SomeException ())
serveWith hooks serveR args = case Opt.execParserPure Opt.defaultPrefs (Opt.info CLI.runCommandParser mempty) ("serve" : args) of
    Opt.Success cmd ->
        try $
            CLI.execCommandOrSeedHooked
                hooks{CLI.hookReadStdin = False}
                serveR
                silent
                []
                (Configure pure :: Configure IO Text Text)
                (Track (\t -> op t nodeps id))
                (CLI.Run cmd)
    _ -> assertFailure "the flags do not parse"

flagsUnder :: FilePath -> [String]
flagsUnder dir = ["--http-tcp", "127.0.0.1:0", "--token-file", dir </> "token", "--acme-domain", "salmon.example.org", "--acme-directory", "https://acme.example.org/dir", "--acme-state-dir", dir </> "state", "--acme-http", "127.0.0.1:0"]

withToken :: (FilePath -> IO a) -> IO a
withToken act = withSocketDir $ \dir -> do
    ByteString.writeFile (dir </> "token") "the-token"
    setFileMode (dir </> "token") 0o600
    act dir

exitsWithOne :: String -> Either SomeException () -> Assertion
exitsWithOne what r = case r of
    Left e | Just (ExitFailure 1) <- fromException e -> pure ()
    other -> assertFailure (what <> ": " <> show other)

refusedStarts :: Assertion
refusedStarts = withToken $ \dir -> do
    exitsWithOne "no provider" =<< serveWith CLI.defaultServeHooks silent (flagsUnder dir)
    exitsWithOne "a provider that cannot start" =<< serveWith CLI.defaultServeHooks{CLI.hookCertificates = Just (const (pure (Left "no")))} silent (flagsUnder dir)
    exitsWithOne "--once" =<< serveWith CLI.defaultServeHooks{CLI.hookCertificates = Just (const (assertFailure "asked"))} silent ("--once" : flagsUnder dir)
    exitsWithOne "beside --tls-cert" =<< serveWith CLI.defaultServeHooks{CLI.hookCertificates = Just (const (assertFailure "asked"))} silent (["--tls-cert", "/c"] <> flagsUnder dir)

{- | The path from the flags to @status@, with an order that fails and then
never ends. The loop has its unix socket too, which is where the status is
read without a certificate.
-}
alongTheLoop :: Assertion
alongTheLoop = withToken $ \dir -> do
    asked <- newEmptyMVar
    said <- newEmptyMVar
    reports <- newIORef []
    let provider wanted = do
            putMVar asked wanted
            pure . Right $
                Certificates
                    { certificateHooks = id
                    , certificateAnswer = const (pure Nothing)
                    , certificateStatuses = pure [failed]
                    , certificateRun = \say -> say failed >> putMVar said () >> threadDelay maxBound
                    }
        lines' = Serve.Producer $ \inbox -> do
            readMVar said
            let Serve.Producer push = Serve.linesProducer (Serve.Origin "test") ["up one", "status", "quit"] (pure ())
            push inbox
        hooks = CLI.defaultServeHooks{CLI.hookCertificates = Just provider, CLI.hookProducers = [lines']}
        keep = ReporterM $ \rep -> atomicModifyIORef' reports (\rs -> (rep : rs, ()))
    ended <- newEmptyMVar
    void . forkIO $ serveWith hooks keep (["--status-sink", dir </> "status.json"] <> flagsUnder dir) >>= putMVar ended
    r <- timeout (30 * 1000000) (takeMVar ended)
    case r of
        Nothing -> assertFailure "the loop did not end: it waits for the order"
        Just (Left e) -> assertFailure ("the loop failed: " <> show e)
        Just (Right ()) -> pure ()
    wanted <- takeMVar asked
    assertEqual "what is wanted" (Right (Just wanted)) (Certificate.validateAcmeOptions complete{acmeContacts = [], acmeStateDir = Just (dir </> "state"), acmeHttp = Just "127.0.0.1:0"})
    rs <- reverse <$> readIORef reports
    let kinds = [k | rep <- rs, k <- case rep of Serve.CertificateReport c -> ["certificate " <> show c.certificateState]; Serve.StatusReport{} -> ["status"]; Serve.ConvergeStop ok n -> ["converged " <> show (ok, n)]; _ -> []]
    assertEqual (intercalate ", " kinds) ["certificate CertificateFailed", "converged (True,0)", "status", "certificate CertificateFailed"] kinds
    doc <- eitherDecode <$> LChar8.readFile (dir </> "status.json") :: IO (Either String Value)
    case doc of
        Right v@(Object o) -> do
            assertEqual "in the status document" (Just (toJSON [Tagged.certificateValue failed])) (KeyMap.lookup "certificates" o)
            assertEqual "which is documented" [] (Api.validateAs True "StatusDocument" v)
        other -> assertFailure ("no status document: " <> show other)
    assertBool "encodes" (isNothing (LChar8.elemIndex '\n' (encode rs')))
  where
    rs' = map Tagged.certificateValue [failed]
