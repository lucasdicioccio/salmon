{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | One sign-in for many names: 'Edge.edge_gate' and 'Sso.ssoShared'
together, which is what the server's half of "SreBox.Experiments" renders.

Layer 0: what is refused, and that neither renders anything unless asked.

Layer 2 (podman, the images of nginx and oauth2-proxy, @openssl@; skipped
loudly without): the rendered nginx configuration and the front's own argv,
hardened, against a stand-in for GitHub and one for a laptop's gateway, which
answers with the headers it was sent. The browser is @curl@. The stand-ins
listen on this machine's loopback; no port is published.
-}
module Test.ExperimentsEdgeSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (forM_, unless, void)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.HTTP.Types as HTTP
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase, testCaseSteps)

import Salmon.Builtin.Nodes.Nginx (Upstream (..))
import qualified Salmon.Builtin.Nodes.Nginx.Edge as Edge
import qualified Salmon.Builtin.Nodes.Podman as Podman
import SreBox.Experiments.Names
import qualified SreBox.SsoFront as Sso
import Test.Harness (requireExecutable, withTempDir)

domain :: Text
domain = "proj.lab.example.org"

cookie :: Text
cookie = "__Secure-salmon_sign_in"

-- | Two laptops, the second of which may publish without the sign-in, one
-- declared project that is open and one behind the same sign-in.
edge :: Int -> Int -> Int -> Edge.EdgeConfig
edge front there gone =
    (Edge.edgeConfig (Edge.EdgeTls "/tls/cert.pem" "/tls/key.pem") [Edge.Route ("blog." <> domain) up Nothing, Edge.Route ("draw." <> domain) up Nothing])
        { Edge.edge_worker_user = "nginx"
        , Edge.edge_gate =
            Just
                Edge.Gate
                    { Edge.gate_name = "signin." <> domain
                    , Edge.gate_front = Upstream "127.0.0.1" front
                    , Edge.gate_domain = domain
                    , Edge.gate_cookie = cookie
                    , Edge.gate_routes = ["draw." <> domain]
                    , Edge.gate_families =
                        [ Edge.Family (suffix domain "anna" SignedIn) (Just (laptopHost domain "anna")) up False
                        , Edge.Family (suffix domain "bob" SignedIn) Nothing up False
                        , Edge.Family (suffix domain "bob" Public) Nothing up True
                        , Edge.Family (suffix domain "gone" SignedIn) Nothing (Upstream "127.0.0.1" gone) False
                        ]
                    , Edge.gate_home = "<h1>home of the signed in</h1>"
                    }
        }
  where
    up = Upstream "127.0.0.1" there

front :: FilePath -> Int -> Sso.SsoFront
front dir port =
    (Sso.ssoTo (Podman.ContainerName "signin") oauth2Proxy Sso.GitHub (Sso.AllowGitHubLogins ["alice"]) "Iv1.0" (dir </> "client") (dir </> "cookie") ("https://signin." <> domain) Sso.NoUpstream (Sso.ListenHostLoopback port))
        { Sso.ssoMinimalSession = True
        , Sso.ssoShared = Just (Sso.SharedSession domain cookie)
        }

nginx, oauth2Proxy :: Text
nginx = "docker.io/library/nginx:alpine"
oauth2Proxy = "quay.io/oauth2-proxy/oauth2-proxy:v7.15.0"

tests :: TestTree
tests =
    testGroup
        "One sign-in for many names (Nginx.Edge, SsoFront)"
        [ testCase "refused: what would send the cookie past this edge, or a name two ways" $ do
            let cfg = edge 9100 8080 8081
                bad f = let c = f cfg in assertBool (show c) (not (null (Edge.validate c)))
                gate f c = c{Edge.edge_gate = f <$> c.edge_gate}
            assertEqual "" [] (Edge.validate cfg)
            bad (\c -> c{Edge.edge_passthrough = [Edge.Passthrough ("site." <> domain) (Upstream "127.0.0.1" 8444)]})
            assertEqual "a name elsewhere is passed on" [] (Edge.validate cfg{Edge.edge_passthrough = [Edge.Passthrough "site.lab.example.org" (Upstream "127.0.0.1" 8444)]})
            bad (\c -> c{Edge.edge_routes = Edge.Route ("x-anna." <> domain) (Upstream "127.0.0.1" 1) Nothing : c.edge_routes})
            bad (\c -> c{Edge.edge_routes = Edge.Route ("anna." <> domain) (Upstream "127.0.0.1" 1) Nothing : c.edge_routes})
            bad (gate (\g -> g{Edge.gate_name = "signin.example.net"}))
            bad (gate (\g -> g{Edge.gate_cookie = "a;b"}))
            bad (gate (\g -> g{Edge.gate_cookie = ""}))
            bad (gate (\g -> g{Edge.gate_routes = ["nosuch." <> domain]}))
            bad (gate (\g -> g{Edge.gate_home = "a\"b"}))
            bad (gate (\g -> g{Edge.gate_families = take 1 g.gate_families <> take 1 g.gate_families}))
            forM_ ["", "-", "-a.b." <> domain, "anna." <> domain, "-anna.example.net", "-an*." <> domain, "-b-a." <> domain <> "-"] $ \x ->
                bad (gate (\g -> g{Edge.gate_families = [Edge.Family x Nothing (Upstream "127.0.0.1" 1) False]}))
        , testCase "without a gate nothing of it is rendered" $ do
            let cfg = (edge 1 2 3){Edge.edge_gate = Nothing}
                text = Edge.renderMain cfg <> Edge.renderRouteTable cfg
            forM_ ["salmon_", "auth_request", "Cookie"] $ \t -> assertBool (Text.unpack t) (not (t `Text.isInfixOf` text))
        , testCase "a front without a shared session renders nothing of it; a shared one is checked" $ do
            let f = front "/s" 9100
                old = f{Sso.ssoShared = Nothing, Sso.ssoUpstream = Sso.UpstreamTcp "10.0.0.2" 80}
            assertEqual "" [] (Sso.frontProblems f <> Sso.frontProblems old)
            forM_ ["--cookie-domain", "--whitelist-domain", "--cookie-name", "--cookie-csrf", "--cookie-expire"] $ \t ->
                assertBool (Text.unpack t) (not (any (t `Text.isPrefixOf`) (Sso.frontArgs old)))
            assertBool "" ("--upstream=static://202" `elem` Sso.frontArgs f)
            forM_ [Sso.SharedSession "example.net" cookie, Sso.SharedSession ("." <> domain) cookie, Sso.SharedSession domain "_oauth2_proxy", Sso.SharedSession domain "__Secure-a.*"] $ \x ->
                assertBool (show x) (not (null (Sso.frontProblems f{Sso.ssoShared = Just x})))
            assertBool "no upstream is for a shared one" (not (null (Sso.frontProblems f{Sso.ssoShared = Nothing})))
        , testCaseSteps "Layer 2: signed in once for every name; no name sees the cookie or uses another through the browser" edgeRun
        ]

-------------------------------------------------------------------------------

-- | What GitHub's API says of anybody: a token, and no organisation or team.
provider :: Wai.Application
provider req respond = respond $ case Wai.pathInfo req of
    ["token"] -> json (Aeson.object ["access_token" Aeson..= ("t" :: Text), "token_type" Aeson..= ("bearer" :: Text)])
    _ -> Wai.responseLBS HTTP.ok200 [] "[]"
  where
    json = Wai.responseLBS HTTP.ok200 [("Content-Type", "application/json")] . Aeson.encode

-- | GitHub, when this account signs in.
githubOf :: Text -> Wai.Application
githubOf login req respond = case Wai.pathInfo req of
    ["user"] -> respond (Wai.responseLBS HTTP.ok200 [("Content-Type", "application/json")] (Aeson.encode (Aeson.object ["login" Aeson..= login, "email" Aeson..= (login <> "@example.org")])))
    ["user", "emails"] -> respond (Wai.responseLBS HTTP.ok200 [] (Aeson.encode [Aeson.object ["email" Aeson..= (login <> "@example.org"), "primary" Aeson..= True, "verified" Aeson..= True]]))
    _ -> provider req respond

-- | What a laptop's gateway stands for: it tells what it was sent.
echo :: Wai.Application
echo req respond = respond $ Wai.responseLBS HTTP.ok200 extra (LByteString.fromStrict (C8.unlines ("reached" : Wai.requestMethod req <> " " <> Wai.rawPathInfo req <> Wai.rawQueryString req : [C8.pack (show k) <> ": " <> v | (k, v) <- Wai.requestHeaders req])))
  where
    extra = case Wai.pathInfo req of
        ["evil"] -> [("Set-Cookie", "tossed=1; Domain=." <> Text.encodeUtf8 domain <> "; Path=/")]
        ["inside"] -> [("X-Accel-Redirect", "/.salmon-sign-in")]
        _ -> []

edgeRun :: (String -> IO ()) -> IO ()
edgeRun step = requireExecutable "podman" $ requireExecutable "openssl" $ do
    missing <- concat <$> mapM (\i -> (\(c, _, _) -> [i | c /= ExitSuccess]) <$> podman ["image", "exists", Text.unpack i]) [nginx, oauth2Proxy]
    if not (null missing)
        then hPutStrLn stderr ("SKIPPED: the shared sign-in's Layer 2 test needs the images " <> show missing)
        else Warp.testWithApplication (pure (githubOf "alice")) $ \gh -> Warp.testWithApplication (pure (githubOf "mallory")) $ \gh2 -> Warp.testWithApplication (pure echo) $ \there -> withTempDir $ \tmp -> do
            pid <- getProcessID
            let name = "salmon-gate-" <> show pid
                signIn = name <> "-signin"
                cfg = edge 9100 there 9 -- nothing listens on port 9
            writeFile (tmp </> "client") "not-a-secret"
            writeFile (tmp </> "cookie") "0123456789abcdef0123456789abcdef"
            mapM_ (\f -> setFileMode (tmp </> f) 0o644) ["client", "cookie"]
            writeText (tmp </> "nginx.conf") (Edge.renderMain cfg)
            writeText (tmp </> "routes.conf") (Edge.renderRouteTable cfg)
            (made, _, err) <- readProcessWithExitCode "openssl" ["req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "2", "-subj", "/CN=test", "-keyout", tmp </> "key.pem", "-out", tmp </> "cert.pem"] ""
            assertEqual err ExitSuccess made
            setFileMode tmp 0o755
            let startEdge = podman' ["run", "-d", "--name", name, "--network", "pasta:-T," <> show gh <> ",-T," <> show gh2 <> ",-T," <> show there, "-v", tmp <> ":/etc/nginx/salmon-edge:ro", "-v", tmp <> ":/tls:ro", Text.unpack nginx, "nginx", "-c", "/etc/nginx/salmon-edge/nginx.conf"]
                startFront p = podman' (["run", "-d", "--name", signIn, "--network", "container:" <> name, "--cap-drop=ALL", "--read-only", "-v", tmp <> ":/run/secrets/sso:ro", Text.unpack oauth2Proxy] <> map (Text.unpack . guest) (Sso.frontArgs (front tmp 9100)) <> ["--login-url=http://127.0.0.1:" <> show p <> "/login", "--redeem-url=http://127.0.0.1:" <> show p <> "/token", "--validate-url=http://127.0.0.1:" <> show p <> "/"])
                guest = Text.replace "/run/secrets/sso/client-secret" "/run/secrets/sso/client" . Text.replace "/run/secrets/sso/cookie-secret" "/run/secrets/sso/cookie"
                -- the front first: it is in the other's network
                removed = mapM_ (\c -> podman' ["rm", "-f", "-t", "1", "-i", c]) [signIn, name]
                curl args h path = do
                    (_, out, _) <- podman (["exec", name, "curl", "-sk", "-m", "10", "-w", "\n%{http_code}", "--connect-to", "::127.0.0.1:443"] <> args <> ["https://" <> Text.unpack h <> path])
                    pure (Text.pack out)
                browser args = curl (["-b", "/tmp/jar", "-c", "/tmp/jar", "-i"] <> args)
                on :: Text -> Text
                on n = n <> "." <> domain
                status t = Text.takeEnd 3 t
                headerOf h t = [Text.drop (Text.length h + 2) (Text.strip l) | l <- Text.lines t, (Text.toLower h <> ":") `Text.isPrefixOf` Text.toLower l]
                reached t = "reached" `elem` map Text.strip (Text.lines t)
                -- the provider's page: straight back with the state it was given
                signInAt h path = do
                    asked <- browser [] h path
                    assertEqual (show asked) "302" (status asked)
                    let place = Text.concat (headerOf "Location" asked)
                        state = Text.takeWhile (/= '&') (snd (Text.breakOnEnd "state=" place))
                    assertBool (show place) (("redirect_uri=https%3A%2F%2Fsignin." <> domain <> "%2Foauth2%2Fcallback") `Text.isInfixOf` place)
                    browser [] (on "signin") ("/oauth2/callback?code=c&state=" <> Text.unpack state)
            bracket (pure ()) (const removed) $ \_ -> do
                startEdge
                startFront gh
                waitFor (30 :: Int) ((== "302") . status <$> curl [] (on "demo-anna") "/")

                step "nobody without the sign-in, whatever they send; a name nobody has is a 404"
                forM_ [on "demo-anna", on "x-bob", on "draw", on "anna", on "signin"] $ \h ->
                    curl [] h "/" >>= \t -> assertEqual (show (h, t)) ("302", False) (status t, reached t)
                forged <- curl ["-H", "Cookie: " <> Text.unpack cookie <> "=forged|1|2", "-H", "X-Forwarded-User: alice", "-H", "X-Forwarded-Uri: /oauth2/auth", "-H", "X-Auth-Request-Redirect: https://example.net/"] (on "demo-anna") "/"
                assertEqual (show forged) ("302", False) (status forged, reached forged)
                forM_ ["nosuch", "x-public-anna-", "demo-anna-public", "x-carol"] $ \n ->
                    curl [] (on n) "/" >>= \t -> assertEqual (show (n, t)) "404" (status t)
                forM_ ["/.salmon-sign-in", "/@salmon_off"] $ \p -> curl [] (on "demo-anna") p >>= \t -> assertBool (show t) (not (reached t) && status t /= "200")
                posted <- curl ["-X", "POST", "-d", "a=b"] (on "demo-anna") "/"
                assertEqual (show posted) "401" (status posted)

                step "without the sign-in where that was asked for, and where it never was"
                forM_ [on "x-bob-public", on "blog"] $ \h ->
                    curl [] h "/" >>= \t -> assertEqual (show (h, t)) ("200", True) (status t, reached t)

                step "signed in once: back at the page asked for, and every other name opens"
                back <- signInAt (on "demo-anna") "/page?a=1&b=2"
                assertEqual (show back) ["https://" <> on "demo-anna" <> "/page?a=1&b=2"] (headerOf "Location" back)
                let sessions = [c | c <- headerOf "Set-Cookie" back, (cookie <> "=") `Text.isPrefixOf` c]
                assertEqual (show back) 1 (length sessions)
                forM_ ["HttpOnly", "Secure", "SameSite=Lax", "Domain=" <> domain] $ \a -> assertBool (show (a, sessions)) (all (a `Text.isInfixOf`) sessions)
                forM_ [on "demo-anna", on "x-bob", on "draw", on "anna"] $ \h ->
                    browser [] h "/" >>= \t -> assertEqual (show (h, t)) ("200", True) (status t, reached t)
                home <- browser [] (on "signin") "/"
                assertBool (show home) ("home of the signed in" `Text.isInfixOf` home)

                step "no service is sent the cookie, behind the sign-in or not, or told who it is; its own cookies pass"
                forM_ [on "demo-anna", on "x-bob", on "draw", on "x-bob-public", on "blog"] $ \h -> do
                    t <- browser ["-b", "/tmp/jar"] h "/"
                    assertBool (show t) (reached t && not ("salmon_sign_in" `Text.isInfixOf` t) && not ("alice" `Text.isInfixOf` t))
                (_, jar, _) <- podman ["exec", name, "cat", "/tmp/jar"]
                let session = Text.concat (take 1 [last (Text.words l) | l <- Text.lines (Text.pack jar), cookie `Text.isInfixOf` l])
                    ours = cookie <> "=" <> session
                forM_
                    [ ("mine=1; " <> ours <> "; yours=2", Just "mine=1; yours=2")
                    , (ours <> "; mine=1", Just "mine=1")
                    , ("mine=1;" <> ours, Just "mine=1;")
                    , (ours, Nothing)
                    , (ours <> "; " <> cookie <> "_0=x; mine=1; " <> cookie <> "_1=y", Just "mine=1;")
                    , (Text.intercalate "; " (ours : replicate 12 (cookie <> "_9=" <> session) <> ["mine=1"]), Nothing)
                    ]
                    $ \(sent, want) -> do
                        t <- curl ["-H", "Cookie: " <> Text.unpack sent] (on "demo-anna") "/"
                        assertEqual (show (sent, status t)) ("200", want) (status t, case headerOf "\"Cookie\"" t of [c] -> Just (Text.strip c); _ -> Nothing)
                        assertBool "" (not (session `Text.isInfixOf` t))

                step "a page of one name does nothing on another but open it"
                let from site mode dest = ["-H", "Sec-Fetch-Site: " <> site, "-H", "Sec-Fetch-Mode: " <> mode, "-H", "Sec-Fetch-Dest: " <> dest]
                    sibling = "https://" <> Text.unpack (on "x-bob")
                    own = "https://" <> Text.unpack (on "demo-anna")
                forM_
                    [ ("fetch", from "same-site" "no-cors" "empty", "403")
                    , ("frame", from "same-site" "navigate" "iframe", "403")
                    , ("script", from "same-site" "no-cors" "script", "403")
                    , ("form", from "same-site" "navigate" "document" <> ["-X", "POST"], "403")
                    , ("form elsewhere", from "cross-site" "navigate" "document" <> ["-X", "POST"], "403")
                    , ("websocket", from "same-site" "websocket" "empty" <> ["-H", "Upgrade: websocket", "-H", "Origin: " <> sibling], "403")
                    , ("old browser's form", ["-X", "POST", "-H", "Origin: " <> sibling], "403")
                    , ("null origin", ["-X", "POST", "-H", "Origin: null"], "403")
                    , ("link", from "same-site" "navigate" "document", "200")
                    , ("link elsewhere", from "cross-site" "navigate" "document", "200")
                    , ("typed", from "none" "navigate" "document", "200")
                    , ("own script", from "same-origin" "cors" "empty" <> ["-X", "POST", "-H", "Origin: " <> own], "200")
                    , ("old browser's own form", ["-X", "POST", "-H", "Origin: " <> own], "200")
                    ]
                    $ \(what, args, want) -> browser args (on "demo-anna") "/" >>= \t -> assertEqual (what <> ": " <> show t) want (status t)

                step "an answer sets no cookie for the other names, and redirects nothing inside the edge"
                evil <- browser [] (on "demo-anna") "/evil"
                assertBool (show evil) (any ("tossed=1" `Text.isPrefixOf`) (headerOf "Set-Cookie" evil) && not (("Domain=." <> domain) `Text.isInfixOf` evil) && not (("Domain=" <> domain) `Text.isInfixOf` evil))
                inside <- browser [] (on "demo-anna") "/inside"
                assertBool (show inside) (reached inside)

                step "a laptop that is away: a clear page"
                away <- browser [] (on "x-gone") "/"
                assertBool (show away) (status away == "503" && "does not answer" `Text.isInfixOf` away && on "x-gone" `Text.isInfixOf` away)

                step "a sign-in started on one name is not finished with another's state, and the callback is on one name only"
                stray <- browser [] (on "demo-anna") "/oauth2/callback?code=c&state=x"
                assertBool (show stray) (reached stray && null [() | c <- headerOf "Set-Cookie" stray, cookie `Text.isPrefixOf` c])

                step "the front gone: nobody gets in, signed in or not"
                podman' ["rm", "-f", "-t", "1", signIn]
                forM_ [browser [], curl []] $ \ask -> ask (on "demo-anna") "/" >>= \t -> assertEqual (show t) ("500", False) (status t, reached t)
                open <- curl [] (on "blog") "/"
                assertEqual "what never had it goes on" "200" (status open)

                step "an account that is not on the list gets nothing"
                startFront gh2
                podman' ["exec", name, "rm", "/tmp/jar"]
                waitFor 30 ((== "302") . status <$> curl [] (on "demo-anna") "/")
                refused <- signInAt (on "demo-anna") "/"
                assertBool (show refused) (status refused `elem` ["403", "500"] && null [() | c <- headerOf "Set-Cookie" refused, (cookie <> "=") `Text.isPrefixOf` c, not ((cookie <> "=;") `Text.isPrefixOf` c)])
                after' <- browser [] (on "demo-anna") "/"
                assertEqual (show after') ("302", False) (status after', reached after')
  where
    podman args = readProcessWithExitCode "podman" args ""
    podman' args = podman args >>= \(c, _, err) -> assertEqual err ExitSuccess c
    writeText p t = C8.writeFile p (Text.encodeUtf8 t)
    waitFor n act = act >>= \ok -> unless ok (if n <= 0 then assertBool "it never answered" False else threadDelay 500000 >> waitFor (n - 1) act)
