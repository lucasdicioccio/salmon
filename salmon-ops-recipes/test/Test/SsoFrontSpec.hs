{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for "SreBox.SsoFront": the front's quadlet as rendered (argv,
binds, the keyed watch of the secrets), what is refused, and the graph's
shape (the quadlet stands on the allow-list file and on a refusal). Nothing
here starts a container; the run against a stub OIDC provider is in
@resources/module-notes.md@ ("@SreBox.SsoFront@").
-}
module Test.SsoFrontSpec (tests) where

import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as C8
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as TextIO
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (Gen, counterexample, elements, forAll, listOf, oneof, resize, testProperty, (==>))

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)
import qualified SreBox.SsoFront as Sso
import Test.Harness (runUp, withTempDir)

tests :: TestTree
tests =
    testGroup
        "SreBox.SsoFront"
        [ testCase "Google, emails, TLS: the quadlet" $ do
            let c = Sso.frontContainer googleFront
            assertEqual "" [] (Quadlet.containerProblems c)
            assertEqual "" [] (Sso.frontProblems googleFront)
            assertEqual
                ""
                ( Text.unlines
                    [ "[Unit]"
                    , "Description=sso front serve-sso (salmon)"
                    , ""
                    , "[Container]"
                    , "ContainerName=serve-sso"
                    , "Image=quay.io/oauth2-proxy/oauth2-proxy:v7.15.0"
                    , "Exec=--provider=google --client-id=123.apps.googleusercontent.com --client-secret-file=/run/secrets/sso/client-secret --cookie-secret-file=/run/secrets/sso/cookie-secret --cookie-secure=true --cookie-samesite=lax --redirect-url=https://ops.example.net/oauth2/callback --upstream=unix:///run/upstream/serve.sock --skip-provider-button=true --authenticated-emails-file=/etc/sso/allowed-emails --https-address=0.0.0.0:4180 --tls-cert-file=/run/tls/cert.pem --tls-key-file=/run/tls/key.pem"
                    , "PublishPort=443:4180/tcp"
                    , "Volume=/srv/sso/client-secret:/run/secrets/sso/client-secret:ro"
                    , "Volume=/srv/sso/cookie-secret:/run/secrets/sso/cookie-secret:ro"
                    , "Volume=/etc/tls/ops.pem:/run/tls/cert.pem:ro"
                    , "Volume=/etc/tls/ops.key:/run/tls/key.pem:ro"
                    , "Volume=/etc/salmon-sso/serve-sso/allowed-emails:/etc/sso/allowed-emails:ro"
                    , "Volume=/run/salmon:/run/upstream:ro"
                    , "DropCapability=ALL"
                    , "ReadOnly=true"
                    , "NoNewPrivileges=true"
                    , ""
                    , "[Service]"
                    , "Restart=on-failure"
                    , ""
                    , "[Install]"
                    , "WantedBy=multi-user.target"
                    ]
                )
                (Quadlet.renderContainer c)
            assertEqual
                "the secrets, the certificate and the allow-list are watched; the socket is not"
                ["/srv/sso/client-secret", "/srv/sso/cookie-secret", "/etc/tls/ops.pem", "/etc/tls/ops.key", "/etc/salmon-sso/serve-sso/allowed-emails"]
                (Quadlet.watchedFiles c)
            assertEqual "" "https://ops.example.net/oauth2/callback" (Sso.redirectUrl googleFront{Sso.ssoPublicUrl = "https://ops.example.net/"})
        , testCase "GitHub logins behind a loopback edge, rootless: the argv, the port and the uid mapping" $ do
            let s = githubFront
                c = Sso.frontContainer s
                args = Sso.frontArgs s
            assertEqual "" [] (Sso.frontProblems s)
            assertEqual "" [] (Quadlet.containerProblems c)
            assertBool (show args) ("--provider=github" `elem` args)
            assertBool (show args) ("--github-user=alice,bob-2" `elem` args)
            assertBool (show args) ("--email-domain=*" `elem` args)
            assertBool (show args) ("--http-address=0.0.0.0:4180" `elem` args)
            assertBool (show args) ("--reverse-proxy=true" `elem` args)
            assertBool "no emails file for GitHub logins" (not (any ("--authenticated-emails-file" `Text.isPrefixOf`) args))
            assertEqual "" Nothing (Sso.allowListPath s)
            assertEqual "" [Podman.PortMapping "127.0.0.1:4181" "4180" Podman.TCPPort] (Quadlet.containerPorts c)
            assertEqual "" (Just (Quadlet.keepIdAs 65532 65532)) (Quadlet.containerKeepId c)
            assertEqual "" ["/home/op/sso/client-secret", "/home/op/sso/cookie-secret"] (Quadlet.watchedFiles c)
            let rendered = Quadlet.renderContainer c
            assertBool (Text.unpack rendered) ("UserNS=keep-id:uid=65532,gid=65532" `Text.isInfixOf` rendered)
            assertBool (Text.unpack rendered) ("WantedBy=default.target" `Text.isInfixOf` rendered)
        , testCase "an OIDC issuer is passed for discovery" $ do
            let s = googleFront{Sso.ssoProvider = Sso.Oidc "https://idp.example.net/realms/ops"}
            assertEqual "" [] (Sso.frontProblems s)
            assertEqual "" ["--provider=oidc", "--oidc-issuer-url=https://idp.example.net/realms/ops"] (take 2 (Sso.frontArgs s))
        , testCase "what is refused" $ do
            let one s = assertEqual (show (Sso.frontProblems s)) 1 (length (Sso.frontProblems s))
            one googleFront{Sso.ssoAllow = Sso.AllowEmails []}
            one githubFront{Sso.ssoAllow = Sso.AllowGitHubLogins []}
            one googleFront{Sso.ssoAllow = Sso.AllowGitHubLogins ["alice"]}
            one googleFront{Sso.ssoAllow = Sso.AllowEmails ["alice@example.net", "not an email"]}
            one googleFront{Sso.ssoAllow = Sso.AllowEmails ["a@b\nc@d"]}
            one githubFront{Sso.ssoAllow = Sso.AllowGitHubLogins ["alice,eve"]}
            one googleFront{Sso.ssoClientSecretFile = "client-secret"}
            one googleFront{Sso.ssoCookieSecretFile = "/srv/a:b/cookie"}
            one googleFront{Sso.ssoCookieSecretFile = "/srv/sso/client-secret"}
            one googleFront{Sso.ssoUpstream = Sso.UpstreamSocket "/serve.sock"}
            one googleFront{Sso.ssoClientId = ""}
            one googleFront{Sso.ssoPublicUrl = "http://ops.example.net"}
            one googleFront{Sso.ssoPublicUrl = "https://ops.example.net/serve"}
            one googleFront{Sso.ssoProvider = Sso.Oidc "http://idp.example.net"}
            one githubFront{Sso.ssoListen = Sso.ListenLoopback 0}
            one tunnelFront{Sso.ssoListen = Sso.ListenHostLoopback 65536}
            one tunnelFront{Sso.ssoUpstream = Sso.UpstreamTcp "10.0.0.2/x" 8080}
            one tunnelFront{Sso.ssoUpstream = Sso.UpstreamTcp "10.0.0.2" 0}
            one tunnelFront{Sso.ssoAllow = Sso.AllowGitHubLogins []}
            one googleFront{Sso.ssoAllow = Sso.AllowEmailsFile "allowed"}
            one googleFront{Sso.ssoAllow = Sso.AllowEmailsFile "/srv/sso/client-secret"}
            one googleFront{Sso.ssoMessage = Just " "}
            one googleFront{Sso.ssoMessage = Just "one\ntwo"}
        , testCase "a TCP upstream, in the host's network: the quadlet" $ do
            assertEqual "" [] (Sso.frontProblems tunnelFront)
            assertEqual "" [] (Quadlet.containerProblems (Sso.frontContainer tunnelFront))
            assertEqual
                ""
                ( Text.unlines
                    [ "[Unit]"
                    , "Description=sso front serve-sso (salmon)"
                    , ""
                    , "[Container]"
                    , "ContainerName=serve-sso"
                    , "Image=quay.io/oauth2-proxy/oauth2-proxy:v7.15.0"
                    , "Exec=--provider=github --client-id=Iv1.0123456789abcdef --client-secret-file=/run/secrets/sso/client-secret --cookie-secret-file=/run/secrets/sso/cookie-secret --cookie-secure=true --cookie-samesite=lax --redirect-url=https://ops.example.net/oauth2/callback --upstream=http://10.0.0.2:8080/ --skip-provider-button=true --session-cookie-minimal=true --github-user=alice --email-domain=* --http-address=127.0.0.1:4181 --reverse-proxy=true"
                    , "Volume=/srv/sso/client-secret:/run/secrets/sso/client-secret:ro"
                    , "Volume=/srv/sso/cookie-secret:/run/secrets/sso/cookie-secret:ro"
                    , "Network=host"
                    , "DropCapability=ALL"
                    , "ReadOnly=true"
                    , "NoNewPrivileges=true"
                    , ""
                    , "[Service]"
                    , "Restart=on-failure"
                    , ""
                    , "[Install]"
                    , "WantedBy=multi-user.target"
                    ]
                )
                (Quadlet.renderContainer (Sso.frontContainer tunnelFront))
        , testCase "a host's loopback upstream needs the host's network" $ do
            let to h l = Sso.frontProblems tunnelFront{Sso.ssoUpstream = Sso.UpstreamTcp h 8080, Sso.ssoListen = l}
            assertEqual "" [] (to "127.0.0.1" (Sso.ListenHostLoopback 4181))
            mapM_ (\h -> assertEqual (Text.unpack h) 1 (length (to h (Sso.ListenLoopback 4181)))) ["127.0.0.1", "localhost", "::1"]
            assertBool "an IPv6 address is bracketed" ("--upstream=http://[fd00::2]:8080/" `elem` Sso.frontArgs tunnelFront{Sso.ssoUpstream = Sso.UpstreamTcp "fd00::2" 8080})
        , testCase "nobody: an empty email file, no domain, no login, whatever the provider" $
            mapM_
                ( \front -> do
                    let s = front{Sso.ssoAllow = Sso.AllowNobody}
                        args = Sso.frontArgs s
                        dag = Dag.foldDag Dag.sameRepresentative (evalDeps (frontOp s))
                    assertEqual "" [] (Sso.frontProblems s)
                    assertBool (show args) ("--authenticated-emails-file=/etc/sso/allowed-emails" `elem` args)
                    assertBool (show args) (not (any (\a -> any (`Text.isPrefixOf` a) ["--email-domain", "--github-user"]) args))
                    file <- maybe (assertFailure "no allow-list") pure (Map.lookup (mkRef "file-contents" ("/etc/salmon-sso/serve-sso/allowed-emails" :: FilePath)) (Dag.dagNodes dag))
                    assertBool (show file.extension.notes) (any (FS.hashBytes "" `Text.isInfixOf`) file.extension.notes)
                )
                [googleFront, tunnelFront, googleFront{Sso.ssoProvider = Sso.Oidc "https://idp.example.net"}]
        , testCase "a file of emails: bound, watched, and written by nobody here" $ do
            let s = googleFront{Sso.ssoAllow = Sso.AllowEmailsFile "/srv/sso/allowed"}
                c = Sso.frontContainer s
                files = [act.extension.ref | act <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps (frontOp s))))]
            assertEqual "" [] (Sso.frontProblems s)
            assertBool "" ("--authenticated-emails-file=/etc/sso/allowed-emails" `elem` Sso.frontArgs s)
            assertBool "" (not (any ("--email-domain" `Text.isPrefixOf`) (Sso.frontArgs s)))
            assertBool "" ("/srv/sso/allowed" `elem` Quadlet.watchedFiles c)
            assertBool "" ("Volume=/srv/sso/allowed:/etc/sso/allowed-emails:ro" `elem` Text.lines (Quadlet.renderContainer c))
            assertBool "" (mkRef "file-contents" ("/srv/sso/allowed" :: FilePath) `notElem` files)
        , testCase "a message: the sign-in page is back, and says it; so does the page of a refusal" $ do
            let s = tunnelFront{Sso.ssoMessage = Just "only the team, ask <ops> {{.Footer}}"}
                args = Sso.frontArgs s
                c = Sso.frontContainer s
                page = mkRef "file-contents" ("/etc/salmon-sso/serve-sso/error.html" :: FilePath)
                dag = Dag.foldDag Dag.sameRepresentative (evalDeps (frontOp s))
                said = "only the team, ask &lt;ops&gt; &#123;&#123;.Footer&#125;&#125;"
            assertEqual "" [] (Sso.frontProblems s)
            assertEqual "" [] (Quadlet.containerProblems c)
            assertBool (show args) (("--banner=" <> said) `elem` args)
            assertBool (show args) (not (any ("--skip-provider-button" `Text.isPrefixOf`) args))
            assertBool "" (said `Text.isInfixOf` Sso.messagePage "only the team, ask <ops> {{.Footer}}")
            assertBool "" (("--custom-templates-dir=/etc/sso/templates") `elem` args)
            assertBool "" ("Volume=/etc/salmon-sso/serve-sso/error.html:/etc/sso/templates/error.html:ro" `elem` Text.lines (Quadlet.renderContainer c))
            assertBool "read at start only, so watched" ("/etc/salmon-sso/serve-sso/error.html" `elem` Quadlet.watchedFiles c)
            assertBool "" (page `Set.member` reachable dag (mkRef "file-contents" ("/etc/containers/systemd/serve-sso.container" :: FilePath)))
        , testCase "the page of a message is readable by the front, and made so again" $ withTempDir $ \tmp -> do
            page <- maybe (assertFailure "no page") pure (Sso.messagePageFile tunnelFront{Sso.ssoMessage = Just "hello", Sso.ssoConfigDir = tmp})
            TextIO.writeFile (tmp </> "error.html") (Sso.messagePage "hello")
            setFileMode (tmp </> "error.html") 0o600
            _ <- runUp page
            mode <- (`mod` 0o1000) . fileMode <$> getFileStatus (tmp </> "error.html")
            assertEqual "" 0o644 mode
        , testProperty "a message is text on the page: no markup, no template action, nothing lost" $
            forAll (listOf (elements "ab <>&\"'{}.%$")) $ \t ->
                let html = Sso.messageHtml (Text.pack t)
                    back = foldr (\(e, c) -> Text.replace e c) html [("&amp;", "&"), ("&lt;", "<"), ("&gt;", ">"), ("&#34;", "\""), ("&#39;", "'"), ("&#123;", "{"), ("&#125;", "}")]
                 in counterexample (Text.unpack html) (not (Text.any (`elem` ("<>\"'{}" :: String)) html) && back == Text.pack t)
        , testCase "private accounts: no log format names the user, and the upstream is told nobody" $ do
            let args = Sso.frontArgs tunnelFront{Sso.ssoPrivateAccounts = True}
                format n = [a | a <- args, ("--" <> n <> "-logging-format=") `Text.isPrefixOf` a]
            mapM_ (\n -> assertEqual (Text.unpack n) 1 (length (format n))) ["auth", "request", "standard"]
            assertBool (show args) (not (any (".Username" `Text.isInfixOf`) args))
            mapM_ (\a -> assertBool (Text.unpack a) (a `elem` args)) ["--pass-user-headers=false", "--pass-basic-auth=false", "--exclude-logging-path=/oauth2/callback"]
            assertEqual "nothing else changes" (Sso.frontArgs tunnelFront) (filter (`elem` Sso.frontArgs tunnelFront) args)
        , testProperty "the three options off, whatever the front, are not in its argv or its binds" $
            forAll (elements [googleFront, githubFront, tunnelFront]) $ \s ->
                let args = Sso.frontArgs s
                 in counterexample (show args) $
                        "--skip-provider-button=true" `elem` args
                            && not (any (\a -> any (`Text.isPrefixOf` a) ["--banner", "--custom-templates", "--pass-", "--exclude-", "--auth-logging", "--request-logging", "--standard-logging"]) args)
                            && not ("error.html" `Text.isInfixOf` Quadlet.renderContainer (Sso.frontContainer s))
        , testProperty "a front that is not refused never lets every email in without a login list" $
            forAll (elements [Sso.Google, Sso.GitHub, Sso.Oidc "https://idp.example.net"]) $ \provider ->
                forAll (oneof [Sso.AllowEmails <$> names "@example.net", Sso.AllowGitHubLogins <$> names "", pure Sso.AllowNobody]) $ \allow ->
                    let s = googleFront{Sso.ssoProvider = provider, Sso.ssoAllow = allow}
                        args = Sso.frontArgs s
                        logins = [l | a <- args, Just l <- [Text.stripPrefix "--github-user=" a]]
                     in null (Sso.frontProblems s) ==>
                            counterexample (show args) ("--email-domain=*" `notElem` args || any (not . Text.null) logins)
        , testCase "the quadlet stands on the allow-list file and the caller's prerequisites" $ do
            let dag = Dag.foldDag Dag.sameRepresentative (evalDeps (frontOp googleFront))
                quadletFile = mkRef "file-contents" ("/etc/containers/systemd/serve-sso.container" :: FilePath)
                allowList = mkRef "file-contents" ("/etc/salmon-sso/serve-sso/allowed-emails" :: FilePath)
            assertEqual "" 0 (length (Dag.dagConflicts dag))
            assertBool "no quadlet file node" (Map.member quadletFile (Dag.dagNodes dag))
            assertBool "the quadlet does not wait for the allow-list" (allowList `Set.member` reachable dag quadletFile)
            act <- maybe (assertFailure "no allow-list node") pure (Map.lookup allowList (Dag.dagNodes dag))
            assertBool "an email is in the allow-list node's help or notes" (not (any ("alice" `Text.isInfixOf`) (act.extension.help : act.extension.notes)))
        , testCase "a refused declaration blocks the quadlet behind a node that says why" $ do
            let bad = googleFront{Sso.ssoAllow = Sso.AllowEmails []}
                dag = Dag.foldDag Dag.sameRepresentative (evalDeps (frontOp bad))
                quadletFile = mkRef "file-contents" ("/etc/containers/systemd/serve-sso.container" :: FilePath)
                refusal = mkRef "sso-front-refused" ("serve-sso" :: Text)
            act <- maybe (assertFailure "no refusal node") pure (Map.lookup refusal (Dag.dagNodes dag))
            assertBool (show act.extension.notes) (any ("empty" `Text.isInfixOf`) act.extension.notes)
            assertBool "the quadlet does not wait for the refusal" (refusal `Set.member` reachable dag quadletFile)
            let good = Dag.foldDag Dag.sameRepresentative (evalDeps (frontOp googleFront))
            assertBool "a good declaration has a refusal node" (not (Map.member refusal (Dag.dagNodes good)))
        , testCase "the secrets are watched keyed: their bytes and plain digests are in nothing written" $ withTempDir $ \tmp -> do
            let s =
                    githubFront
                        { Sso.ssoUnitDir = tmp </> "units"
                        , Sso.ssoClientSecretFile = tmp </> "client-secret"
                        , Sso.ssoCookieSecretFile = tmp </> "cookie-secret"
                        }
                c = Sso.frontContainer s
                clientSecret = "GOCSPX-q8Zr1vN3xKc7mT2wY5bE0hJ4"
                cookieSecret = "0123456789abcdef0123456789abcdef"
            C8.writeFile (tmp </> "client-secret") clientSecret
            C8.writeFile (tmp </> "cookie-secret") cookieSecret
            createDirectoryIfMissing True (tmp </> "units")
            Quadlet.ensureWatchKey c
            rendered <- Quadlet.renderQuadlet c
            fingerprint <- Quadlet.quadletFingerprint c
            let acts = Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps (frontOp s))))
                written = Text.unlines (rendered : fingerprint : map (\act -> act.extension.help) acts <> concatMap (\act -> act.extension.notes) acts)
            mapM_
                ( \secret -> do
                    assertBool "a secret's bytes are written" (not (Text.decodeUtf8 secret `Text.isInfixOf` written))
                    mapM_
                        (\d -> assertBool ("a plain digest of a secret is written: " <> Text.unpack d) (not (d `Text.isInfixOf` written)))
                        [Text.decodeUtf8 (Base64.encode (SHA256.hash secret)), FS.hashBytes secret]
                )
                [clientSecret, cookieSecret]
            C8.writeFile (tmp </> "client-secret") "GOCSPX-rotated"
            rotated <- Quadlet.quadletFingerprint c
            assertBool "a rotated client secret leaves the fingerprint as it was" (rotated /= fingerprint)
        ]

googleFront :: Sso.SsoFront
googleFront =
    Sso.sso
        (Podman.ContainerName "serve-sso")
        "quay.io/oauth2-proxy/oauth2-proxy:v7.15.0"
        Sso.Google
        (Sso.AllowEmails ["alice@example.net", "bob@example.org"])
        "123.apps.googleusercontent.com"
        "/srv/sso/client-secret"
        "/srv/sso/cookie-secret"
        "https://ops.example.net"
        "/run/salmon/serve.sock"
        (Sso.ListenTls "443" "/etc/tls/ops.pem" "/etc/tls/ops.key")

githubFront :: Sso.SsoFront
githubFront =
    ( Sso.sso
        (Podman.ContainerName "serve-sso")
        "quay.io/oauth2-proxy/oauth2-proxy:v7.15.0"
        Sso.GitHub
        (Sso.AllowGitHubLogins ["alice", "bob-2"])
        "Iv1.0123456789abcdef"
        "/home/op/sso/client-secret"
        "/home/op/sso/cookie-secret"
        "https://ops.example.net"
        "/run/user/1000/salmon/serve.sock"
        (Sso.ListenLoopback 4181)
    )
        { Sso.ssoScope = Systemd.User
        , Sso.ssoUnitDir = "/home/op/.config/containers/systemd"
        }

tunnelFront :: Sso.SsoFront
tunnelFront =
    ( Sso.ssoTo
        (Podman.ContainerName "serve-sso")
        "quay.io/oauth2-proxy/oauth2-proxy:v7.15.0"
        Sso.GitHub
        (Sso.AllowGitHubLogins ["alice"])
        "Iv1.0123456789abcdef"
        "/srv/sso/client-secret"
        "/srv/sso/cookie-secret"
        "https://ops.example.net"
        (Sso.UpstreamTcp "10.0.0.2" 8080)
        (Sso.ListenHostLoopback 4181)
    )
        { Sso.ssoMinimalSession = True
        }

names :: Text -> Gen [Text]
names suffix = map ((<> suffix) . Text.pack) <$> resize 4 (listOf (resize 5 (listOf (elements "ab-c"))))

frontOp :: Sso.SsoFront -> Op
frontOp = Sso.ssoFront silent ignoreTrack ignoreTrack

-- | Every node this one waits for, transitively.
reachable :: Dag.Dag Extension -> Ref -> Set.Set Ref
reachable dag = go Set.empty . pure
  where
    go seen [] = seen
    go seen (r : rest)
        | r `Set.member` seen = go seen rest
        | otherwise =
            let next = toList (Map.findWithDefault mempty r (Dag.dagDependencies dag))
             in go (Set.insert r seen) (next <> rest)
