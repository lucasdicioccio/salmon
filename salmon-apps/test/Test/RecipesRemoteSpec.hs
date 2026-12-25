{- | What a published document makes a machine run, Layer 2: a throwaway
Ubuntu 24.04 that boots with systemd (@test\/recipes-l2@, with podman, nginx
and python3 on it), set up over nothing but its own shell with
@salmon-init-locally bootstrap --follow@, then told by documents of a directory
registry, signed.

Each kind of "SreBox.Recipes" is published, changed and taken out, with what a
document may not do in between. The sign-in is the real oauth2-proxy with a
made-up GitHub application: that a visitor without a session is sent to GitHub is
looked at, and a sign-in that succeeds is "Test.ExperimentsEdgeSpec"'s, against a
stand-in.

The outer container is @--privileged@, for podman in it: rootless, so root of
its own user namespace and nothing more. The images it runs are copied from this
machine's store. Needs @podman@, the images and the static binary (see
"Test.InitializerSpec"); else skipped loudly (reported as passing).
-}
module Test.RecipesRemoteSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (forM_, unless, void)
import Data.Aeson (Value, eitherDecode, encode, object, (.=))
import qualified Data.ByteString.Lazy.Char8 as LChar8
import Data.List (intercalate, isInfixOf, isPrefixOf)
import Data.Maybe (isJust)
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCaseSteps)

import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Follow.Signature as Signature

import Test.InitializerSpec (staticBinary)

tests :: TestTree
tests = testCaseSteps "salmon-init-locally, Layer 2: a booted Ubuntu runs what documents say (podman)" $ \step -> do
    hasPodman <- isJust <$> findExecutable "podman"
    bin <- staticBinary
    missing <- if hasPodman then filterM' (\i -> (\(c, _, _) -> c /= ExitSuccess) <$> readProcessWithExitCode "podman" ["image", "exists", i] "") [image, whoami, oauth2Proxy] else pure []
    let skip why = hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
    case bin of
        _ | not hasPodman -> skip "`podman` not found on PATH"
        _ | (i : _) <- missing -> skip ("the image " <> i <> " is not here (podman pull, or see salmon-apps/test/recipes-l2)")
        Nothing -> skip "no static salmon-init-locally (see Test.InitializerSpec)"
        Just b -> do
            suffix <- show . (`mod` (10 ^ (10 :: Int))) . (floor :: Double -> Integer) . (* 1000) . realToFrac <$> getPOSIXTime
            let target = "salmon-recipes-target-" <> suffix
            flip finally (readProcessWithExitCode "podman" ["rm", "-f", "-v", "-t", "1", target] "") $ do
                void (podman ["run", "-d", "--systemd=always", "--privileged", "--name", target, "-v", b <> ":/usr/local/bin/salmon-init-locally:ro,Z", image])
                scenario step target
  where
    filterM' p = fmap concat . mapM (\x -> (\y -> [x | y]) <$> p x)

image, whoami, oauth2Proxy :: String
image = "localhost/salmon-recipes-l2:1"
whoami = "docker.io/traefik/whoami:latest"
oauth2Proxy = "quay.io/oauth2-proxy/oauth2-proxy:v7.15.0"

podman :: [String] -> IO String
podman args = do
    (code, out, err) <- readProcessWithExitCode "podman" args ""
    unless (code == ExitSuccess) $
        ioError (userError ("podman " <> unwords (take 6 args) <> " ... exited " <> show code <> ": " <> err))
    pure out

scenario :: (String -> IO ()) -> String -> IO ()
scenario step target = do
    signing <- Signature.generateKeyPair
    let there script = podman ["exec", target, "sh", "-c", script]
        attempt script = (\(c, o, e) -> (c, o <> e)) <$> readProcessWithExitCode "podman" ["exec", target, "sh", "-c", script] ""
        put path bytes = do
            (code, _, err) <- readProcessWithExitCode "podman" ["exec", "-i", target, "sh", "-c", "mkdir -p \"$(dirname \"$1\")\" && cat > \"$1.n\" && mv \"$1.n\" \"$1\"", "sh", path] bytes
            assertEqual err ExitSuccess code
        -- each entry is the text of a recipes object
        publish :: String -> [String] -> IO ()
        publish name entries = do
            recipes <- mapM (\e -> either (\w -> assertFailure (w <> " in " <> e)) pure (eitherDecode (LChar8.pack e) :: Either String Value)) entries
            let doc = encode (Follow.Document (Text.pack name) [Follow.SeedDirective (object ["recipes" .= r]) | r <- recipes] Nothing)
            signed <- Signature.signDocumentFor signing (either (const Nothing) Just (Follow.mkLabel "web")) doc
            put "/srv/registry/web.json" =<< either (assertFailure . Text.unpack) (pure . LChar8.unpack) signed
        journal = there "journalctl -u salmon-follow-init-locally.service -o cat --no-pager"
        state = there "cat /var/lib/salmon-follow/init-locally/status.json"
        eventually what probe = go (180 :: Int)
          where
            go 0 = do
                said <- filter (not . ("directory\"" `isInfixOf`)) . lines <$> journal
                listed <- things
                assertFailure (what <> ": never. There is:\n" <> listed <> "The loop said:\n" <> unlines (map (take 400) (lastOf 30 said)))
            go n = probe >>= \y -> unless y (threadDelay 500000 >> go (n - 1))
        answers url wanted = (\(c, o) -> c == ExitSuccess && wanted `isInfixOf` o) <$> attempt ("curl -sS -m 5 " <> url)
        applied name = eventually (name <> " applied") ((("\"" <> name <> "\"") `isInfixOf`) <$> state)
        invocation unit = there ("systemctl show -p InvocationID --value " <> unit)
        -- everything a document can make, with the time it was made
        things = there "ls -d /etc/salmon-test/* /opt/*.sh /etc/systemd/system/salmon-app-* /etc/systemd/system/nginx.service /etc/containers/systemd/*.container /etc/nginx/salmon-edge/* /var/lib/salmon-recipes/files/* 2>/dev/null || true; podman ps --format '{{.Names}}'; systemctl list-units --all --no-legend --plain 'salmon-app-*' 'salmon-sign-in*'"

    void (there "for i in $(seq 60); do systemctl is-system-running 2>/dev/null | grep -Eq 'running|degraded' && exit 0; sleep 0.5; done; exit 1")
    forM_ [whoami, oauth2Proxy] $ \i -> do
        (code, _, err) <- readProcessWithExitCode "sh" ["-c", "podman save \"$1\" | podman exec -i \"$2\" podman load", "sh", i, target] ""
        assertEqual err ExitSuccess code
    put "/root/fleet.pub" (Text.unpack (Signature.publicKeyText (Signature.publicKey signing)))

    step "bootstrapped with a document that has a file, a service that reads it, and a container"
    let file text = "{\"path\":\"/etc/salmon-test/greeting\",\"contents\":\"" <> text <> "\\n\"}"
        script = "{\"path\":\"/opt/web.sh\",\"mode\":\"0755\",\"contents\":\"#!/bin/sh\\ncp /etc/salmon-test/greeting index.html\\necho \\\"$WHO\\\" > who\\nid -u > user\\nexec python3 -m http.server --bind 127.0.0.1 8081\\n\"}"
        service who = "{\"name\":\"hello\",\"command\":[\"/opt/web.sh\"],\"env\":{\"WHO\":\"" <> who <> "\"},\"restart_on\":[\"/etc/salmon-test/greeting\"]}"
        container name = "{\"name\":\"" <> name <> "\",\"image\":\"" <> whoami <> "\",\"command\":[\"--name\",\"" <> name <> "\"],\"ports\":[{\"host\":8080,\"container\":80}],\"volumes\":[{\"host\":\"/srv/who\",\"container\":\"/data\"}]}"
        doc fs ss cs more = "{\"files\":[" <> intercalate "," fs <> "],\"services\":[" <> intercalate "," ss <> "],\"containers\":[" <> intercalate "," cs <> "]" <> more <> "}"
        first_ = doc [file "one", script] [service "50% of $you"] [container "who"] ""
    publish "web@1" [first_]
    (code1, out1) <- attempt "salmon-init-locally bootstrap --follow-only --follow /srv/registry --label web --follow-key web=/root/fleet.pub --follow-every 1"
    assertBool out1 (code1 == ExitSuccess && "follows web (document web@1)" `isInfixOf` out1)
    eventually "the service answers" (answers "http://127.0.0.1:8081/" "one")
    eventually "the container answers" (answers "http://127.0.0.1:8080/" "Name: who")
    assertEqual "its variable, as written" "50% of $you\n" =<< there "curl -sS http://127.0.0.1:8081/who"
    uid <- there "curl -sS http://127.0.0.1:8081/user"
    -- by number: the image has no libnss-systemd to name it
    assertBool ("not an account systemd made: " <> uid) (case reads uid of [(n, _)] -> n >= (61184 :: Int) && n <= 65519; _ -> False)
    assertEqual "no salmon user was made" "none\n" =<< there "getent passwd salmon || echo none"
    here_ <- there "ss -Hltn 'sport = :8080' 2>/dev/null || true; podman port salmon-app-who"
    assertBool ("not on the loopback alone: " <> here_) (not ("0.0.0.0:8080" `isInfixOf` here_))

    step "a document with a mistake changes nothing, and says where it is"
    before <- (,,) <$> things <*> invocation "salmon-app-hello.service" <*> invocation "salmon-app-who.service"
    publish "web@bad" [doc [file "two", script] [] ["{\"name\":\"who\",\"image\":\"whoami\"}"] ""]
    eventually "the refusal" (("$.seeds[0].directive.recipes.containers[0].image" `isInfixOf`) <$> journal)
    threadDelay 3000000
    assertEqual "nothing moved" before =<< ((,,) <$> things <*> invocation "salmon-app-hello.service" <*> invocation "salmon-app-who.service")
    assertBool "its status says so" . ("\"web@1\"" `isInfixOf`) =<< state

    step "a change: the file, and with it the service, and not the container"
    (_, hello1, who1) <- pure before
    publish "web@2" [doc [file "two", script] [service "you"] [container "who"] ""]
    eventually "the new file is served" (answers "http://127.0.0.1:8081/" "two")
    eventually "and the new variable" (answers "http://127.0.0.1:8081/who" "you")
    assertBool "the service did not restart" . (/= hello1) =<< invocation "salmon-app-hello.service"
    assertEqual "the container did" who1 =<< invocation "salmon-app-who.service"

    step "the container is another; the first is gone, though both want one port"
    publish "web@3" [doc [file "two", script] [service "you"] [container "other"] ""]
    eventually "the other answers" (answers "http://127.0.0.1:8080/" "Name: other")
    eventually "the first is gone" (not . ("salmon-app-who" `isInfixOf`) <$> things)

    step "a file of somebody else's is left, and the rest goes on"
    void (there "echo theirs > /etc/salmon-test/theirs")
    publish "web@4" ["{\"files\":[{\"path\":\"/etc/salmon-test/theirs\",\"contents\":\"mine\\n\"}]}", doc [file "three", script] [service "you"] [] ""]
    eventually "the other entry is applied" (answers "http://127.0.0.1:8081/" "three")
    eventually "it says why" (("was there before" `isInfixOf`) <$> journal)
    eventually "the container is gone" (not . ("salmon-app-other" `isInfixOf`) <$> things)
    assertEqual "" "theirs\n" =<< there "cat /etc/salmon-test/theirs"
    void (there "test -d /srv/who")

    step "a site behind the sign-in: what is missing on the machine is asked for by name"
    let web sites =
            ",\"web\":{\"certificate\":\"/etc/tls/c.pem\",\"certificate_key\":\"/etc/tls/k.pem\",\"sign_in\":{\"name\":\"auth.example.org\",\"domain\":\"example.org\",\"provider\":\"github\",\"allow\":[\"alice\"],\"client_id\":\"Iv1.0\",\"client_secret_file\":\"/etc/sso/client\",\"cookie_secret_file\":\"/etc/sso/cookie\"},\"sites\":["
                <> intercalate "," sites
                <> "]}"
        closed = "{\"name\":\"hello.example.org\",\"port\":8081}"
        open = "{\"name\":\"who.example.org\",\"port\":8080,\"open\":true}"
        visit name args = attempt ("curl -sS -m 5 -o /dev/null -w '%{http_code} %{redirect_url}' --cacert /etc/tls/c.pem --resolve " <> name <> ":443:127.0.0.1 " <> args <> " https://" <> name <> "/")
    publish "web@5" [doc [file "three", script] [service "you"] [container "who"] (web [closed, open])]
    eventually "it names the certificate" (("there is no /etc/tls/c.pem" `isInfixOf`) <$> journal)
    eventually "the rest is there" (answers "http://127.0.0.1:8080/" "Name: who")
    void (there "mkdir -p /etc/tls /etc/sso && cd /etc/tls && openssl req -x509 -newkey rsa:2048 -nodes -days 2 -keyout k.pem -out c.pem -subj /CN=example.org -addext 'subjectAltName=DNS:*.example.org' 2>/dev/null && chmod 600 k.pem")
    void (there "printf %s made-up-client-secret > /etc/sso/client; printf %s 0123456789abcdef0123456789abcdef > /etc/sso/cookie; chown 65532 /etc/sso/*; chmod 400 /etc/sso/*")
    void (there "salmon-init-locally bootstrap --follow-only --follow /srv/registry --label web --follow-key web=/root/fleet.pub --follow-every 1")
    eventually "the open site answers" ((== (ExitSuccess, "200 ")) <$> visit "who.example.org" "")
    eventually "the other sends a visitor to GitHub" ((\(c, o) -> c == ExitSuccess && "302 https://github.com/login/oauth/authorize?" `isPrefixOf` o) <$> visit "hello.example.org" "")
    assertEqual "a post without a session" (ExitSuccess, "401 ") =<< visit "hello.example.org" "-X POST"
    assertEqual "a name nobody declared" (ExitSuccess, "404 ") =<< visit "nobody.example.org" ""

    step "nothing secret in what is public"
    public <- there "journalctl -o cat --no-pager; cat /etc/systemd/system/*.service /etc/containers/systemd/*.container /etc/nginx/salmon-edge/* /run/systemd/generator/*.service; cat /var/lib/salmon-follow/init-locally/status.json; ps axww -o args"
    forM_ ["made-up-client-secret", "0123456789abcdef0123456789abcdef"] $ \s -> assertBool ("a secret is there: " <> s) (not (s `isInfixOf` public))

    step "a site is taken out; then the web part"
    publish "web@6" [doc [file "three", script] [service "you"] [container "who"] (web [closed])]
    eventually "the site is gone" ((== (ExitSuccess, "404 ")) <$> visit "who.example.org" "")
    eventually "the other is not" ((\(_, o) -> "302 " `isPrefixOf` o) <$> visit "hello.example.org" "")
    publish "web@7" [doc [file "three", script] [service "you"] [] ""]
    eventually "nginx is stopped" ((/= ExitSuccess) . fst <$> visit "hello.example.org" "")
    eventually "and the sign-in" (not . ("salmon-sign-in" `isInfixOf`) <$> things)
    assertBool "the service went with them" =<< answers "http://127.0.0.1:8081/" "three"

    step "an empty document takes all of it back, and what is somebody's stays"
    publish "web@8" []
    applied "web@8"
    eventually "all is gone" ((== "/etc/salmon-test/theirs\n") <$> things)
    void (there "test -f /etc/tls/k.pem && test -f /etc/sso/client && test -d /srv/who && test -d /var/lib/salmon-app-hello")
  where
    lastOf n xs = drop (length xs - n) xs
