{- | @salmon-init-locally bootstrap --remote ... --follow ...@ over a real ssh
hop, Layer 2: a throwaway Ubuntu 24.04 that boots with systemd, and a second
container that is the operator's machine (@test\/follow-l2@).

The registry is a directory of the target. What its documents declare is the
salmon setup itself with one authorized key more or less, which is what
@salmon-init-locally@ can be told. "Test.FollowServiceSpec" of
@salmon-ops-recipes@ has the service's own cases (a crash, a registry that is
away, another binary, a git login); this one has the delivery, the system
service, a restart of the machine, and the service of a login without sudo.

Needs what "Test.InitializerSpec" does, and that image; else skipped loudly
(reported as passing).
-}
module Test.FollowRemoteSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (forM_, unless, void)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy.Char8 as LChar8
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCaseSteps)

import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Follow.Signature as Signature

import Test.InitializerSpec (staticBinary)

tests :: TestTree
tests = testCaseSteps "salmon-init-locally --remote --follow, Layer 2: a booted Ubuntu over ssh (podman)" $ \step -> do
    hasPodman <- isJust <$> findExecutable "podman"
    bin <- staticBinary
    hasImage <- if hasPodman then (\(c, _, _) -> c == ExitSuccess) <$> readProcessWithExitCode "podman" ["image", "exists", image] "" else pure False
    let skip why = hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
    case bin of
        _ | not hasPodman -> skip "`podman` not found on PATH"
        _ | not hasImage -> skip ("the image " <> image <> " is not built (podman build -t " <> image <> " salmon-apps/test/follow-l2)")
        Nothing -> skip "no static salmon-init-locally (see Test.InitializerSpec)"
        Just b -> do
            suffix <- show . (`mod` (10 ^ (10 :: Int))) . (floor :: Double -> Integer) . (* 1000) . realToFrac <$> getPOSIXTime
            let net = "salmon-follow-net-" <> suffix
                target = "salmon-follow-target-" <> suffix
                laptop = "salmon-follow-laptop-" <> suffix
                stop = do
                    forM_ [laptop, target] $ \c -> readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] ""
                    void (readProcessWithExitCode "podman" ["network", "rm", "-f", net] "")
            flip finally stop $ do
                void (podman ["network", "create", net])
                void (podman ["run", "-d", "--systemd=always", "--name", target, "--network", net, image])
                void (podman ["run", "-d", "--name", laptop, "--network", net, "-v", b <> ":/usr/local/bin/salmon-init-locally:ro,Z", "-w", "/root", image, "sleep", "infinity"])
                scenario step target laptop

image :: String
image = "localhost/salmon-follow-l2:1"

podman :: [String] -> IO String
podman args = do
    (code, out, err) <- readProcessWithExitCode "podman" args ""
    unless (code == ExitSuccess) $
        ioError (userError ("podman " <> unwords (take 4 args) <> " ... exited " <> show code <> ": " <> err))
    pure out

scenario :: (String -> IO ()) -> String -> String -> IO ()
scenario step target laptop = do
    signing <- Signature.generateKeyPair
    let there = on target
        here = on laptop
        on c script = podman ["exec", c, "sh", "-c", script]
        put c path bytes = do
            (code, _, err) <- readProcessWithExitCode "podman" ["exec", "-i", c, "sh", "-c", "mkdir -p \"$(dirname \"$1\")\" && cat > \"$1.n\" && mv \"$1.n\" \"$1\"", "sh", path] bytes
            assertEqual err ExitSuccess code
        attempt script = (\(c, o, e) -> (c, o <> e)) <$> readProcessWithExitCode "podman" ["exec", laptop, "sh", "-c", script] ""
        remote = " --remote ubuntu@" <> target <> " --identity /root/id "
        follow registry = " --follow " <> registry <> " --label web --follow-key web=/root/fleet.pub --follow-every 1 "
        whole = remote <> "--authorized-key-file /root/id.pub" <> follow "/srv/registry"
        bootstrap args = attempt ("salmon-init-locally bootstrap" <> args)
        ok what (code, o) = o <$ assertBool (what <> " failed: " <> o) (code == ExitSuccess)
        says ws o = forM_ ws $ \w -> assertBool ("no " <> show w <> " in: " <> o) (w `isInfixOf` o)
        unit = "salmon-follow-init-locally.service"
        invocation = there ("systemctl show -p InvocationID --value " <> unit)
        -- the comments of the keys that let salmon in
        letIn = lines <$> there "cut -d' ' -f3 /home/salmon/.ssh/authorized_keys 2>/dev/null || true"
        document :: String -> [String] -> IO String
        document name keys = do
            let seed k = Follow.SeedDirective (object ["authorizedKey" .= ("ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAI" <> k <> " " <> k)])
                doc = encode (Follow.Document (Text.pack name) (map seed keys) Nothing)
            signed <- Signature.signDocumentFor signing (either (const Nothing) Just (Follow.mkLabel "web")) doc
            either (assertFailure . Text.unpack) (pure . LChar8.unpack) signed

    void (here "ssh-keygen -q -t ed25519 -N '' -C operator -f /root/id")
    put laptop "/root/fleet.pub" (Text.unpack (Signature.publicKeyText (Signature.publicKey signing)))
    operator <- here "cat /root/id.pub"
    put target "/home/ubuntu/.ssh/authorized_keys" operator
    void (there "chown ubuntu: /home/ubuntu/.ssh/authorized_keys && chmod 600 /home/ubuntu/.ssh/authorized_keys")
    let known = here ("mkdir -p /root/.ssh && ssh-keyscan -T 2 " <> target <> " > /root/.ssh/known_hosts 2>/dev/null; cat /root/.ssh/known_hosts")
        booted = eventually "the target answers over ssh" (("ed25519" `isInfixOf`) <$> known)
    booted

    step "a fresh machine: set up, then following, and told so here"
    put target "/srv/registry/web.json" =<< document "web@1" ["operator", "one"]
    r1 <- ok "the first run" =<< bootstrap whole
    hPutStrLn stderr ("REMOTE FOLLOW\n" <> r1)
    says ["sending ", "salmon-follow-init-locally.service runs and follows web (document web@1)", "bootstrap: done"] r1
    eventually "one is let in" (elem "one" <$> letIn)
    first <- invocation

    step "again: nothing sent, nothing restarted"
    r2 <- ok "the second run" =<< bootstrap whole
    assertBool "sent again" (not ("sending " `isInfixOf` r2))
    says ["follows web (document web@1)"] r2
    assertEqual "" first =<< invocation

    step "a change is applied with no one from here"
    put target "/srv/registry/web.json" =<< document "web@2" ["operator", "two"]
    -- a line of authorized_keys is added and never taken out by its node
    eventually "two is let in" (elem "two" <$> letIn)
    assertEqual "no restart for a document" first =<< invocation

    step "the machine restarts, with another document waiting"
    third <- document "web@3" ["operator", "two", "three"]
    void (podman ["stop", "-t", "20", target])
    withSystemTempDirectory "salmon-follow" $ \dir -> do
        writeFile (dir </> "web.json") third
        void (podman ["cp", dir </> "web.json", target <> ":/srv/registry/web.json"])
    void (podman ["start", target])
    eventually "three is let in" (elem "three" <$> letIn)
    second <- invocation
    assertBool "not another process" (second /= first && second /= "\n")

    step "another binary: delivered beside, one restart"
    booted
    void (here "cp /usr/local/bin/salmon-init-locally /root/newer && printf x >> /root/newer")
    let newer = remote <> "--follow-only" <> follow "/srv/registry" <> "--follow-name init-locally --follow-binary /root/newer"
    void (ok "with another binary" =<< bootstrap newer)
    after <- invocation
    assertBool "not restarted" (after /= second)
    void (ok "again" =<< bootstrap newer)
    assertEqual "restarted twice" after =<< invocation

    step "taken back: the service and its files; the setup and what the documents made stay"
    void (ok "run down" =<< attempt ("salmon-init-locally config" <> newer <> " | salmon-init-locally run down"))
    assertEqual "" "inactive\n" =<< there ("systemctl show -p ActiveState --value " <> unit)
    left <- there ("ls -d /var/lib/salmon-follow/init-locally /etc/systemd/system/" <> unit <> " /etc/systemd/system/*/" <> unit <> " 2>/dev/null || true")
    assertEqual "left behind" "" left
    assertBool "a key was taken back" . elem "three" =<< letIn
    void (there "id salmon && test -f /srv/registry/web.json && test -f /etc/sudoers.d/salmon")
    void (ok "run down again" =<< attempt ("salmon-init-locally config" <> newer <> " | salmon-init-locally run down"))

    step "a service of the login: no sudo there"
    void (there "loginctl enable-linger ubuntu; mv /etc/sudoers.d/90-cloud-init-users /root/")
    put target "/home/ubuntu/registry/web.json" =<< document "web@mine" []
    let mine = remote <> "--follow-as-user" <> follow "/home/ubuntu/registry"
        asUbuntu script = there ("runuser -u ubuntu -- env XDG_RUNTIME_DIR=/run/user/$(id -u ubuntu) sh -c '" <> script <> "'")
    r3 <- ok "as the login" =<< bootstrap mine
    says ["ubuntu@" <> target <> " answers", "follows web (document web@mine)"] r3
    assertBool "a word about lingering" (not ("enable-linger" `isInfixOf` r3))
    assertEqual "" "active\n" =<< asUbuntu ("systemctl --user show -p ActiveState --value " <> unit)
    assertEqual "its files are the login's" "ubuntu\n" =<< there "stat -c %U /home/ubuntu/.local/state/salmon-follow/init-locally"
    void (ok "run down" =<< attempt ("salmon-init-locally config" <> mine <> " | salmon-init-locally run down"))
    assertEqual "left behind" "" =<< there ("find /home/ubuntu/.local/state/salmon-follow /home/ubuntu/.config/systemd -name '*init-locally*'")
  where
    eventually what probe = go (120 :: Int)
      where
        go 0 = assertFailure (what <> ": never")
        go n = probe >>= \y -> unless y (threadDelay 500000 >> go (n - 1))
