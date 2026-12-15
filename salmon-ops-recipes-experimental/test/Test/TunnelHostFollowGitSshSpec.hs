{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The @host_follow@ unit ("SreBox.TunnelHost") following its document
from a git registry over __ssh__ (part 11 of the tunnel's Layer 2
follow-ups, feature @f763afd5@). "Test.TunnelHostFollowRegistriesSpec" ran
@git:\/\/@ and @https:\/\/@ with a credential helper; this is the third git
transport, with the operator's ssh configuration and nothing of salmon's.

Layer 0: @config host-follow@ keeps an @ssh:\/\/@ URL and an scp-like
address verbatim and the unit's @ExecStart=@ carries them; the checkout the
teardown removes is the loop's, and the teardown's notes name it with the
same line as for the other git transports; the directive's JSON has the
keys it had.

Layer 2, the set-up of "Test.TunnelHostFollowRegistriesSpec" (an edge, the
registry, dnsmasq, a host booted with systemd, a network of the test's own
with no aardvark-dns and no host port) from
@localhost\/salmon-tunnel-l2-registries-ssh:1@ (that image plus sshd and
the ssh client, @test\/tunnel-l2\/Containerfile.registries-ssh@). The
registry also runs sshd (its host key made at start, public-key
authentication only, one login @git@ whose shell is @git-shell@) over the
same bare repository. The host makes its own ssh key; the test authorizes
its public half at the registry and pins the registry's host key in a
known-hosts file of the host's: nothing reads the operator's @~\/.ssh@.

The case: @run up@ with @--registry
git+ssh:\/\/git\@registry.l2.test\/srv\/git\/hosts.git#main:hosts@ and no ssh
configuration on the host: the unit runs, every round fails (ssh cannot
ask whether to trust the host key: no terminal) and nothing is applied; the
operator's drop-in in @\/etc\/ssh\/ssh_config.d@ (the key and the
known-hosts file) before the key is authorized: rounds fail on the
registry's refusal; the key authorized and @run up@ again (the unit not
restarted): the loop clones over ssh and applies, the host handshakes with
the edge; the branch force-pushed: applied; @run down@ removes the
checkout. The host's ssh private key is in no output, journal or sshd log.

The ssh edge cases (part 12, feature @81e25968@), in a set-up of their own
(containers prefixed @salmon-hfk-@, so they run beside the first case):
the registry given in the __scp-like__ form
(@git+git\@registry.l2.test:\/srv\/git\/hosts.git#main:hosts@); the host's
key made __with a passphrase__ and authorized from the start: every round
fails on @Permission denied (publickey)@ (ssh cannot ask for the passphrase
under the unit) and nothing is applied; the passphrase loaded into __an ssh
agent__ the operator runs on the host, named by @IdentityAgent@ in the
drop-in (nothing in salmon's unit or environment): applied, a handshake; the
registry's __host key rotated__ under the loop and a commit pushed: rounds
fail on @Host key verification failed@ and the document in force stays (the
peer, its keepalive); the operator pins the new host key: the commit is
applied; @run down@. Neither the private key nor the passphrase is in any
output, journal or sshd log.

The known-hosts cases (part 13, feature @45ccb1f5@), in a set-up of their
own (containers prefixed @salmon-hfh-@): the operator pins the registry's
host key and __hashes the file__ (@ssh-keygen -H@, no name in clear): the
loop clones and applies; the registry's host key rotated and a commit
pushed: refused against the hashed pin, the document in force stays; the
operator forgets the old key (@ssh-keygen -R@) and sets
@StrictHostKeyChecking accept-new@ and @HashKnownHosts yes@ in the drop-in:
ssh learns the new key on its own, hashed, and the commit is applied; the
host key rotated again: __accept-new refuses a changed key__ (it only learns
hosts it has never seen) and the document in force stays; @run down@. The
unit is never restarted and names no ssh material.

Needs, else skipped loudly (reported as passing): @podman@, the image
(@SALMON_TEST_TUNNEL_REGISTRIES_SSH_IMAGE@), and @salmon-tunnel@
(@SALMON_TEST_TUNNEL_BIN@, else the PATH). It pulls nothing and builds
nothing.
-}
module Test.TunnelHostFollowGitSshSpec (tests) where

import Control.Exception (try)
import Control.Monad (forM_, unless)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.List (isInfixOf, isPrefixOf, nub, sort)
import qualified Data.Text as Text
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Actions.Follow.Registry as Registry
import qualified Salmon.Actions.Follow.Registry.Git as Git
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Configure (Configure (..))
import qualified SreBox.TunnelHost as Host
import SreBox.TunnelTurnup
import Test.TunnelHostFollowRegistriesSpec (Env (..), Host (..))
import qualified Test.TunnelHostFollowRegistriesSpec as R

tests :: TestTree
tests =
    testGroup
        "TunnelHostFollowGitSshSpec: the host-follow unit with a git registry over ssh"
        [ testGroup "Layer 0" layer0
        , layer2
        , layer2EdgeCases
        , layer2KnownHosts
        ]

-- | The registry's bare repository, as the registry container's sshd serves it to @git@.
gitSshRegistry :: String
gitSshRegistry = "git+ssh://git@" <> R.registryName <> "/srv/git/hosts.git#main:hosts"

-- | The same, scp-like (Layer 2 in the edge cases, part 12).
gitScpRegistry :: String
gitScpRegistry = "git+git@" <> R.registryName <> ":/srv/git/hosts.git#main:hosts"

-------------------------------------------------------------------------------
-- Layer 0

layer0 :: [TestTree]
layer0 =
    [ testCase "config host-follow keeps a git-over-ssh registry (ssh:// and scp-like) as given, and the unit's ExecStart= carries it" $
        forM_ [Text.pack gitSshRegistry, Text.pack gitScpRegistry] $ \reg -> do
            d <- runConfigure configure (SeedHostFollow "nas" reg Nothing (Just 5) Nothing)
            h <- case d of
                DirHostFollow h -> pure h
                _ -> assertFailure "not a host_follow directive"
            assertEqual "the registry, verbatim" reg h.follow_registry
            assertEqual "no problem with it" [] (Host.hostFollowProblems h)
            let rendered = Systemd.render_config (Host.hostServeUnitConfig h)
                execs = [l | l <- Text.lines rendered, "ExecStart=" `Text.isPrefixOf` l]
            assertEqual
                "ExecStart="
                ["ExecStart=/var/lib/salmon-tunnel-host/nas/salmon-tunnel run serve --follow " <> reg <> " --label nas --follow-base 5 --follow-cache /var/lib/salmon-tunnel-host/nas/cache --listen /var/lib/salmon-tunnel-host/nas/serve.sock"]
                execs
            -- nothing new in the directive: the same keys as for any registry
            case Aeson.toJSON h of
                Aeson.Object o -> assertEqual "the directive's keys" (sort ["peer", "registry", "follow_base_seconds", "state_dir"]) (sort (map Key.toText (KeyMap.keys o)))
                _ -> assertFailure "the directive is not an object"
    , testCase "the checkout the teardown removes is the loop's, and the URL the loop clones is the ssh part" $
        forM_ [(gitSshRegistry, "ssh://git@" <> Text.pack R.registryName <> "/srv/git/hosts.git"), (gitScpRegistry, "git@" <> Text.pack R.registryName <> ":/srv/git/hosts.git")] $ \(reg, url) -> do
            let h = Host.hostFollow "nas" (Text.pack reg) Nothing
            source <- either (assertFailure . Text.unpack) pure (Git.parseSource (Text.drop 4 (Text.pack reg)))
            assertEqual (reg <> ": the URL") url source.sourceUrl
            assertEqual (reg <> ": the branch") (Just "main") source.sourceBranch
            assertEqual (reg <> ": the subdirectory") (Just "hosts") source.sourceSubdir
            loops <- Registry.defaultWorkdir (Just "/var/lib/salmon-tunnel-host/nas/cache") source
            assertEqual (reg <> ": where the loop checks out") (Just loops) (Host.hostGitCheckout h)
            assertEqual (reg <> ": under the cache") (Just "/var/lib/salmon-tunnel-host/nas/cache/checkout") (Host.hostGitCheckout h)
    , testCase "the teardown's notes name the checkout, the same line as for git:// and https://" $
        forM_ [gitSshRegistry, gitScpRegistry] $ \reg ->
            assertEqual
                reg
                [ "reads /var/lib/salmon-tunnel-host/nas/cache/nas.applied.json at down, verified for label nas under /srv/hosts.pub"
                , "does nothing at up: the loop applies the document"
                , "removes the git registry's checkout /var/lib/salmon-tunnel-host/nas/cache/checkout at down, after the cache entry"
                ]
                (Host.spokeTeardownNotes (Host.hostFollow "nas" (Text.pack reg) (Just "/srv/hosts.pub")))
    ]
  where
    runConfigure (Configure f) = f

-------------------------------------------------------------------------------
-- Layer 2

sshImage :: String
sshImage = "localhost/salmon-tunnel-l2-registries-ssh:1"

-- | The operator's ssh material on the host: outside salmon's state directory and unit.
sshDir :: String
sshDir = "/etc/salmon-l2-git-ssh"

dropIn :: String
dropIn = "/etc/ssh/ssh_config.d/salmon-l2-git.conf"

layer2 :: TestTree
layer2 =
    withResource
        (R.acquireWith sshImage "SALMON_TEST_TUNNEL_REGISTRIES_SSH_IMAGE" "Containerfile.registries-ssh" "salmon-hfs-")
        R.release
        $ \getEnv ->
            testGroup
                "Layer 2 (an edge, a git registry over ssh, a systemd host)"
                [ testCase "host-follow from git over ssh: refused without the operator's ssh configuration, then without an authorized key, cloned once authorized, a force-push applied, run down" $ do
                    r <- getEnv
                    case r of
                        Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                        Right (env, _) -> gitSshCase env
                ]

{- | sshd in the registry container over the same bare repository: a host
key made now, public-key authentication only, the login @git@ only (its
shell is @git-shell@), logging to a file. Returns the registry's host key
(@ssh-ed25519 AAAA...@).
-}
startSshd :: Env -> IO String
startSshd env = prepareSshd env >> launchSshd env

-- | Host keys made now, the repository readable by @git@, no authorized key.
prepareSshd :: Env -> IO ()
prepareSshd env =
    R.podman
        [ "exec", env.envRegistry, "sh", "-c"
        , unwords
            [ "set -e; ssh-keygen -q -A;"
            , -- the repository is root's (created and pushed to as root); git-shell serves it as git
              "git config --system safe.directory '*';"
            , "chmod -R a+rX /srv/git;"
            , "install -m 0600 -o git -g git /dev/null /home/git/.ssh/authorized_keys"
            ]
        ]

-- | sshd started over the registry's host keys as they are; its ed25519 public key.
launchSshd :: Env -> IO String
launchSshd env = do
    R.podman
        [ "exec", "-d", env.envRegistry
        , "/usr/sbin/sshd", "-D", "-E", "/var/log/sshd.log"
        , "-o", "PasswordAuthentication=no", "-o", "KbdInteractiveAuthentication=no", "-o", "PermitRootLogin=no", "-o", "AllowUsers=git"
        ]
    R.waitForSecs 30 "the registry's sshd answering" $
        R.succeeds ["exec", env.envRegistry, "sh", "-c", "ssh-keyscan -t ed25519 127.0.0.1 2>/dev/null | grep -q ssh-ed25519"]
    hostKey <- R.podmanOut ["exec", env.envRegistry, "cat", "/etc/ssh/ssh_host_ed25519_key.pub"]
    case words hostKey of
        (t : k : _) -> pure (t <> " " <> k)
        _ -> ioError (userError "the registry's host key is not a public key line")

-- | The journal's lines naming ssh's refusals (no secret: the journal is checked for them), once each.
report :: String -> String -> IO ()
report what j =
    hPutStrLn stderr ("HOST FOLLOW GIT SSH, " <> what <> ": " <> show (nub [take 160 l | l <- lines j, any (`isInfixOf` l) ["Host key verification failed", "Permission denied", "failed round(s)"]]))

-- | Write @content@ to @path@ in a container through stdin (never on an argv).
writeIn :: String -> String -> String -> String -> IO ()
writeIn container path mode content = do
    (code, _, err) <- readProcessWithExitCode "podman" ["exec", "-i", container, "sh", "-c", "umask 077; cat > " <> path <> ".new && chmod " <> mode <> " " <> path <> ".new && mv " <> path <> ".new " <> path] content
    unless (code == ExitSuccess) $ assertFailure ("writing " <> path <> " in " <> container <> " failed: " <> err)

gitSshCase :: Env -> IO ()
gitSshCase env = do
    registryHostKey <- startSshd env
    edgePub <- R.trim <$> readFile (env.envDir </> "edge.pub")
    let h = R.hostOf env edgePub
        checkout = R.stateDir </> "cache" </> "checkout"
        sshdLog = R.podmanOut ["exec", env.envRegistry, "cat", "/var/log/sshd.log"]
        failedRounds n = ((show n <> " failed round(s) in a row") `isInfixOf`) <$> h.journal
    R.commitDocument env Nothing

    -- no ssh configuration on the host: the unit runs, every round fails, nothing applied
    r0 <- h.runWith gitSshRegistry "up"
    R.expectOk "up from git over ssh, no ssh configuration" r0
    assertEqual "the unit is active" "active" =<< h.property "ActiveState"
    R.waitForSecs 60 "two failed rounds in a row" (failedRounds (2 :: Int))
    journal0 <- h.journal
    assertBool ("ssh could not ask about the unknown host key, so the round failed instead of waiting: " <> R.lastLines journal0) ("Host key verification failed" `isInfixOf` journal0)
    assertEqual "nothing applied" [] =<< h.peersNow
    report "before any ssh configuration" journal0
    invocation0 <- h.property "InvocationID"

    -- the host makes its key; the operator's drop-in names it and pins the registry's host key; not yet authorized
    R.podman ["exec", env.envHost, "sh", "-c", "install -d -m 0700 " <> sshDir <> " && ssh-keygen -q -t ed25519 -N '' -C salmon-l2-host-nas -f " <> sshDir <> "/id_ed25519"]
    hostSshPub <- R.trim <$> h.onHost ["cat", sshDir </> "id_ed25519.pub"]
    writeIn env.envHost (sshDir </> "known_hosts") "0644" (R.registryName <> " " <> registryHostKey <> "\n")
    writeIn env.envHost dropIn "0644" $
        unlines
            [ "Host " <> R.registryName
            , "  IdentityFile " <> sshDir <> "/id_ed25519"
            , "  IdentitiesOnly yes"
            , "  UserKnownHostsFile " <> sshDir <> "/known_hosts"
            ]
    R.waitForSecs 90 "a round refused by the registry (key not authorized)" (("Permission denied (publickey)" `isInfixOf`) <$> h.journal)
    assertEqual "still nothing applied" [] =<< h.peersNow
    report "with the drop-in, the key not authorized" =<< h.journal
    refusedLog <- sshdLog
    assertBool ("sshd saw no accepted key yet: " <> R.lastLines refusedLog) (not ("Accepted publickey" `isInfixOf` refusedLog))

    -- the key authorized at the registry: the loop clones over ssh and applies
    writeIn env.envRegistry "/home/git/.ssh/authorized_keys" "0600" (hostSshPub <> "\n")
    R.podman ["exec", env.envRegistry, "chown", "git:git", "/home/git/.ssh/authorized_keys"]
    r1 <- R.upAndHandshake env h gitSshRegistry
    assertEqual "the second run up did not restart the unit" invocation0 =<< h.property "InvocationID"
    journal1 <- h.journal
    assertBool ("the loop says it applied the document: " <> R.lastLines journal1) ("follow: nas id=salmon-tunnel tun nas" `isInfixOf` journal1)
    served1 <- R.trim <$> R.podmanOut ["exec", env.envRegistry, "git", "-C", "/srv/git/hosts.git", "rev-parse", "main"]
    checkout1 <- R.trim <$> h.onHost ["git", "-C", checkout, "rev-parse", "HEAD"]
    assertEqual "the checkout under the cache is at the served commit" served1 checkout1
    origin <- R.trim <$> h.onHost ["git", "-C", checkout, "config", "remote.origin.url"]
    assertEqual "the checkout's remote is the URL as given" ("ssh://git@" <> R.registryName <> "/srv/git/hosts.git") origin
    acceptedLog <- sshdLog
    hPutStrLn stderr ("HOST FOLLOW GIT SSH: sshd's accepted logins so far: " <> show (length [l | l <- lines acceptedLog, "Accepted publickey for git" `isInfixOf` l]))
    assertBool ("sshd accepted the host's key for git: " <> R.lastLines acceptedLog) ("Accepted publickey for git" `isInfixOf` acceptedLog)
    applied1 <- h.applied

    -- the branch force-pushed: the served commit does not descend from the loop's
    R.commitDocumentWith True env (Just 15)
    served2 <- R.trim <$> R.podmanOut ["exec", env.envRegistry, "git", "-C", "/srv/git/hosts.git", "rev-parse", "main"]
    (ancestor, _, _) <- readProcessWithExitCode "podman" ["exec", env.envRegistry, "git", "-C", "/srv/git/hosts.git", "merge-base", "--is-ancestor", served1, served2] ""
    assertBool "the push rewrote the branch" (served1 /= served2 && ancestor /= ExitSuccess)
    R.waitForSecs 90 "the loop applying the force-pushed branch" ((== "15") <$> h.keepalive)
    applied2 <- h.applied
    assertBool ("a second application in the journal: " <> show (applied1, applied2)) (applied2 > applied1)
    checkout2 <- R.trim <$> h.onHost ["git", "-C", checkout, "rev-parse", "HEAD"]
    assertEqual "the checkout followed the rewritten branch" served2 checkout2
    gitConfig <- h.onHost ["cat", checkout </> ".git" </> "config"]
    unitFile <- h.onHost ["systemctl", "cat", R.unit]
    assertBool ("the unit names no ssh material: " <> unitFile) (not (sshDir `isInfixOf` unitFile))

    -- down: no unit, no peer, no state directory (the checkout included)
    d1 <- h.runWith gitSshRegistry "down"
    R.expectOk "down from git over ssh" d1
    assertEqual "the unit is gone" "not-found" =<< h.property "LoadState"
    assertEqual "no peer left" [] =<< h.peersNow
    d2 <- h.runWith gitSshRegistry "down"
    R.expectOk "down (2) from git over ssh" d2
    R.stateDirGone env
    finalLog <- sshdLog
    let outputs = [snd r0, snd r1, snd d1, snd d2, finalLog, gitConfig, unitFile]
    R.noSecrets env h outputs
    -- the host's ssh private key: its base64 body, line by line
    private <- h.onHost ["cat", sshDir </> "id_ed25519"]
    let body = [l | l <- lines private, not ("-----" `isInfixOf` l), length l > 20]
    assertBool "the private key has a body" (not (null body))
    fullJournal <- h.onHost ["journalctl", "--no-pager", "-o", "cat"]
    forM_ (zip [1 :: Int ..] (fullJournal : outputs)) $ \(i, o) ->
        forM_ body $ \l -> assertBool ("output " <> show i <> " holds the host's ssh private key") (not (l `isInfixOf` o))
    -- the ssh configuration was the operator's, so it is the test's to take away
    R.podman ["exec", env.envHost, "rm", "-rf", dropIn, sshDir]
    R.podman ["exec", env.envRegistry, "sh", "-c", ": > /home/git/.ssh/authorized_keys"]

-------------------------------------------------------------------------------
-- Layer 2: the ssh edge cases (part 12)

-- | The operator's ssh agent on the host, named in the drop-in by @IdentityAgent@.
agentSocket :: String
agentSocket = "/run/salmon-l2-ssh-agent.sock"

layer2EdgeCases :: TestTree
layer2EdgeCases =
    withResource
        (R.acquireWith sshImage "SALMON_TEST_TUNNEL_REGISTRIES_SSH_IMAGE" "Containerfile.registries-ssh" "salmon-hfk-")
        R.release
        $ \getEnv ->
            testGroup
                "Layer 2 (ssh edge cases: scp-like address, a passphrase key and an agent, the registry's host key rotated)"
                [ testCase "host-follow from git over ssh, scp-like: a passphrase key refused, applied through the operator's agent; the registry's host key rotated refused with the document kept, re-pinned applied; run down" $ do
                    r <- getEnv
                    case r of
                        Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                        Right (env, _) -> edgeCases env
                ]

{- | The registry's sshd stopped, its host keys replaced by new ones, and
started again; the new host key.
-}
rotateRegistryHostKey :: Env -> String -> IO String
rotateRegistryHostKey env old = do
    R.podman ["exec", env.envRegistry, "sh", "-c", "pkill -x sshd; while pgrep -x sshd >/dev/null; do sleep 0.2; done; rm -f /etc/ssh/ssh_host_*; ssh-keygen -q -A"]
    new <- launchSshd env
    assertBool "the registry's host key changed" (new /= old)
    pure new

-- | How many lines of the unit's journal hold this text.
countIn :: Host -> String -> IO Int
countIn h needle = length . filter (needle `isInfixOf`) . lines <$> h.journal

edgeCases :: Env -> IO ()
edgeCases env = do
    hostKey1 <- startSshd env
    edgePub <- R.trim <$> readFile (env.envDir </> "edge.pub")
    let h = R.hostOf env edgePub
        checkout = R.stateDir </> "cache" </> "checkout"
        sshdLog = R.podmanOut ["exec", env.envRegistry, "cat", "/var/log/sshd.log"]
        accepted = length . filter ("Accepted publickey for git" `isInfixOf`) . lines <$> sshdLog
        passFile = sshDir </> "passphrase"
        askpass = sshDir </> "askpass"
        writeDropIn withAgent =
            writeIn env.envHost dropIn "0644" $
                unlines $
                    [ "Host " <> R.registryName
                    , "  IdentityFile " <> sshDir <> "/id_ed25519"
                    , "  IdentitiesOnly yes"
                    , "  UserKnownHostsFile " <> sshDir <> "/known_hosts"
                    ]
                        <> ["  IdentityAgent " <> agentSocket | withAgent]
    R.commitDocument env Nothing

    -- the host's key, with a passphrase (handed through a file, never on the test's argv), authorized from the start
    passphrase <- R.randomHex 24
    R.podman ["exec", env.envHost, "install", "-d", "-m", "0700", sshDir]
    writeIn env.envHost passFile "0600" passphrase
    R.podman ["exec", env.envHost, "sh", "-c", "ssh-keygen -q -t ed25519 -C salmon-l2-host-nas -N \"$(cat " <> passFile <> ")\" -f " <> sshDir <> "/id_ed25519"]
    encrypted <- h.onHost ["ssh-keygen", "-y", "-P", "", "-f", sshDir </> "id_ed25519"] `orFailure` ()
    assertBool "the key does not open without its passphrase" (not encrypted)
    hostSshPub <- R.trim <$> h.onHost ["cat", sshDir </> "id_ed25519.pub"]
    writeIn env.envRegistry "/home/git/.ssh/authorized_keys" "0600" (hostSshPub <> "\n")
    R.podman ["exec", env.envRegistry, "chown", "git:git", "/home/git/.ssh/authorized_keys"]
    writeIn env.envHost (sshDir </> "known_hosts") "0644" (R.registryName <> " " <> hostKey1 <> "\n")
    writeDropIn False

    -- the scp-like address, the key unusable under the unit: every round fails, nothing applied
    r0 <- h.runWith gitScpRegistry "up"
    R.expectOk "up from git over ssh (scp-like), a passphrase key" r0
    assertEqual "the unit is active" "active" =<< h.property "ActiveState"
    R.waitForSecs 60 "two failed rounds in a row" ((("2 failed round(s) in a row") `isInfixOf`) <$> h.journal)
    journal0 <- h.journal
    report "a passphrase key, no agent" journal0
    assertBool ("the registry refused: the key's passphrase cannot be asked for under the unit: " <> R.lastLines journal0) ("Permission denied (publickey)" `isInfixOf` journal0)
    assertEqual "nothing applied" [] =<< h.peersNow
    assertEqual "sshd accepted no key" 0 =<< accepted
    invocation0 <- h.property "InvocationID"

    -- the operator's agent: started on the host, the passphrase given through askpass, the drop-in names its socket
    R.podman ["exec", "-d", env.envHost, "ssh-agent", "-D", "-a", agentSocket]
    R.waitForSecs 30 "the agent's socket" (R.succeeds ["exec", env.envHost, "test", "-S", agentSocket])
    writeIn env.envHost askpass "0700" ("#!/bin/sh\nexec cat " <> passFile <> "\n")
    R.podman ["exec", "--env", "SSH_AUTH_SOCK=" <> agentSocket, "--env", "SSH_ASKPASS=" <> askpass, "--env", "SSH_ASKPASS_REQUIRE=force", "--env", "DISPLAY=none", env.envHost, "ssh-add", "-q", sshDir </> "id_ed25519"]
    R.podman ["exec", env.envHost, "rm", "-f", passFile, askpass]
    listed <- R.podmanOut ["exec", "--env", "SSH_AUTH_SOCK=" <> agentSocket, env.envHost, "ssh-add", "-L"]
    assertBool "the agent holds the host's key" (take 2 (words hostSshPub) `elem` map (take 2 . words) (lines listed))
    writeDropIn True
    r1 <- R.upAndHandshake env h gitScpRegistry
    assertEqual "the second run up did not restart the unit" invocation0 =<< h.property "InvocationID"
    served1 <- R.trim <$> R.podmanOut ["exec", env.envRegistry, "git", "-C", "/srv/git/hosts.git", "rev-parse", "main"]
    checkout1 <- R.trim <$> h.onHost ["git", "-C", checkout, "rev-parse", "HEAD"]
    assertEqual "the checkout under the cache is at the served commit" served1 checkout1
    origin <- R.trim <$> h.onHost ["git", "-C", checkout, "config", "remote.origin.url"]
    assertEqual "the checkout's remote is the scp-like address as given" ("git@" <> R.registryName <> ":/srv/git/hosts.git") origin
    accepted1 <- accepted
    assertBool "sshd accepted the agent's key" (accepted1 > 0)
    applied1 <- h.applied

    -- the registry's host key rotated, a commit pushed: refused, the document in force stays
    hostKey2 <- rotateRegistryHostKey env hostKey1
    -- the baseline after the rotation: the loop's rounds before it logged in as well
    acceptedAtRotation <- accepted
    verificationFailed0 <- countIn h "Host key verification failed"
    failedRounds0 <- countIn h "failed round(s) in a row"
    R.commitDocument env (Just 15)
    waited <- try (R.waitForSecs 120 "two rounds failed after the rotation" ((>= failedRounds0 + 2) <$> countIn h "failed round(s) in a row"))
    journal2 <- h.journal
    report "the registry's host key rotated" journal2
    either (\(e :: IOError) -> assertFailure (show e <> ": " <> R.lastLines journal2)) pure waited
    verificationFailed1 <- countIn h "Host key verification failed"
    assertBool ("the rounds failed on the host key: " <> R.lastLines journal2) (verificationFailed1 > verificationFailed0)
    failedRounds1 <- countIn h "failed round(s) in a row"
    replayed <- countIn h "replaying the cached document"
    hPutStrLn stderr ("HOST FOLLOW GIT SSH, after the rotation: " <> show (failedRounds1 - failedRounds0) <> " failed round(s), " <> show (verificationFailed1 - verificationFailed0) <> " 'Host key verification failed' line(s), " <> show replayed <> " replay line(s)")
    assertEqual "the document in force stays: the peer" [edgePub] =<< h.peersNow
    assertEqual "the document in force stays: its keepalive" "25" =<< h.keepalive
    assertEqual "nothing applied since" applied1 =<< h.applied
    assertEqual "sshd accepted no new login" acceptedAtRotation =<< accepted
    assertEqual "the checkout did not move" checkout1 . R.trim =<< h.onHost ["git", "-C", checkout, "rev-parse", "HEAD"]

    -- the operator pins the new host key: the commit applied
    writeIn env.envHost (sshDir </> "known_hosts") "0644" (R.registryName <> " " <> hostKey2 <> "\n")
    R.waitForSecs 90 "the loop applying the commit after the re-pin" ((== "15") <$> h.keepalive)
    applied2 <- h.applied
    assertBool ("a second application in the journal: " <> show (applied1, applied2)) (applied2 > applied1)
    served2 <- R.trim <$> R.podmanOut ["exec", env.envRegistry, "git", "-C", "/srv/git/hosts.git", "rev-parse", "main"]
    assertEqual "the checkout followed" served2 . R.trim =<< h.onHost ["git", "-C", checkout, "rev-parse", "HEAD"]
    unitFile <- h.onHost ["systemctl", "cat", R.unit]
    assertBool ("the unit names no ssh material: " <> unitFile) (not (sshDir `isInfixOf` unitFile) && not (agentSocket `isInfixOf` unitFile))
    gitConfig <- h.onHost ["cat", checkout </> ".git" </> "config"]

    -- down
    d1 <- h.runWith gitScpRegistry "down"
    R.expectOk "down from git over ssh (scp-like)" d1
    assertEqual "the unit is gone" "not-found" =<< h.property "LoadState"
    assertEqual "no peer left" [] =<< h.peersNow
    R.stateDirGone env
    finalLog <- sshdLog
    let outputs = [snd r0, snd r1, snd d1, finalLog, gitConfig, unitFile]
    R.noSecrets env h outputs
    private <- h.onHost ["cat", sshDir </> "id_ed25519"]
    let body = [l | l <- lines private, not ("-----" `isInfixOf` l), length l > 20]
    assertBool "the private key has a body" (not (null body))
    fullJournal <- h.onHost ["journalctl", "--no-pager", "-o", "cat"]
    forM_ (zip [1 :: Int ..] (fullJournal : outputs)) $ \(i, o) -> do
        forM_ body $ \l -> assertBool ("output " <> show i <> " holds the host's ssh private key") (not (l `isInfixOf` o))
        assertBool ("output " <> show i <> " holds the key's passphrase") (not (passphrase `isInfixOf` o))
    -- the agent and the ssh configuration were the operator's, so they are the test's to take away
    R.podman ["exec", env.envHost, "sh", "-c", "pkill -x ssh-agent; rm -rf " <> dropIn <> " " <> sshDir <> " " <> agentSocket]
    R.podman ["exec", env.envRegistry, "sh", "-c", ": > /home/git/.ssh/authorized_keys"]
  where
    -- True when the command succeeded
    orFailure act () = either (const False :: IOError -> Bool) (const True) <$> try act

-------------------------------------------------------------------------------
-- Layer 2: a hashed known-hosts file and accept-new (part 13)

layer2KnownHosts :: TestTree
layer2KnownHosts =
    withResource
        (R.acquireWith sshImage "SALMON_TEST_TUNNEL_REGISTRIES_SSH_IMAGE" "Containerfile.registries-ssh" "salmon-hfh-")
        R.release
        $ \getEnv ->
            testGroup
                "Layer 2 (ssh known hosts: a hashed file, accept-new)"
                [ testCase "host-follow from git over ssh: applied with the registry pinned in a hashed known-hosts file; a rotated host key refused; accept-new learns the new key (hashed) and applies; a second rotation refused by accept-new; run down" $ do
                    r <- getEnv
                    case r of
                        Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                        Right (env, _) -> knownHostsCase env
                ]

knownHostsCase :: Env -> IO ()
knownHostsCase env = do
    hostKey1 <- startSshd env
    edgePub <- R.trim <$> readFile (env.envDir </> "edge.pub")
    let h = R.hostOf env edgePub
        checkout = R.stateDir </> "cache" </> "checkout"
        knownHosts = sshDir </> "known_hosts"
        sshdLog = R.podmanOut ["exec", env.envRegistry, "cat", "/var/log/sshd.log"]
        accepted = length . filter ("Accepted publickey for git" `isInfixOf`) . lines <$> sshdLog
        writeDropIn extra =
            writeIn env.envHost dropIn "0644" $
                unlines $
                    [ "Host " <> R.registryName
                    , "  IdentityFile " <> sshDir <> "/id_ed25519"
                    , "  IdentitiesOnly yes"
                    , "  UserKnownHostsFile " <> knownHosts
                    ]
                        <> extra
        -- the registry's keys as ssh-keygen finds them in the host's file (the hashed entries included)
        pinned = do
            (_, out, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "ssh-keygen", "-F", R.registryName, "-f", knownHosts] ""
            pure [unwords (take 2 rest) | l <- lines out, not ("#" `isPrefixOf` l), (_ : rest) <- [words l]]
        -- every entry hashed, the registry's name nowhere in clear
        assertHashed what = do
            content <- h.onHost ["cat", knownHosts]
            let entries = [l | l <- lines content, not (null l), not ("#" `isPrefixOf` l)]
            assertBool (what <> ": the file has entries") (not (null entries))
            assertBool (what <> ": every entry is hashed: " <> content) (all ("|1|" `isPrefixOf`) entries)
            assertBool (what <> ": the registry's name is not in clear") (not (R.registryName `isInfixOf` content))
        refusedAfterRotation what keepaliveInForce appliedInForce keepaliveNew = do
            -- the baseline after the rotation: the loop's rounds before it logged in as well
            acceptedInForce <- accepted
            verificationFailed0 <- countIn h "Host key verification failed"
            failedRounds0 <- countIn h "failed round(s) in a row"
            R.commitDocument env (Just keepaliveNew)
            waited <- try (R.waitForSecs 120 ("two rounds failed after the rotation (" <> what <> ")") ((>= failedRounds0 + 2) <$> countIn h "failed round(s) in a row"))
            journal <- h.journal
            report what journal
            either (\(e :: IOError) -> assertFailure (show e <> ": " <> R.lastLines journal)) pure waited
            verificationFailed1 <- countIn h "Host key verification failed"
            assertBool ("the rounds failed on the host key (" <> what <> "): " <> R.lastLines journal) (verificationFailed1 > verificationFailed0)
            assertEqual ("the document in force stays (" <> what <> "): the peer") [edgePub] =<< h.peersNow
            assertEqual ("the document in force stays (" <> what <> "): its keepalive") keepaliveInForce =<< h.keepalive
            assertEqual ("nothing applied since (" <> what <> ")") appliedInForce =<< h.applied
            assertEqual ("sshd accepted no new login (" <> what <> ")") acceptedInForce =<< accepted
    R.commitDocument env Nothing

    -- the host's key, authorized from the start
    R.podman ["exec", env.envHost, "sh", "-c", "install -d -m 0700 " <> sshDir <> " && ssh-keygen -q -t ed25519 -N '' -C salmon-l2-host-nas -f " <> sshDir <> "/id_ed25519"]
    hostSshPub <- R.trim <$> h.onHost ["cat", sshDir </> "id_ed25519.pub"]
    writeIn env.envRegistry "/home/git/.ssh/authorized_keys" "0600" (hostSshPub <> "\n")
    R.podman ["exec", env.envRegistry, "chown", "git:git", "/home/git/.ssh/authorized_keys"]

    -- 1. the operator pins the registry's host key and hashes the file (ssh-keygen -H): applied
    writeIn env.envHost knownHosts "0644" (R.registryName <> " " <> hostKey1 <> "\n")
    R.podman ["exec", env.envHost, "sh", "-c", "ssh-keygen -q -H -f " <> knownHosts <> " >/dev/null && rm -f " <> knownHosts <> ".old"]
    assertHashed "pinned by the operator"
    assertEqual "ssh-keygen finds the registry's key in the hashed file" [hostKey1] =<< pinned
    writeDropIn []
    r0 <- R.upAndHandshake env h gitSshRegistry
    accepted1 <- accepted
    assertBool "sshd accepted the host's key" (accepted1 > 0)
    applied1 <- h.applied
    served1 <- R.trim <$> R.podmanOut ["exec", env.envRegistry, "git", "-C", "/srv/git/hosts.git", "rev-parse", "main"]
    assertEqual "the checkout under the cache is at the served commit" served1 . R.trim =<< h.onHost ["git", "-C", checkout, "rev-parse", "HEAD"]
    invocation0 <- h.property "InvocationID"

    -- 2. the registry's host key rotated, a commit pushed: refused against the hashed pin, the document in force stays
    hostKey2 <- rotateRegistryHostKey env hostKey1
    refusedAfterRotation "the hashed pin, the key rotated" "25" applied1 15

    -- 3. the operator forgets the old key and lets ssh learn the next one (accept-new), hashed: the commit applied
    writeDropIn ["  StrictHostKeyChecking accept-new", "  HashKnownHosts yes"]
    R.podman ["exec", env.envHost, "sh", "-c", "ssh-keygen -q -R " <> R.registryName <> " -f " <> knownHosts <> " >/dev/null && rm -f " <> knownHosts <> ".old"]
    assertEqual "the old key is forgotten" [] =<< pinned
    R.waitForSecs 90 "the loop applying the commit once accept-new learnt the new key" ((== "15") <$> h.keepalive)
    applied2 <- h.applied
    assertBool ("a second application in the journal: " <> show (applied1, applied2)) (applied2 > applied1)
    assertEqual "ssh learnt the registry's new key" [hostKey2] =<< pinned
    assertHashed "learnt by accept-new"
    accepted2 <- accepted
    assertBool "sshd accepted a new login" (accepted2 > accepted1)
    learnt <- countIn h "Permanently added"
    hPutStrLn stderr ("HOST FOLLOW GIT SSH, accept-new: " <> show learnt <> " 'Permanently added' line(s) in the unit's journal")

    -- 4. rotated again: accept-new learns a new host, never a changed key; the document in force stays
    _hostKey3 <- rotateRegistryHostKey env hostKey2
    refusedAfterRotation "accept-new, the key rotated again" "15" applied2 20
    assertEqual "the file still holds the key accept-new learnt" [hostKey2] =<< pinned
    assertEqual "the unit was never restarted" invocation0 =<< h.property "InvocationID"
    unitFile <- h.onHost ["systemctl", "cat", R.unit]
    assertBool ("the unit names no ssh material: " <> unitFile) (not (sshDir `isInfixOf` unitFile))
    gitConfig <- h.onHost ["cat", checkout </> ".git" </> "config"]

    -- down
    d1 <- h.runWith gitSshRegistry "down"
    R.expectOk "down from git over ssh (known hosts)" d1
    assertEqual "the unit is gone" "not-found" =<< h.property "LoadState"
    assertEqual "no peer left" [] =<< h.peersNow
    R.stateDirGone env
    finalLog <- sshdLog
    let outputs = [snd r0, snd d1, finalLog, gitConfig, unitFile]
    R.noSecrets env h outputs
    private <- h.onHost ["cat", sshDir </> "id_ed25519"]
    let body = [l | l <- lines private, not ("-----" `isInfixOf` l), length l > 20]
    assertBool "the private key has a body" (not (null body))
    fullJournal <- h.onHost ["journalctl", "--no-pager", "-o", "cat"]
    forM_ (zip [1 :: Int ..] (fullJournal : outputs)) $ \(i, o) ->
        forM_ body $ \l -> assertBool ("output " <> show i <> " holds the host's ssh private key") (not (l `isInfixOf` o))
    -- the ssh configuration was the operator's, so it is the test's to take away
    R.podman ["exec", env.envHost, "rm", "-rf", dropIn, sshDir]
    R.podman ["exec", env.envRegistry, "sh", "-c", ": > /home/git/.ssh/authorized_keys"]
