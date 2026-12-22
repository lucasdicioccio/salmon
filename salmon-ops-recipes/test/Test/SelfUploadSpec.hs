{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 2: "Salmon.Builtin.Nodes.Self"'s upload-and-call
(@Self.uploadAndCallSelfAsSudoWith@, through @salmon-ops-self-upload-fixture@)
against a throwaway sshd whose login has never logged in: no @~\/tmp@.
rsync does not make the directory it copies into, so before feature
@9314ab24@ the upload exited 3 there (what "Test.TunnelSshDeliverySpec"
found for the tunnel's own uploads); the upload now stands on
@Self.remoteDirectory@ (@mkdir -p DIR@ over ssh, as the login).

Two containers of one image ('sshImage', @test\/self-upload-l2\/Containerfile@)
on a podman network of the test's own, nothing on a host port:

* __the host__: @sshd -D -e@ with a host key the test generated, the login
  @salmon@ (passwordless sudo) with the test's public key as its only
  authorized key.
* __the control machine__: the fixture bind-mounted, the test's temporary
  directory at @\/work@ (the client key, the known-hosts file pinning the
  host's key). No ssh runs from the machine running the test, so nothing
  reads the operator's @~\/.ssh@.

The run: @config push ... --remote-dir tmp | run up@ makes @~\/tmp@ (the
login's), uploads the fixture there and runs it under sudo, which writes a
root-owned marker; a second run succeeds unchanged; a nested
@--remote-dir tmp\/a\/b@ is made whole; no output holds the client's key.

Needs, else skipped loudly (reported as passing): @podman@, the image
(@SALMON_TEST_SELF_SSH_IMAGE@), and the fixture
(@SALMON_TEST_SELF_UPLOAD_BIN@, else the PATH, where @cabal test@ puts it).
It pulls nothing and builds nothing.
-}
module Test.SelfUploadSpec (
    tests,

    -- * The two containers, for "Test.BootstrapSpec"
    Env (..),
    acquire,
    release,
    fixtureName,
    podman,
    podmanOut,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, void, when)
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (doesDirectoryExist, doesFileExist, findExecutable, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (createTempDirectory)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

sshImage :: String
sshImage = "localhost/salmon-self-upload-l2-ssh:1"

fixtureName :: String
fixtureName = "salmon-ops-self-upload-fixture"

data Env = Env
    { envBin :: FilePath
    , envImage :: String
    , envDir :: FilePath
    , envNet :: String
    , envHost :: String
    , envCtl :: String
    }

tests :: TestTree
tests =
    withResource acquire release $ \getEnv ->
        testGroup
            "SelfUploadSpec: Self.uploadAndCallSelfAsSudoWith to a fresh login (Layer 2, a throwaway sshd)"
            [ testCase "the upload makes its directory first; again unchanged; a nested directory" $ do
                r <- getEnv
                case r of
                    Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                    Right (env, _) -> uploading env
            ]

type Resource = Either String (Env, IO ())

acquire :: IO Resource
acquire = do
    hasPodman <- isJust <$> findExecutable "podman"
    image <- maybe sshImage id <$> lookupEnv "SALMON_TEST_SELF_SSH_IMAGE"
    fromEnv <- lookupEnv "SALMON_TEST_SELF_UPLOAD_BIN"
    bin <- maybe (findExecutable fixtureName) (pure . Just) fromEnv
    binOk <- maybe (pure False) doesFileExist bin
    imageOk <- if hasPodman then succeeds ["image", "exists", image] else pure False
    case bin of
        _ | not hasPodman -> pure (Left "`podman` not found on PATH")
        _ | not imageOk -> pure (Left ("the image " <> image <> " is not built (podman build --pull=never -t " <> sshImage <> " salmon-ops-recipes/test/self-upload-l2)"))
        Just b | binOk -> do
            suffix <- uniqueSuffix
            tmp <- getTemporaryDirectory
            dir <- createTempDirectory tmp "salmon-self-upload"
            let name what = "salmon-su-" <> what <> "-" <> suffix
                env = Env b image dir (name "net") (name "host") (name "ctl")
                stop = do
                    forM_ [env.envCtl, env.envHost] $ \c ->
                        void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "1", c] "")
                    void (readProcessWithExitCode "podman" ["network", "rm", "-f", env.envNet] "")
                    -- files the containers made in /work are owned by subordinate ids
                    void (readProcessWithExitCode "podman" ["unshare", "rm", "-rf", env.envDir] "")
                    present <- doesDirectoryExist env.envDir
                    when present (removeDirectoryRecursive env.envDir)
            started <- try (setUp env)
            case started of
                Left (e :: SomeException) -> do
                    stop
                    ioError (userError ("setting up the Self upload Layer 2 test failed: " <> show e))
                Right () -> pure (Right (env, stop))
        _ -> pure (Left ("no " <> fixtureName <> " binary (SALMON_TEST_SELF_UPLOAD_BIN or on PATH)"))

release :: Resource -> IO ()
release (Right (_, stop)) = stop
release (Left _) = pure ()

{- | The keys (made in a throwaway container: none by this machine's ssh
tools), then the host's sshd and the control container, and a wait until
the control container logs in.
-}
setUp :: Env -> IO ()
setUp env = do
    podman ["network", "create", env.envNet]
    let work = env.envDir <> ":/work:Z"
    podman
        [ "run", "--rm", "--network", "none", "-v", work, "--entrypoint", "sh", env.envImage, "-c"
        , "set -e; cd /work; umask 077"
            <> "; ssh-keygen -q -t ed25519 -N '' -C salmon-self-upload-test-client -f id"
            <> "; ssh-keygen -q -t ed25519 -N '' -C salmon-self-upload-test-host -f hostkey"
            <> "; cp id.pub authorized_keys; chmod 644 authorized_keys"
            <> "; echo \"" <> env.envHost <> " $(cut -d' ' -f1,2 hostkey.pub)\" > known_hosts"
        ]
    podman
        [ "run", "-d", "--name", env.envHost, "--network", env.envNet
        , "-v", env.envDir </> "hostkey" <> ":/etc/ssh/ssh_host_ed25519_key:ro,Z"
        , "-v", env.envDir </> "authorized_keys" <> ":/home/salmon/.ssh/authorized_keys:ro,Z"
        , env.envImage
        ]
    podman
        [ "run", "-d", "--name", env.envCtl, "--network", env.envNet
        , "-v", work
        , "-v", env.envBin <> ":/usr/local/bin/" <> fixtureName <> ":ro,Z"
        , "--entrypoint", "sleep", env.envImage, "infinity"
        ]
    waitForSecs 30 "sshd answering the control container" $
        (\(code, _, _) -> code == ExitSuccess)
            <$> readProcessWithExitCode
                "podman"
                ["exec", env.envCtl, "ssh", "-F", "/dev/null", "-i", "/work/id", "-o", "IdentitiesOnly=yes", "-o", "UserKnownHostsFile=/work/known_hosts", "-o", "BatchMode=yes", "-o", "ConnectTimeout=3", "salmon@" <> env.envHost, "true"]
                ""

-------------------------------------------------------------------------------

uploading :: Env -> IO ()
uploading env = do
    let push remoteDir marker = do
            (code, out, err) <-
                readProcessWithExitCode
                    "podman"
                    [ "exec", "-w", "/work", env.envCtl, "sh", "-c"
                    , fixtureName <> " config push --host " <> env.envHost <> " --user salmon --identity /work/id --known-hosts /work/known_hosts"
                        <> " --remote-dir " <> remoteDir <> " --marker " <> marker
                        <> " | " <> fixtureName <> " run up"
                    ]
                    ""
            hPutStrLn stderr ("SELF UPLOAD --remote-dir " <> remoteDir <> ": exit " <> show code)
            pure (code, out <> err)
        expectOk label (code, o) =
            unless (code == ExitSuccess) $
                assertFailure ("run up " <> label <> " failed: " <> unlines [take 600 l | l <- lines o, any (`isInfixOf` l) ["Failed", "Blocked", "stderr", "rror", "denied", "refused", "rsync"]])
        onHost args = podmanOut (["exec", env.envHost] <> args)
        trim = takeWhile (`notElem` ("\n\r" :: String))

    -- 0. a fresh login: no ~/tmp
    (fresh, _, _) <- readProcessWithExitCode "podman" ["exec", env.envHost, "test", "-e", "/home/salmon/tmp"] ""
    assertEqual "the login has no ~/tmp to begin with" (ExitFailure 1) fresh

    -- 1. up: ~/tmp made by the login, the binary uploaded, run under sudo
    r1 <- push "tmp" "/var/tmp/salmon-self-upload-1"
    expectOk "(1)" r1
    tmpOwner <- trim <$> onHost ["stat", "-c", "%U", "/home/salmon/tmp"]
    assertEqual "~/tmp, made by the login over ssh" "salmon" tmpOwner
    uploaded <- trim <$> onHost ["stat", "-c", "%U %s", "/home/salmon/tmp/" <> fixtureName]
    localSize <- trim <$> podmanOut ["exec", env.envCtl, "stat", "-L", "-c", "%s", "/usr/local/bin/" <> fixtureName]
    assertEqual "the upload: the login's, the same size" ("salmon " <> localSize) uploaded
    marker <- onHost ["stat", "-c", "%U", "/var/tmp/salmon-self-upload-1"]
    assertEqual "the remote run wrote its marker, under sudo" "root" (trim marker)
    said <- onHost ["cat", "/var/tmp/salmon-self-upload-1"]
    assertEqual "the marker's contents" "salmon-self-upload-fixture\n" said

    -- 2. again: the mkdir is idempotent
    r2 <- push "tmp" "/var/tmp/salmon-self-upload-1"
    expectOk "(2)" r2

    -- 3. a nested directory, made whole
    r3 <- push "tmp/a/b" "/var/tmp/salmon-self-upload-3"
    expectOk "(nested)" r3
    nested <- trim <$> onHost ["stat", "-c", "%U", "/home/salmon/tmp/a/b/" <> fixtureName]
    assertEqual "the upload under tmp/a/b" "salmon" nested
    void (onHost ["test", "-f", "/var/tmp/salmon-self-upload-3"])

    -- no secret in what any run printed
    clientKey <- readFile (env.envDir </> "id")
    let clientKeyBody = concat (filter (not . ("-----" `isInfixOf`)) (lines clientKey))
    forM_ (zip [1 :: Int ..] [snd r1, snd r2, snd r3]) $ \(i, o) ->
        assertBool ("run " <> show i <> " printed the client's private key") (null clientKeyBody || not (take 40 clientKeyBody `isInfixOf` o))

-------------------------------------------------------------------------------
-- helpers

podman :: [String] -> IO ()
podman args = void (podmanOut args)

podmanOut :: [String] -> IO String
podmanOut args = do
    (code, out, err) <- readProcessWithExitCode "podman" args ""
    unless (code == ExitSuccess) $
        ioError (userError ("podman " <> unwords (take 4 args) <> " ... exited " <> show code <> ": " <> err))
    pure out

succeeds :: [String] -> IO Bool
succeeds args = (\(code, _, _) -> code == ExitSuccess) <$> readProcessWithExitCode "podman" args ""

waitForSecs :: Int -> String -> IO Bool -> IO ()
waitForSecs secs what probe = do
    t0 <- getPOSIXTime
    let go = do
            ok <- probe
            unless ok $ do
                t <- getPOSIXTime
                when (t - t0 > fromIntegral secs) $ ioError (userError (what <> " did not happen within " <> show secs <> "s"))
                threadDelay 500000 >> go
    go

uniqueSuffix :: IO String
uniqueSuffix = do
    pid <- getProcessID
    t <- getPOSIXTime
    pure (show pid <> "-" <> show (floor (t * 1000) `mod` (100000000 :: Integer)))
