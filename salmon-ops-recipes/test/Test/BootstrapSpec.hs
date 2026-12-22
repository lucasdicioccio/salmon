{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | "Salmon.Builtin.Nodes.Bootstrap": the right binary for the target's
architecture, verified there, or a refusal.

Three kinds of case. /Pure/: reading @uname@, choosing from a manifest, what
the node declares. /The scripts/ the target would run, run here by @sh@ in a
temporary directory. /Layer 2/, over a real ssh hop to the throwaway sshd of
"Test.SelfUploadSpec" (same image, same needs, skipped as loudly), with the
@bootstrap@ half of @salmon-ops-self-upload-fixture@.

Every machine here is x86_64. The aarch64 target is a @uname@ that says so,
in front of the real one on the test host's PATH: it shows which binary is
chosen and what is refused, and not that an aarch64 binary runs.
-}
module Test.BootstrapSpec (tests) where

import Control.Monad (unless, void)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.List (isInfixOf, isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (createDirectory, createDirectoryLink, getSymbolicLinkTarget, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..), opAct)
import Salmon.Builtin.Nodes.Bootstrap
import Salmon.Builtin.Nodes.RemoteFile (contentDigest)
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import Salmon.Op.Actions (Act (..), Actions (..))
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Track (trackedGraph)
import Salmon.Reporter (silent)

import Test.Harness (withTempDir)
import Test.SelfUploadSpec (Env (..), acquire, fixtureName, podman, podmanOut, release)

tests :: TestTree
tests =
    testGroup
        "Bootstrap: the binary for the target's architecture"
        [ testGroup
            "choosing"
            [ testCase "uname's answers, aliases folded; anything else is no answer" unames
            , testCase "this binary is for this platform only" thisPlatformOnly
            , testCase "a manifest: found, missing, another commit" fromManifest
            , testCase "a manifest file: relative paths, bad digests, no file" manifestFile
            , testCase "what the node says is fixed before the target is asked" declared
            ]
        , testGroup
            "the scripts, under a local sh"
            [ testCase "place, check, damage, a second version, prune" scripts
            , testCase "bytes that are not the declared ones leave the link alone" truncated
            , testCase "a directory by the link's name is refused; a plain file is replaced" inTheWay
            ]
        , withResource acquire release $ \getEnv ->
            testCase "over ssh: chosen, verified, refused (Layer 2, a throwaway sshd)" $ do
                r <- getEnv
                case r of
                    Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                    Right (env, _) -> overSsh env
        ]

x86, arm :: Platform
x86 = Platform "linux" "x86_64"
arm = Platform "linux" "aarch64"

boot :: Binaries -> Bootstrap
boot b = Bootstrap "app" "tmp" (Self.Remote "salmon" "host.example") b Nothing

-------------------------------------------------------------------------------

unames :: IO ()
unames = do
    assertEqual "x86_64" (Just x86) (parseUname "Linux x86_64\n")
    assertEqual "aarch64" (Just arm) (parseUname "Linux aarch64\n")
    assertEqual "arm64" (Just arm) (parseUname "Linux arm64\n")
    mapM_
        (\t -> assertEqual (Text.unpack t) Nothing (parseUname t))
        ["", "Linux", "Welcome!\nLinux x86_64\n", "Linux ../x86", "Linux $(id)"]

thisPlatformOnly :: IO ()
thisPlatformOnly = withTempDir $ \dir -> do
    ByteString.writeFile (dir </> "self") "me"
    let self = ThisPlatformOnly (Self.SelfPath (dir </> "self"))
    choose self localPlatform >>= assertEqual "chosen" (Right (Chosen localPlatform (dir </> "self") (contentDigest "me")))
    refused ["linux-riscv64", platformName localPlatform] =<< choose self (Platform "linux" "riscv64")

refused :: [Text] -> Either Text Chosen -> IO ()
refused ws (Left why) = mapM_ (\w -> assertBool (Text.unpack (w <> " in: " <> why)) (w `Text.isInfixOf` why)) ws
refused _ (Right c) = assertFailure ("chose " <> show c)

fromManifest :: IO ()
fromManifest = do
    let sha = Text.replicate 64 "a"
        m = Manifest "abc" (Map.fromList [("linux-aarch64", ManifestEntry "/b/arm" sha)])
        pick commit p = chooseFromManifest "/m.json" commit p m
    assertEqual "found" (Right (Chosen arm "/b/arm" sha)) (pick Nothing arm)
    assertEqual "found, of the commit" (Right (Chosen arm "/b/arm" sha)) (pick (Just "abc") arm)
    refused ["linux-x86_64", "it has linux-aarch64"] (pick Nothing x86)
    refused ["abc", "def"] (pick (Just "def") arm)

manifestFile :: IO ()
manifestFile = withTempDir $ \dir -> do
    let file = dir </> "m.json"
        sha = Text.replicate 32 "0f"
        m = Manifest "abc" (Map.fromList [("linux-x86_64", ManifestEntry "app" sha), ("linux-aarch64", ManifestEntry "/abs/app" sha)])
    Aeson.encodeFile file m
    r <- readManifest file
    assertEqual "paths" (Right [("linux-aarch64", "/abs/app"), ("linux-x86_64", dir </> "app")]) (fmap (Map.toList . fmap entryPath . manifestBinaries) r)
    Aeson.encodeFile file (Manifest "abc" (Map.fromList [("linux-x86_64", ManifestEntry "app" "0f'; id")]))
    either (const (pure ())) (assertFailure . show) =<< readManifest file
    either (const (pure ())) (assertFailure . show) =<< readManifest (dir </> "none")

declared :: IO ()
declared = do
    let extOf b = case (trackedGraph (deliverBinary Ssh.noClientOpts silent silent b)).node of
            Actions a -> a.extension
            Actionless -> error "an op without actions"
        a = extOf (boot (FromManifest "/no/such/manifest" (Just "abc")))
    assertEqual "notes" ["manifest /no/such/manifest", "commit abc"] a.notes
    assertEqual "help" "puts the app built for the machine at salmon@host.example:tmp/app" a.help
    assertEqual "one effect site whatever the source" a.ref (extOf (boot (ThisPlatformOnly (Self.SelfPath "/self")))).ref

-------------------------------------------------------------------------------

-- | A script as the target would run it, from the directory standing for the login's home.
sh :: FilePath -> Text -> String -> IO ExitCode
sh home script input = do
    (code, _, _) <- readProcessWithExitCode "sh" ["-c", "cd \"$1\" && eval \"$2\"", "sh", home, Text.unpack script] input
    pure code

version :: String -> Chosen
version bytes = Chosen x86 "/unused" (contentDigest (C8.pack bytes))

scripts :: IO ()
scripts = withTempDir $ \home -> do
    createDirectory (home </> "tmp")
    let b = boot (FromManifest "/unused" Nothing)
        (v1, v2) = (version "one", version "two")
        checkIs what c expected = sh home (checkScript b c) "" >>= assertEqual what expected
        kept = sort <$> listDirectory (home </> "tmp")
        file = Text.unpack . storedName "app"
    checkIs "nothing there" v1 (ExitFailure 3)
    sh home (placeScript b v1) "one" >>= assertEqual "placed" ExitSuccess
    checkIs "in place" v1 ExitSuccess
    getSymbolicLinkTarget (home </> "tmp/app") >>= assertEqual "the link" (file v1)
    kept >>= assertEqual "no temporary left" (sort ["app", file v1])
    ByteString.writeFile (home </> "tmp" </> file v1) "onf"
    checkIs "damaged" v1 (ExitFailure 4)
    sh home (placeScript b v1) "one" >>= assertEqual "placed again" ExitSuccess
    checkIs "repaired" v1 ExitSuccess
    checkIs "another version is not in place" v2 (ExitFailure 3)
    sh home (placeScript b v2) "two" >>= assertEqual "the second version" ExitSuccess
    kept >>= assertEqual "both kept" (sort ["app", file v1, file v2])
    ByteString.writeFile (home </> "tmp/app-notes") "mine"
    sh home (pruneScript b) "" >>= assertEqual "pruned" ExitSuccess
    kept >>= assertEqual "the superseded one gone, nothing else" (sort ["app", "app-notes", file v2])
    checkIs "still in place" v2 ExitSuccess
    assertBool "3 and 4 are failures, the rest unknown" $
        case map (interpretCheck . ExitFailure) [3, 4, 6, 255] of
            [Failure _, Failure _, Unknown, Unknown] -> True
            _ -> False

truncated :: IO ()
truncated = withTempDir $ \home -> do
    createDirectory (home </> "tmp")
    let b = boot (FromManifest "/unused" Nothing)
    sh home (placeScript b (version "one")) "one" >>= assertEqual "placed" ExitSuccess
    before <- sort <$> listDirectory (home </> "tmp")
    sh home (placeScript b (version "two")) "tw" >>= assertEqual "refused" (ExitFailure 7)
    after <- sort <$> listDirectory (home </> "tmp")
    assertEqual "nothing left behind" before after
    sh home (checkScript b (version "one")) "" >>= assertEqual "the old one still in place" ExitSuccess

inTheWay :: IO ()
inTheWay = withTempDir $ \home -> do
    let b = boot (FromManifest "/unused" Nothing)
        v = version "one"
    createDirectory (home </> "tmp")
    createDirectory (home </> "tmp/app")
    sh home (placeScript b v) "one" >>= assertEqual "a directory" (ExitFailure 8)
    listDirectory (home </> "tmp/app") >>= assertEqual "left as it was" []
    createDirectory (home </> "other")
    createDirectoryLink "../other" (home </> "tmp/app2")
    sh home (placeScript b{bootName = "app2"} v) "one" >>= assertEqual "a link to a directory" (ExitFailure 8)
    ByteString.writeFile (home </> "tmp/app3") "a self upload"
    sh home (placeScript b{bootName = "app3"} v) "one" >>= assertEqual "a plain file" ExitSuccess
    sh home (checkScript b{bootName = "app3"} v) "" >>= assertEqual "replaced" ExitSuccess

-------------------------------------------------------------------------------

overSsh :: Env -> IO ()
overSsh env = do
    let onHost args = podmanOut (["exec", env.envHost] <> args)
        onCtl script = podmanOut ["exec", "-w", "/work", env.envCtl, "sh", "-c", script]
        line = takeWhile (`notElem` ("\r\n" :: String))
        bootstrap extra marker = do
            (code, out, err) <-
                readProcessWithExitCode
                    "podman"
                    [ "exec", "-w", "/work", env.envCtl, "sh", "-c"
                    , fixtureName <> " config bootstrap --host " <> env.envHost <> " --user salmon --identity /work/id --known-hosts /work/known_hosts"
                        <> " --marker " <> marker <> " " <> extra <> " | " <> fixtureName <> " run up"
                    ]
                    ""
            hPutStrLn stderr ("BOOTSTRAP " <> extra <> ": exit " <> show code)
            pure (code, out <> err)
        sent o = "Sending" `isInfixOf` o
        expectOk what (code, o) = unless (code == ExitSuccess) $ assertFailure (what <> " failed: " <> take 3000 o)
        expectRefused what why (code, o) = do
            assertBool (what <> " was not refused") (code /= ExitSuccess)
            assertBool (what <> ": no " <> show why <> " in " <> take 3000 o) (why `isInfixOf` o)
            assertBool (what <> " sent something") (not (sent o))
        stored = sort . filter ("salmon-boot" `isPrefixOf`) . lines <$> onHost ["ls", "-1", "/home/salmon/tmp"]
        linked = line <$> onHost ["readlink", "/home/salmon/tmp/salmon-boot"]
        shaOf script = takeWhile (/= ' ') . line <$> script
        uname answer = podman ["exec", env.envHost, "sh", "-c", "printf '#!/bin/sh\\necho " <> answer <> "\\n' > /usr/local/bin/uname && chmod 755 /usr/local/bin/uname"]
        manifest file entries =
            void . onCtl $
                "cat > " <> file <> " <<'EOF'\n{\"commit\": \"abc\", \"binaries\": {"
                    <> drop 1 (concat [",\"" <> p <> "\": {\"path\": \"" <> path <> "\", \"sha256\": \"" <> sha <> "\"}" | (p, path, sha) <- entries])
                    <> "}}\nEOF"

    -- no rsync on the target: nothing here needs it
    podman ["exec", env.envHost, "rm", "/usr/bin/rsync"]
    sha <- shaOf (onCtl ("sha256sum /usr/local/bin/" <> fixtureName))
    let own = "salmon-boot-linux-x86_64-" <> take 12 sha

    -- 1. this binary, to a machine like this one
    r1 <- bootstrap "" "/var/tmp/boot-1"
    expectOk "(1)" r1
    assertBool "(1) sent" (sent (snd r1))
    linked >>= assertEqual "the link" own
    shaOf (onHost ["sha256sum", "/home/salmon/tmp/" <> own]) >>= assertEqual "its contents" sha
    onHost ["cat", "/var/tmp/boot-1"] >>= assertEqual "it ran there" "salmon-self-upload-fixture\n"

    -- 2. again: checked, not sent; then damaged: sent
    r2 <- bootstrap "" "/var/tmp/boot-2"
    expectOk "(2)" r2
    assertBool "(2) sent it again" (not (sent (snd r2)))
    void (onHost ["test", "-f", "/var/tmp/boot-2"])
    podman ["exec", env.envHost, "sh", "-c", "printf x >> /home/salmon/tmp/" <> own]
    r2' <- bootstrap "" "/var/tmp/boot-2"
    expectOk "(2, damaged)" r2'
    assertBool "(2) a damaged copy is sent again" (sent (snd r2'))

    -- 3. refusals, each leaving the target as it was
    other <- shaOf (onCtl ("cp /usr/local/bin/" <> fixtureName <> " /work/other && printf v2 >> /work/other && sha256sum /work/other"))
    let otherOn arch = "salmon-boot-linux-" <> arch <> "-" <> take 12 other
    manifest "arm-only.json" [("linux-aarch64", "other", other)]
    manifest "both.json" [("linux-aarch64", "other", other), ("linux-x86_64", "/usr/local/bin/" <> fixtureName, sha)]
    manifest "wrong-sha.json" [("linux-x86_64", "other", sha)]
    before <- stored
    bootstrap "--manifest arm-only.json" "/var/tmp/boot-3" >>= expectRefused "no x86_64 binary" "has no binary for it"
    bootstrap "--manifest both.json --commit def" "/var/tmp/boot-3" >>= expectRefused "another commit" "is of commit abc, not def"
    -- a digest nothing on the target has, or the check would be satisfied
    podman ["exec", env.envHost, "rm", "/home/salmon/tmp/salmon-boot"]
    bootstrap "--manifest wrong-sha.json" "/var/tmp/boot-3" >>= expectRefused "a file that is not the declared one" "nothing was sent"
    podman ["exec", "-u", "salmon", env.envHost, "ln", "-s", own, "/home/salmon/tmp/salmon-boot"]
    uname "Linux aarch64"
    bootstrap "" "/var/tmp/boot-3" >>= expectRefused "this binary to an aarch64 machine" "the target is linux-aarch64 and the only binary here is for linux-x86_64"
    stored >>= assertEqual "what the target holds after the refusals" before
    linked >>= assertEqual "the link after the refusals" own
    ran <- readProcessWithExitCode "podman" ["exec", env.envHost, "test", "-e", "/var/tmp/boot-3"] ""
    assertEqual "nothing refused was run" (ExitFailure 1) (let (c, _, _) = ran in c)

    -- 4. the manifest's aarch64 entry, for what says it is aarch64; the superseded one pruned
    r4 <- bootstrap "--manifest both.json --commit abc --prune" "/var/tmp/boot-4"
    expectOk "(4)" r4
    linked >>= assertEqual "the aarch64 entry" (otherOn "aarch64")
    void (onHost ["test", "-f", "/var/tmp/boot-4"])
    stored >>= assertEqual "one binary and the link" (sort ["salmon-boot", otherOn "aarch64"])
