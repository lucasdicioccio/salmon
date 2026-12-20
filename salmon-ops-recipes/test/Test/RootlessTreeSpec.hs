{- | Layer 0 for "Salmon.Builtin.Nodes.Debian.RootlessTree" (building a
Layer 3 guest tree without root) and the harness's 'vmRootfsUnder': the id
map parser, the translations both ways, the guest script (compiled with
@perl -c@ when there is a @perl@; never run, it walks @\/@), qemu's argv,
the namespace argv, and the fallback in
'Salmon.Builtin.Nodes.Debian.Debootstrap.ensureVm9pBootScript' that lets it
run there. The build and the ownership boot themselves are Layer 3 and run
by hand (module notes, "Rootless rootfses").
-}
module Test.RootlessTreeSpec (tests) where

import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Text as Text
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..))
import Salmon.Builtin.Nodes.Debian.Debootstrap (ensureVm9pBootScript)
import qualified Salmon.Builtin.Nodes.Debian.Debootstrap as Debootstrap
import Data.Foldable (toList)
import Salmon.Op.OpGraph (OpGraph (..))
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Process (proc, readCreateProcessWithExitCode)
import qualified System.Process as Process
import Salmon.Builtin.Nodes.Debian.RootlessTree
import System.Process (CmdSpec (..), CreateProcess (cmdspec))
import Test.Harness (defaultVmRootfsBase, vmRootfsUnder, withTempDir)

podmanMap :: [IdRange]
podmanMap = [IdRange 0 1000 1, IdRange 1 100000 65536]

tests :: TestTree
tests =
    testGroup
        "RootlessTree (Layer 0)"
        [ testCase "parses podman's uid_map, padding and all" $
            parseIdMap "         0       1000          1\n         1     100000      65536\n" @?= Right podmanMap
        , testCase "refuses an empty map and a line that is not three ids" $ do
            assertBool "empty" (isLeft (parseIdMap "\n"))
            assertBool "two fields" (isLeft (parseIdMap "0 1000\n"))
            assertBool "zero count" (isLeft (parseIdMap "0 1000 0\n"))
        , testCase "reclaim maps host ids to namespace ids, release the other way" $ do
            translations Reclaim podmanMap @?= [(1000, 0, 1), (100000, 1, 65536)]
            translations Release podmanMap @?= [(0, 1000, 1), (1, 100000, 65536)]
        , testCase "the guest script carries the ranges and removes itself" $ do
            let s = guestScript Reclaim podmanMap podmanMap
            assertBool "shebang" ("#!/usr/bin/perl\n" `isPrefixOf` s)
            assertBool "uid ranges" ("my @uids = ([1000, 0, 1], [100000, 1, 65536]);" `isInfixOf` s)
            assertBool "unlinks itself" (("unlink('" <> guestScriptPath <> "');") `isInfixOf` s)
            assertBool "says done" (Text.unpack finishedLine `isInfixOf` s)
        , testCase "the guest script compiles (perl -c), both directions" perlCompiles
        , testCase "the ownership boot: 9p passthrough root, init= the script, no network" $ do
            let args = map Text.unpack (reclaimQemuArgs True "/t/root" "/t/root/boot/vmlinuz-x" "/t/root/boot/initrd.img-x")
            assertBool "passthrough root" ("local,id=root,path=/t/root,security_model=passthrough" `elem` args)
            assertBool "init" (any (("init=" <> guestScriptPath) `isInfixOf`) args)
            assertBool "nodefaults" ("-nodefaults" `elem` args)
            assertBool "no netdev" (not (any ("netdev" `isInfixOf`) args))
            assertBool "no reboot" ("-no-reboot" `elem` args)
            assertBool "kvm" ("-enable-kvm" `elem` args)
            assertBool "no kvm when unusable" (not ("-enable-kvm" `elem` map Text.unpack (reclaimQemuArgs False "/t" "k" "i")))
        , testCase "the builder runs under podman unshare with its own mount and pid namespaces" $
            cmdspec (Binary.prepare userNamespaceCommand ["b", "x y"])
                @?= RawCommand "podman" ["unshare", "unshare", "--mount", "--pid", "--fork", "--mount-proc", "--", "b", "x y"]
        , testCase "every rootless build runs its builder after binding the host's devices into the tree" $ do
            withDevices "/t/root" ["b", "x y"] @?= ["sh", "-c", deviceBindScript, "salmon-rootless-devices", "/t/root", "b", "x y"]
            boundDevices @?= ["null", "zero", "full", "random", "urandom", "tty"]
            (code, _, err) <- readProcessWithExitCode "sh" ["-n", "-c", deviceBindScript] ""
            assertBool ("sh -n: " <> err) (code == ExitSuccess)
        , testCase "the device script, with mount shimmed: a file per device, bound, then exec of the builder" devicesShimmed
        , testCase "a tree's hostname: written, then satisfied; the build host's name replaced" hostnameNode
        , testCase "hostsWithName and hostnameForTree" $ do
            Debootstrap.hostsWithName "pg-primary" ["127.0.0.1\tlocalhost", "::1 localhost"]
                @?= ["127.0.0.1\tlocalhost", "127.0.1.1\tpg-primary", "::1 localhost"]
            Debootstrap.hostsWithName "pg-primary" ["127.0.0.1 localhost", "127.0.1.1 buildhost", "127.0.1.1 other"]
                @?= ["127.0.0.1 localhost", "127.0.1.1\tpg-primary"]
            Debootstrap.hostsWithName "x" [] @?= ["127.0.1.1\tx"]
            Debootstrap.hostnameForTree "smoke" "/v/crontask/root" @?= "crontask"
            Debootstrap.hostnameForTree "smoke" "/v/crontask/root/" @?= "crontask"
            Debootstrap.hostnameForTree "smoke" "/var/lib/salmon-test-vms/smoke" @?= "smoke"
            Debootstrap.hostnameForTree "smoke" "/v/-bad/root" @?= "smoke"
            Debootstrap.hostnameForTree "smoke" "/v/UPPER/root" @?= "smoke"
            Debootstrap.hostnameForTree "smoke" "/v/a_b/root" @?= "smoke"
        , testCase "ensureVm9pBoot binds plainly first, recursively only when refused" $ do
            let s = ensureVm9pBootScript "/r"
            assertBool "plain bind first" ("mount --bind \"/$d\" \"$root/$d\" 2>/dev/null || { mount --rbind" `isInfixOf` s)
            assertBool "slave" ("mount --make-rslave" `isInfixOf` s)
            assertBool "lazy detach fallback" ("umount -R \"$root/$d\" 2>/dev/null || umount -l \"$root/$d\"" `isInfixOf` s)
        , testCase "treeOwnership: absent, and a directory of one's own" $
            withTempDir $ \d -> do
                (treeOwnership (d </> "nope") >>= (@?= Absent))
                (treeOwnership d >>= (@?= InNamespace))
        , testCase "vmRootfsUnder: the default base, and SALMON_TEST_VMS_ROOT" $ do
            vmRootfsUnder Nothing "smoke" @?= "/var/lib/salmon-test-vms/smoke/root"
            vmRootfsUnder (Just "") "smoke" @?= defaultVmRootfsBase </> "smoke" </> "root"
            vmRootfsUnder (Just "/home/u/vms") "wg-left" @?= "/home/u/vms/wg-left/root"
        ]
  where
    isLeft = either (const True) (const False)

devicesShimmed :: IO ()
devicesShimmed =
    withTempDir $ \d -> do
        let shims = d </> "bin"
            tree = d </> "tree" </> "root"
            logFile = d </> "mounts.log"
        createDirectoryIfMissing True shims
        writeFile (shims </> "mount") ("#!/bin/sh\necho \"$*\" >> " <> show logFile <> "\n")
        _ <- readProcessWithExitCode "chmod" ["+x", shims </> "mount"] ""
        (cmd, args) <- case withDevices tree ["echo", "builder ran"] of
            c : as -> pure (c, as)
            [] -> fail "an empty argv"
        let cp = (proc cmd args){Process.env = Just [("PATH", shims <> ":/usr/bin:/bin")]}
        (code, out, err) <- readCreateProcessWithExitCode cp ""
        assertBool ("exit: " <> show code <> " " <> err) (code == ExitSuccess)
        out @?= "builder ran\n"
        binds <- lines <$> readFile logFile
        binds @?= ["--bind /dev/" <> n <> " " <> tree </> "dev" </> n | n <- boundDevices]
        mapM_ (\n -> doesFileExist (tree </> "dev" </> n) >>= assertBool ("dev/" <> n)) boundDevices

hostnameNode :: IO ()
hostnameNode =
    withTempDir $ \d -> do
        let tree = d </> "pg-primary" </> "root"
        createDirectoryIfMissing True (tree </> "etc")
        writeFile (tree </> "etc/hostname") "buildhost\n"
        writeFile (tree </> "etc/hosts") "127.0.0.1\tlocalhost\n::1\t\tlocalhost ip6-localhost ip6-loopback\n"
        let x :: Extension
            x = case toList (Debootstrap.hostname tree "pg-primary").node of
                (e : _) -> e
                [] -> error "no extension"
        before <- x.check
        assertBool "the build host's name is not the tree's" (case before of Failure _ -> True; _ -> False)
        x.up
        readFile (tree </> "etc/hostname") >>= (@?= "pg-primary\n")
        readFile (tree </> "etc/hosts") >>= (@?= "127.0.0.1\tlocalhost\n127.0.1.1\tpg-primary\n::1\t\tlocalhost ip6-localhost ip6-loopback\n")
        after <- x.check
        assertBool "satisfied" (case after of Success -> True; _ -> False)
        x.help @?= Text.pack ("names the tree " <> tree <> " pg-primary")

perlCompiles :: IO ()
perlCompiles = do
    perl <- findExecutable "perl"
    case perl of
        Nothing -> putStrLn "SKIP: no perl on PATH; the script was not compiled"
        Just p ->
            withTempDir $ \d ->
                mapM_
                    ( \dir -> do
                        let f = d </> show dir
                        writeFile f (guestScript dir podmanMap podmanMap)
                        (code, _, err) <- readProcessWithExitCode p ["-c", f] ""
                        assertBool ("perl -c " <> show dir <> ": " <> err) (code == ExitSuccess)
                    )
                    [Reclaim, Release]
