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
import Salmon.Builtin.Nodes.Debian.Debootstrap (ensureVm9pBootScript)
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
