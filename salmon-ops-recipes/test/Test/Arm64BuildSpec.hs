{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 0 of "Salmon.Builtin.Nodes.Arm64Emulation" and
"SreBox.Arm64Build": what is registered, whose it is, what the build
renders, and which files are taken for a static arm64 binary. Nothing here
reads or writes this machine's own @binfmt_misc@: the registration runs
against a directory. The real one is "Test.Arm64EmulationVmSpec"'s.
-}
module Test.Arm64BuildSpec (tests) where

import Control.Exception (try)
import Control.Monad (forM_)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (createDirectory, doesFileExist, listDirectory)
import System.Environment (getExecutablePath)
import System.FilePath ((</>))
import System.Info (arch)
import Test.QuickCheck (Property, arbitrary, choose, forAll, listOf, total)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..), Op, evalDeps, ignoreTrack)
import Salmon.Builtin.Nodes.Arm64Emulation
import Salmon.Builtin.Nodes.RemoteFile (contentDigest)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)
import SreBox.Arm64Build
import qualified SreBox.GuestFixtures as GuestFixtures

import Test.Harness (withTempDir)

tests :: TestTree
tests =
    testGroup
        "arm64: the emulation and the static build (Layer 0)"
        [ testGroup
            "the registration"
            [ testCase "the line, and the kernel's rendering of it" line
            , testCase "the check: whose entry it is decides what is looked at" verdicts
            , testCase "registering proves it, and takes back what does not work" registering
            , testCase "down removes salmon's entry and file, and no other" unregistering
            ]
        , testGroup
            "a static arm64 binary"
            [ testCase "the probe is one; this test binary is not" elfs
            , testProperty "any bytes get an answer" (\ws -> total (elfProblem (ByteString.pack ws)))
            , testProperty "the probe with any bytes of its headers changed gets an answer" propPatched
            , testCase "a refused binary leaves the old one in place" placing
            ]
        , testGroup
            "the build"
            [ testCase "the image waits for the emulation, when it is declared" graph
            , testCase "arm64 pins, and the guest fixtures' own file unchanged" containerfiles
            , testCase "source read-only, arm64, the package index kept" running
            ]
        ]

emulator :: Emulator
emulator = debianEmulator

line :: IO ()
line = do
    registrationLine emulator
        @?= ":salmon-qemu-aarch64:M::\\x7f\\x45\\x4c\\x46\\x02\\x01\\x01\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x00\\x02\\x00\\xb7\\x00:\\xff\\xff\\xff\\xff\\xff\\xff\\xff\\x00\\xff\\xff\\xff\\xff\\xff\\xff\\xff\\xff\\xfe\\xff\\xff\\xff:/usr/bin/qemu-aarch64:PF"
    assertBool "the kernel's limit on a line" (Text.length (registrationLine emulator) < 1920)
    parseEntry kernelSays @?= wantedEntry emulator
    assertBool "a disabled entry is another" (parseEntry (Text.replace "enabled" "disabled" kernelSays) /= wantedEntry emulator)

-- | As Linux 6.12 prints it ("Test.Arm64EmulationVmSpec" compares with the real one).
kernelSays :: Text
kernelSays =
    Text.unlines
        [ "enabled"
        , "interpreter /usr/bin/qemu-aarch64"
        , "flags: PF"
        , "offset 0"
        , "magic 7f454c460201010000000000000000000200b700"
        , "mask ffffffffffffff00fffffffffffffffffeffffff"
        ]

verdicts :: IO ()
verdicts = do
    let ours = Just (wantedEntry emulator)
        conf = Just (confText emulator)
        ask = verdict emulator
    ask Proved Nothing Nothing @?= Success
    ask Proved ours conf @?= Success
    assertFails "no file: gone at the next boot" (ask Proved ours Nothing)
    assertFails "another file" (ask Proved ours (Just "x"))
    assertFails "another entry" (ask Proved (Just (wantedEntry emulator{emulatorPath = "/old"})) conf)
    assertFails "does not run" (ask (Disproved "") ours conf)
    ask (CannotTry "") Nothing Nothing @?= Unknown

assertFails :: String -> CheckResult -> IO ()
assertFails _ (Failure _) = pure ()
assertFails what other = assertFailure (what <> ": " <> show other)

-- | A directory as @binfmt_misc@ would be with a foreign entry, and an emulator.
withBinfmt :: (Binfmt -> Emulator -> IO a) -> IO a
withBinfmt act = withTempDir $ \dir -> do
    let b = Binfmt (dir </> "misc") (dir </> "binfmt.d" </> "salmon.conf")
        e = emulator{emulatorPath = dir </> "qemu"}
    createDirectory b.binfmtDir
    writeFile (b.binfmtDir </> "register") ""
    writeFile (b.binfmtDir </> "qemu-aarch64") "someone else's"
    writeFile e.emulatorPath ""
    act b e

registering :: IO ()
registering = withBinfmt $ \b e -> do
    let registerFile = b.binfmtDir </> "register"
    proofs <- newIORef (0 :: Int)
    register b e (modifyIORef proofs (+ 1) >> pure Proved)
    readIORef proofs >>= (@?= 1)
    ByteString.readFile registerFile >>= (@?= Text.encodeUtf8 (registrationLine e))
    ByteString.readFile b.binfmtConf >>= (@?= confText e)
    forM_ [Disproved "no", CannotTry "no"] $ \proof -> do
        r <- try (register b e (pure proof))
        assertBool "it throws" (either (\(_ :: EmulationError) -> True) (const False) r)
        doesFileExist b.binfmtConf >>= assertEqual "the file is taken back" False
    r <- try (register b e{emulatorPath = "/nowhere"} (pure Proved))
    assertBool "no emulator" (either (\(_ :: EmulationError) -> True) (const False) r)
    readFile (b.binfmtDir </> "qemu-aarch64") >>= (@?= "someone else's")

unregistering :: IO ()
unregistering = withBinfmt $ \b e -> do
    unregister b >>= assertEqual "nothing of salmon's is there" False
    let entry = b.binfmtDir </> Text.unpack registrationName
    -- shorter than what is written: a real entry is not a file of bytes
    writeFile entry ""
    register b e (pure Proved) -- replaces the entry: "-1" is written to it
    readFile entry >>= (@?= "-1")
    writeFile entry ""
    unregister b >>= assertEqual "salmon's was there" True
    readFile entry >>= (@?= "-1")
    doesFileExist b.binfmtConf >>= assertEqual "and its file" False
    readFile (b.binfmtDir </> "qemu-aarch64") >>= (@?= "someone else's")

-------------------------------------------------------------------------------

elfs :: IO ()
elfs = do
    elfProblem probeElf @?= Nothing
    ByteString.length probeElf @?= 171
    self <- ByteString.readFile =<< getExecutablePath
    assertBool "this binary" (arch == "aarch64" || maybe False ("not for aarch64" `Text.isInfixOf`) (elfProblem self))
    elfProblem (patch 64 3 probeElf) @?= Just "is not static: it names a program interpreter"
    elfProblem (patch 18 0x3e probeElf) @?= Just "is not for aarch64 (ELF machine 62)"
    elfProblem (ByteString.take 100 probeElf) @?= Just "has no readable program headers"
    elfProblem "#!/bin/sh\n" @?= Just "is not a 64-bit little-endian ELF file"
    elfProblem "" @?= Just "is not a 64-bit little-endian ELF file"
  where
    patch at w bytes = ByteString.take at bytes <> ByteString.singleton w <> ByteString.drop (at + 1) bytes

propPatched :: Property
propPatched = forAll (listOf ((,) <$> choose (0, 119) <*> arbitrary)) $ \patches ->
    let bytes = Map.fromList (zip [0 :: Int ..] (ByteString.unpack probeElf))
     in total (elfProblem (ByteString.pack (Map.elems (foldr (uncurry Map.insert) bytes patches))))

placing :: IO ()
placing = withTempDir $ \dir -> do
    let built = dir </> "built"
        output = dir </> "bin" </> "salmon"
    createDirectory (dir </> "bin")
    writeFile output "the old one"
    writeFile built "not a binary"
    r <- try (placeBuilt built output)
    assertBool "refused" (either (\(_ :: Arm64BuildError) -> True) (const False) r)
    C8.readFile output >>= (@?= "the old one")
    ByteString.writeFile built probeElf
    placeBuilt built output >>= (@?= (171, contentDigest probeElf))
    ByteString.readFile output >>= (@?= probeElf)
    listDirectory (dir </> "bin") >>= (@?= ["salmon"])

-------------------------------------------------------------------------------

theBuild :: Arm64Build
theBuild =
    Arm64Build
        { abSource = "/src/salmon"
        , abTarget = "salmon-migrator"
        , abOutput = "/srv/bin/salmon-migrator-aarch64"
        , abWorkDir = "/srv/work"
        , abEmulator = Just emulator
        }

dagOf :: Op -> Dag.Dag Extension
dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps

graph :: IO ()
graph = do
    let dag = dagOf (arm64Build silent ignoreTrack theBuild)
        rootless = dagOf (arm64Build silent ignoreTrack theBuild{abEmulator = Nothing})
        image = mkRef "podman-build" builderTag
        emulation = mkRef "arm64-emulation" registrationName
        package = mkRef "arm64-emulator" ("qemu-user" :: Text)
        depsOf :: Dag.Dag Extension -> Ref -> [Ref]
        depsOf d = sort . Dag.dependenciesOf d
    assertBool "no conflicts" (null (Dag.dagConflicts dag) && null (Dag.dagConflicts rootless))
    assertBool "the build waits for the image" (image `elem` depsOf dag (mkRef "arm64-build" theBuild.abOutput))
    assertBool "the image waits for the emulation" (emulation `elem` depsOf dag image)
    depsOf dag emulation @?= [package]
    assertBool "not declared, not there" (not (any (`Map.member` Dag.dagNodes rootless) [emulation, package]))
    Map.size (Dag.dagNodes dag) - Map.size (Dag.dagNodes rootless) @?= 3 -- those two and apt's index

containerfiles :: IO ()
containerfiles = do
    let ls = Text.lines renderContainerfile
    take 1 ls @?= ["FROM " <> arm64Base]
    assertBool "ghcup for arm64" (any ("/aarch64-linux-ghcup-" `Text.isInfixOf`) ls && any (ghcupArm64Sha256 `Text.isInfixOf`) ls)
    assertBool "nothing for x86_64" (not (any ("x86_64" `Text.isInfixOf`) ls))
    assertBool "GHC without its HTML documentation" ("RUN ghcup install ghc 9.10.3 --set --install-targets 'install_bin install_lib install_extra install_man install_data update_package_db' \\" `elem` ls)
    -- the function it is made with rendered this before it took an architecture
    contentDigest (Text.encodeUtf8 (GuestFixtures.renderContainerfileFor GuestFixtures.MuslStatic)) @?= "79b680b2e2ae273f613507e377efc4cef7e64f848fe1e9a72b42dd20f5fdb012"

running :: IO ()
running = do
    let args = runArgs theBuild
        script = buildScript "salmon-migrator"
    assertBool "arm64" (["--platform", "linux/arm64"] `isSublistOf` args)
    assertBool "source read-only" ("/src/salmon:/src:ro" `elem` args)
    assertBool "its own volume" (cabalVolume `notElem` fmap GuestFixtures.flavourVolume [minBound .. maxBound])
    assertBool "static" ("--enable-executable-static" `Text.isInfixOf` script)
    assertBool "the index is refreshed only when it does not do" ("planned || (cd / && cabal update)" `Text.isInfixOf` script)
    assertBool "the output is not where the container writes" (isJust (Text.stripPrefix "/srv/work/" (Text.pack (concat [a | a <- args, ":/out" `Text.isSuffixOf` Text.pack a]))))
  where
    isSublistOf xs ys = any ((== xs) . take (length xs)) (tails' ys)
    tails' [] = [[]]
    tails' l@(_ : r) = l : tails' r
