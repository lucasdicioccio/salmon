{- | Layer 0: what @salmon-guest-fixtures@ declares and renders. No node's
@up@ is run here (it pulls an image and builds GHC packages); the real build
was run by hand, see "GuestFixtures" in @resources\/module-notes.md@.
-}
module Test.GuestFixturesSpec (tests) where

import qualified Data.Aeson as Aeson
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (Gen, Property, elements, forAll, listOf1, testProperty)

-- `Dag.foldDag` needs these selectors in scope (GHC solves `HasField` only then).
import Salmon.Builtin.Extension (Extension, deps, dynamics, evalDeps, help, notes, op, ref)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))

import GuestFixtures
import qualified SreBox.GuestFixtures as GF

tests :: TestTree
tests =
    testGroup
        "salmon-guest-fixtures (Layer 3 fixtures built in a Debian container)"
        [ testCase "the base image is Debian trixie, pinned by digest" baseIsPinned
        , testCase "the Containerfile installs the pinned ghcup, GHC and cabal" toolchainIsPinned
        , testCase "the build mounts the source read-only, the store volume and the output" mounts
        , testCase "every guest fixture is a default target, copied out through a rename" targets
        , testCase "the build waits for the image and the output directory, and nothing collides" graph
        , testCase "the directive survives JSON" directiveRoundTrips
        , testGroup
            "the musl static flavour (feature 66e9e0e1)"
            [ testCase "a Debian directive renders as before: no specStatic key, and one without it is Debian" debianDirectiveUnchanged
            , testCase "the Containerfile is Alpine by digest, with the static libraries and the same toolchain pins" muslContainerfile
            , testCase "its own container, volume and output directory" muslMounts
            , testCase "links static and refuses a binary with an interpreter before copying it" muslScript
            , testCase "both flavours in one graph: distinct nodes, nothing collides" bothFlavours
            , testProperty "every target is built and copied, quoted, in both scripts" scriptsNameEveryTarget
            ]
        ]

spec :: Spec
spec = Build{specSource = "/src/salmon", specOut = "/cache/gf", specTargets = GF.defaultTargets, specStatic = Nothing}

muslSpec :: Spec
muslSpec = spec{specStatic = Just True}

dagOf :: Spec -> Dag.Dag Extension
dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps . run program

has :: Text.Text -> Text.Text -> Bool
has = Text.isInfixOf

baseIsPinned :: IO ()
baseIsPinned = do
    assertBool "trixie by digest" ("docker.io/library/debian:trixie@sha256:" `Text.isPrefixOf` GF.builderBase)
    assertEqual "a full sha256" 64 (Text.length (Text.drop 1 (Text.dropWhile (/= ':') (Text.dropWhile (/= '@') GF.builderBase))))
    assertEqual "FROM it" (Just ("FROM " <> GF.builderBase)) (headMay (Text.lines GF.renderContainerfile))
  where
    headMay (x : _) = Just x
    headMay [] = Nothing

toolchainIsPinned :: IO ()
toolchainIsPinned = do
    let cf = GF.renderContainerfile
    assertBool "ghcup by version" (has ("/~ghcup/" <> GF.ghcupVersion <> "/x86_64-linux-ghcup-" <> GF.ghcupVersion) cf)
    assertBool "ghcup checked" (has (GF.ghcupSha256 <> "  /usr/local/bin/ghcup' | sha256sum -c -") cf)
    assertBool "GHC 9.10.3" (has "ghcup install ghc 9.10.3 --set" cf)
    assertBool "cabal" (has ("ghcup install cabal " <> GF.cabalVersion <> " --set") cf)
    assertBool "CABAL_DIR on the volume" (has "ENV CABAL_DIR=/cabal" cf)
    assertBool "the tag names the pins" (has GF.ghcVersion GF.builderTag && has GF.cabalVersion GF.builderTag)

mounts :: IO ()
mounts = do
    let args = GF.runArgs (specBuild spec)
        volumes = [v | ("-v", v) <- zip args (drop 1 args)]
    assertEqual
        "volumes"
        ["/src/salmon:/src:ro", Text.unpack GF.cabalVolume <> ":/cabal", "/cache/gf/debian-trixie:/out"]
        volumes
    assertEqual "removed after the run" (Just "--rm") (lookup "run" (zip args (drop 1 args)))
    assertBool "the builder image" (Text.unpack GF.builderTag `elem` args)

targets :: IO ()
targets = do
    assertEqual
        "the seven binaries a spec copies into a guest"
        ["salmon-postgres-replication-fixture", "salmon-wireguard-mesh-fixture", "salmon-pg-backup", "salmon-migrator", "salmon-init-supervisor-fixture", "salmon-interrupted-up-fixture", "salmon-debian-packages-fixture"]
        GF.defaultTargets
    let script = GF.buildScript ["a", "b"]
    assertBool "built together" (has "cabal build --builddir=/cabal/builddir 'a' 'b'" script)
    assertBool "copied to a temporary name" (has "cp \"$bin\" \"/out/.$t.tmp\"" script)
    assertBool "then renamed" (has "mv \"/out/.$t.tmp\" \"/out/$t\"" script)
    assertBool "stops on the first failure" ("set -eu" `Text.isPrefixOf` script)

graph :: IO ()
graph = do
    let dag = dagOf spec
        build = mkRef (Text.pack "guest-fixtures-build") ("/cache/gf/debian-trixie" :: FilePath)
        image = mkRef (Text.pack "podman-build") GF.builderTag
        containerfile = mkRef (Text.pack "file-contents") ("/cache/gf/builder/Containerfile" :: FilePath)
        outDir = mkRef (Text.pack "shared-directory") ("/cache/gf/debian-trixie" :: FilePath)
    assertBool "the build node" (Map.member build (Dag.dagNodes dag))
    assertBool "after the image" (image `elem` Dag.dependenciesOf dag build)
    assertBool "after the output directory" (outDir `elem` Dag.dependenciesOf dag build)
    assertBool "the image after its Containerfile" (containerfile `elem` Dag.dependenciesOf dag image)
    assertEqual "conflicts" 0 (length (Dag.dagConflicts dag))

directiveRoundTrips :: IO ()
directiveRoundTrips = do
    assertEqual "default" (Just spec) (Aeson.decode (Aeson.encode spec))
    let one = spec{specTargets = ["salmon-postgres-replication-fixture"]}
    assertEqual "one target" (Just one) (Aeson.decode (Aeson.encode one))

debianDirectiveUnchanged :: IO ()
debianDirectiveUnchanged = do
    let json = Aeson.encode spec
    assertBool "no specStatic key" (not (has "specStatic" (Text.pack (show json))))
    let old = "{\"specSource\":\"/src/salmon\",\"specOut\":\"/cache/gf\",\"specTargets\":[\"a\"]}"
    assertEqual "a directive from before decodes" (Just spec{specTargets = ["a"]}) (Aeson.decode old)
    assertEqual "and builds the Debian flavour" GF.DebianTrixie (specBuild spec).gbFlavour
    assertEqual "--static builds the musl one" GF.MuslStatic (specBuild muslSpec).gbFlavour
    assertEqual "the musl directive survives JSON" (Just muslSpec) (Aeson.decode (Aeson.encode muslSpec))
    assertEqual "the Debian Containerfile is the Debian flavour's" GF.renderContainerfile (GF.renderContainerfileFor GF.DebianTrixie)
    assertEqual "and its context is where it was" "/cache/gf/builder/Containerfile" (GF.containerfileFor "/cache/gf")

muslContainerfile :: IO ()
muslContainerfile = do
    let cf = GF.renderContainerfileFor GF.MuslStatic
    assertBool "alpine by digest" ("docker.io/library/alpine:3.22@sha256:" `Text.isPrefixOf` GF.muslBase)
    assertEqual "a full sha256" 64 (Text.length (Text.drop 1 (Text.dropWhile (/= ':') (Text.dropWhile (/= '@') GF.muslBase))))
    assertEqual "FROM it" (Just ("FROM " <> GF.muslBase)) (take 1 (Text.lines cf) `seqHead` ())
    mapM_
        (\pkg -> assertBool (Text.unpack pkg) (has (" " <> pkg <> " ") cf || has (" " <> pkg <> "\n") cf))
        ["gmp-static", "zlib-static", "ncurses-static", "binutils", "build-base"]
    assertBool "ghcup checked" (has (GF.ghcupSha256 <> "  /usr/local/bin/ghcup' | sha256sum -c -") cf)
    assertBool "GHC 9.10.3" (has ("ghcup install ghc " <> GF.ghcVersion <> " --set") cf)
    assertBool "cabal" (has ("ghcup install cabal " <> GF.cabalVersion <> " --set") cf)
    assertBool "CABAL_DIR on the volume" (has "ENV CABAL_DIR=/cabal" cf)
    assertBool "the tag names the pins" (has GF.ghcVersion GF.muslBuilderTag && has GF.cabalVersion GF.muslBuilderTag && has "musl" GF.muslBuilderTag)
  where
    seqHead xs () = case xs of
        (x : _) -> Just x
        [] -> Nothing

muslMounts :: IO ()
muslMounts = do
    let args = GF.runArgs (specBuild muslSpec)
        volumes = [v | ("-v", v) <- zip args (drop 1 args)]
    assertEqual
        "volumes"
        ["/src/salmon:/src:ro", Text.unpack GF.muslCabalVolume <> ":/cabal", "/cache/gf/musl-static:/out"]
        volumes
    assertEqual "its own name" (Just (Text.unpack GF.muslBuildContainerName)) (lookup "--name" (zip args (drop 1 args)))
    assertBool "the musl builder image" (Text.unpack GF.muslBuilderTag `elem` args)
    assertBool "not the Debian one" (Text.unpack GF.builderTag `notElem` args)
    let differ f = f GF.DebianTrixie /= f GF.MuslStatic
    assertBool "tags differ" (differ GF.flavourTag)
    assertBool "volumes differ" (differ GF.flavourVolume)
    assertBool "container names differ" (differ GF.flavourContainerName)
    assertBool "output directories differ" (differ GF.releaseDir)
    assertBool "build contexts differ" (differ (`GF.builderDirFor` "/r"))

muslScript :: IO ()
muslScript = do
    let script = GF.staticBuildScript ["a", "b"]
    assertBool "static executables" (has "cabal build --builddir=/cabal/builddir --enable-executable-static 'a' 'b'" script)
    assertBool "the same configuration for list-bin" (has "cabal list-bin --builddir=/cabal/builddir --enable-executable-static" script)
    let ls = Text.lines script
        idx needle = length (takeWhile (not . has needle) ls)
    assertBool "the interpreter check" (has "readelf -l \"$bin\" | grep -q INTERP" script)
    assertBool "copied out stripped" (has "strip -o \"/out/.$t.tmp\" \"$bin\"" script)
    assertBool "not copied unstripped" (not (has "cp \"$bin\"" script))
    assertBool "before the copy" (idx "INTERP" < idx "strip -o")
    assertBool "the build itself is not asked to strip" (not (has "stripping" script))
    assertBool "copied through a rename" (has "mv \"/out/.$t.tmp\" \"/out/$t\"" script)
    assertBool "stops on the first failure" ("set -eu" `Text.isPrefixOf` script)
    assertBool "the Debian script is not static" (not (has "static" (GF.buildScript ["a"])))
    assertBool "the Debian script does not strip" (not (has "strip" (GF.buildScript ["a"])))

bothFlavours :: IO ()
bothFlavours = do
    let both = Dag.foldDag Dag.sameRepresentative (evalDeps (op "both-flavours" (deps [run program spec, run program muslSpec]) id))
        buildOf d = mkRef (Text.pack "guest-fixtures-build") (d :: FilePath)
        muslImage = mkRef (Text.pack "podman-build") GF.muslBuilderTag
        muslContainerfileRef = mkRef (Text.pack "file-contents") ("/cache/gf/builder-musl/Containerfile" :: FilePath)
    assertBool "the Debian build" (Map.member (buildOf "/cache/gf/debian-trixie") (Dag.dagNodes both))
    assertBool "the musl build" (Map.member (buildOf "/cache/gf/musl-static") (Dag.dagNodes both))
    assertBool "after the musl image" (muslImage `elem` Dag.dependenciesOf both (buildOf "/cache/gf/musl-static"))
    assertBool "the musl image after its own Containerfile" (muslContainerfileRef `elem` Dag.dependenciesOf both muslImage)
    assertEqual "conflicts" 0 (length (Dag.dagConflicts both))

genTarget :: Gen Text.Text
genTarget = Text.pack <$> listOf1 (elements ("abcxyz0129-" :: String))

scriptsNameEveryTarget :: Property
scriptsNameEveryTarget =
    forAll (listOf1 genTarget) $ \ts ->
        all
            (\script -> all (\t -> has ("'" <> t <> "'") script) ts && has ("for t in " <> Text.unwords ["'" <> t <> "'" | t <- ts] <> "; do") script)
            [GF.buildScript ts, GF.staticBuildScript ts]
