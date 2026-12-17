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

-- `Dag.foldDag` needs these selectors in scope (GHC solves `HasField` only then).
import Salmon.Builtin.Extension (Extension, dynamics, evalDeps, help, notes, ref)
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
        ]

spec :: Spec
spec = Build{specSource = "/src/salmon", specOut = "/cache/gf", specTargets = GF.defaultTargets}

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
        "the four binaries a spec copies into a guest"
        ["salmon-postgres-replication-fixture", "salmon-wireguard-mesh-fixture", "salmon-pg-backup", "salmon-migrator"]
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
