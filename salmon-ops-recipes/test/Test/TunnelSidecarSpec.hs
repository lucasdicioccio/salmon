{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for "SreBox.TunnelSidecar": the kit's quadlet as rendered (argv,
binds, namespace, the keyed watch of the key), what is refused, and the
graph's shape (the kit's file stands on the service's node). Nothing here
starts a container or talks to systemd; the rendering is done in a scratch
quadlet directory, whose watch key this test makes. "Test.QuadletUserSpec"
runs a sidecar in another's namespace against this user's systemd.
-}
module Test.TunnelSidecarSpec (tests) where

import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Base64.URL as Base64URL
import qualified Data.ByteString.Char8 as C8
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)
import qualified SreBox.TunnelSidecar as Sidecar
import Test.Harness (withTempDir)

tests :: TestTree
tests =
    testGroup
        "SreBox.TunnelSidecar"
        [ testCase "the kit's quadlet: argv of guest paths, both files read-only, the service's namespace" $ do
            let k = Sidecar.kitContainer service (kitFor "/srv/kits/blog")
            assertEqual "" [] (Quadlet.containerProblems k)
            assertEqual "" [] (Sidecar.sidecarProblems service (kitFor "/srv/kits/blog"))
            assertEqual
                ""
                ( Text.unlines
                    [ "[Unit]"
                    , "Description=tunnel kit for blog (salmon)"
                    , "Requires=blog.service"
                    , "After=blog.service"
                    , "PartOf=blog.service"
                    , ""
                    , "[Container]"
                    , "ContainerName=blog-tunnel"
                    , "Image=localhost/salmon-tunnel-kit:1"
                    , "Exec=--config /run/tunnel/join.json --key-file /run/secrets/tunnel.key"
                    , "Volume=/srv/kits/blog/join.json:/run/tunnel/join.json:ro"
                    , "Volume=/srv/kits/blog/private.key:/run/secrets/tunnel.key:ro"
                    , "Network=container:blog"
                    , "DropCapability=ALL"
                    , "ReadOnly=true"
                    , "NoNewPrivileges=true"
                    , ""
                    , "[Service]"
                    , "Restart=on-failure"
                    , ""
                    , "[Install]"
                    , "WantedBy=default.target"
                    ]
                )
                (Quadlet.renderContainer k)
            assertEqual "" ["/srv/kits/blog/join.json", "/srv/kits/blog/private.key"] (Quadlet.watchedFiles k)
            assertEqual "" Systemd.User k.containerScope
            assertEqual "" service.containerUnitDir k.containerUnitDir
        , testCase "by default the kit's quadlet drops every capability, is read-only and gains no privilege; opted out it renders as before hardening" $ do
            let base = kitFor "/srv/kits/blog"
                plain = Sidecar.kitContainer service base{Sidecar.sidecarHardened = False}
                hard = Sidecar.kitContainer service base
                added = ["DropCapability=ALL", "ReadOnly=true", "NoNewPrivileges=true"]
            assertEqual "hardening is not the default" True base.sidecarHardened
            assertEqual "" hard (Sidecar.kitContainer service base{Sidecar.sidecarHardened = True})
            assertEqual "" (Quadlet.hardened plain) hard
            assertEqual "" [] (Quadlet.containerProblems hard)
            assertEqual "" [] (Quadlet.containerProblems plain)
            assertEqual "" [] (Sidecar.sidecarProblems service base{Sidecar.sidecarHardened = False})
            -- opted out: nothing of the hardening is rendered
            assertEqual "" [] (filter (`elem` added) (Text.lines (Quadlet.renderContainer plain)))
            -- the three lines after the namespace, nothing else changed
            let rendered = Text.lines (Quadlet.renderContainer hard)
            assertEqual "" (Text.lines (Quadlet.renderContainer plain)) (filter (`notElem` added) rendered)
            assertEqual "" ["Network=container:blog"] (take 1 (dropWhile (/= "Network=container:blog") rendered))
            assertEqual "" added (take 3 (drop 1 (dropWhile (/= "Network=container:blog") rendered)))
            assertEqual "" (Quadlet.watchedFiles plain) (Quadlet.watchedFiles hard)
        , testCase "the service is declared as it would be without the kit" $ do
            let dag = Dag.foldDag Dag.sameRepresentative (evalDeps (sidecarOp (kitFor "/srv/kits/blog")))
                alone = Dag.foldDag Dag.sameRepresentative (evalDeps (Quadlet.quadletContainer silent ignoreTrack ignoreTrack service))
                serviceRef = mkRef "systemd-unit" ("blog.service" :: Text)
            assertEqual "" 0 (length (Dag.dagConflicts dag))
            assertEqual
                ""
                (fmap describe (Map.lookup serviceRef (Dag.dagNodes alone)))
                (fmap describe (Map.lookup serviceRef (Dag.dagNodes dag)))
        , testCase "the kit's quadlet file stands on the service's node" $ do
            let dag = Dag.foldDag Dag.sameRepresentative (evalDeps (sidecarOp (kitFor "/srv/kits/blog")))
                kitFile = mkRef "file-contents" ("/home/op/.config/containers/systemd/blog-tunnel.container" :: FilePath)
                serviceRef = mkRef "systemd-unit" ("blog.service" :: Text)
            assertBool "no kit file node" (Map.member kitFile (Dag.dagNodes dag))
            assertBool "the kit's file does not wait for the service" (serviceRef `Set.member` reachable dag kitFile)
            assertBool "the kit's file does not stand on the watch key" (mkRef "podman-quadlet-key" ("/home/op/.config/containers/systemd/.salmon-watch.key" :: FilePath) `Set.member` reachable dag kitFile)
        , testCase "a refused declaration blocks the kit's file behind a node that says why" $ do
            let bad = (kitFor "/srv/kits/blog"){Sidecar.sidecarKeyFile = "private.key"}
                dag = Dag.foldDag Dag.sameRepresentative (evalDeps (sidecarOp bad))
                kitFile = mkRef "file-contents" ("/home/op/.config/containers/systemd/blog-tunnel.container" :: FilePath)
                refusal = mkRef "tunnel-sidecar-refused" ("blog-tunnel" :: Text)
            act <- maybe (assertFailure "no refusal node") pure (Map.lookup refusal (Dag.dagNodes dag))
            assertBool (show act.extension.notes) (any ("absolute" `Text.isInfixOf`) act.extension.notes)
            assertBool "the kit's file does not wait for the refusal" (refusal `Set.member` reachable dag kitFile)
            let good = Dag.foldDag Dag.sameRepresentative (evalDeps (sidecarOp (kitFor "/srv/kits/blog")))
            assertBool "a good declaration has a refusal node" (not (Map.member refusal (Dag.dagNodes good)))
        , testCase "a kit of the service's own image is no cycle: the kit's pull comes after the service's unit" $ do
            let s = (kitFor "/srv/kits/blog"){Sidecar.sidecarImage = service.containerImage}
                dag = Dag.foldDag Dag.sameRepresentative (evalDeps (sidecarOp s))
                serviceUnit = mkRef "systemd-unit" ("blog.service" :: Text)
                kitPull = mkRef "podman-quadlet-image" (service.containerImage, Nothing :: Maybe FilePath, "/home/op/.config/containers/systemd/blog-tunnel.container" :: FilePath)
            assertEqual "the graph has a cycle" [] (toList (Dag.stuck (\d r -> toList (Map.findWithDefault mempty r (Dag.dagDependencies d))) dag))
            assertBool "the kit's pull is not a node" (Map.member kitPull (Dag.dagNodes dag))
            assertBool "the kit's pull does not wait for the service's unit" (serviceUnit `Set.member` reachable dag kitPull)
        , testCase "what is refused" $ do
            let problems s = Sidecar.sidecarProblems service s
                base = kitFor "/srv/kits/blog"
            assertEqual "" 1 (length (problems base{Sidecar.sidecarJoinFile = "join.json"}))
            assertEqual "" 1 (length (problems base{Sidecar.sidecarKeyFile = "/srv/a:b/private.key"}))
            assertEqual "" 1 (length (problems base{Sidecar.sidecarKeyFile = base.sidecarJoinFile}))
            assertEqual "the service's own image is refused" 0 (length (problems base{Sidecar.sidecarImage = service.containerImage}))
            assertEqual "" 1 (length (Sidecar.sidecarProblems (Quadlet.containerJob (Podman.ContainerName "blog") "x:1" ["run"]) base))
        , testCase "the key is watched keyed: its bytes and their plain digests are in nothing written" $ withTempDir $ \tmp -> do
            let s = kitFor tmp
                k = (Sidecar.kitContainer service{Quadlet.containerUnitDir = tmp </> "units"} s)
                secret = "eJ3v1kSdYH4cvN2r7cVq0lQ1y0zU5w8Q2v7mP1kXgEY="
                otherSecret = "kF7k2mWq9cVb1nX4pR8sT6uY3iO0aZ5eD2gH7jL1qMc="
            C8.writeFile (tmp </> "join.json") "{\"version\":1}\n"
            C8.writeFile (tmp </> "private.key") (secret <> "\n")
            createDirectoryIfMissing True (tmp </> "units")
            Quadlet.ensureWatchKey k
            rendered <- Quadlet.renderQuadlet k
            fingerprint <- Quadlet.quadletFingerprint k
            let acts = nodesOf (tmp </> "units") s
                written = Text.unlines (rendered : fingerprint : map (\act -> act.extension.help) acts <> concatMap (\act -> act.extension.notes) acts)
                keyBytes = secret <> "\n"
                digests =
                    [ Text.decodeUtf8 (Base64.encode (SHA256.hash keyBytes))
                    , Text.decodeUtf8 (Base64URL.encode (SHA256.hash keyBytes))
                    , FS.hashBytes keyBytes
                    , FS.hashBytes secret
                    ]
            assertBool "the key's bytes are in the quadlet" (not (Text.decodeUtf8 secret `Text.isInfixOf` written))
            mapM_ (\d -> assertBool ("a plain digest of the key is written: " <> Text.unpack d) (not (d `Text.isInfixOf` written))) digests
            assertBool (Text.unpack rendered) ("# salmon-watches: hmac-sha256:" `Text.isInfixOf` rendered)
            -- a rotated key is a changed quadlet, so a restart at the next pass
            C8.writeFile (tmp </> "private.key") (otherSecret <> "\n")
            rotated <- Quadlet.quadletFingerprint k
            assertBool "a rotated key leaves the fingerprint as it was" (rotated /= fingerprint)
            C8.writeFile (tmp </> "private.key") (secret <> "\n")
            back <- Quadlet.quadletFingerprint k
            assertEqual "the same key is not the same fingerprint" fingerprint back
        ]

-- | The service as it would be declared without the tunnel: rootless nginx.
service :: Quadlet.Container
service =
    (Quadlet.container (Podman.ContainerName "blog") "docker.io/library/nginx:alpine")
        { Quadlet.containerScope = Systemd.User
        , Quadlet.containerUnitDir = "/home/op/.config/containers/systemd"
        , Quadlet.containerWantedBy = Just "default.target"
        }

kitFor :: FilePath -> Sidecar.Sidecar
kitFor dir = Sidecar.sidecar service "localhost/salmon-tunnel-kit:1" (dir </> "join.json") (dir </> "private.key")

sidecarOp :: Sidecar.Sidecar -> Op
sidecarOp = Sidecar.tunnelSidecar silent ignoreTrack ignoreTrack ignoreTrack service

describe :: Act Extension -> ([Text], Text)
describe act = (act.extension.notes, act.extension.help)

-- | Every node of the graph, the service's included, in this quadlet directory.
nodesOf :: FilePath -> Sidecar.Sidecar -> [Act Extension]
nodesOf unitDir s =
    Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps (Sidecar.tunnelSidecar silent ignoreTrack ignoreTrack ignoreTrack service{Quadlet.containerUnitDir = unitDir} s))))

-- | Every node this one waits for, transitively.
reachable :: Dag.Dag Extension -> Ref -> Set.Set Ref
reachable dag = go Set.empty . pure
  where
    go seen [] = seen
    go seen (r : rest)
        | r `Set.member` seen = go seen rest
        | otherwise =
            let next = toList (Map.findWithDefault mempty r (Dag.dagDependencies dag))
             in go (Set.insert r seen) (next <> rest)
