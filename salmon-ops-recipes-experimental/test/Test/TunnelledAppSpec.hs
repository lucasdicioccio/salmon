{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for "SreBox.TunnelledApp": the declaration's file, its refusals,
the two quadlets, and the key and @join.json@ written in a scratch directory
(with @openssl@). No container is started.
-}
module Test.TunnelledAppSpec (tests) where

import Control.Exception (IOException, try)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LC8
import Data.Functor.Identity (runIdentity)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as TextIO
import System.Directory (createDirectory, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Eval (expand)
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)

import SreBox.SiteRebuild (Rebuild (..))
import SreBox.TunnelKitJoin (JoinDoc (..), isWireGuardKey, parseJoin)
import qualified SreBox.TunnelSidecar as Sidecar
import SreBox.TunnelledApp

app :: TunnelledApp
app =
    TunnelledApp
        { app_name = "demo"
        , app_image = "docker.io/example/hello@sha256:0"
        , app_args = ["--port=8080"]
        , app_hardened = True
        , app_kit_image = "localhost/salmon-tunnel-kit:1"
        , app_unit_dir = "/home/me/.config/containers/systemd"
        , app_state_dir = "/home/me/.local/state/demo"
        , app_join = JoinDoc "edge.example.org:51820" (Text.replicate 43 "A" <> "=") "10.99.0.2" "10.99.0.0/24" 25 [(8080, 8080)]
        , app_site = Nothing
        , app_rebuild = Nothing
        }

declaration :: LC8.ByteString
declaration =
    LC8.unlines
        [ "{ \"name\": \"demo\", \"image\": \"docker.io/example/hello@sha256:0\", \"args\": [\"--port=8080\"], \"hardened\": true"
        , ", \"kit_image\": \"localhost/salmon-tunnel-kit:1\""
        , ", \"unit_dir\": \"/home/me/.config/containers/systemd\", \"state_dir\": \"/home/me/.local/state/demo\""
        , ", \"join\": {\"version\": 1, \"endpoint\": \"edge.example.org:51820\", \"edge_public_key\": \"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=\""
        , "  , \"address\": \"10.99.0.2\", \"subnet\": \"10.99.0.0/24\", \"keepalive_seconds\": 25, \"ports\": [8080]} }"
        ]

site :: FilePath -> TunnelledApp
site dir = app{app_image = "docker.io/library/nginx:alpine", app_args = [], app_site = Just dir}

rebuilt :: TunnelledApp
rebuilt = (site "/home/me/site"){app_rebuild = Just (Rebuild ["/home/me/build"] ["/home/me/src"] Nothing (Just 60) "/home/me/.config/systemd/user")}

tests :: TestTree
tests =
    testGroup
        "SreBox.TunnelledApp"
        [ testCase "the declaration's file and its round trip" $ do
            assertEqual "" (Right app) (Aeson.eitherDecode declaration)
            assertEqual "" (Just app) (Aeson.decode (Aeson.encode app))
            assertEqual "" (Just (site "/home/me/site")) (Aeson.decode (Aeson.encode (site "/home/me/site")))
            assertEqual "" (Just rebuilt) (Aeson.decode (Aeson.encode rebuilt))
            assertBool "without a site nothing says so" (not ("site" `isInfixOf` LC8.unpack (Aeson.encode app)))
            assertBool "nor a rebuild" (not ("rebuild" `isInfixOf` LC8.unpack (Aeson.encode app)))
        , testCase "without a rebuild, both kinds of app render what they always did" $ do
            assertEqual "an app, a site" ("AAuL-P4UserI", "ez5u6BND0nuv") (fingerprint app, fingerprint (site "/home/me/site"))
        , testCase "refusals" $ do
            assertEqual "" [] (problems app)
            mapM_
                (\a -> assertBool (show a) (not (null (problems a))))
                [ app{app_name = "My App"}
                , app{app_state_dir = "state"}
                , app{app_unit_dir = "/home/me/a b"}
                , app{app_join = (app_join app){join_address = "10.98.0.2"}}
                , site "site"
                , site "/home/me/a:b"
                , (site "/home/me/site"){app_args = ["-v"]}
                , (site "/home/me/site"){app_join = (app_join app){join_ports = []}}
                ]
            assertEqual "one node, nothing applied" ["tunnelled-app-refused"] (map (.shorthand) (Map.elems (nodes app{app_name = ""})))
        , testCase "a rebuild adds a timer, its job and a script, and changes nothing else" $ do
            assertEqual "" [] (problems rebuilt)
            assertBool "a rebuild of no site" (not (null (problems rebuilt{app_site = Nothing})))
            assertBool "its problems are the declaration's" (not (null (problems rebuilt{app_state_dir = "/home/me/src/state"})))
            let before = nodes (site "/home/me/site")
                after = nodes rebuilt
                script = mkRef "file-contents" ("/home/me/.local/state/demo/rebuild" :: FilePath)
            assertEqual
                "added"
                (Set.fromList (script : [mkRef "systemd-unit" (u :: Text) | u <- ["demo-rebuild.timer", "demo-rebuild.service"]] <> [mkRef "systemd-unit-dir" ("/home/me/.config/systemd/user" :: FilePath)] <> [mkRef "file-contents" f | f <- ["/home/me/.config/systemd/user/demo-rebuild.timer", "/home/me/.config/systemd/user/demo-rebuild.service" :: FilePath]]))
                (Map.keysSet after `Set.difference` Map.keysSet before)
            assertEqual "gone" Set.empty (Map.keysSet before `Set.difference` Map.keysSet after)
            assertEqual "the quadlet" (Quadlet.renderContainer (appContainer (site "/home/me/site"))) (Quadlet.renderContainer (appContainer rebuilt))
            assertBool "the source is named in a report" (not (any ("/home/me/src" `Text.isInfixOf`) (concat [n.extension.help : n.extension.notes | n <- Map.elems after])))
        , testCase "nothing is published, and the app has no address of the machine's" $ do
            let service = Quadlet.renderContainer (appContainer app)
                kit = Quadlet.renderContainer (Sidecar.kitContainer (appContainer app) (kitOf app))
            assertBool (Text.unpack service) ("Network=bridge" `Text.isInfixOf` service)
            assertBool (Text.unpack kit) ("Network=container:demo" `Text.isInfixOf` kit)
            mapM_ (\t -> assertBool (Text.unpack t) (not ("PublishPort" `Text.isInfixOf` t))) [service, kit]
            mapM_ (\t -> assertBool (Text.unpack t) ("DropCapability=ALL" `Text.isInfixOf` t)) [service, kit]
        , testCase "a site: the folder read-only, one setting, private headers" $ do
            let quadlet = Quadlet.renderContainer . appContainer . site
                rendered = quadlet "/home/me/site"
                conf = renderSiteServer 8080
            assertEqual "" [] (problems (site "/home/me/site"))
            mapM_
                (\l -> assertBool (Text.unpack (l <> " in " <> rendered)) (l `elem` Text.lines rendered))
                [ "Volume=/home/me/site:/srv/site:ro"
                , "Volume=/home/me/.local/state/demo/site.conf:/etc/salmon/site.conf:ro"
                , "Network=bridge"
                , "ReadOnly=true"
                , "DropCapability=ALL"
                ]
            assertBool "" (not ("PublishPort" `Text.isInfixOf` rendered))
            assertEqual "another folder changes one line" (Text.replace "/home/me/site" "/home/me/other" rendered) (quadlet "/home/me/other")
            mapM_
                (\l -> assertBool (Text.unpack l) (l `Text.isInfixOf` conf))
                [ "listen 127.0.0.1:8080;"
                , "X-Robots-Tag \"noindex, nofollow, noarchive\" always;"
                , "Referrer-Policy no-referrer always;"
                , "Cache-Control \"private, no-store\" always;"
                , "default-src 'self'"
                ]
        , testCase "a site's folder: built, and not the sources" $ withSystemTempDirectory "site" $ \tmp -> do
            let check = maybe (assertFailure "no site node") (pure . (.extension)) (Map.lookup siteRef (nodes (site tmp)))
                refused = check >>= \ext -> either (\e -> const True (e :: IOException)) (const False) <$> try ext.up
            assertEqual "nothing built" True =<< refused
            TextIO.writeFile (tmp </> "index.html") "<p>hello</p>"
            assertEqual "built" False =<< refused
            createDirectory (tmp </> ".git")
            assertEqual "a checkout" True =<< refused
            assertBool "no site, no node" (Map.notMember siteRef (nodes app))
        , testCase "the key and join.json: private, readable by the kit, the key kept by down" $ withSystemTempDirectory "app" $ \tmp -> do
            let here = app{app_state_dir = tmp </> "state"}
                node ref = maybe (assertFailure (show ref)) (pure . (.extension)) (Map.lookup ref (nodes here))
            dir <- node (mkRef "directory" (tmp </> "state"))
            key <- node (mkRef "gen-secret" (keyPath here))
            owned <- node (mkRef "file-ownership" (keyPath here))
            joined <- node (mkRef "file-contents" (joinPath here))
            mapM_ (.up) [dir, key, owned, joined]
            assertEqual "" 0o700 =<< mode (tmp </> "state")
            assertEqual "" 0o600 =<< mode (keyPath here)
            made <- TextIO.readFile (keyPath here)
            assertBool "not a WireGuard key" (isWireGuardKey made)
            assertEqual "" (Right (app_join app)) . parseJoin =<< LC8.readFile (joinPath here)
            assertBool "the key is in no note" (not (any (made `Text.isInfixOf`) (concat [e.extension.help : e.extension.notes | e <- Map.elems (nodes here)])))
            mapM_ (.down) [joined, owned, key, dir]
            assertEqual "the key is kept" True =<< doesFileExist (keyPath here)
            assertEqual "join.json is not" False =<< doesFileExist (joinPath here)
        ]
  where
    siteRef = mkRef "tunnelled-app-site" ("demo" :: Text)
    -- every node as a reader sees it, and both quadlets
    fingerprint a =
        FS.hashBytes . Text.encodeUtf8 . Text.unlines $
            [Text.pack (show ref) <> n.shorthand <> Text.unlines (n.extension.help : n.extension.notes) | (ref, n) <- Map.toList (nodes a)]
                <> [Quadlet.renderContainer (appContainer a), Quadlet.renderContainer (Sidecar.kitContainer (appContainer a) (kitOf a))]
    mode f = (`mod` 0o1000) . fileMode <$> getFileStatus f

nodes = Dag.dagNodes . Dag.foldDag Dag.sameRepresentative . runIdentity . expand . appOp silent
