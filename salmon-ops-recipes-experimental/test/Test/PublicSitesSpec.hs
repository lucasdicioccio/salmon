{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "SreBox.PublicSites": the declaration's JSON, its
refusals, what separates one certificate authority from another, and the
order and the @down@ of the folded graph. Nothing here runs a program.
-}
module Test.PublicSitesSpec (tests) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LC8
import Data.Functor.Identity (runIdentity)
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Nginx.Edge as NginxEdge
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.Systemd.Job as Job
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Eval (expand)
import Salmon.Reporter (silent)

import SreBox.PublicSites

spec :: SitesSpec
spec =
    SitesSpec
        { sites_address = "192.0.2.10"
        , sites_state_dir = "/var/lib/salmon-sites"
        , sites_run_dir = "/opt/rundir/sites"
        , sites_dns = DnsApi "lab.example.org" 65432 "/var/lib/salmon-microdns/api-cert/cert.pem" "/var/lib/salmon-microdns/secret/hmac.secret"
        , sites_projects_domain = "proj.lab.example.org"
        , sites_projects_ca = "letsencrypt-staging"
        , sites_projects = [Project "hello" (InContainer hello), Project "far" (At "10.0.0.2" 8080)]
        , sites_kitchen_sink_bin = Just "/home/me/kitchen-sink"
        , sites_kitchen_sink = [site]
        , sites_ufw = True
        }

hello :: ContainerProject
hello = ContainerProject "docker.io/example/hello@sha256:0" 80 9001 ["--name=hello"] True

site :: Site
site = Site "www.ks.lab.example.org" "/srv/www" 8444 "letsencrypt-staging"

declaration :: LC8.ByteString
declaration =
    LC8.unlines
        [ "{ \"address\": \"192.0.2.10\", \"state_dir\": \"/var/lib/salmon-sites\", \"run_dir\": \"/opt/rundir/sites\""
        , ", \"dns\": {\"zone\": \"lab.example.org\", \"port\": 65432, \"certificate\": \"/var/lib/salmon-microdns/api-cert/cert.pem\", \"secret\": \"/var/lib/salmon-microdns/secret/hmac.secret\"}"
        , ", \"projects_domain\": \"proj.lab.example.org\", \"projects_ca\": \"letsencrypt-staging\""
        , ", \"projects\":"
        , "  [ {\"name\": \"hello\", \"backend\": {\"container\": {\"image\": \"docker.io/example/hello@sha256:0\", \"port\": 80, \"loopback_port\": 9001, \"args\": [\"--name=hello\"], \"hardened\": true}}}"
        , "  , {\"name\": \"far\", \"backend\": {\"at\": {\"host\": \"10.0.0.2\", \"port\": 8080}}} ]"
        , ", \"kitchen_sink_bin\": \"/home/me/kitchen-sink\""
        , ", \"kitchen_sink\": [{\"name\": \"www.ks.lab.example.org\", \"source\": \"/srv/www\", \"port\": 8444, \"ca\": \"letsencrypt-staging\"}]"
        , ", \"ufw\": true }"
        ]

tests :: TestTree
tests =
    testGroup
        "SreBox.PublicSites"
        [ testCase "the declaration's file, and the round trip of each directive" $ do
            assertEqual "" (Right spec) (Aeson.eitherDecode declaration)
            mapM_ (\d -> assertEqual "" (Just d) (Aeson.decode (Aeson.encode d))) [Apply spec, Renew spec, Only "hello" spec]
            let typo = Aeson.eitherDecode (LC8.pack (replaceFirst "\"ufw\"" "\"uwf\"" (LC8.unpack declaration))) :: Either String SitesSpec
            assertBool "an unknown key is refused" (either (const True) (const False) typo)
        , testCase "refusals" $ do
            assertEqual "" [] (problems spec)
            assertEqual "no site needs no kitchen-sink" [] (problems spec{sites_kitchen_sink = [], sites_kitchen_sink_bin = Nothing})
            let refused s = assertBool (show s) (not (null (problems s)))
            mapM_
                refused
                [ spec{sites_address = "192.0.2.256"}
                , spec{sites_state_dir = "state"}
                , spec{sites_projects_domain = "proj.example.net"}
                , spec{sites_projects_ca = "https://acme.example.org/"}
                , spec{sites_projects = [Project "a.b" (At "10.0.0.2" 80)]}
                , spec{sites_projects = [Project "a" (At "10.0.0.2" 80), Project "a" (At "10.0.0.3" 80)]}
                , spec{sites_projects = [Project "a" (InContainer hello{container_loopback_port = 443})]}
                , spec{sites_projects = [Project "a" (InContainer hello), Project "b" (InContainer hello)]}
                , spec{sites_kitchen_sink = [site{site_port = 9001}]}
                , spec{sites_kitchen_sink = [site{site_ca = "staging"}]}
                , spec{sites_kitchen_sink_bin = Nothing}
                ]
            assertEqual "one node, nothing applied" ["public-sites-refused"] (shorthands (Apply spec{sites_address = "x"}))
        , testCase "nginx: the projects are routes, the site is passed on, an unknown name is told" $ do
            let e = edgeConfigOf spec
            assertEqual "" ["hello.proj.lab.example.org", "far.proj.lab.example.org"] (map (.route_name) e.edge_routes)
            assertEqual "" ["www.ks.lab.example.org"] (map (.passthrough_name) e.edge_passthrough)
            assertEqual "" [] (NginxEdge.validate e)
            assertBool "" ("no project" `Text.isInfixOf` NginxEdge.renderRouteTable e)
        , testCase "a certificate authority has its own certificates and its own kitchen-sink state" $ do
            let production = spec{sites_projects_ca = "letsencrypt"}
            assertBool "" (certificatePath spec /= certificatePath production)
            assertBool "" (siteStateDir spec site /= siteStateDir spec site{site_ca = "letsencrypt"})
            assertEqual "" (Just "https://acme.example.org/v2/") (directoryUrl "https://acme.example.org/v2/directory")
        , testCase "a project's container is on loopback, hardened unless declared otherwise" $ do
            let rendered c = Quadlet.renderContainer (containerOf (Project "hello" (InContainer c)) c)
            assertBool "" ("PublishPort=127.0.0.1:9001:80" `Text.isInfixOf` rendered hello)
            assertBool "" ("DropCapability=" `Text.isInfixOf` rendered hello)
            assertBool "" (not ("DropCapability=" `Text.isInfixOf` rendered hello{container_hardened = False}))
        , testCase "the site's command: no contact address, its own state" $ do
            let args = Systemd.start_args (siteStart spec site)
            assertBool "" (not (any ("ontact" `Text.isInfixOf`) args))
            assertEqual "" ["--acmeStateDir", "/var/lib/salmon-sites/sites/www.ks.lab.example.org/letsencrypt-staging"] (drop (length args - 2) args)
        , testCase "the renewal applies the certificate and nginx, no container and no site" $ do
            assertBool "" ("exec \"$$1\" run up < \"$$2\"" `Text.isInfixOf` Text.replace "\\\"" "\"" (Job.renderJobService (renewalJob spec)))
            let names = shorthands (Renew spec)
            assertBool "" ("acme-challenge" `elem` names)
            assertBool "" (not (any (`elem` names) ["podman-quadlet", "systemd-timer"]))
        , testCase "one of them alone is its own nodes" $ do
            assertBool "" ("podman-quadlet" `elem` shorthands (Only "hello" spec))
            assertBool "" (not ("acme-challenge" `elem` shorthands (Only "hello" spec)))
            assertBool "" ("systemd-service" `elem` shorthands (Only "www.ks.lab.example.org" spec))
            assertEqual "" ["public-sites-refused"] (shorthands (Only "far" spec))
        , testCase "one site taken away leaves the binary the others run" $ do
            let kept = [n.shorthand | n <- Map.elems (nodes (Only "www.ks.lab.example.org" spec{sites_kitchen_sink_bin = Just "/srv/kitchen-sink"})), "kept by run down: shared" `elem` n.extension.notes]
            assertEqual "" ["directory", "file-copy"] (sort kept)
        , testCase "run down keeps every key and certificate" $ withSystemTempDirectory "sites" $ \tmp -> do
            let here = spec{sites_state_dir = tmp </> "state"}
                files =
                    [certificatePath here, tmp </> "state/projects/letsencrypt-staging/key/wildcard.key", tmp </> "state/projects/letsencrypt-staging/account/account.jwk", siteStateDir here site </> "account.jwk"]
                stateDirs = [n | n <- Map.elems (nodes (Apply here)), n.shorthand `elem` ["directory", "retained-directory"], any ((tmp </> "state") `isInfixOf`) (map Text.unpack [n.extension.help])]
            mapM_ (\f -> createDirectoryIfMissing True (dirOf f) >> TextIO.writeFile f "x") files
            assertEqual "state, key, csr, account, certificate, site" 6 (length stateDirs)
            mapM_ (\n -> n.extension.up) stateDirs
            mode <- (`mod` 0o1000) . fileMode <$> getFileStatus (tmp </> "state")
            assertEqual "root's alone" 0o700 mode
            mapM_ (\n -> n.extension.down) stateDirs
            mapM_ (\f -> assertBool f =<< doesFileExist f) files
        ]
  where
    dirOf = reverse . drop 1 . dropWhile (/= '/') . reverse

    replaceFirst :: String -> String -> String -> String
    replaceFirst a b s@(c : cs)
        | take (length a) s == a = b <> drop (length a) s
        | otherwise = c : replaceFirst a b cs
    replaceFirst _ _ [] = []

nodes = Dag.dagNodes . Dag.foldDag Dag.sameRepresentative . runIdentity . expand . sitesOp silent

shorthands :: Directive -> [Text]
shorthands = fmap (.shorthand) . Map.elems . nodes
