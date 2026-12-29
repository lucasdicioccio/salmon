{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "SreBox.KitchenSinkEdge" (kitchen-sink as the
tunnel edge, beside "Salmon.Builtin.Nodes.Nginx.Edge"): the rendered
multisite config and arguments in both certificate modes, the unit, the
watched files, the refusals, the config written whole into a temporary
directory, and that no node's public text carries a key's bytes.

Nothing here runs kitchen-sink, systemd or an ACME server.
-}
module Test.KitchenSinkEdgeSpec (tests) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.Functor.Identity (runIdentity)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as TextIO
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (elements, forAll, testProperty)

import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Nginx as Nginx
import qualified Salmon.Builtin.Nodes.Nginx.Edge as NginxEdge
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)

import KitchenSink.Engine.MultiSiteConfig (MultiSiteConfig)
import qualified SreBox.KitchenSinkEdge as Ks
import Test.ServiceOrder (Watching (..), secondPassRestartsNothing)

tests :: TestTree
tests =
    testGroup
        "SreBox.KitchenSinkEdge"
        [ testCase "files: the multisite config, one proxying stanza per route" $
            assertEqual "" goldenFilesConfig (Ks.renderConfig filesCfg)
        , testCase "acme: every route without a certificate of its own is an ACME stanza" $
            assertEqual "" goldenAcmeConfig (Ks.renderConfig acmeCfg)
        , testCase "the rendered config is read back by kitchen-sink's own parser" $ do
            let decoded = Aeson.eitherDecodeStrict (Text.encodeUtf8 (Ks.renderConfig acmeCfg)) :: Either String MultiSiteConfig
            assertEqual "" (Right (Ks.renderConfig acmeCfg)) (Text.decodeUtf8 . ByteString.toStrict . Aeson.encode <$> decoded)
        , testCase "files: arguments, no http port" $
            assertEqual
                ""
                [ "multisite"
                , "--configFile"
                , "/opt/rundir/ks-edge/multisite.json"
                , "--httpsPort"
                , "443"
                , "--tlsCertFile"
                , "/etc/edge/tls/cert.pem"
                , "--tlsKeyFile"
                , "/etc/edge/tls/cert.key"
                , "--proxyingTimeout"
                , "3600000000"
                ]
                (Ks.startArgs filesCfg)
        , testCase "acme: arguments, the directory, contacts and state dir, no fallback files" $
            assertEqual
                ""
                [ "multisite"
                , "--configFile"
                , "/opt/rundir/ks-edge/multisite.json"
                , "--httpsPort"
                , "443"
                , "--acmeDirectory"
                , "https://127.0.0.1:14000/dir"
                , "--acmeContact"
                , "certmaster@example.com"
                , "--acmeStateDir"
                , "/opt/rundir/ks-edge/acme-state"
                , "--proxyingTimeout"
                , "3600000000"
                ]
                (Ks.startArgs acmeCfg)
        , testCase "an http port only when asked for" $ do
            assertBool "" (not ("--httpPort" `elem` Ks.startArgs filesCfg))
            assertBool "" (["--httpPort", "80"] `isInfixOf'` Ks.startArgs filesCfg{Ks.ks_edge_http_port = Just 80})
        , testCase "the unit runs kitchen-sink as root with a private umask" $
            assertEqual "" goldenUnit (Systemd.render_config (Ks.systemdConfig filesCfg))
        , testCase "watched: the config and the files' certificate and key; with ACME the config alone" $ do
            assertEqual "" ["/opt/rundir/ks-edge/multisite.json", "/etc/edge/tls/cert.pem", "/etc/edge/tls/cert.key"] (Ks.watchedFiles filesCfg)
            assertEqual "" ["/opt/rundir/ks-edge/multisite.json"] (Ks.watchedFiles acmeCfg)
        , testCase "a route's own certificate is a file stanza under ACME too, and watched" $ do
            let own = NginxEdge.EdgeTls "/etc/edge/tls/blog.pem" "/etc/edge/tls/blog.key"
                cfg' = acmeCfg{Ks.ks_edge_routes = [blog{NginxEdge.route_tls = Just own}, wiki]}
                rendered = Ks.renderConfig cfg'
            assertBool "" ("{\"contents\":{\"key\":\"/etc/edge/tls/blog.key\",\"pem\":\"/etc/edge/tls/blog.pem\"},\"tag\":\"CertificateFileSource\"}" `Text.isInfixOf` rendered)
            assertBool "" ("{\"tag\":\"AcmeCertificate\"}" `Text.isInfixOf` rendered)
            assertEqual "" ["/opt/rundir/ks-edge/multisite.json", "/etc/edge/tls/blog.pem", "/etc/edge/tls/blog.key"] (Ks.watchedFiles cfg')
        , testCase "fromNginxEdge: the nginx edge's routes and certificate, unchanged" $ do
            let nginxCfg = NginxEdge.edgeConfig tls [blog, wiki]
            assertEqual "" (Ks.renderConfig filesCfg) (Ks.renderConfig (Ks.fromNginxEdge Nothing nginxCfg))
            assertEqual "" (Ks.startArgs filesCfg) (Ks.startArgs (Ks.fromNginxEdge Nothing nginxCfg))
            assertEqual "" (Ks.renderConfig acmeCfg) (Ks.renderConfig (Ks.fromNginxEdge (Just acme) nginxCfg))
        , testCase "the defaults are valid" $ do
            assertEqual "" [] (Ks.validate filesCfg)
            assertEqual "" [] (Ks.validate acmeCfg)
        , testCase "refusals are collected" $
            assertEqual
                ""
                [ "route name \"Blog.tun.example.com\" is not a lowercase DNS name"
                , "route name \"wiki.tun.example.com\" is declared more than once"
                , "route \"wiki.tun.example.com\" has upstream host \"10.0.0.1;x\", which is not a host name or address"
                , "route \"wiki.tun.example.com\" has upstream port 0, which is not a port"
                , "http and https ports are both 443"
                , "path \"relative/dir\" is not absolute"
                , "path \"relative/dir/multisite.json\" is not absolute"
                , "path \"relative/dir/acme-state\" is not absolute"
                , "ACME directory \"pebble\" is not letsencrypt, letsencrypt-staging or an http(s) URL"
                , "ACME contact \"a b\" is empty or holds a space"
                ]
                ( Ks.validate
                    acmeCfg
                        { Ks.ks_edge_dir = "relative/dir"
                        , Ks.ks_edge_http_port = Just 443
                        , Ks.ks_edge_tls = Ks.KsEdgeTlsAcme acme{Ks.acme_directory = "pebble", Ks.acme_contacts = ["a b"]}
                        , Ks.ks_edge_routes =
                            [ blog{NginxEdge.route_name = "Blog.tun.example.com"}
                            , wiki
                            , wiki{NginxEdge.route_upstream = Nginx.Upstream "10.0.0.1;x" 0}
                            ]
                        }
                )
        , testCase "ACME with no route is refused" $
            assertEqual "" ["ACME certificates need at least one route"] (Ks.validate acmeCfg{Ks.ks_edge_routes = []})
        , testCase "a dropped route is gone from the file after a plain up; the ACME state dir is made" $ withTmp $ \tmp -> do
            let at = acmeCfg{Ks.ks_edge_dir = tmp </> "edge"}
            ok1 <- upTree (Ks.configFile at)
            assertBool "first up failed" ok1
            before <- TextIO.readFile (Ks.configPath at)
            assertBool "" ("wiki.tun.example.com" `Text.isInfixOf` before)
            assertBool "no state dir" =<< doesDirectoryExist (tmp </> "edge" </> "acme-state")
            ok2 <- upTree (Ks.configFile at{Ks.ks_edge_routes = [blog]})
            assertBool "second up failed" ok2
            after <- TextIO.readFile (Ks.configPath at)
            assertEqual "" (Ks.renderConfig at{Ks.ks_edge_routes = [blog]}) after
            assertBool "" (not ("wiki" `Text.isInfixOf` after))
        , testCase "an invalid configuration is not written and fails the up" $ withTmp $ \tmp -> do
            let at = filesCfg{Ks.ks_edge_dir = tmp </> "edge", Ks.ks_edge_routes = [blog{NginxEdge.route_name = "a b"}]}
            ok <- upTree (Ks.configFile at)
            assertBool "up succeeded" (not ok)
            assertBool "the config was written" . not =<< doesFileExist (Ks.configPath at)
        , testCase "the unit's watch is keyed, and no node's public text holds the key's bytes" $ withTmp $ \tmp -> do
            let sentinel = "SENTINEL-PRIVATE-KEY-BYTES-7c21"
                keyFile = tmp </> "cert.key"
                certFile = tmp </> "cert.pem"
            ByteString.writeFile keyFile ("-----BEGIN PRIVATE KEY-----\n" <> C8.pack sentinel <> "\n-----END PRIVATE KEY-----\n")
            ByteString.writeFile certFile "-----BEGIN CERTIFICATE-----\nnot a cert\n-----END CERTIFICATE-----\n"
            let at = filesCfg{Ks.ks_edge_tls = Ks.KsEdgeTlsFiles (NginxEdge.EdgeTls certFile keyFile)}
                node = Ks.setup silent fakeBin (Track $ const noop') at
                acts = Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps node)))
                public = Text.unlines (concat [act.shorthand : act.extension.help : act.extension.notes | act <- acts])
                shorthands = fmap (.shorthand) acts
            assertBool "no keyed watch key node" ("systemd-unit-watch-key" `elem` shorthands)
            assertBool "the edge config node is missing" ("ks-edge-config" `elem` shorthands)
            assertBool "the key's bytes are in public text" (not (Text.pack sentinel `Text.isInfixOf` public))
        , testProperty "the unit file is written after the config and certificates it watches, and a second identical apply restarts nothing" $
            forAll (elements [filesCfg, acmeCfg, acmeCfg{Ks.ks_edge_routes = [blog{NginxEdge.route_tls = Just tls}, wiki]}]) $ \c ->
                -- the certificates are the caller's, written by what it passes
                let theirs = Track (\c' -> op "certificates" (deps [FS.filecontents (FS.FileContents p ("" :: Text)) | p <- Ks.watchedFiles c', p /= Ks.configPath c']) id)
                 in secondPassRestartsNothing
                        (Watching (Ks.systemdConfig c) [(p, mkRef "file-contents" p) | p <- Ks.watchedFiles c])
                        (Ks.setup silent ignoreTrack theirs c)
        , testCase "run down disables the edge's unit: its service node carries one note, the default down of an authored service (feature 1760ba6f)" $ do
            let node = Ks.setup silent fakeBin (Track $ const noop') filesCfg
                acts = Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps node)))
                unit = Systemd.config_target (Ks.systemdConfig filesCfg)
            assertEqual
                ""
                [["run down disables " <> unit <> " (systemctl disable --now), so /etc/systemd/system/multi-user.target.wants/" <> unit <> " does not dangle"]]
                [act.extension.notes | act <- acts, act.shorthand == "systemd-service"]
            assertEqual "" [Just ["systemctl", "disable", "--now", Text.unpack unit]] (map Systemd.disableStepArgv (Systemd.disableSteps (Ks.systemdConfig filesCfg) True Nothing))
        ]
  where
    noop' :: Op
    noop' = op "prereqs" nodeps id

    fakeBin :: Track' (Binary.Binary x)
    fakeBin = Track $ const noop'

    upTree :: Op -> IO Bool
    upTree = UpDown.upTree silent (pure . runIdentity)

    withTmp :: (FilePath -> IO a) -> IO a
    withTmp = withSystemTempDirectory "salmon-ks-edge-test"

-- | Is the first list a contiguous run of the second?
isInfixOf' :: (Eq a) => [a] -> [a] -> Bool
isInfixOf' needle hay = any (\i -> take (length needle) (drop i hay) == needle) [0 .. length hay]


tls :: NginxEdge.EdgeTls
tls = NginxEdge.EdgeTls "/etc/edge/tls/cert.pem" "/etc/edge/tls/cert.key"

acme :: Ks.AcmeSettings
acme = Ks.AcmeSettings "https://127.0.0.1:14000/dir" ["certmaster@example.com"] Nothing Nothing

blog :: NginxEdge.Route
blog = NginxEdge.Route "blog.tun.example.com" (Nginx.Upstream "10.77.0.2" 8080) Nothing

wiki :: NginxEdge.Route
wiki = NginxEdge.Route "wiki.tun.example.com" (Nginx.Upstream "10.77.0.3" 3000) Nothing

filesCfg :: Ks.KsEdgeConfig
filesCfg = Ks.ksEdgeConfig (Ks.KsEdgeTlsFiles tls) [blog, wiki]

acmeCfg :: Ks.KsEdgeConfig
acmeCfg = Ks.ksEdgeConfig (Ks.KsEdgeTlsAcme acme) [blog, wiki]

goldenFilesConfig :: Text
goldenFilesConfig =
    Text.concat
        [ "{\"fallback\":{\"tag\":\"FallbackWithOminousError\"},\"services\":["
        , "{\"api\":{\"contents\":[\"10.77.0.2\",8080],\"tag\":\"SlashApiProxy\"},"
        , "\"domain\":\"blog.tun.example.com\",\"extraDomains\":[],\"site\":{\"tag\":\"NoFiles\"},"
        , "\"tls\":[{\"certificate\":{\"contents\":{\"key\":\"/etc/edge/tls/cert.key\",\"pem\":\"/etc/edge/tls/cert.pem\"},\"tag\":\"CertificateFileSource\"},\"sniDomains\":null}]}"
        , ","
        , "{\"api\":{\"contents\":[\"10.77.0.3\",3000],\"tag\":\"SlashApiProxy\"},"
        , "\"domain\":\"wiki.tun.example.com\",\"extraDomains\":[],\"site\":{\"tag\":\"NoFiles\"},"
        , "\"tls\":[{\"certificate\":{\"contents\":{\"key\":\"/etc/edge/tls/cert.key\",\"pem\":\"/etc/edge/tls/cert.pem\"},\"tag\":\"CertificateFileSource\"},\"sniDomains\":null}]}"
        , "]}"
        ]

goldenAcmeConfig :: Text
goldenAcmeConfig =
    Text.concat
        [ "{\"fallback\":{\"tag\":\"FallbackWithOminousError\"},\"services\":["
        , "{\"api\":{\"contents\":[\"10.77.0.2\",8080],\"tag\":\"SlashApiProxy\"},"
        , "\"domain\":\"blog.tun.example.com\",\"extraDomains\":[],\"site\":{\"tag\":\"NoFiles\"},"
        , "\"tls\":[{\"certificate\":{\"tag\":\"AcmeCertificate\"},\"sniDomains\":null}]}"
        , ","
        , "{\"api\":{\"contents\":[\"10.77.0.3\",3000],\"tag\":\"SlashApiProxy\"},"
        , "\"domain\":\"wiki.tun.example.com\",\"extraDomains\":[],\"site\":{\"tag\":\"NoFiles\"},"
        , "\"tls\":[{\"certificate\":{\"tag\":\"AcmeCertificate\"},\"sniDomains\":null}]}"
        , "]}"
        ]

goldenUnit :: Text
goldenUnit =
    Text.unlines
        [ "[Unit]"
        , "Description=kitchen-sink TLS edge (from Salmon)"
        , "After=network-online.target"
        , ""
        , ""
        , "[Service]"
        , "Type=simple"
        , "User=root"
        , "Group=root"
        , "UMask=0077"
        , "ExecStart=/opt/rundir/ks-edge/bin/kitchen-sink multisite --configFile /opt/rundir/ks-edge/multisite.json --httpsPort 443 --tlsCertFile /etc/edge/tls/cert.pem --tlsKeyFile /etc/edge/tls/cert.key --proxyingTimeout 3600000000"
        , "Restart=on-failure"
        , "KillMode=process"
        , "WorkingDirectory=/opt/rundir/ks-edge"
        , ""
        , ""
        , "[Install]"
        , "WantedBy=multi-user.target"
        , ""
        ]
