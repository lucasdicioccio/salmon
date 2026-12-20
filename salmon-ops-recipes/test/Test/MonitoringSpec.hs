{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "Salmon.Builtin.Nodes.Monitoring": the exporter's
command line and unit, the scrape-target file, and what each refuses.

The scrape-target file is checked by parsing it back as JSON (QuickCheck,
labels holding quotes, backslashes, newlines and non-ASCII), since the format
is a collector's input and a mis-escaped label is a file it refuses. Running
the exporter itself, or a collector reading the file, is not done here; see
@resources\/module-notes.md@.
-}
module Test.MonitoringSpec (tests) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath ((</>))
import Test.QuickCheck (Gen, choose, elements, forAll, listOf, listOf1, oneof, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Monitoring as Monitoring
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)
import Test.Harness (runDown, runUp, withTempDir)
import Test.SystemdSpec (authoredServiceNotes)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Monitoring"
        [ agentTests
        , targetTests
        , scrapeConfigTests
        , properties
        ]

agentTests :: TestTree
agentTests =
    testGroup
        "agent"
        [ testCase "the default exporter listens where it is told, on 9100" $
            assertEqual "" ["--web.listen-address=10.0.0.1:9100"] (Monitoring.agentArgs agent)
        , testCase "the unit file" $
            assertEqual
                ""
                "[Unit]\nDescription=Prometheus node_exporter (from Salmon)\nAfter=network-online.target\n\n\n[Service]\nType=simple\nUser=prometheus\nGroup=prometheus\nUMask=0022\nExecStart=/usr/bin/prometheus-node-exporter --web.listen-address=10.0.0.1:9100\nRestart=on-failure\nKillMode=process\nWorkingDirectory=/\n\n\n[Install]\nWantedBy=multi-user.target\n\n"
                (Systemd.render_config (Monitoring.systemdConfig agent))
        , testCase "nodeExporter is unsandboxed: no hardening line in its unit" $
            assertEqual "" Systemd.noHardening (Monitoring.agent_hardening agent)
        , testCase "the hardened unit file (feature 8b42712b)" $
            assertEqual
                ""
                "[Unit]\nDescription=Prometheus node_exporter (from Salmon)\nAfter=network-online.target\n\n\n[Service]\nType=simple\nUser=prometheus\nGroup=prometheus\nUMask=0022\nExecStart=/usr/bin/prometheus-node-exporter --web.listen-address=10.0.0.1:9100\nRestart=on-failure\nKillMode=process\nWorkingDirectory=/\nProtectSystem=strict\nPrivateTmp=yes\nNoNewPrivileges=yes\nCapabilityBoundingSet=\nRestrictAddressFamilies=AF_UNIX AF_INET AF_INET6 AF_NETLINK\nPrivateIPC=yes\n\n\n[Install]\nWantedBy=multi-user.target\n\n"
                (Systemd.render_config (Monitoring.systemdConfig (Monitoring.hardenedExporter agent)))
        , testCase "hardenedExporter changes the sandbox and nothing else" $ do
            let h = Monitoring.hardenedExporter agent
            assertEqual "" Monitoring.hardening (Monitoring.agent_hardening h)
            assertEqual "" agent h{Monitoring.agent_hardening = Systemd.noHardening}
            assertEqual "" (Monitoring.agentArgs agent) (Monitoring.agentArgs h)
        , testCase "the profile keeps the host's view where the exporter reports it: no ProtectHome, ProtectHostname, PrivateNetwork or namespace" $ do
            let h = Monitoring.hardening
            assertBool "ProtectHome" (not (Systemd.harden_protect_home h))
            assertBool "ProtectHostname" (not (Systemd.harden_protect_hostname h))
            assertBool "PrivateNetwork" (not (Systemd.harden_private_network h))
            assertEqual "NetworkNamespacePath" Nothing (Systemd.harden_network_namespace_path h)
            assertEqual "read-write paths" [] (Systemd.harden_read_write_paths h)
        , testCase "it takes the place of Debian's packaged unit, not a second one beside it" $
            assertEqual "" "prometheus-node-exporter.service" (Systemd.config_target (Monitoring.systemdConfig agent))
        , testCase "collectors and extra flags, in declared order" $
            assertEqual
                ""
                [ "--web.listen-address=[fd00::1]:9101"
                , "--collector.disable-defaults"
                , "--collector.cpu"
                , "--collector.systemd"
                , "--no-collector.mdadm"
                , "--collector.textfile.directory=/var/lib/node-exporter"
                ]
                ( Monitoring.agentArgs
                    (Monitoring.nodeExporter "fd00::1")
                        { Monitoring.agent_listen_port = 9101
                        , Monitoring.agent_disable_defaults = True
                        , Monitoring.agent_collectors_enabled = ["cpu", "systemd"]
                        , Monitoring.agent_collectors_disabled = ["mdadm"]
                        , Monitoring.agent_extra_flags = ["--collector.textfile.directory=/var/lib/node-exporter"]
                        }
                )
        , testCase "a sound configuration has nothing said against it" $
            assertEqual "" [] (Monitoring.validateAgent agent)
        , testCase "objections are collected, not first-found" $
            assertEqual
                ""
                [ "executable \"node_exporter\" is not an absolute path"
                , "listen address \"10.0.0.1 9100\" is not a host"
                , "port 0 is not a port"
                , "collector name \"Cpu\" is not a collector name"
                , "collector \"systemd\" is both enabled and disabled"
                , "collector \"systemd\" is named more than once"
                , "extra flag \"--web.config.file=$HOME/x\" is not one --flag[=value] word"
                , "extra flag \"-v\" is not one --flag[=value] word"
                ]
                ( Monitoring.validateAgent
                    agent
                        { Monitoring.agent_executable = "node_exporter"
                        , Monitoring.agent_listen_addr = "10.0.0.1 9100"
                        , Monitoring.agent_listen_port = 0
                        , Monitoring.agent_collectors_enabled = ["Cpu", "systemd", "systemd"]
                        , Monitoring.agent_collectors_disabled = ["systemd"]
                        , Monitoring.agent_extra_flags = ["--web.config.file=$HOME/x", "-v"]
                        }
                )
        , testCase "a web configuration is one flag after the listen address, and renders nothing when absent" $ do
            assertEqual "" Nothing (Monitoring.agent_web_config agent)
            assertEqual "" ["--web.listen-address=10.0.0.1:9100", "--web.config.file=/etc/prometheus/web.yml"] (Monitoring.agentArgs agent{Monitoring.agent_web_config = Just "/etc/prometheus/web.yml"})
        , testCase "a web configuration must be an absolute path systemd passes through" $
            assertEqual
                ""
                [ "web config \"web.yml\" is not an absolute path"
                , "web config \"/etc/prometheus/my web.yml\" is not a path systemd passes through untouched"
                ]
                (Monitoring.validateAgent agent{Monitoring.agent_web_config = Just "web.yml"} <> Monitoring.validateAgent agent{Monitoring.agent_web_config = Just "/etc/prometheus/my web.yml"})
        , testCase "hardened, a web configuration under /tmp or /var/tmp is refused (PrivateTmp hides it); unhardened, it is not" $ do
            let under p = agent{Monitoring.agent_web_config = Just p}
            assertEqual
                ""
                [ "web config \"/tmp/web.yml\" is under /tmp, which the unit's PrivateTmp=yes hides from the exporter"
                , "web config \"/var/tmp/x/web.yml\" is under /var/tmp, which the unit's PrivateTmp=yes hides from the exporter"
                ]
                (concatMap (Monitoring.validateAgent . Monitoring.hardenedExporter . under) ["/tmp/web.yml", "/var/tmp/x/web.yml"])
            assertEqual "" [] (concatMap (Monitoring.validateAgent . Monitoring.hardenedExporter . under) ["/etc/prometheus/web.yml", "/tmpfoo/web.yml", "/var/lib/tmp/web.yml"])
            assertEqual "" [] (concatMap (Monitoring.validateAgent . under) ["/tmp/web.yml", "/var/tmp/web.yml"])
            let unitLines = Text.lines . Systemd.render_config . Monitoring.systemdConfig
                withWeb = under "/etc/prometheus/web.yml"
                extra = Systemd.render_hardening Monitoring.hardening
            assertEqual
                "the hardened unit with a web configuration is the unhardened one plus the profile's lines"
                (unitLines withWeb)
                (filter (`notElem` extra) (unitLines (Monitoring.hardenedExporter withWeb)))
            assertBool "the flag stays" (any ("--web.config.file=/etc/prometheus/web.yml" `Text.isInfixOf`) (unitLines (Monitoring.hardenedExporter withWeb)))
        , testCase "with a web configuration, a node before the unit asks that it exists; without, there is none" $ do
            let webRef = mkRef "monitoring-agent-web-config" ("/etc/prometheus/web.yml" :: FilePath)
                refsOf o = [act.extension.ref | act <- nodesOf o]
            assertBool "" (webRef `elem` refsOf (Monitoring.setup silent ignoreTrack ignoreTrack agent{Monitoring.agent_web_config = Just "/etc/prometheus/web.yml"}))
            assertBool "" (webRef `notElem` refsOf (Monitoring.setup silent ignoreTrack ignoreTrack agent))
        , testCase "the web-configuration node: missing fails up, present is satisfied; it never changes the file" $ withTempDir $ \tmp -> do
            let file = tmp </> "web.yml"
            ok <- runUp (Monitoring.webConfigInPlace file)
            assertBool "up fails while the file is missing" (not ok)
            Text.writeFile file "basic_auth_users: {}\n"
            ok' <- runUp (Monitoring.webConfigInPlace file)
            assertBool "up succeeds once it is there" ok'
            down' <- runDown (Monitoring.webConfigInPlace file)
            assertBool "down" down'
            Text.readFile file >>= assertEqual "the file is the operator's: untouched, still there" "basic_auth_users: {}\n"
        , testCase "run down disables the exporter's unit: one systemd-service node, the default note" $
            assertEqual
                ""
                [["run down disables prometheus-node-exporter.service (systemctl disable --now), so /etc/systemd/system/multi-user.target.wants/prometheus-node-exporter.service does not dangle"]]
                (authoredServiceNotes (Monitoring.setup silent ignoreTrack ignoreTrack agent))
        , testCase "a sound configuration declares no refusal node" $
            assertEqual "" [] (refusalsOf (Monitoring.setup silent ignoreTrack ignoreTrack agent))
        , testCase "an invalid configuration puts a refusal before the unit, carrying the objections" $ do
            let bad = agent{Monitoring.agent_listen_port = 70000}
            assertEqual "" [["port 70000 is not a port"]] (refusalsOf (Monitoring.setup silent ignoreTrack ignoreTrack bad))
        ]
  where
    refusalsOf :: Op -> [[Text]]
    refusalsOf g = [act.extension.notes | act <- nodesOf g, act.extension.ref == mkRef "monitoring-invalid-agent" ("prometheus-node-exporter.service" :: Text)]

targetTests :: TestTree
targetTests =
    testGroup
        "scrape targets"
        [ testCase "the file_sd file: groups in order, labels sorted, targets as host:port" $
            assertEqual "" golden (Monitoring.renderTargets groups)
        , testCase "nothing to scrape is an empty list, and a group may have no labels or no targets" $ do
            assertEqual "" "[]\n" (Monitoring.renderTargets [])
            assertEqual
                ""
                "[\n  {\n    \"labels\": {},\n    \"targets\": []\n  }\n]\n"
                (Monitoring.renderTargets [Monitoring.TargetGroup Map.empty []])
        , testCase "an agent's target is its host on the agent's port; an IPv6 host is bracketed" $ do
            assertEqual "" "db-1.internal:9100" (Monitoring.renderTarget (Monitoring.agentTarget "db-1.internal" agent))
            assertEqual "" "[fd00::2]:9100" (Monitoring.renderTarget (Monitoring.agentTarget "fd00::2" agent))
        , testCase "a sound list has nothing said against it" $
            assertEqual "" [] (Monitoring.validateTargets (Monitoring.ScrapeTargets "/etc/prometheus/file_sd/nodes.json" groups))
        , testCase "objections are collected, not first-found" $
            assertEqual
                ""
                [ "file \"nodes.json\" is not an absolute path"
                , "label name \"1st\" is not a label name"
                , "label name \"my-env\" is not a label name"
                , "target host \"\" is not a host"
                , "target host \"a/b\" is not a host"
                , "target port 0 is not a port"
                , "target 10.0.0.1:9100 is listed more than once in a group"
                ]
                ( Monitoring.validateTargets
                    ( Monitoring.ScrapeTargets
                        "nodes.json"
                        [ Monitoring.TargetGroup
                            (Map.fromList [("my-env", "x"), ("1st", "y"), ("__metrics_path__", "/m")])
                            [Monitoring.Target "" 9100, Monitoring.Target "a/b" 0, Monitoring.Target "10.0.0.1" 9100, Monitoring.Target "10.0.0.1" 9100]
                        ]
                    )
                )
        , testCase "up writes the file into a shared directory, down removes the file and leaves the directory" $ withTempDir $ \tmp -> do
            let dir = tmp </> "file_sd"
                path = dir </> "salmon-nodes.json"
                node = Monitoring.scrapeTargets (Monitoring.ScrapeTargets path groups)
            assertEqual "the directory is a shared-directory node" 1 (length [() | act <- nodesOf node, act.extension.ref == mkRef "shared-directory" dir])
            assertBool "up" =<< runUp node
            assertEqual "" golden =<< Text.readFile path
            assertBool "a second up" =<< runUp node
            assertBool "down" =<< runDown node
            assertBool "the file is gone" . not =<< doesFileExist path
            assertBool "the directory stays" =<< doesDirectoryExist dir
        , testCase "an invalid list fails the node and writes nothing" $ withTempDir $ \tmp -> do
            let path = tmp </> "file_sd" </> "bad.json"
            ok <- runUp (Monitoring.scrapeTargets (Monitoring.ScrapeTargets path [Monitoring.TargetGroup Map.empty [Monitoring.Target "h" 0]]))
            assertBool "the pass reported a failure" (not ok)
            assertBool "nothing was written" . not =<< doesFileExist path
        ]

scrapeConfigTests :: TestTree
scrapeConfigTests =
    testGroup
        "scrape configuration"
        [ testCase "the file: a plain job, then a TLS job with basic auth, each keeping its own job label" $
            assertEqual "" scrapeGolden (Monitoring.renderScrapeConfig scrapeJobs)
        , testCase "no jobs is an empty list" $
            assertEqual "" "# written by salmon (Salmon.Builtin.Nodes.Monitoring); edits are overwritten\nscrape_configs: []\n" (Monitoring.renderScrapeConfig [])
        , testCase "a job label is matched literally" $
            assertBool "" ("regex: \"a\\\\.b\"" `Text.isInfixOf` Monitoring.renderScrapeConfig [(scrapeJobs !! 0){Monitoring.sj_keep_job = Just "a.b"}])
        , testCase "a sound configuration has nothing said against it" $
            assertEqual "" [] (Monitoring.validateScrapeConfig (Monitoring.ScrapeConfig "/etc/prometheus/scrape/db.yml" scrapeJobs))
        , testCase "objections are collected, not first-found; a password never goes over plain HTTP" $
            assertEqual
                ""
                [ "file \"scrape.yml\" is not an absolute path"
                , "scrape job \"db-node\" is declared more than once"
                , "scrape job \"db-node\" names the relative path \"pw\""
                , "scrape job \"db-node\" would send its password over plain HTTP"
                ]
                ( Monitoring.validateScrapeConfig
                    (Monitoring.ScrapeConfig "scrape.yml" [scrapeJobs !! 1, (scrapeJobs !! 1){Monitoring.sj_ca_file = Nothing, Monitoring.sj_basic_auth = Just ("prometheus", "pw")}])
                )
        , testCase "up writes the file into a shared directory, down removes the file and leaves the directory" $ withTempDir $ \tmp -> do
            let file = tmp </> "scrape" </> "db.yml"
            ok <- runUp (Monitoring.scrapeConfig (Monitoring.ScrapeConfig file scrapeJobs))
            assertBool "up" ok
            Text.readFile file >>= assertEqual "" scrapeGolden
            down' <- runDown (Monitoring.scrapeConfig (Monitoring.ScrapeConfig file scrapeJobs))
            assertBool "down" down'
            doesFileExist file >>= assertBool "gone" . not
            doesDirectoryExist (tmp </> "scrape") >>= assertBool "the directory stays"
        , testCase "an invalid configuration fails the node and writes nothing" $ withTempDir $ \tmp -> do
            let file = tmp </> "db.yml"
            ok <- runUp (Monitoring.scrapeConfig (Monitoring.ScrapeConfig file [(scrapeJobs !! 1){Monitoring.sj_ca_file = Nothing}]))
            assertBool "up fails" (not ok)
            doesFileExist file >>= assertBool "nothing written" . not
        ]

scrapeJobs :: [Monitoring.ScrapeJob]
scrapeJobs =
    [ Monitoring.ScrapeJob "db-patroni" ["/etc/prometheus/file_sd/db.json"] (Just "patroni") Nothing Nothing
    , Monitoring.ScrapeJob "db-node" ["/etc/prometheus/file_sd/db.json"] (Just "node") (Just "/etc/prometheus/ca.pem") (Just ("prometheus", "/etc/prometheus/scrape-password"))
    ]

scrapeGolden :: Text
scrapeGolden =
    Text.unlines
        [ "# written by salmon (Salmon.Builtin.Nodes.Monitoring); edits are overwritten"
        , "scrape_configs:"
        , "  - job_name: \"db-patroni\""
        , "    file_sd_configs:"
        , "      - files:"
        , "          - \"/etc/prometheus/file_sd/db.json\""
        , "    relabel_configs:"
        , "      - source_labels: [\"job\"]"
        , "        regex: \"patroni\""
        , "        action: \"keep\""
        , "  - job_name: \"db-node\""
        , "    scheme: \"https\""
        , "    tls_config:"
        , "      ca_file: \"/etc/prometheus/ca.pem\""
        , "    basic_auth:"
        , "      username: \"prometheus\""
        , "      password_file: \"/etc/prometheus/scrape-password\""
        , "    file_sd_configs:"
        , "      - files:"
        , "          - \"/etc/prometheus/file_sd/db.json\""
        , "    relabel_configs:"
        , "      - source_labels: [\"job\"]"
        , "        regex: \"node\""
        , "        action: \"keep\""
        ]

properties :: TestTree
properties =
    testGroup
        "properties"
        [ testProperty "the target file parses back as JSON to the declared labels and targets" $
            forAll (listOf genGroup) $ \gs ->
                Aeson.eitherDecode (LByteString.fromStrict (Text.encodeUtf8 (Monitoring.renderTargets gs)))
                    === Right [Decoded g.group_labels (fmap Monitoring.renderTarget g.group_targets) | g <- gs]
        , testProperty "generated lists are valid, and a bad port anywhere is objected to" $
            forAll (listOf genGroup) $ \gs ->
                forAll (elements [0, -1, 65536, 100000]) $ \badPort ->
                    let sound = Monitoring.ScrapeTargets "/etc/prometheus/file_sd/x.json" gs
                        broken = sound{Monitoring.scrape_groups = gs <> [Monitoring.TargetGroup Map.empty [Monitoring.Target "h" badPort]]}
                     in (Monitoring.validateTargets sound, ("target port " <> Text.pack (show badPort) <> " is not a port") `elem` Monitoring.validateTargets broken)
                            === ([], True)
        , testProperty "a target's host and port read back from its rendering" $
            forAll genTarget $ \t ->
                let rendered = Monitoring.renderTarget t
                    (hostPart, portPart) = Text.breakOnEnd ":" rendered
                    host = Text.dropWhile (== '[') (Text.dropWhileEnd (\c -> c == ']' || c == ':') hostPart)
                 in (host, read (Text.unpack portPart)) === (t.target_host, t.target_port)
        , testProperty "a valid agent's command line is one unquoted word per argument in ExecStart" $
            forAll genAgent $ \a ->
                let execStart = [l | l <- Text.lines (Systemd.render_config (Monitoring.systemdConfig a)), "ExecStart=" `Text.isPrefixOf` l]
                 in (Monitoring.validateAgent a, execStart)
                        === ([], [Text.unwords ("ExecStart=" <> Text.pack a.agent_executable : Monitoring.agentArgs a)])
        , testProperty "the rendered file does not depend on the order labels were given in" $
            forAll (listOf1 ((,) <$> genLabelName <*> genLabelValue)) $ \kvs ->
                forAll genTarget $ \t ->
                    Monitoring.renderTargets [Monitoring.TargetGroup (Map.fromList kvs) [t]]
                        === Monitoring.renderTargets [Monitoring.TargetGroup (Map.fromList (reverse (dedupKeys kvs))) [t]]
        ]
  where
    -- Map.fromList keeps the last of a duplicated key; keep that one when reversing
    dedupKeys kvs = Map.toList (Map.fromList kvs)

data Decoded = Decoded (Map.Map Text Text) [Text]
    deriving (Show, Eq)

instance Aeson.FromJSON Decoded where
    parseJSON = Aeson.withObject "group" $ \o -> Decoded <$> o Aeson..: "labels" <*> o Aeson..: "targets"

genGroup :: Gen Monitoring.TargetGroup
genGroup = do
    labels <- Map.fromList <$> listOf ((,) <$> genLabelName <*> genLabelValue)
    targets <- listOf genTarget
    -- duplicates within a group are refused; keep generated groups valid
    pure (Monitoring.TargetGroup labels (Map.keys (Map.fromList [(t, ()) | t <- targets])))

genLabelName :: Gen Text
genLabelName = do
    first <- elements ("_abzAZ" :: String)
    rest <- listOf (elements ("_azAZ09" :: String))
    pure (Text.pack (first : rest))

genLabelValue :: Gen Text
genLabelValue = Text.pack <$> listOf (elements ("az09 \"\\\n\t/:{}[],é漢🐟" :: String))

genTarget :: Gen Monitoring.Target
genTarget = Monitoring.Target <$> genHost <*> choose (1, 65535)

genHost :: Gen Text
genHost =
    oneof
        [ Text.pack <$> listOf1 (elements ("abz09-." :: String))
        , (\a b c d -> Text.intercalate "." (fmap (Text.pack . show) [a, b, c, d :: Int])) <$> choose (0, 255) <*> choose (0, 255) <*> choose (0, 255) <*> choose (0, 255)
        , elements ["::1", "fd00::2", "fe80::1:2:3"]
        ]

genAgent :: Gen Monitoring.AgentConfig
genAgent = do
    addr <- genHost
    port <- choose (1, 65535)
    defaultsOff <- elements [False, True]
    names <- Map.keys . Map.fromList . fmap (\n -> (n, ())) <$> listOf genCollector
    let (enabled, disabled) = splitAt (length names `div` 2) names
    flags <- listOf (elements ["--log.level=debug", "--collector.textfile.directory=/var/lib/node-exporter", "--web.disable-exporter-metrics"])
    pure
        (Monitoring.nodeExporter addr)
            { Monitoring.agent_listen_port = port
            , Monitoring.agent_disable_defaults = defaultsOff
            , Monitoring.agent_collectors_enabled = enabled
            , Monitoring.agent_collectors_disabled = disabled
            , Monitoring.agent_extra_flags = flags
            }
  where
    genCollector = Text.pack <$> listOf1 (elements ("az09_" :: String))

nodesOf :: Op -> [Act Extension]
nodesOf o = Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o)))

agent :: Monitoring.AgentConfig
agent = Monitoring.nodeExporter "10.0.0.1"

groups :: [Monitoring.TargetGroup]
groups =
    [ Monitoring.TargetGroup
        (Map.fromList [("role", "db"), ("job", "node"), ("env", "prod \"eu\"")])
        [Monitoring.agentTarget "10.0.0.1" agent, Monitoring.agentTarget "10.0.0.2" agent]
    , Monitoring.TargetGroup
        (Map.fromList [("job", "node"), ("role", "bouncer")])
        [Monitoring.agentTarget "fd00::3" agent]
    ]

golden :: Text
golden =
    Text.unlines
        [ "["
        , "  {"
        , "    \"labels\": {"
        , "      \"env\": \"prod \\\"eu\\\"\","
        , "      \"job\": \"node\","
        , "      \"role\": \"db\""
        , "    },"
        , "    \"targets\": ["
        , "      \"10.0.0.1:9100\","
        , "      \"10.0.0.2:9100\""
        , "    ]"
        , "  },"
        , "  {"
        , "    \"labels\": {"
        , "      \"job\": \"node\","
        , "      \"role\": \"bouncer\""
        , "    },"
        , "    \"targets\": ["
        , "      \"[fd00::3]:9100\""
        , "    ]"
        , "  }"
        , "]"
        ]
