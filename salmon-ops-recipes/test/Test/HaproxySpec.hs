{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "Salmon.Builtin.Nodes.Haproxy": what it renders and
what it refuses to render.

The property the module exists for is not a line of configuration but the
absence of one: nothing in @haproxy.cfg@ says which member leads, so a
failover is not a configuration change (@specs\/pg-patroni.md@, T3). The
golden text below is that claim spelled out -- every member is behind every
listener, and only the health-check path differs.
-}
module Test.HaproxySpec (tests) where

import qualified Data.ByteString as ByteString
import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.QuickCheck (Gen, choose, counterexample, elements, forAll, ioProperty, listOf1, vectorOf, withMaxSuccess, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Haproxy as Haproxy
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Builtin.Extension (Extension (..), Op, deps, evalDeps, ignoreTrack, nodeps, op, opAct)
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import Test.Harness (runUp)
import Test.SystemdSpec (authoredServiceNotes)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Haproxy"
        [ testCase "run down disables haproxy.service: its service node carries one note, the default down of an authored service (feature 1760ba6f)" $
            assertEqual "" [["run down disables haproxy.service (systemctl disable --now), so /etc/systemd/system/multi-user.target.wants/haproxy.service does not dangle"]] (authoredServiceNotes (Haproxy.setup silent ignoreTrack ignoreTrack cfg))
        , -- Systemd.Service grew a hardening field (feature 2c7439ad); noHardening must render
          -- nothing, since a changed unit file restarts the running service.
          testCase "the unit file renders the bytes it rendered before Systemd.Service had hardening (feature 2c7439ad)" $
            assertEqual
                ""
                "[Unit]\nDescription=HAProxy (from Salmon)\nAfter=network-online.target\n\n\n[Service]\nType=simple\nUser=haproxy\nGroup=haproxy\nUMask=0022\nExecStart=/usr/sbin/haproxy -W -db -f /etc/haproxy/haproxy.cfg\nRestart=on-failure\nKillMode=process\nWorkingDirectory=/etc/haproxy\n\n\n[Install]\nWantedBy=multi-user.target\n\n"
                (Systemd.render_config (Haproxy.systemdConfig cfg))
        , testCase "the leader port and the replica port, over the same members" $
            assertEqual "" golden (Haproxy.renderConfig cfg)
        , testCase "each role asks Patroni's own endpoint" $
            assertEqual
                ""
                ["/primary", "/replica", "/replica?lag=1048576", "/read-only"]
                (fmap Haproxy.checkPath [Haproxy.Primary, Haproxy.Replica, Haproxy.ReplicaWithin 1048576, Haproxy.ReadOnly])
        , testCase "a read-only listener with a lag bound asks /read-only?lag=N, balanced, and a negative bound is refused" $ do
            assertEqual "" "/read-only?lag=1048576" (Haproxy.checkPath (Haproxy.ReadOnlyWithin 1048576))
            let ro = cfg{Haproxy.haproxy_listeners = [Haproxy.Listener "primary" "*" 5000 Haproxy.Primary, Haproxy.Listener "reads" "*" 5001 (Haproxy.ReadOnlyWithin 1048576)]}
            assertEqual "" [] (Haproxy.validate ro)
            assertBool "" ("listen reads\n    bind *:5001\n    option httpchk GET /read-only?lag=1048576\n" `Text.isInfixOf` Haproxy.renderConfig ro)
            assertBool "" ("    balance leastconn" `Text.isInfixOf` snd (Text.breakOn "listen reads" (Haproxy.renderConfig ro)))
            assertEqual
                ""
                ["a lag bound cannot be negative"]
                (Haproxy.validate cfg{Haproxy.haproxy_listeners = [Haproxy.Listener "primary" "*" 5000 Haproxy.Primary, Haproxy.Listener "reads" "*" 5001 (Haproxy.ReadOnlyWithin (-1))]})
        , testCase "members are listed in declared order under every listener, whoever leads" $ do
            let servers = filter ("    server " `Text.isPrefixOf`) (Text.lines (Haproxy.renderConfig cfg))
            assertEqual "" ["pg-a", "pg-b", "pg-c", "pg-a", "pg-b", "pg-c"] (fmap ((!! 1) . Text.words) servers)
        , testCase "a demoted leader's sessions are closed, not left writing into a replica" $
            assertBool "" ("on-marked-down shutdown-sessions" `Text.isInfixOf` Haproxy.renderConfig cfg)
        , testCase "the status page is there only when asked for" $ do
            assertBool "" (not ("listen stats" `Text.isInfixOf` Haproxy.renderConfig cfg))
            let withStats = Haproxy.renderConfig cfg{Haproxy.haproxy_stats = Just ("127.0.0.1", 7000)}
            assertBool "" ("listen stats\n    mode http\n    bind 127.0.0.1:7000\n" `Text.isInfixOf` withStats)
        , testCase "HAProxy's Prometheus exporter is there only when asked for, after the status page and before the listeners" $ do
            assertBool "" (not ("prometheus" `Text.isInfixOf` Haproxy.renderConfig cfg))
            let withBoth = Haproxy.renderConfig cfg{Haproxy.haproxy_stats = Just ("127.0.0.1", 7000), Haproxy.haproxy_prometheus = Just ("*", 8404)}
                block = "\nfrontend prometheus\n    mode http\n    bind *:8404\n    http-request use-service prometheus-exporter if { path /metrics }\n    no log\n"
            assertBool (Text.unpack withBoth) (block `Text.isInfixOf` withBoth)
            assertEqual "" (Haproxy.renderConfig cfg{Haproxy.haproxy_stats = Just ("127.0.0.1", 7000)}) (Text.replace block "" withBoth)
            assertBool "" (Text.isInfixOf "listen stats" (fst (Text.breakOn "frontend prometheus" withBoth)))
            assertEqual "" (length (Haproxy.haproxy_listeners cfg)) (length (filter ("listen " `Text.isPrefixOf`) (Text.lines (snd (Text.breakOn "frontend prometheus" withBoth)))))
        , testCase "the exporter's port and name are not a listener's to take" $
            assertEqual
                ""
                [ "listener name \"prometheus\" is taken by the metrics exporter"
                , "port 5000 is bound more than once"
                ]
                ( Haproxy.validate
                    cfg
                        { Haproxy.haproxy_prometheus = Just ("*", 5000)
                        , Haproxy.haproxy_listeners = [Haproxy.Listener "prometheus" "*" 5000 Haproxy.Primary]
                        }
                )
        , testCase "the exporter over TLS and behind basic auth: the bind line, the auth rule before the service, the userlist loaded first" $ do
            let secured = cfg{Haproxy.haproxy_prometheus = Just ("*", 8404), Haproxy.haproxy_prometheus_crt = Just "/etc/haproxy/metrics.pem", Haproxy.haproxy_prometheus_userlist = Just "/etc/haproxy/metrics-users.cfg"}
                block = "\nfrontend prometheus\n    mode http\n    bind *:8404 ssl crt /etc/haproxy/metrics.pem\n    http-request auth realm metrics unless { http_auth(salmon_metrics) }\n    http-request use-service prometheus-exporter if { path /metrics }\n    no log\n"
            assertEqual "" [] (Haproxy.validate secured)
            assertBool (Text.unpack (Haproxy.renderConfig secured)) (block `Text.isInfixOf` Haproxy.renderConfig secured)
            assertEqual "" ["-W", "-db", "-f", "/etc/haproxy/metrics-users.cfg", "-f", "/etc/haproxy/haproxy.cfg"] (Haproxy.haproxyArgs secured)
            assertBool "" ("ExecStart=/usr/sbin/haproxy -W -db -f /etc/haproxy/metrics-users.cfg -f /etc/haproxy/haproxy.cfg\n" `Text.isInfixOf` Systemd.render_config (Haproxy.systemdConfig secured))
        , testCase "TLS alone: no auth rule, the command line unchanged" $ do
            let tlsOnly = cfg{Haproxy.haproxy_prometheus = Just ("*", 8404), Haproxy.haproxy_prometheus_crt = Just "/etc/haproxy/metrics.pem"}
            assertBool "" ("    bind *:8404 ssl crt /etc/haproxy/metrics.pem\n    http-request use-service" `Text.isInfixOf` Haproxy.renderConfig tlsOnly)
            assertEqual "" ["-W", "-db", "-f", "/etc/haproxy/haproxy.cfg"] (Haproxy.haproxyArgs tlsOnly)
        , testCase "the exporter's files: absolute, one word, and only with the exporter" $
            assertEqual
                ""
                [ "the exporter's certificate is set without the metrics exporter"
                , "the exporter's userlist is set without the metrics exporter"
                , "the exporter's certificate \"metrics.pem\" is not an absolute path"
                , "the exporter's userlist \"/etc/haproxy/metrics users.cfg\" is not one word"
                ]
                (Haproxy.validate cfg{Haproxy.haproxy_prometheus_crt = Just "metrics.pem", Haproxy.haproxy_prometheus_userlist = Just "/etc/haproxy/metrics users.cfg"})
        , testCase "the watched file is the one rendered" $
            assertEqual "" "/etc/haproxy/haproxy.cfg" (Haproxy.configPath cfg)
        , testCase "a sound configuration has nothing said against it" $
            assertEqual "" [] (Haproxy.validate cfg)
        , testCase "objections are collected, not first-found" $
            assertEqual
                ""
                [ "listener name \"primary\" is declared more than once"
                , "member name \"pg-a\" is declared more than once"
                , "port 5000 is bound more than once"
                ]
                ( Haproxy.validate
                    cfg
                        { Haproxy.haproxy_listeners =
                            [ Haproxy.Listener "primary" "*" 5000 Haproxy.Primary
                            , Haproxy.Listener "primary" "*" 5000 Haproxy.Replica
                            ]
                        , Haproxy.haproxy_members = [member "pg-a" "10.0.0.1", member "pg-a" "10.0.0.2"]
                        }
                )
        , testCase "an empty configuration is refused" $
            assertEqual
                ""
                ["no listeners", "no members"]
                (Haproxy.validate cfg{Haproxy.haproxy_listeners = [], Haproxy.haproxy_members = []})
        , testCase "a name or host that would split into two words is refused" $ do
            let bad = Haproxy.validate cfg{Haproxy.haproxy_members = [(member "pg a" "10.0.0.1 backup")]}
            assertEqual
                ""
                [ "member name \"pg a\" is not a valid server name"
                , "member \"pg a\" has host \"10.0.0.1 backup\", which is not one word"
                ]
                bad
        , testCase "the status page's port and name are not a listener's to take" $
            assertEqual
                ""
                [ "listener name \"stats\" is taken by the status page"
                , "port 5000 is bound more than once"
                ]
                ( Haproxy.validate
                    cfg
                        { Haproxy.haproxy_stats = Just ("*", 5000)
                        , Haproxy.haproxy_listeners = [Haproxy.Listener "stats" "*" 5000 Haproxy.Primary]
                        }
                )
        , testCase "out-of-range ports and non-positive check settings are refused" $
            assertEqual
                ""
                [ "port 0 is not a port"
                , "port 70000 is not a port"
                , "checks need a positive interval, fall, rise and timeout"
                ]
                ( Haproxy.validate
                    cfg
                        { Haproxy.haproxy_members = [(member "pg-a" "10.0.0.1"){Haproxy.member_pg_port = 0, Haproxy.member_rest_port = 70000}]
                        , Haproxy.haproxy_checks = Haproxy.defaultChecks{Haproxy.checks_fall = 0}
                        }
                )
        , -- a file haproxy refuses is a router that stays down at its next
          -- restart, so the node fails instead of writing it.
          testCase "an invalid configuration fails the node rather than being written" $ do
            ok <- runUp (Haproxy.configFiles cfg{Haproxy.haproxy_config_dir = "/nonexistent-salmon-test", Haproxy.haproxy_members = []})
            assertBool "the pass reported a failure" (not ok)
        , testGroup "a second identical apply restarts nothing (feature d4c22539)" secondApplyTests
        , testProperty "haproxy.cfg waits for HAProxy's install (dpkg stops at a prompt over a file that is there), and nothing else changes" $
            forAll genConfig $ \c ->
                let install = op "install-haproxy" nodeps $ \x -> x{ref = mkRef "install-haproxy" ()}
                    dag = Dag.foldDag Dag.sameRepresentative (evalDeps (Haproxy.setup silent ignoreTrack (Track (const install)) c))
                    said :: Op -> [(Ref, Text.Text, [Text.Text])]
                    said o = [(a.extension.ref, a.extension.help, a.extension.notes) | a <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))), a.shorthand /= "install-haproxy"]
                 in counterexample "haproxy.cfg can be written before the package is installed" (mkRef "install-haproxy" () `elem` Dag.dependenciesOf dag (mkRef "file-contents" (Haproxy.configPath c)))
                        .&&. said (Haproxy.configFiles c) === said (Haproxy.configFilesAfter [install] c)
        ]

{- | The unit file carries a digest of @haproxy.cfg@, so one written before
@haproxy.cfg@ is has the digest of whatever was there: nothing, or the
package's own file. The next pass then writes the unit again and restarts
HAProxy, which cuts every client.
-}
secondApplyTests :: [TestTree]
secondApplyTests =
    [ testProperty "the unit file stands on haproxy.cfg, whatever the configuration" $
        forAll genConfig $ \c ->
            let dag = Dag.foldDag Dag.sameRepresentative (evalDeps (Haproxy.setup silent ignoreTrack ignoreTrack c))
                unitRef = refOf (FS.FileContents "/etc/systemd/system/haproxy.service" "")
                cfgRef = refOf (FS.FileContents (Haproxy.configPath c) "")
             in counterexample "one of the two files is not in the graph" (all (`Map.member` Dag.dagNodes dag) [unitRef, cfgRef])
                    .&&. counterexample "haproxy.service can be written before haproxy.cfg" (cfgRef `Set.member` below dag (Set.singleton unitRef))
    , testProperty "up for real (no systemd): one pass over any file writes a unit that the next one leaves alone, and a real change shows in the same pass" $
        withMaxSuccess 25 $
            forAll ((,,) <$> genLeftover <*> genConfig <*> genConfig) $ \(leftover, c1, c2) -> ioProperty $
                withSystemTempDirectory "salmon-haproxy" $ \dir -> do
                    let at c = c{Haproxy.haproxy_config_dir = dir </> "haproxy"}
                        unitPath = dir </> "units" </> "haproxy.service"
                        pass c = do
                            ok <- runUp (filesOf dir (at c))
                            (,) ok <$> ByteString.readFile unitPath
                        digested c = Systemd.withWatchedFingerprint [Haproxy.configPath (at c)] (Systemd.render_config (unitIn dir (at c)))
                    mapM_ (\t -> createDirectoryIfMissing True (dir </> "haproxy") >> writeFile (Haproxy.configPath (at c1)) t) leftover
                    (ok1, first) <- pass c1
                    expected1 <- digested c1
                    (ok2, second) <- pass c1
                    (ok3, third) <- pass c2
                    (ok4, fourth) <- pass c2
                    pure $
                        counterexample "a pass failed" (and [ok1, ok2, ok3, ok4])
                            .&&. counterexample "the unit is not of the haproxy.cfg the pass wrote" (first === Text.encodeUtf8 expected1)
                            .&&. counterexample "the second identical pass wrote the unit again" (second === first)
                            .&&. counterexample "a changed haproxy.cfg did not reach the unit in its own pass, or an unchanged one did" ((third /= first) === (Haproxy.renderConfig c1 /= Haproxy.renderConfig c2))
                            .&&. counterexample "the second identical pass after a change wrote the unit again" (fourth === third)
    ]
  where
    refOf :: FS.FileContents Text.Text -> Ref
    refOf f = maybe (error "a file node has a ref") (.extension.ref) (opAct (FS.filecontents f))

    -- everything the given nodes wait for
    below dag from =
        let next = Set.union from (Set.fromList (concatMap (Dag.dependenciesOf dag) from))
         in if next == from then from else below dag next

    unitIn :: FilePath -> Haproxy.HaproxyConfig -> Systemd.Config
    unitIn dir c = (Haproxy.systemdConfig c){Systemd.config_unit_dir = dir </> "units"}

    -- what the service node stands on, without the service: files only
    filesOf :: FilePath -> Haproxy.HaproxyConfig -> Op
    filesOf dir c = op "haproxy-files" (deps (toList (runIdentity (Haproxy.setupUnit (unitIn dir c) silent ignoreTrack ignoreTrack c).predecessors))) id

    -- no file, or one somebody else left (the package ships its own)
    genLeftover :: Gen (Maybe String)
    genLeftover = elements [Nothing, Just "", Just "global\n    daemon\n"]

genConfig :: Gen Haproxy.HaproxyConfig
genConfig = do
    n <- choose (1, 5)
    hosts <- vectorOf n (listOf1 (elements "abc123.-"))
    stats <- elements [Nothing, Just ("127.0.0.1", 7000)]
    dir <- ("/etc/" <>) <$> listOf1 (elements "abcxyz-")
    pure (Haproxy.patroniRouter [member ("pg-" <> Text.pack (show i)) (Text.pack h) | (i, h) <- zip [1 :: Int ..] hosts]){Haproxy.haproxy_config_dir = dir, Haproxy.haproxy_stats = stats}

member :: Text.Text -> Text.Text -> Haproxy.Member
member name host = Haproxy.Member name host 5432 8008

cfg :: Haproxy.HaproxyConfig
cfg = Haproxy.patroniRouter [member "pg-a" "10.0.0.1", member "pg-b" "10.0.0.2", member "pg-c" "10.0.0.3"]

golden :: Text.Text
golden =
    Text.unlines
        [ "# written by salmon (Salmon.Builtin.Nodes.Haproxy); edits are overwritten"
        , "global"
        , "    maxconn 100"
        , "    log stdout format short daemon"
        , ""
        , "defaults"
        , "    log global"
        , "    mode tcp"
        , "    retries 2"
        , "    timeout connect 4s"
        , "    timeout client 1800s"
        , "    timeout server 1800s"
        , "    timeout check 5s"
        , ""
        , "listen primary"
        , "    bind *:5000"
        , "    option httpchk GET /primary"
        , "    http-check expect status 200"
        , "    default-server inter 3s fall 3 rise 2 on-marked-down shutdown-sessions"
        , "    server pg-a 10.0.0.1:5432 maxconn 100 check port 8008"
        , "    server pg-b 10.0.0.2:5432 maxconn 100 check port 8008"
        , "    server pg-c 10.0.0.3:5432 maxconn 100 check port 8008"
        , ""
        , "listen replicas"
        , "    bind *:5001"
        , "    option httpchk GET /replica"
        , "    http-check expect status 200"
        , "    default-server inter 3s fall 3 rise 2 on-marked-down shutdown-sessions"
        , "    balance leastconn"
        , "    server pg-a 10.0.0.1:5432 maxconn 100 check port 8008"
        , "    server pg-b 10.0.0.2:5432 maxconn 100 check port 8008"
        , "    server pg-c 10.0.0.3:5432 maxconn 100 check port 8008"
        ]
