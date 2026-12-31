{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for "SreBox.MicroDNSZone", the unit "SreBox.MicroDNS" renders and
"Salmon.Builtin.Nodes.Ufw"'s argv and parser. No Op is run.
-}
module Test.MicroDNSZoneSpec (tests) where

import Data.Aeson (Value, decode, encode)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (counterexample, elements, forAll, testProperty)

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.Ufw as Ufw
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import SreBox.MicroDNS (MicroDNSSetup (..), UnitOptions (..), defaultUnitOptions, systemdMicroDNSWith, unitConfig, zoneFilePath)
import SreBox.MicroDNSZone
import Test.ServiceOrder (Watching (..), secondPassRestartsNothing)

spec :: ZoneSpec
spec =
    ZoneSpec
        { zone_domain = "lab.example.org"
        , zone_nameserver = "ns-lab.example.org"
        , zone_address = "192.0.2.10"
        , zone_microdns_bin = "/home/me/microdns"
        , zone_api_port = 65432
        , zone_state_dir = "/var/lib/salmon-microdns"
        , zone_ufw = True
        , zone_names = Nothing
        }

setup :: MicroDNSSetup
setup = MicroDNSSetup "bin" "lab.example.org." 65432 "pem" "key" "secret" "zone" Nothing

udp53 :: Ufw.Allow
udp53 = Ufw.Allow "192.0.2.10" 53 Ufw.Udp "salmon microdns lab.example.org"

tests :: TestTree
tests =
    testGroup
        "SreBox.MicroDNSZone"
        [ testCase "the zone: SOA, NS, the apex and the wildcard; a trailing dot changes nothing" $ do
            let expected =
                    Text.unlines
                        [ "SOA lab.example.org. ns-lab.example.org. hostmaster.lab.example.org."
                        , "NS lab.example.org. ns-lab.example.org."
                        , "A lab.example.org. 192.0.2.10"
                        , "A *.lab.example.org. 192.0.2.10"
                        ]
            assertEqual "" expected (renderZone spec)
            assertEqual "" expected (renderZone spec{zone_domain = "lab.example.org.", zone_nameserver = "ns-lab.example.org."})
        , testCase "more names: after the wildcard, one A each" $ do
            let more = spec{zone_names = Just ["*.proj.lab.example.org", "www.ks.lab.example.org."]}
            assertEqual "" [] (problems more)
            assertEqual "" (renderZone spec <> "A *.proj.lab.example.org. 192.0.2.10\nA www.ks.lab.example.org. 192.0.2.10\n") (renderZone more)
            assertEqual "" (Just more) (decode (encode more))
            assertEqual "a directive from before the field" (Just spec) (decode "{\"zone_address\":\"192.0.2.10\",\"zone_api_port\":65432,\"zone_domain\":\"lab.example.org\",\"zone_microdns_bin\":\"/home/me/microdns\",\"zone_nameserver\":\"ns-lab.example.org\",\"zone_state_dir\":\"/var/lib/salmon-microdns\",\"zone_ufw\":true}")
        , testCase "refusals" $ do
            assertEqual "" [] (problems spec)
            let refused s = assertEqual (show s) 1 (length (problems s))
            mapM_
                refused
                [ spec{zone_domain = "lab"}
                , spec{zone_domain = "lab..example.org"}
                , spec{zone_domain = "lab.example.org\nA x. 192.0.2.1"}
                , spec{zone_nameserver = "ns lab.example.org"}
                , spec{zone_address = "192.0.2.256"}
                , spec{zone_address = " 192.0.2.10"}
                , spec{zone_api_port = 53}
                , spec{zone_microdns_bin = "microdns"}
                , spec{zone_state_dir = "state"}
                , spec{zone_names = Just ["www.example.org"]}
                , spec{zone_names = Just ["*.lab.example.org"]}
                , spec{zone_names = Just ["a.*.lab.example.org"]}
                , spec{zone_names = Just ["a.lab.example.org", "a.lab.example.org."]}
                ]
            let dag = fold (zoneOp silent spec{zone_domain = "lab"})
            assertEqual "one node, nothing applied" 1 (Map.size (Dag.dagNodes dag))
        , testCase "JSON round trip" $ assertEqual "" (Just spec) (decode (encode spec))
        , testCase "the default unit is what microdns's unit always was" $
            assertEqual
                ""
                [ "[Unit]"
                , "Description=MicroDNS from Salmon"
                , "After=network-online.target"
                , "[Service]"
                , "Type=simple"
                , "User=root"
                , "Group=root"
                , "UMask=007"
                , "ExecStart=/opt/rundir/microdns/bin/microdns tls --webPort 65432 --dnsPort 53 --dnsApex lab.example.org. --webHmacSecretFile /opt/rundir/microdns/microdns.secret --zoneFile /opt/rundir/microdns/microdns.zone --certFile /opt/rundir/microdns/cert.pem --keyFile /opt/rundir/microdns/cert.key"
                , "Restart=on-failure"
                , "KillMode=process"
                , "WorkingDirectory=/opt/rundir/microdns"
                , "[Install]"
                , "WantedBy=multi-user.target"
                ]
                (unitLines defaultUnitOptions)
        , testCase "the setup's bind address: one flag, before the unit options' own; --dnsTcp only when asked" $ do
            let execOf opts s = Text.unwords [l | l <- Text.lines (Systemd.render_config (unitConfig opts s)), "ExecStart=" `Text.isPrefixOf` l]
                plain = execOf defaultUnitOptions setup
                bound = setup{microdns_setup_dnsBindAddress = Just "192.0.2.10"}
                other = defaultUnitOptions{unit_dns_bind_address = Just "192.0.2.20"}
            assertEqual "from the setup" (plain <> " --dnsBindAddress 192.0.2.10") (execOf defaultUnitOptions bound)
            assertEqual "from the unit options" (plain <> " --dnsBindAddress 192.0.2.20") (execOf other setup)
            assertEqual "both: the setup's" (plain <> " --dnsBindAddress 192.0.2.10") (execOf other bound)
            assertEqual "TCP" (plain <> " --dnsBindAddress 192.0.2.10 --dnsTcp") (execOf defaultUnitOptions{unit_dns_tcp = True} bound)
        , testCase "the setup's JSON: unset, the keys from before the field; an old directive parses; a set one round-trips" $ do
            let old = "{\"microdns_setup_apex\":\"lab.example.org.\",\"microdns_setup_localBinPath\":\"bin\",\"microdns_setup_localKeyPath\":\"key\",\"microdns_setup_localPemPath\":\"pem\",\"microdns_setup_localSecretPath\":\"secret\",\"microdns_setup_portnum\":65432,\"microdns_setup_zoneFileContents\":\"zone\"}"
                bound = setup{microdns_setup_dnsBindAddress = Just "192.0.2.10"}
                rendered = fmap (\s -> (Systemd.render_config (unitConfig defaultUnitOptions s), encode s))
            assertEqual "written" (decode old :: Maybe Value) (decode (encode setup))
            assertEqual "read" (rendered (Just setup)) (rendered (decode old))
            assertEqual "round trip" (rendered (Just bound)) (rendered (decode (encode bound)))
        , testProperty "microdns's unit file is written after what it watches, whatever the options, and a second identical apply restarts nothing" $
            forAll ((,,) <$> elements [False, True] <*> elements [False, True] <*> elements [False, True]) $ \(zoned, before, fresh) ->
                let opts =
                        defaultUnitOptions
                            { unit_watch_zone = zoned
                            , unit_prerequisites = if before then Just (Track (const (op "prerequisites" nodeps id))) else Nothing
                            , unit_fresh = fresh
                            }
                    copied src p = (p, mkRef "file-copy" (src :: FilePath, p :: FilePath))
                    dir = "/opt/rundir/microdns/"
                    watched =
                        [copied "pem" (dir <> "cert.pem"), copied "key" (dir <> "cert.key"), copied "secret" (dir <> "microdns.secret")]
                            <> [(zoneFilePath, mkRef "file-contents" zoneFilePath) | zoned]
                            <> [copied "bin" (dir <> "bin/microdns") | fresh]
                 in counterexample (show (zoned, before, fresh)) (secondPassRestartsNothing (Watching (unitConfig opts setup) watched) (systemdMicroDNSWith silent opts setup))
        , testCase "the zone's unit: DNS on the address only, the API on loopback, hardened" $ do
            let ls = unitLines (unitOptions spec)
                exec = Text.unwords [l | l <- ls, "ExecStart=" `Text.isPrefixOf` l]
            assertBool "" ("--dnsBindAddress 192.0.2.10 --webBindAddress 127.0.0.1" `Text.isSuffixOf` exec)
            mapM_ (\l -> assertBool (Text.unpack l) (l `elem` ls)) ["ProtectSystem=strict", "NoNewPrivileges=yes", "CapabilityBoundingSet=CAP_NET_BIND_SERVICE"]
        , testCase "the graph: no conflict; the ufw rules only when asked; the state directories say they are kept" $ do
            let dag = fold (zoneOp silent spec)
                has d r = Map.member r (Dag.dagNodes d)
                rules = [mkRef "ufw-allow" ("192.0.2.10" :: Text, 53 :: Int, p) | p <- ["udp", "tcp" :: Text]]
            assertEqual "conflicts" 0 (length (Dag.dagConflicts dag))
            assertBool "rules" (all (has dag) rules)
            assertBool "no rules" (not (any (has (fold (zoneOp silent spec{zone_ufw = False}))) rules))
            assertEqual
                "kept"
                (map (mkRef "directory") ["/var/lib/salmon-microdns" :: FilePath, "/var/lib/salmon-microdns/secret"])
                [r | (r, a) <- Map.toList (Dag.dagNodes dag), "kept by run down" `elem` a.extension.notes]
        , testCase "port 53's other holders: loopback, another address and microdns itself do not clash" $ do
            let line addr process = "udp UNCONN 0 0 " <> addr <> " 0.0.0.0:* " <> process
                resolved = "users:((\"systemd-resolve\",pid=5,fd=1))"
                holders = otherHolders "192.0.2.10" . Text.unlines
            assertEqual
                ""
                []
                ( holders
                    [ line "127.0.0.53%lo:53" resolved
                    , line "127.0.0.54:53" resolved
                    , line "192.0.2.1:53" resolved
                    , line "[::1]:53" resolved
                    , line "192.0.2.10:53" "users:((\"microdns\",pid=9,fd=9))"
                    ]
                )
            assertEqual "" 5 (length (holders [line a resolved | a <- ["192.0.2.10:53", "192.0.2.10%eno1:53", "0.0.0.0:53", "*:53", "[::]:53"]]))
            assertEqual "a holder ss cannot name" ["0.0.0.0:53"] (holders ["udp UNCONN 0 0 0.0.0.0:53 0.0.0.0:*"])
        , testCase "ufw: argv, and the rule read back from `ufw show added` (as ufw 0.36 prints it)" $ do
            assertEqual "" ["allow", "proto", "udp", "to", "192.0.2.10", "port", "53", "comment", "salmon microdns lab.example.org"] (Ufw.ufwArgs (Ufw.Add udp53))
            assertEqual "" ["delete", "allow", "proto", "udp", "to", "192.0.2.10", "port", "53"] (Ufw.ufwArgs (Ufw.Delete udp53))
            let state ls = Ufw.ruleState udp53 (Text.unlines ("Added user rules (see 'ufw status' for running firewall):" : ls))
                stored = "ufw allow to 192.0.2.10 port 53 proto udp"
            assertEqual "" Ufw.Absent (state ["(None)"])
            assertEqual "" Ufw.Absent (state ["ufw allow to 192.0.2.10 port 53 proto tcp", "ufw allow to 192.0.2.1 port 53 proto udp", "ufw allow 22/tcp"])
            assertEqual "" Ufw.Ours (state [stored <> " comment 'salmon microdns lab.example.org'"])
            assertEqual "" Ufw.Foreign (state [stored])
            assertEqual "" Ufw.Foreign (state [stored <> " comment 'mine'"])
            assertEqual "" Nothing (Ufw.ruleProblem udp53)
            assertBool "" (all (\c -> Ufw.ruleProblem udp53{Ufw.allowComment = c} /= Nothing) ["", "it's", "two  spaces"])
        ]
  where
    fold :: Op -> Dag.Dag Extension
    fold = Dag.foldDag Dag.sameRepresentative . evalDeps
    unitLines opts = filter (not . Text.null) (Text.lines (Systemd.render_config (unitConfig opts setup)))
