{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "Salmon.Builtin.Nodes.Etcd": rendering, the
membership verdict and the seed decision. The three-VM Layer 3 case (seed,
then a member restart without re-bootstrapping) needs the Patroni harness and
is not here.
-}
module Test.EtcdSpec (tests) where

import Data.List (isInfixOf)
import qualified Data.Text as Text
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Nodes.Etcd
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Builtin.Extension (ignoreTrack)
import Salmon.Reporter (silent)
import Test.SystemdSpec (authoredServiceNotes)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Etcd"
        [ testCase "run down disables etcd.service: its service node carries one note, the default down of an authored service (feature 1760ba6f)" $
            assertEqual "" [["run down disables etcd.service (systemctl disable --now), so /etc/systemd/system/multi-user.target.wants/etcd.service does not dangle"]] (authoredServiceNotes (etcdMember silent ignoreTrack ignoreTrack ignoreTrack cfg))
        , -- Systemd.Service grew a hardening field (feature 2c7439ad); noHardening must render
          -- nothing, since a changed unit file restarts the running service.
          testCase "the unit file renders the bytes it rendered before Systemd.Service had hardening (feature 2c7439ad)" $
            assertEqual
                ""
                "[Unit]\nDescription=etcd (from Salmon)\nAfter=network-online.target\n\n\n[Service]\nType=simple\nUser=etcd\nGroup=etcd\nUMask=0027\nExecStart=/usr/bin/etcd --config-file /etc/etcd/etcd.yaml\nRestart=on-failure\nKillMode=process\nWorkingDirectory=/var/lib/etcd\n\n\n[Install]\nWantedBy=multi-user.target\n\n"
                (Systemd.render_config (unitConfig cfg))
        , testCase "the config seeds with state new and lists every member" $ do
            assertBool cfgText ("initial-cluster-state: new" `isInfixOf` cfgText)
            assertBool cfgText ("initial-cluster: a=https://10.0.0.1:2380,b=https://10.0.0.2:2380,c=https://10.0.0.3:2380" `isInfixOf` cfgText)
            assertBool cfgText ("name: b" `isInfixOf` cfgText)
        , testCase "the initial cluster does not depend on declaration order" $
            assertEqual "" (renderInitialCluster members) (renderInitialCluster (reverse members))
        , testCase "TLS paths are used as given" $
            assertBool cfgText ("cert-file: /pki/peer.crt" `isInfixOf` cfgText)
        , testCase "the member list parses, and an unstarted member has no name" $
            assertEqual
                ""
                (Right [Listed "a" ["https://10.0.0.1:2380"], Listed "" ["https://10.0.0.9:2380"]])
                (parseMemberList "{\"header\":{},\"members\":[{\"ID\":1,\"name\":\"a\",\"peerURLs\":[\"https://10.0.0.1:2380\"]},{\"ID\":2,\"peerURLs\":[\"https://10.0.0.9:2380\"]}]}")
        , testCase "garbage is a Left, not an exception" $
            assertBool "" (either (const True) (const False) (parseMemberList "nope"))
        , testCase "membership matching the declaration is Success" $
            assertEqual "" Success (interpretMembers members (fmap listedOf members))
        , testCase "a missing member is a Failure naming it" $
            case interpretMembers members (fmap listedOf (take 2 members)) of
                Failure why -> assertBool (Text.unpack why) ("10.0.0.3" `isInfixOf` Text.unpack why)
                other -> assertFailure (show other)
        , testCase "an unexpected member is a Failure too" $
            case interpretMembers (take 2 members) (fmap listedOf members) of
                Failure why -> assertBool (Text.unpack why) ("unexpected" `isInfixOf` Text.unpack why)
                other -> assertFailure (show other)
        , testCase "seed: nobody answering is a seed" $
            assertEqual "" True (ok (seedDecision self [(m, Nothing) | m <- others]))
        , testCase "seed: a cluster that lists us is a late bootstrap member, not a refusal" $
            assertEqual "" True (ok (seedDecision self [(head others, Just (fmap listedOf members))]))
        , testCase "seed: a cluster that does not list us is refused" $
            assertEqual "" False (ok (seedDecision self [(head others, Just (fmap listedOf others))]))
        , testCase "join: the config says existing and still lists every member" $ do
            let t = Text.unpack (renderConfigFor Join cfg)
            assertBool t ("initial-cluster-state: existing" `isInfixOf` t)
            assertBool t (not ("initial-cluster-state: new" `isInfixOf` t))
            assertBool t ("name: b" `isInfixOf` t)
        , testCase "join: nobody answering is refused" $
            assertEqual "" True (either (const True) (const False) (joinDecision self [(m, Nothing) | m <- others]))
        , testCase "join: a cluster not listing us is added through its answerer" $
            assertEqual "" (Right (AddVia (head others))) (joinDecision self [(head others, Just (fmap listedOf others))])
        , testCase "join: a cluster already listing us is not asked to add again" $
            assertEqual "" (Right AlreadyListed) (joinDecision self [(head others, Just (fmap listedOf members))])
        , testCase "join: skips unreachable members and uses one that answers" $
            assertEqual "" (Right (AddVia (others !! 1))) (joinDecision self [(head others, Nothing), (others !! 1, Just (fmap listedOf others))])
        ]
  where
    cfgText = Text.unpack (renderConfig cfg)
    ok = either (const False) (const True)

members :: [Member]
members =
    [ Member "a" "https://10.0.0.1:2380" "https://10.0.0.1:2379"
    , Member "b" "https://10.0.0.2:2380" "https://10.0.0.2:2379"
    , Member "c" "https://10.0.0.3:2380" "https://10.0.0.3:2379"
    ]

self :: Member
self = members !! 1

others :: [Member]
others = filter (/= self) members

listedOf :: Member -> Listed
listedOf m = Listed (member_name m) [member_peer_url m]

cfg :: EtcdConfig
cfg =
    EtcdConfig
        { etcd_self = self
        , etcd_cluster = members
        , etcd_cluster_token = "tok"
        , etcd_data_dir = "/var/lib/etcd"
        , etcd_config_file = "/etc/etcd/etcd.yaml"
        , etcd_user = "etcd"
        , etcd_client_tls = TlsFiles "/pki/ca.crt" "/pki/client.crt" "/pki/client.key"
        , etcd_peer_tls = TlsFiles "/pki/ca.crt" "/pki/peer.crt" "/pki/peer.key"
        , etcd_ready_timeout_seconds = 30
        }
