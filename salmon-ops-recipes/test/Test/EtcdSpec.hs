{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "Salmon.Builtin.Nodes.Etcd": rendering, the
membership verdict and the seed decision. The three-VM Layer 3 case (seed,
then a member restart without re-bootstrapping) needs the Patroni harness and
is not here.
-}
module Test.EtcdSpec (tests) where

import Control.Exception (SomeException, displayException, try)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import System.Process (CmdSpec (..), CreateProcess (..), proc)
import qualified Data.Text as Text
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (choose, counterexample, elements, forAll, testProperty, (==>))

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Nodes.Etcd
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Builtin.Extension (Extension (..), Op, evalDeps, ignoreTrack)
import qualified Data.Map.Strict as Map
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)

import Salmon.Reporter (silent)
import Test.ServiceOrder (Watching (..), secondPassRestartsNothing)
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
        , testProperty "the unit file is written after the config it watches, in both phases, and a second identical apply restarts nothing" $
            forAll ((,,) <$> elements [Seed, Join] <*> elements [False, True] <*> choose (0, 2)) $ \(phase, fresh, i) ->
                let c = cfg{etcd_self = members !! i}
                    member = etcdMemberWith defaultMemberOptions{mo_fresh_unit = fresh} phase silent ignoreTrack ignoreTrack ignoreTrack c
                 in counterexample (show (phase, fresh, i)) $
                        secondPassRestartsNothing (Watching (unitConfig c) [(etcd_config_file c, mkRef "file-contents" (etcd_config_file c))]) member
        , rollingTests
        , lockTests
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

{- | The rolling restart of a running member (feature 3ab5b375): the quorum
gate's decision, the member list it reads, and that the service node it
amends renders as before.
-}
rollingTests :: TestTree
rollingTests =
    testGroup
        "rolling restart: a running member restarts only when the others keep a quorum (feature 3ab5b375)"
        [ testCase "the decision table" $ do
            assertEqual "not healthy: never held" RestartNotRunning (restartDecision False 3 0)
            assertEqual "three, both others healthy" (RestartKeepsQuorum 2 3 2) (restartDecision True 3 2)
            assertEqual "three, one other down: held" (RestartWouldLoseQuorum 1 3 2) (restartDecision True 3 1)
            assertEqual "four (a newcomer added, not started), two others healthy: held" (RestartWouldLoseQuorum 2 4 3) (restartDecision True 4 2)
            assertEqual "four, three others healthy" (RestartKeepsQuorum 3 4 3) (restartDecision True 4 3)
            assertEqual "five, one other down" (RestartKeepsQuorum 3 5 3) (restartDecision True 5 3)
            assertEqual "one member" (RestartSmallCluster 1) (restartDecision True 1 0)
            assertEqual "two, the other healthy" (RestartSmallCluster 2) (restartDecision True 2 1)
            assertEqual "two, the other down: held" (RestartWouldLoseQuorum 0 2 2) (restartDecision True 2 0)
        , testProperty "from three members up, an allowed restart of a healthy member leaves a quorum healthy" $
            forAll (choose (3, 9)) $ \n -> forAll (choose (0, n - 1)) $ \h ->
                let v = restartDecision True n h
                 in counterexample (show v) (restartAllowed v == (h >= n `div` 2 + 1))
        , testProperty "a member that is not healthy is never held" $
            forAll (choose (0, 9)) $ \n -> forAll (choose (0, 9)) $ \h -> restartAllowed (restartDecision False n h)
        , testProperty "a held restart says so with counts only" $
            forAll (choose (3, 9)) $ \n -> forAll (choose (0, 9)) $ \h ->
                h < n `div` 2 + 1 ==> "would lose it" `Text.isInfixOf` renderRestartVerdict (restartDecision True n h)
        , testCase "the member list's client URLs; an added, unstarted member has none" $
            assertEqual
                ""
                (Right [Peer ["https://10.0.0.1:2380"] ["https://10.0.0.1:2379"], Peer ["https://10.0.0.9:2380"] []])
                (parsePeers "{\"header\":{},\"members\":[{\"ID\":1,\"name\":\"a\",\"peerURLs\":[\"https://10.0.0.1:2380\"],\"clientURLs\":[\"https://10.0.0.1:2379\"]},{\"ID\":2,\"peerURLs\":[\"https://10.0.0.9:2380\"]}]}")
        , testCase "the amended service node renders as the unit's own (ref, help, notes): nothing restarts on upgrade" $ do
            let plain = Systemd.systemdServiceWatching [etcd_config_file cfg] silent ignoreTrack ignoreTrack (unitConfig cfg)
                rootOf o = [(a.extension.ref, a.extension.help, a.extension.notes) | a <- nodesOf o, a.shorthand == "systemd-service"]
                member = etcdMember silent ignoreTrack ignoreTrack ignoreTrack cfg
            assertEqual "" (rootOf plain) (rootOf member)
            assertEqual "one service node" 1 (length (rootOf member))
        ]
  where
    nodesOf :: Op -> [Act Extension]
    nodesOf = Map.elems . Dag.dagNodes . Dag.foldDag Dag.sameRepresentative . evalDeps

{- | The lock around a restart (feature 3ab5b375, the owner's answer on PR
453): its name, lease and argv, and what the lock's process does to the
restart, with @sh@ standing in for @etcdctl lock@.
-}
lockTests :: TestTree
lockTests =
    testGroup
        "the restart lock: one driver at a time per cluster, in a lease (feature 3ab5b375)"
        [ testCase "the lock is named after the cluster's token" $ do
            assertEqual "" "salmon/etcd-rolling-restart/tok" (restartLockName cfg)
            assertBool "another cluster, another lock" (restartLockName cfg /= restartLockName cfg{etcd_cluster_token = "other"})
        , testCase "etcdctl lock against every member's client URL, over the client TLS files, with the lease's TTL and no command timeout" $
            assertEqual
                ""
                [ "etcdctl"
                , "--endpoints=https://10.0.0.1:2379,https://10.0.0.2:2379,https://10.0.0.3:2379"
                , "--cacert=/pki/ca.crt"
                , "--cert=/pki/client.crt"
                , "--key=/pki/client.key"
                , "lock"
                , "--ttl=30"
                , "salmon/etcd-rolling-restart/tok"
                ]
                (argvOf (Binary.prepare etcdctl (restartLockCall cfg)))
        , testCase "the lease outlives a member's restart (about ten seconds), so the lock does not lapse under it" $
            assertBool "" (restartLockTtlSeconds >= 20)
        , testCase "held: the action runs once the process says it holds the lock, and the process is interrupted afterwards" $ do
            ran <- newIORef (0 :: Int)
            said <- newIORef []
            withLockProcess (\t -> modifyIORef' said (t :)) "n" 5 (proc "sh" ["-c", "echo /n/1234; exec sleep 60"]) (modifyIORef' ran (+ 1))
            assertEqual "ran once" 1 =<< readIORef ran
            assertBool "said it holds the lock" . any ("holding the lock n" `Text.isPrefixOf`) =<< readIORef said
        , testCase "held elsewhere: nothing runs, and RestartHeld says the lock is held" $ do
            ran <- newIORef (0 :: Int)
            r <- try (withLockProcess (const (pure ())) "n" 1 (proc "sh" ["-c", "exec sleep 60"]) (modifyIORef' ran (+ 1)))
            case r of
                Left (e :: SomeException) -> assertBool (displayException e) ("held by another driver" `isInfixOf` displayException e)
                Right () -> assertFailure "ran without the lock"
            assertEqual "nothing ran" 0 =<< readIORef ran
        , testCase "etcdctl failing: nothing runs, and RestartHeld carries its error" $ do
            ran <- newIORef (0 :: Int)
            r <- try (withLockProcess (const (pure ())) "n" 5 (proc "sh" ["-c", "echo 'context deadline exceeded' >&2; exit 1"]) (modifyIORef' ran (+ 1)))
            case r of
                Left (e :: SomeException) -> assertBool (displayException e) ("context deadline exceeded" `isInfixOf` displayException e)
                Right () -> assertFailure "ran without the lock"
            assertEqual "nothing ran" 0 =<< readIORef ran
        , testCase "an action that throws still releases the lock (the process is interrupted, the error comes through)" $ do
            r <- try (withLockProcess (const (pure ())) "n" 5 (proc "sh" ["-c", "echo /n/1; exec sleep 60"]) (ioError (userError "restart failed")))
            case r of
                Left (e :: SomeException) -> assertBool (displayException e) ("restart failed" `isInfixOf` displayException e)
                Right () -> assertFailure "no error"
        ]
  where
    argvOf p = case cmdspec p of
        RawCommand exe args -> exe : args
        ShellCommand line -> [line]
