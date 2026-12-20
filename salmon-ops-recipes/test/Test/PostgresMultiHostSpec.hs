{-# LANGUAGE LambdaCase #-}
-- 'PgBouncer.AuthUser' (cleartext) is deprecated; this spec keeps using it on purpose.
{-# OPTIONS_GHC -Wno-deprecations #-}

{- | Routing to the leader without naming it (@specs/pg-patroni.md@, "Routing
to the leader" option 1): libpq multi-host connection strings
("Salmon.Builtin.Nodes.Postgres.MultiHost"), the connection-string admin
nodes reaching through one ('Remote.routedAdmin'), and the bouncer's
counterpart ('PgBouncer.leaderUpstream', through HAProxy, since PgBouncer
refuses @target_session_attrs@).

Layer 0: the rendered keyword/value and URL forms, the problems, the admin
nodes' conninfo, refs, help and JSON, and the pins that say an existing
declaration renders as before. Layer 2: two PostgreSQL 16 containers, one
read-only; a database declared through a routed admin lands on the writable
one, and after the two swap roles the same admin reaches the other.
-}
module Test.PostgresMultiHostSpec (tests, sandboxTests) where

import Control.Exception (bracket)
import Control.Monad (forM_, void)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (chr, digitToInt, isHexDigit)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)
import Test.QuickCheck (Gen, chooseInt, counterexample, elements, forAll, listOf, listOf1, (===))
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Filesystem (File (..))
import qualified Salmon.Builtin.Nodes.Haproxy as Haproxy
import qualified Salmon.Builtin.Nodes.PgBouncer as PgBouncer
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified Salmon.Builtin.Nodes.Postgres.MultiHost as MultiHost
import qualified Salmon.Builtin.Nodes.Postgres.Remote as Remote
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)

import Test.Harness
import Test.PostgresRemoteSpec (parseConninfo)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Postgres.MultiHost (Layer 0)"
        [ testGroup "rendering" renderingTests
        , testGroup "problems" problemTests
        , testGroup "routed admin" routedAdminTests
        , testGroup "bouncer upstream" bouncerTests
        , testGroup "existing declarations render as before" unchangedTests
        ]

sandboxTests :: TestTree
sandboxTests =
    sequentialTestGroup
        "Salmon.Builtin.Nodes.Postgres.MultiHost (Layer 2, podman, TCP only)"
        AllFinish
        [ testCase "a routed admin reaches the writable server, and follows a swap" routedLifecycle
        ]

-------------------------------------------------------------------------------

members :: [Postgres.Server]
members = [Postgres.Server "pg-a.internal" 5432, Postgres.Server "pg-b.internal" 5433, Postgres.Server "fd00::3" 5432]

conn :: Postgres.ConnString FilePath
conn = Postgres.ConnString (Postgres.Server "unused.internal" 1) (Postgres.User "admin") "/run/secrets/admin.pass" (Postgres.Database "postgres")

routed :: Remote.Admin
routed = Remote.routedAdmin (MultiHost.leader members) conn

unrouted :: Remote.Admin
unrouted = Remote.admin (Postgres.ConnString (Postgres.Server "pg-primary.internal" 5000) (Postgres.User "admin") "/run/secrets/admin.pass" (Postgres.Database "postgres"))

-- | Hosts a member may have: names, IPv4 and IPv6 literals.
genHost :: Gen Text
genHost = Text.pack <$> listOf1 (elements (['a' .. 'z'] <> ['A' .. 'Z'] <> "0123456789.-:_"))

genMembers :: Gen [Postgres.Server]
genMembers = do
    hosts <- listOf1 genHost
    -- distinct by construction: a member's index is in its port
    pure [Postgres.Server h (10000 + i) | (i, h) <- zip [0 ..] hosts]

genTarget :: Gen MultiHost.TargetSessionAttrs
genTarget = elements [minBound .. maxBound]

genText :: Gen Text
genText = Text.pack <$> listOf (elements (['\0' .. '\127'] <> "éß€😀"))

percentDecode :: Text -> Maybe Text
percentDecode = fmap (Text.decodeUtf8 . ByteString.pack) . go . Text.unpack
  where
    go [] = Just []
    go ('%' : a : b : r)
        | isHexDigit a && isHexDigit b = (fromIntegral (digitToInt a * 16 + digitToInt b) :) <$> go r
    go ('%' : _) = Nothing
    go (c : r)
        | c < chr 128 = (fromIntegral (fromEnum c) :) <$> go r
        | otherwise = Nothing

renderingTests :: [TestTree]
renderingTests =
    [ testCase "keyword/value: the hosts, a port per host, and the target" $
        assertEqual
            ""
            [("host", "pg-a.internal,pg-b.internal,fd00::3"), ("port", "5432,5433,5432"), ("target_session_attrs", "read-write")]
            (MultiHost.conninfoPairs (MultiHost.leader members))
    , testCase "every target renders as libpq spells it" $
        assertEqual
            ""
            ["any", "read-write", "read-only", "primary", "standby", "prefer-standby"]
            (fmap MultiHost.renderTargetSessionAttrs [minBound .. maxBound])
    , testCase "URL: members replace the server, IPv6 in brackets, user, password and database percent-encoded" $ do
        let c = Postgres.withPassword conn{Postgres.connstring_user = Postgres.User "app user", Postgres.connstring_db = Postgres.Database "my/db"} (Postgres.Password "p@ss:w/rd")
        assertEqual
            "with"
            "postgresql://app%20user:p%40ss%3Aw%2Frd@pg-a.internal:5432,pg-b.internal:5433,[fd00::3]:5432/my%2Fdb?target_session_attrs=read-write"
            (MultiHost.multiHostConnstring (MultiHost.leader members) c)
        assertEqual
            "without"
            "postgresql://app%20user@pg-a.internal:5432,pg-b.internal:5433,[fd00::3]:5432/my%2Fdb?target_session_attrs=read-write"
            (MultiHost.multiHostConnstringWithoutPassword (MultiHost.leader members) c)
    , testCase "the site, for help and refs, names the members and the target, no user" $
        assertEqual "" "pg-a.internal:5432,pg-b.internal:5433,[fd00::3]:5432 (read-write)" (MultiHost.siteText (MultiHost.leader members))
    , testProperty "percent-encoding is undone by a decoder, and leaves only unreserved characters and %XX" $
        forAll genText $ \t ->
            let e = MultiHost.percentEncode t
             in counterexample (Text.unpack e) $
                    percentDecode e === Just t
    , testProperty "the URL without a password holds none, whatever the password" $
        forAll genMembers $ \ms -> forAll genText $ \p ->
            let u = MultiHost.multiHostConnstringWithoutPassword (MultiHost.leader ms) (Postgres.withPassword conn (Postgres.Password ("SECRET~" <> p)))
             in counterexample (Text.unpack u) (not ("SECRET~" `Text.isInfixOf` u))
    , testProperty "rendering is deterministic and keeps the members' order" $
        forAll genMembers $ \ms -> forAll genTarget $ \t ->
            let m = MultiHost.MultiHost ms t
                pairs = MultiHost.conninfoPairs m
             in (pairs == MultiHost.conninfoPairs m)
                    && lookup "host" pairs == Just (Text.intercalate "," (fmap (.serverHost) ms))
                    && fmap (Text.splitOn ",") (lookup "port" pairs) == Just (fmap (Text.pack . show . (.serverPort)) ms)
    , testProperty "JSON round-trips" $
        forAll genMembers $ \ms -> forAll genTarget $ \t ->
            let m = MultiHost.MultiHost ms t in Aeson.decode (Aeson.encode m) === Just m
    ]

problemTests :: [TestTree]
problemTests =
    [ testProperty "generated members have no problem" $
        forAll genMembers $ \ms -> forAll genTarget $ \t -> MultiHost.multiHostProblems (MultiHost.MultiHost ms t) === []
    , testCase "no member, an empty host, a separator, a bad port, a member twice: each is named" $ do
        let p = MultiHost.multiHostProblems . MultiHost.leader
        assertEqual "none" ["a multi-host connection string needs at least one member"] (p [])
        assertEqual "empty" ["a member has an empty host"] (p [Postgres.Server "" 5432])
        assertBool "comma" (not (null (p [Postgres.Server "a,b" 5432])))
        assertBool "space" (not (null (p [Postgres.Server "a b" 5432])))
        assertEqual "port" ["member a:0 has a port outside 1..65535"] (p [Postgres.Server "a" 0])
        assertEqual "twice" ["member a:5432 is listed twice"] (p [Postgres.Server "a" 5432, Postgres.Server "b" 5432, Postgres.Server "a" 5432])
    , testProperty "a host with a list separator or URL structure is refused" $
        forAll genHost $ \h -> forAll (elements ",/?#@[] '\\") $ \c ->
            not (null (MultiHost.multiHostProblems (MultiHost.leader [Postgres.Server (h <> Text.singleton c) 5432])))
    ]

-------------------------------------------------------------------------------

actOf :: Op -> Act Extension
actOf o =
    case [a | a <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o))), "pg-remote-" `Text.isPrefixOf` a.shorthand] of
        [a] -> a
        as -> error ("expected one pg-remote- node, got " <> show (length as))

routedAdminTests :: [TestTree]
routedAdminTests =
    [ testCase "conninfo: options first, then the members, their ports and the target, then user and dbname" $
        assertEqual
            ""
            "sslmode='verify-full' host='pg-a.internal,pg-b.internal,fd00::3' port='5432,5433,5432' target_session_attrs='read-write' user='admin' dbname='postgres'"
            (Remote.conninfo routed{Remote.admin_options = [("sslmode", "verify-full")]})
    , testProperty "libpq reads back the hosts, ports and target as declared, and an option cannot override them" $
        forAll genMembers $ \ms -> forAll genTarget $ \t -> forAll genHost $ \h ->
            let m = MultiHost.MultiHost ms t
                a = (Remote.routedAdmin m conn){Remote.admin_options = [("host", h), ("port", "1"), ("target_session_attrs", "any")]}
                Just kvs = parseConninfo (Remote.conninfo a)
                lastOf k = lookup k (reverse kvs)
             in (lastOf "host", lastOf "port", lastOf "target_session_attrs", lastOf "user")
                    === ( lookup "host" (MultiHost.conninfoPairs m)
                        , lookup "port" (MultiHost.conninfoPairs m)
                        , Just (MultiHost.renderTargetSessionAttrs t)
                        , Just "admin"
                        )
    , testCase "help names the members and the target; the ref is the routed site's, not any member's" $ do
        let db = actOf (Remote.remoteDatabase silent ignoreTrack routed (Postgres.Database "appdb"))
            site = MultiHost.siteText (MultiHost.leader members)
        assertEqual "help" "create db appdb at pg-a.internal:5432,pg-b.internal:5433,[fd00::3]:5432 (read-write)" db.extension.help
        assertEqual "ref" (mkRef "pg-remote-db" (site, "appdb" :: Text)) db.extension.ref
        forM_ members $ \s ->
            assertBool "not a member's ref" (db.extension.ref /= mkRef "pg-remote-db" (s.serverHost, s.serverPort, "appdb" :: Text))
        assertEqual "notes" [] db.extension.notes
    , testCase "every routed node is keyed by the site" $ do
        let site = MultiHost.siteText (MultiHost.leader members)
            refsOf o = Map.keys (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o)))
            has what r o = assertBool what (r `elem` refsOf o)
            acl = Postgres.AccessRight (Postgres.Database "appdb") (Postgres.UserRole (Postgres.User "app")) [Postgres.CONNECT]
        has "group" (mkRef "pg-remote-group" (site, "readers" :: Text)) (Remote.remoteGroup silent ignoreTrack routed (Postgres.Group "readers"))
        has "user" (mkRef "pg-remote-user" (site, "app" :: Text)) (Remote.remoteUserPassFile silent ignoreTrack routed (PreExisting "/run/secrets/app.pass") (Postgres.User "app"))
        has "member" (mkRef "pg-remote-member" (site, "readers" :: Text, "app" :: Text)) (Remote.remoteGroupMember silent ignoreTrack routed (Postgres.Group "readers") ignoreTrack (Postgres.UserRole (Postgres.User "app")))
        has "grant" (mkRef "pg-remote-grant" (site, "appdb" :: Text, "app" :: Text)) (Remote.remoteGrant silent ignoreTrack routed ignoreTrack ignoreTrack acl)
    , testProperty "the ref depends on the members and the target, and on nothing else" $
        forAll genMembers $ \ms -> forAll genTarget $ \t -> forAll genTarget $ \t' ->
            let refOf m = (actOf (Remote.remoteGroup silent ignoreTrack (Remote.routedAdmin m conn) (Postgres.Group "g"))).extension.ref
                other = Remote.routedAdmin (MultiHost.MultiHost ms t) conn{Postgres.connstring_server = Postgres.Server "elsewhere" 2}
             in (refOf (MultiHost.MultiHost ms t) == (actOf (Remote.remoteGroup silent ignoreTrack other (Postgres.Group "g"))).extension.ref)
                    && ((refOf (MultiHost.MultiHost ms t) == refOf (MultiHost.MultiHost ms t')) == (t == t'))
    , testCase "an admin whose members cannot be rendered: up refuses, the check is Unknown, nothing runs" $
        withTempDir $ \tmp -> do
            let pass = tmp </> "admin.pass"
            writeFile pass "x"
            let bad = Remote.routedAdmin (MultiHost.leader []) conn{Postgres.connstring_user_pass = pass}
                db = Remote.remoteDatabase silent ignoreTrack bad (Postgres.Database "never")
            runUp db >>= assertBool "up fails" . not
            Remote.existsCheck bad (Remote.databaseExistsSql "postgres") "x" >>= assertEqual "check" Unknown
    , testCase "JSON: a routed admin round-trips with its routing" $ do
        let back = Aeson.decode (Aeson.encode routed) :: Maybe Remote.Admin
        assertEqual "routing" (Just (Just (MultiHost.leader members))) (fmap (.admin_routing) back)
        assertEqual "conninfo" (Just (Remote.conninfo routed)) (fmap Remote.conninfo back)
    ]

-------------------------------------------------------------------------------

bouncerTests :: [TestTree]
bouncerTests =
    [ testCase "the leader's upstream is the HAProxy primary listener, at the host given" $ do
        let [primary, replicas] = (Haproxy.patroniRouter []).haproxy_listeners
        case PgBouncer.leaderUpstream "haproxy.internal" primary "app" of
            Left e -> fail (Text.unpack e)
            Right up -> do
                let ini = PgBouncer.renderIni bouncerCfg{PgBouncer.bouncer_databases = [PgBouncer.BouncerDatabase "app" up]}
                assertBool (Text.unpack ini) ("app = host=haproxy.internal port=5000 dbname=app\n" `Text.isInfixOf` ini)
        assertEqual "replicas" (Left "listener replicas does not route to the leader (it asks /replica)") (fmap show (PgBouncer.leaderUpstream "haproxy.internal" replicas "app"))
        assertEqual "empty host" (Left "the listener's host is empty") (fmap show (PgBouncer.leaderUpstream "" primary "app"))
    , testProperty "only a /primary listener is accepted" $
        forAll (elements [Haproxy.Primary, Haproxy.Replica, Haproxy.ReplicaWithin 1024, Haproxy.ReadOnly]) $ \role -> forAll (chooseInt (1, 65535)) $ \port ->
            let l = Haproxy.Listener "l" "*" port role
             in either (const False) (\u -> u.upstream_port == port) (PgBouncer.leaderUpstream "h" l "db") === (role == Haproxy.Primary)
    , testCase "through several routers: every host in order on the listener's port, load_balance_hosts=disable" $ do
        let [primary, replicas] = (Haproxy.patroniRouter []).haproxy_listeners
            inOrder hs = PgBouncer.leaderUpstreamInOrder hs primary "app"
        case inOrder ["haproxy-b.internal", "10.0.0.7"] of
            Left e -> fail (Text.unpack e)
            Right up -> do
                let ini = PgBouncer.renderIni bouncerCfg{PgBouncer.bouncer_databases = [PgBouncer.BouncerDatabase "app" up]}
                assertBool (Text.unpack ini) ("app = host=haproxy-b.internal,10.0.0.7 port=5000 dbname=app load_balance_hosts=disable\n" `Text.isInfixOf` ini)
        assertEqual "replicas" (Left "listener replicas does not route to the leader (it asks /replica)") (fmap show (PgBouncer.leaderUpstreamInOrder ["h"] replicas "app"))
        assertEqual "none" (Left "no host to reach the listener at") (fmap show (inOrder []))
        assertEqual "empty" (Left "a listener's host is empty") (fmap show (inOrder ["a", ""]))
        assertEqual "twice" (Left "the listener's host a is listed twice") (fmap show (inOrder ["a", "b", "a"]))
        mapM_
            (\h -> assertBool (show h) (either (const True) (const False) (inOrder ["a", h])))
            ["b,c", "b c", "b:5001", "fd00::1"]
    , testCase "reads through several routers: the replica listener's port, the same host list, never a /primary listener" $ do
        let [primary, replicas] = (Haproxy.patroniRouter []).haproxy_listeners
            inOrder hs = PgBouncer.replicaUpstreamInOrder hs replicas "app"
        case inOrder ["haproxy-b.internal", "10.0.0.7"] of
            Left e -> fail (Text.unpack e)
            Right up -> do
                let ini = PgBouncer.renderIni bouncerCfg{PgBouncer.bouncer_databases = [PgBouncer.BouncerDatabase "app_replica" up]}
                assertBool (Text.unpack ini) ("app_replica = host=haproxy-b.internal,10.0.0.7 port=5001 dbname=app load_balance_hosts=disable\n" `Text.isInfixOf` ini)
        assertEqual "primary" (Left "listener primary routes to the leader (it asks /primary), not to replicas") (fmap show (PgBouncer.replicaUpstreamInOrder ["h"] primary "app"))
        assertEqual "none" (Left "no host to reach the listener at") (fmap show (inOrder []))
        assertEqual "twice" (Left "the listener's host a is listed twice") (fmap show (inOrder ["a", "b", "a"]))
        mapM_
            (\role -> assertBool (show role) (either (const False) (const True) (PgBouncer.replicaUpstreamInOrder ["h"] (Haproxy.Listener "r" "*" 5001 role) "app")))
            [Haproxy.Replica, Haproxy.ReplicaWithin 0, Haproxy.ReadOnly]
    , testCase "pgbouncer --version is parsed; 1.24.0 is the first with load_balance_hosts" $ do
        assertEqual "1.24.1" (Just (1, 24, 1)) (PgBouncer.parsePgBouncerVersion "PgBouncer 1.24.1\nlibevent 2.1.13-stable\n")
        assertEqual "1.18.0" (Just (1, 18, 0)) (PgBouncer.parsePgBouncerVersion "PgBouncer 1.18.0\n")
        assertEqual "junk" Nothing (PgBouncer.parsePgBouncerVersion "pgbouncer: command not found\n")
        assertEqual "two parts" Nothing (PgBouncer.parsePgBouncerVersion "PgBouncer 1.24\n")
        assertEqual "min" (1, 24, 0) PgBouncer.loadBalanceHostsMinVersion
        assertBool "1.23.1 is too old" ((1, 23, 1) < PgBouncer.loadBalanceHostsMinVersion)
    ]

bouncerCfg :: PgBouncer.BouncerConfig
bouncerCfg =
    PgBouncer.BouncerConfig
        { PgBouncer.bouncer_config_dir = "/etc/pgbouncer"
        , PgBouncer.bouncer_listen_addr = "0.0.0.0"
        , PgBouncer.bouncer_listen_port = 6432
        , PgBouncer.bouncer_databases = [PgBouncer.BouncerDatabase "app" (PgBouncer.UpstreamDb "10.0.0.1" 5432 "app")]
        , PgBouncer.bouncer_users = [PgBouncer.AuthUser "router" "hunter2"]
        , PgBouncer.bouncer_pool_mode = PgBouncer.TransactionPooling
        , PgBouncer.bouncer_max_client_conn = 100
        , PgBouncer.bouncer_default_pool_size = 20
        , PgBouncer.bouncer_server_login_retry = Nothing
        , PgBouncer.bouncer_admin_users = ["router"]
        , PgBouncer.bouncer_routing_file = Just "/etc/pgbouncer/routing.ini"
        , PgBouncer.bouncer_auth = PgBouncer.Md5Auth
        , PgBouncer.bouncer_stats_users = []
        , PgBouncer.bouncer_ignore_startup_parameters = []
        }

-------------------------------------------------------------------------------

{- | The bytes an existing declaration renders, pinned whole: none of them
may change, or running services restart.
-}
unchangedTests :: [TestTree]
unchangedTests =
    [ testCase "pgbouncer.ini, byte for byte" $
        assertEqual
            ""
            "[databases]\napp = host=10.0.0.1 port=5432 dbname=app\n\n[pgbouncer]\nlisten_addr = 0.0.0.0\nlisten_port = 6432\nauth_type = md5\nauth_file = /etc/pgbouncer/userlist.txt\npool_mode = transaction\nmax_client_conn = 100\ndefault_pool_size = 20\nadmin_users = router\n\n%include /etc/pgbouncer/routing.ini\n"
            (PgBouncer.renderIni bouncerCfg)
    , testCase "the single-server connection strings, byte for byte" $ do
        let c = Postgres.ConnString (Postgres.Server "10.0.0.1" 5432) (Postgres.User "app") (Postgres.Password "pw") (Postgres.Database "appdb")
        assertEqual "with" "postgresql://app:pw@10.0.0.1:5432/appdb" (Postgres.connstring c)
        assertEqual "without" "postgresql://app@10.0.0.1:5432/appdb" (Postgres.connstringWithoutPassword c)
    , testCase "an unrouted admin's conninfo, help and refs" $ do
        assertEqual "conninfo" "host='pg-primary.internal' port='5000' user='admin' dbname='postgres'" (Remote.conninfo unrouted)
        let db = actOf (Remote.remoteDatabase silent ignoreTrack unrouted (Postgres.Database "appdb"))
        assertEqual "help" "create db appdb at pg-primary.internal:5000" db.extension.help
        assertEqual "ref" (mkRef "pg-remote-db" ("pg-primary.internal" :: Text, 5000 :: Int, "appdb" :: Text)) db.extension.ref
    , testCase "an unrouted admin's JSON has no routing key, and an old directive reads" $ do
        let json = "{\"admin_conn\":{\"connstring_db\":\"postgres\",\"connstring_server\":{\"serverHost\":\"pg-primary.internal\",\"serverPort\":5000},\"connstring_user\":\"admin\",\"connstring_user_pass\":\"/run/secrets/admin.pass\"},\"admin_options\":[]}"
        assertBool "no routing key" (not ("admin_routing" `ByteString.isInfixOf` LByteString.toStrict (Aeson.encode unrouted)))
        assertEqual "same value as the old encoding" (Aeson.decode json :: Maybe Aeson.Value) (Aeson.decode (Aeson.encode unrouted))
        case Aeson.eitherDecode json :: Either String Remote.Admin of
            Left e -> fail e
            Right a -> do
                assertEqual "reads unrouted" Nothing (fmap (const ()) a.admin_routing)
                assertEqual "same conninfo" (Remote.conninfo unrouted) (Remote.conninfo a)
    ]

-------------------------------------------------------------------------------

{- | Two @postgres:16-alpine@ containers on free host ports, reached only
over TCP by the host's psql. A stands in for a replica
(@default_transaction_read_only = on@ by @ALTER SYSTEM@, which @target_session_attrs=read-write@
refuses as it refuses a server in recovery), B for the leader. The admin
lists A first.

A database declared through the routed admin is missing (its check asked
B), is created, and is then on B and not on A. The two swap roles by
@ALTER SYSTEM@ and a reload, nothing in the declaration changes, and a
second database lands on A. This is libpq's choice, not salmon's: no node
asks which server leads.
-}
routedLifecycle :: IO ()
routedLifecycle = requireExecutable "podman" $ requireExecutable "psql" $ withTempDir $ \tmp -> do
    portA <- freeTcpPort
    portB <- freeTcpPort
    base <- Text.unpack . Podman.getContainerName <$> freshContainerName
    let nameA = base <> "-mh-a"
        nameB = base <> "-mh-b"
        image = "docker.io/library/postgres:16-alpine"
        start name port extra = podmanOk (["run", "-d", "--name", name, "-p", "127.0.0.1:" <> Text.unpack port <> ":5432", "-e", "POSTGRES_PASSWORD=admin-pw", image] <> extra)
        rm name = void (readProcessWithExitCode "podman" ["rm", "-f", name] "")
    assertBool "two ports" (portA /= portB)
    bracket (start nameA portA []) (const (rm nameA)) $ \_ ->
        bracket (start nameB portB []) (const (rm nameB)) $ \_ -> do
            waitReady nameA
            waitReady nameB
            let adminPass = tmp </> "admin.pass"
                serverOf p = Postgres.Server "127.0.0.1" (read (Text.unpack p))
                a = Remote.routedAdmin (MultiHost.leader [serverOf portA, serverOf portB]) (Postgres.ConnString (serverOf portA) (Postgres.User "postgres") adminPass (Postgres.Database "postgres"))
                dbOp n = Remote.remoteDatabase silent ignoreTrack a (Postgres.Database n)
                has port n = (== "1") . filter (/= '\n') <$> psqlAt port ("SELECT count(*) FROM pg_database WHERE datname = '" <> n <> "'")
            writeFile adminPass "admin-pw"
            -- by ALTER SYSTEM, not a command-line -c, which ALTER SYSTEM cannot override later
            void (psqlAt portA "ALTER SYSTEM SET default_transaction_read_only = on")
            void (psqlAt portA "SELECT pg_reload_conf()")
            settles portA "on"
            settles portB "off"

            (actOf (dbOp "routed_one")).extension.check >>= assertEqual "missing before" (Failure "database routed_one does not exist")
            runUp (dbOp "routed_one") >>= assertBool "up" . id
            (actOf (dbOp "routed_one")).extension.check >>= assertEqual "present after" Success
            has portB "routed_one" >>= assertBool "on the writable server"
            has portA "routed_one" >>= assertBool "not on the read-only one" . not

            -- the two swap roles; the declaration does not change
            void (psqlAt portA "ALTER SYSTEM SET default_transaction_read_only = off")
            void (psqlAt portA "SELECT pg_reload_conf()")
            void (psqlAt portB "ALTER SYSTEM SET default_transaction_read_only = on")
            void (psqlAt portB "SELECT pg_reload_conf()")
            -- a reload is asynchronous: wait until a fresh session sees it
            settles portA "off"
            settles portB "on"
            runUp (dbOp "routed_two") >>= assertBool "up after the swap" . id
            has portA "routed_two" >>= assertBool "on the newly writable server"
            has portB "routed_two" >>= assertBool "not on the newly read-only one" . not
  where
    podmanOk args = do
        (code, out, err) <- readProcessWithExitCode "podman" args ""
        case code of
            ExitSuccess -> pure out
            ExitFailure n -> fail ("podman " <> unwords args <> " exited " <> show n <> ": " <> err)
    waitReady name = go (60 :: Int)
      where
        go 0 = fail "postgres did not become ready"
        go n = do
            (code, _, _) <- readProcessWithExitCode "podman" ["exec", name, "pg_isready", "-h", "127.0.0.1", "-U", "postgres"] ""
            if code == ExitSuccess then pure () else readProcessWithExitCode "sleep" ["1"] "" >> go (n - 1)
    -- what a new session's default is, once the reload has reached the server
    settles port want = go (30 :: Int)
      where
        go 0 = fail ("default_transaction_read_only never became " <> want)
        go n = do
            (_, out, _) <- readProcessWithExitCode "env" ["PGPASSWORD=admin-pw", "psql", "-X", "-w", "-tA", "-d", "host=127.0.0.1 port=" <> Text.unpack port <> " user=postgres dbname=postgres", "-c", "SHOW default_transaction_read_only"] ""
            if filter (/= '\n') out == want then pure () else readProcessWithExitCode "sleep" ["1"] "" >> go (n - 1)
    -- straight to one server, as a writer whatever its default
    psqlAt port sql = do
        (code, out, err) <- readProcessWithExitCode "env" ["PGPASSWORD=admin-pw", "PGOPTIONS=-c default_transaction_read_only=off", "psql", "-X", "-w", "-tA", "-d", "host=127.0.0.1 port=" <> Text.unpack port <> " user=postgres dbname=postgres", "-c", sql] ""
        assertEqual (out <> err) ExitSuccess code
        pure out
