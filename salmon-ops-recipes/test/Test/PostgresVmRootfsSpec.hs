{- | Layer 0 for "SreBox.PostgresVmRootfs" (@salmon-qemu-pg-rootfs-fixture@):
the flavours and the trees they serve, their packages, the graph's shape,
the port rewrite (examples and QuickCheck), and 'pinPostgresPort' run
against a scratch directory standing in for a tree. Building a real tree
needs debootstrap and is not done here (see the module notes for what was
run).
-}
module Test.PostgresVmRootfsSpec (tests) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_)
import Data.List (isInfixOf, isSuffixOf, nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.Exit (ExitCode (..))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.QuickCheck (Gen, chooseInt, elements, forAll, listOf, oneof)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..), Op, evalDeps)
import Data.Foldable (toList)
import qualified Salmon.Builtin.Nodes.Debian.Debootstrap as Debootstrap
import Salmon.Builtin.Nodes.Debian.Package (Package (..))
import qualified Salmon.Builtin.Nodes.User as User
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (mkRef)
import SreBox.PostgresVmRootfs
import qualified Test.PostgresVms as PostgresVms

tests :: TestTree
tests = testGroup "SreBox.PostgresVmRootfs (Layer 0)" [flavourTests, graphTests, portTests, pinTests]

flavourTests :: TestTree
flavourTests =
    testGroup
        "flavours"
        [ testCase "each flavour's word parses back to it; nothing else parses" $ do
            forM_ flavours $ \f -> assertEqual (flavourName f) (Just f) (parseFlavour (flavourName f))
            forM_ ["", "pg-primary", "Postgres", "postgres "] $ \w -> assertEqual w Nothing (parseFlavour w)
        , testCase "the trees served are the ones the specs look for, each by one flavour" $ do
            let served = concatMap servedTrees flavours
            assertEqual "no tree named twice" (nub served) served
            assertEqual
                "the names"
                (sort ["pg-primary", "pg-standby", "pg-template", "pg-backup", "pg-bouncer"])
                (sort served)
            -- the two the replication specs share
            assertBool "pg-primary" ("/pg-primary/root" `isSuffixOf` PostgresVms.primaryRootfs)
            assertBool "pg-standby" ("/pg-standby/root" `isSuffixOf` PostgresVms.standbyRootfs)
        , testCase "packages: a server and a client where a spec runs them, rsync for backups, no server on the bouncer" $ do
            let has f p = Package p `elem` guestPackages f
            forM_ flavours $ \f ->
                forM_ Debootstrap.vmEssentials $ \p ->
                    assertBool (flavourName f <> " has " <> show p) (p `elem` guestPackages f)
            forM_ [PostgresGuest, BackupGuest] $ \f ->
                forM_ ["postgresql", "postgresql-client", "sudo", "openssl"] $ \p ->
                    assertBool (flavourName f <> " has " <> Text.unpack p) (has f p)
            assertBool "pg-backup has rsync" (has BackupGuest "rsync")
            assertBool "postgres has no rsync (its tree is what it was)" (not (has PostgresGuest "rsync"))
            assertBool "pg-bouncer has pgbouncer" (has BouncerGuest "pgbouncer")
            assertBool "pg-bouncer has a client" (has BouncerGuest "postgresql-client")
            assertBool "pg-bouncer has no server" (not (has BouncerGuest "postgresql"))
        ]

graphTests :: TestTree
graphTests =
    testGroup
        "the graph"
        [ testCase "debootstrap, the 9p fix, the hostname, the default cluster and the port (servers only), etc/ssh; no conflict" $
            forM_ flavours $ \f -> do
                let dag = Dag.foldDag Dag.sameRepresentative (evalDeps (postgresVmRootfs f owner tree0))
                    deboot = mkRef "debootstrap" tree0
                    ninep = mkRef "debootstrap-9p-boot" tree0
                    port = mkRef "postgres-vm-port" tree0
                    cluster = mkRef "postgres-vm-default-cluster" tree0
                    named = mkRef "debootstrap-hostname" tree0
                    ssh = mkRef "chown" (tree0 </> "etc/ssh", "tester" :: Text.Text, "tester" :: Text.Text)
                    depsOf = Dag.dependenciesOf dag
                    name = flavourName f
                assertEqual (name <> ": conflicts") 0 (length dag.dagConflicts)
                forM_ [deboot, ninep, named, ssh] $ \r -> assertBool (name <> ": missing " <> show r) (Map.member r dag.dagNodes)
                assertBool (name <> ": the 9p fix waits for debootstrap") (deboot `elem` depsOf ninep)
                assertBool (name <> ": the hostname waits for the 9p fix") (ninep `elem` depsOf named)
                case f of
                    BouncerGuest -> do
                        assertBool "no port node on the bouncer" (not (Map.member port dag.dagNodes))
                        assertBool "no cluster node on the bouncer" (not (Map.member cluster dag.dagNodes))
                        assertBool "etc/ssh waits for the hostname" (named `elem` depsOf ssh)
                    _ -> do
                        assertBool (name <> ": the cluster waits for the hostname") (named `elem` depsOf cluster)
                        assertBool (name <> ": the port waits for the cluster") (cluster `elem` depsOf port)
                        assertBool (name <> ": etc/ssh waits for the port") (port `elem` depsOf ssh)
        , testCase "the port node's help and notes, pinned" $ do
            let xs = toList (pinPostgresPort tree0).node :: [Extension]
            assertEqual "help" ["sets port = 5432 in the clusters of the test tree " <> Text.pack tree0] [x.help | x <- xs]
            assertEqual "notes" [["the build shares the host's network, so the package's postinst may have picked another port"]] [x.notes | x <- xs]
        , testCase "the default cluster's script parses, binds nothing and runs pg_createcluster as debootstrap would" $ do
            let script = defaultClusterScript "/srv/it's here/root"
            (code, _, err) <- readProcessWithExitCode "bash" ["-n", "-c", script] ""
            assertEqual ("bash -n: " <> err) ExitSuccess code
            assertBool "quoted root" ("root='/srv/it'\\''s here/root'" `isInfixOf` script)
            assertBool "no mount of its own: the rootless build binds the devices" (not ("mount" `isInfixOf` script))
            assertBool "LANG=C, as debootstrap sets it" ("env -i PATH=/usr/sbin:/usr/bin:/sbin:/bin LANG=C pg_createcluster -u postgres \"$version\" main" `isInfixOf` script)
        , testCase "the default cluster's help and notes, pinned" $ do
            let xs = toList (defaultCluster tree0).node :: [Extension]
            assertEqual "help" ["makes the default cluster of the test tree " <> Text.pack tree0 <> " if the package did not"] [x.help | x <- xs]
            assertEqual "notes" [["the postinst makes the cluster; this repairs a tree whose postinst could not (no working /dev/null)"]] [x.notes | x <- xs]
        , testCase "each tree is named after its directory, else after its flavour" $ do
            assertEqual "pg-primary" "pg-primary" (treeHostname PostgresGuest tree0)
            assertEqual "pg-bouncer" "pg-bouncer" (treeHostname BouncerGuest "/srv/vms/pg-bouncer/root/")
            assertEqual "not BASE/NAME/root" "postgres" (treeHostname PostgresGuest "/srv/vms/pg-primary")
            assertEqual "not a host name" "pg-backup" (treeHostname BackupGuest "/srv/vms/Not_A_Name/root")
            forM_ (concatMap servedTrees flavours) $ \n ->
                assertEqual n (Text.pack n) (treeHostname PostgresGuest ("/srv" </> n </> "root"))
        , testCase "the default cluster's check: satisfied by a configuration, not without one" $
            withSystemTempDirectory "pg-vm-rootfs" $ \tree -> do
                let x = case toList (defaultCluster tree).node of
                        (e : _) -> e
                        [] -> error "no extension"
                before <- x.check
                assertBool "no cluster" (case before of Failure _ -> True; _ -> False)
                createDirectoryIfMissing True (tree </> "etc/postgresql/17/main")
                writeFile (tree </> "etc/postgresql/17/main/postgresql.conf") "port = 5433\n"
                after <- x.check
                assertBool "a cluster" (case after of Success -> True; _ -> False)
        ]
  where
    owner = User.Owner (User.User "tester") (User.Group "tester")

tree0 :: FilePath
tree0 = "/srv/vms/pg-primary/root"

portTests :: TestTree
portTests =
    testGroup
        "pinPortLines"
        [ testCase "the active line is rewritten; a commented one and port-like names are not" $ do
            let before =
                    [ "#port = 5432"
                    , "port = 5433\t\t\t\t# (change requires restart)"
                    , "max_connections = 100"
                    , "ssl_port = 1"
                    , "portal = 3"
                    ]
            assertEqual
                "lines"
                ["#port = 5432", "port = 5432", "max_connections = 100", "ssl_port = 1", "portal = 3"]
                (pinPortLines 5432 before)
            assertEqual "activePorts before" [5433] (activePorts (Text.unlines before))
        , testCase "no active line: one is appended" $
            assertEqual "lines" ["#port = 5433", "port = 5432"] (pinPortLines 5432 ["#port = 5433"])
        , testCase "spellings: leading blanks, no spaces around =" $
            assertEqual "ports" [7, 8, 9] (activePorts "port=7\n  port = 8\nport\t=9 # c\n#port=1\n")
        , testProperty "after pinning every active port is the pinned one, and every other line is untouched" $
            forAll genConf $ \ls ->
                let out = pinPortLines 5432 ls
                    others = filter (not . active) ls
                 in all (== 5432) (activePorts (Text.unlines out))
                        && not (null (activePorts (Text.unlines out)))
                        && filter (not . active) out == others
        , testProperty "pinning is idempotent" $
            forAll genConf $ \ls -> pinPortLines 5432 (pinPortLines 5432 ls) == pinPortLines 5432 ls
        ]
  where
    active l = not (null (activePorts l))
    genConf :: Gen [Text.Text]
    genConf = listOf genLine
    genLine =
        oneof
            [ (\n -> Text.pack ("port = " <> show n)) <$> chooseInt (1, 65535)
            , (\n -> Text.pack ("#port = " <> show n)) <$> chooseInt (1, 65535)
            , (\n -> Text.pack ("  port=" <> show n <> "  # x")) <$> chooseInt (1, 65535)
            , elements ["", "listen_addresses = '*'", "ssl_port = 1", "portal = 2", "# a comment", "shared_buffers = 128MB"]
            ]

pinTests :: TestTree
pinTests =
    testGroup
        "pinPostgresPort on a scratch tree"
        [ testCase "a cluster on 5433 is moved to 5432, the rest of its file kept; then satisfied" $
            withSystemTempDirectory "pg-vm-rootfs" $ \tree -> do
                let conf = tree </> "etc/postgresql/17/main/postgresql.conf"
                createDirectoryIfMissing True (tree </> "etc/postgresql/17/main")
                Text.writeFile conf "data_directory = '/var/lib/postgresql/17/main'\nport = 5433\t\t# (change requires restart)\n#port = 1\n"
                let node = pinPostgresPort tree
                before <- runCheck node
                assertBool ("a cluster on 5433 is not satisfied: " <> show before) (isFailure before)
                runUp node
                after <- runCheck node
                assertBool ("satisfied after up: " <> show after) (isSuccess after)
                body <- Text.readFile conf
                assertEqual "file" "data_directory = '/var/lib/postgresql/17/main'\nport = 5432\n#port = 1\n" body
        , testCase "a tree with no cluster: the check fails and up refuses, naming the tree" $
            withSystemTempDirectory "pg-vm-rootfs" $ \tree -> do
                let node = pinPostgresPort tree
                c <- runCheck node
                assertBool ("no cluster is not satisfied: " <> show c) (isFailure c)
                r <- try (runUp node) :: IO (Either SomeException ())
                case r of
                    Left e -> assertBool ("names the tree: " <> show e) (tree `isInfixOf` show e)
                    Right () -> assertBool "up should have refused" False
        ]
  where
    ext :: Op -> Extension
    ext node = case toList node.node of
        (x : _) -> x
        [] -> error "the port node carries no extension"
    runCheck :: Op -> IO CheckResult
    runCheck node = (ext node).check
    runUp :: Op -> IO ()
    runUp node = (ext node).up
    isFailure (Failure _) = True
    isFailure _ = False
    isSuccess Success = True
    isSuccess _ = False
