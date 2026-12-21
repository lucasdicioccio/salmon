{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "SreBox.AppInstance": one application instance
wired to one bouncer of a "SreBox.PostgresPair".

The declaration is checked as data ('instanceProblems', 'configOnPair'), the
unit and the connection string as rendered text, both graphs (the push from
the commanding machine and what the target evaluates) as folded DAGs, and
the one node whose mistakes are quiet -- the connection string, which holds
the password -- is /run/, against a temporary directory: written @0600@,
checked, noticed when the password rotates, and never in public text.

Nothing here reaches a machine: no rsync, no ssh, no systemd.
-}
module Test.AppInstanceSpec (tests) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (accessModes, fileMode, getFileStatus, intersectFileModes)
import qualified System.Posix.Files as Posix
import Test.QuickCheck (Gen, choose, counterexample, elements, forAll, listOf, listOf1, oneof, (.&&.), (===), (==>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Test.Harness (runDown, runUp)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension, Op, check, dynamics, evalDeps, help, nodeps, notes, op, ref)
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)

import qualified SreBox.AppInstance as App
import qualified SreBox.PostgresPair as Pair

tests :: TestTree
tests =
    testGroup
        "SreBox.AppInstance"
        [ testGroup "the declaration" declarationTests
        , testGroup "what is rendered" renderTests
        , testGroup "the graphs" graphTests
        , testGroup "the connection string, run" connstringTests
        , testGroup "a read-only connection string" replicaTests
        , testGroup "properties" propertyTests
        ]

-------------------------------------------------------------------------------

declarationTests :: [TestTree]
declarationTests =
    [ testCase "the example is fine" $
        assertEqual "" [] (App.instanceProblems pair instance0)
    , testCase "it resolves to the bouncer's host, client port and alias" $
        case App.configOnPair pair instance0 of
            Left problems -> assertFailure (show problems)
            Right cfg -> do
                assertEqual "" "postgresql://tool_a@10.0.0.3:6433/app" (App.publicConnstring cfg.app_cfg_connection)
                assertEqual "" "/run/secrets/tool.pgpass" cfg.app_cfg_connection.connstring_user_pass
                assertEqual "" (Self.Remote "admin" "10.0.1.10") cfg.app_cfg_remote
    , testCase "the bouncer host as clients see it, and another routed database" $
        case App.configOnPair pair instance0{App.app_bouncer_host = Just "bouncer.internal", App.app_database = Just "reports"} of
            Left problems -> assertFailure (show problems)
            Right cfg -> assertEqual "" "postgresql://tool_a@bouncer.internal:6433/reports" (App.publicConnstring cfg.app_cfg_connection)
    , testCase "an unknown bouncer is named, with the ones there are" $ do
        let problems = App.instanceProblems pair instance0{App.app_bouncer = "nope"}
        assertBool (show problems) (any ("has no bouncer named \"nope\" (it has: bouncer-1)" `Text.isInfixOf`) problems)
        assertBool "" (isLeft (App.configOnPair pair instance0{App.app_bouncer = "nope"}))
    , testCase "a database the bouncer does not route is refused" $ do
        let problems = App.instanceProblems pair instance0{App.app_database = Just "other"}
        assertBool (show problems) (any ("does not route \"other\"" `Text.isInfixOf`) problems)
    , testCase "every refusal is reported, not the first" $ do
        let bad =
                instance0
                    { App.app_name = "tool a"
                    , App.app_ssh_user = "Admin"
                    , App.app_role = "replicator"
                    , App.app_passfile = "relative.pgpass"
                    , App.app_args = ["--x\n--y", ""]
                    }
            problems = App.instanceProblems pair bad
        -- name, user, role is the pair's own, passfile, a line break, an empty argument
        assertEqual (show problems) 6 (length problems)
    , testCase "a role that is not an identifier is refused" $
        assertBool "" (not (null (App.instanceProblems pair instance0{App.app_role = "tool'; DROP"})))
    , testCase "a directive the target is handed is checked again there" $ do
        assertEqual "" [] (App.setupProblems setup0)
        let bad = setup0{App.app_setup_connection = (App.app_setup_connection setup0){Postgres.connstring_user_pass = "x"}}
        assertBool "" (not (null (App.setupProblems bad)))
    ]

renderTests :: [TestTree]
renderTests =
    [ testCase "the unit runs the binary with its arguments and the connection string's path" $ do
        let unit = Systemd.render_config (App.unitConfig App.defaultFilePaths setup0)
        assertBool (Text.unpack unit) ("ExecStart=/opt/rundir/app-instance/internaltool.a.0/bin/app --port 8080 --db-uri-file /opt/rundir/app-instance/internaltool.a.0/connstring" `Text.isInfixOf` unit)
        assertBool (Text.unpack unit) ("WorkingDirectory=/opt/rundir/app-instance/internaltool.a.0" `Text.isInfixOf` unit)
        assertBool (Text.unpack unit) ("Description=App instance from Salmon (internaltool.a.0)" `Text.isInfixOf` unit)
        assertEqual "" "salmon-app-internaltool.a.0.service" (App.unitTarget "internaltool.a.0")
    , testCase "the unit pinned" $
        assertEqual
            ""
            ( Text.unlines
                [ "[Unit]"
                , "Description=App instance from Salmon (internaltool.a.0)"
                , "After=network-online.target"
                , ""
                , ""
                , "[Service]"
                , "Type=simple"
                , "User=root"
                , "Group=root"
                , "UMask=077"
                , "ExecStart=/opt/rundir/app-instance/internaltool.a.0/bin/app --port 8080 --db-uri-file /opt/rundir/app-instance/internaltool.a.0/connstring"
                , "Restart=on-failure"
                , "KillMode=process"
                , "WorkingDirectory=/opt/rundir/app-instance/internaltool.a.0"
                , ""
                , ""
                , "[Install]"
                , "WantedBy=multi-user.target"
                , ""
                ]
            )
            (Systemd.render_config (App.unitConfig App.defaultFilePaths setup0))
    , testCase "a flag ending in '=' is glued to the path, an empty one is the path alone" $ do
        assertEqual "" ["--db=/p"] (App.connstringFlagArgs "--db=" "/p")
        assertEqual "" ["--db", "/p"] (App.connstringFlagArgs "--db" "/p")
        assertEqual "" ["/p"] (App.connstringFlagArgs "" "/p")
    , testCase "a '$' in an argument reaches the program as written" $ do
        let unit = Systemd.render_config (App.unitConfig App.defaultFilePaths setup0{App.app_setup_args = ["--greeting", "$HOME"]})
        assertBool (Text.unpack unit) ("--greeting \"$$HOME\"" `Text.isInfixOf` unit)
    , testCase "the password is percent-encoded, an IPv6 host bracketed" $ do
        assertEqual "" "postgresql://tool_a:p%40ss%3Aw%2Fd@10.0.0.3:6433/app" (App.renderConnstring connection0 "p@ss:w/d")
        let v6 = connection0{Postgres.connstring_server = Postgres.Server "fd00::3" 6433}
        assertEqual "" "postgresql://tool_a@[fd00::3]:6433/app" (App.publicConnstring v6)
    , testCase "a .pgpass line's password, escapes undone" $ do
        assertEqual "" (Just "s3cret") (App.pgpassPassword "*:*:*:tool_a:s3cret\n")
        assertEqual "" (Just "a:b\\c") (App.pgpassPassword "*:*:*:tool_a:a\\:b\\\\c\nnext:line:is:ignored:x\n")
        assertEqual "" (Just "x:y") (App.pgpassPassword "h:1:d:u:x:y")
        assertEqual "" Nothing (App.pgpassPassword "h:1:d:u:")
        assertEqual "" Nothing (App.pgpassPassword "just-a-password")
        assertEqual "" Nothing (App.pgpassPassword "")
    ]

-------------------------------------------------------------------------------

graphTests :: [TestTree]
graphTests =
    [ testCase "the binary is pushed before the remote call, and the pair before both" $ do
        let deps = Dag.dependenciesOf pushDag
        assertBool "grouping node" (refOf "app-instance" "internaltool.a.0" `elem` Dag.dagOrder pushDag)
        -- the remote call is the one node standing on the pair stand-in
        case Dag.dependantsOf pushDag pairRef of
            [call] -> do
                assertBool (show (deps call)) (uploadRef `elem` deps call)
                assertBool (show call) (call `elem` deps (refOf "app-instance" "internaltool.a.0"))
            others -> assertFailure ("expected one node on the pair, got " <> show others)
    , testCase "no conflict in the push" $
        assertEqual "" 0 (length (Dag.dagConflicts pushDag))
    , testCase "a declaration with problems is a node that says them" $ do
        let o = App.appInstanceOnPair silent Ssh.preExistingRemoteMachine (Track (const pairStandIn)) (Self.SelfPath "/bin/salmon") id (App.uploadBinary silent "/build/internaltool") [] pair instance0{App.app_bouncer = "nope"}
            dag = foldOf o
            ext = extOf dag (refOf "app-instance" "internaltool.a.0")
        assertBool (show ext.notes) (any ("no bouncer named" `Text.isInfixOf`) ext.notes)
        ok <- runUp o
        assertBool "up refuses" (not ok)
    , testCase "the target: unit after the binary and the connection string" $ do
        let deps = Dag.dependenciesOf targetDag
            unitFile = mkRef "file-contents" ("/etc/systemd/system/salmon-app-internaltool.a.0.service" :: FilePath)
            setupNode = refOf "app-instance-systemd" "internaltool.a.0"
            cs = mkRef "app-instance-connstring" ("/opt/rundir/app-instance/internaltool.a.0/connstring" :: FilePath)
        assertBool (show (deps setupNode)) (cs `elem` deps setupNode)
        assertBool (show (Dag.dagOrder targetDag)) (refOf "systemd-unit" "salmon-app-internaltool.a.0.service" `elem` Dag.dagOrder targetDag)
        -- the fresh variant: the unit file stands on the files it watches
        assertBool (show (deps unitFile)) (setupNode `elem` deps unitFile)
    , testCase "nothing public on either side holds the password or the passfile's contents" $
        mapM_
            (\ext -> assertBool (show ext.notes) (not (any (secretText `Text.isInfixOf`) (ext.help : ext.notes))))
            (allExts pushDag <> allExts targetDag)
    ]
  where
    pushDag = foldOf pushOp
    targetDag = foldOf (App.systemdAppInstance silent App.defaultFilePaths setup0)
    pairRef = refOf "pair-stand-in" "app"
    uploadRef = mkRef "rsync-sendfile" ("/build/internaltool" :: FilePath, "tmp/" :: FilePath, "admin" :: Text, "10.0.1.10" :: Text)
    pushOp =
        App.appInstanceOnPair
            silent
            Ssh.preExistingRemoteMachine
            (Track (const pairStandIn))
            (Self.SelfPath "/bin/salmon")
            id
            (App.uploadBinary silent "/build/internaltool")
            [pairStandIn]
            pair
            instance0

-- | What the instance waits for: the pair (in a binary, 'SreBox.PostgresPairPrereqs.pairWithPrereqs').
pairStandIn :: Op
pairStandIn = op "pair-stand-in" nodeps $ \actions -> actions{ref = mkRef "pair-stand-in" ("app" :: Text)}

-------------------------------------------------------------------------------

connstringTests :: [TestTree]
connstringTests =
    [ testCase "written 0600 from the passfile, then satisfied" $
        withSystemTempDirectory "app-instance" $ \tmp -> do
            let (paths, setup) = inTemp tmp
            ByteString.writeFile (tmp </> "tool.pgpass") "*:*:*:tool_a:p@ss\n"
            ok <- runUp (App.connstringFile paths setup)
            assertBool "up" ok
            written <- ByteString.readFile (paths.connstringPath "t")
            assertEqual "" "postgresql://tool_a:p%40ss@10.0.0.3:6433/app" written
            mode <- intersectFileModes accessModes . fileMode <$> getFileStatus (paths.connstringPath "t")
            assertEqual "" 0o600 mode
            result <- checkOf paths setup
            assertEqual "" "Success" (show' result)
    , testCase "a rotated password is a failure that says nothing of either" $
        withSystemTempDirectory "app-instance" $ \tmp -> do
            let (paths, setup) = inTemp tmp
            ByteString.writeFile (tmp </> "tool.pgpass") "*:*:*:tool_a:old-pw\n"
            _ <- runUp (App.connstringFile paths setup)
            ByteString.writeFile (tmp </> "tool.pgpass") "*:*:*:tool_a:new-pw\n"
            result <- checkOf paths setup
            case result of
                Failure why -> assertBool (Text.unpack why) (not ("pw" `Text.isInfixOf` why))
                other -> assertFailure (show' other)
            _ <- runUp (App.connstringFile paths setup)
            written <- ByteString.readFile (paths.connstringPath "t")
            assertBool (show written) ("new-pw" `ByteString.isInfixOf` written)
    , testCase "a file left readable by others is a failure" $
        withSystemTempDirectory "app-instance" $ \tmp -> do
            let (paths, setup) = inTemp tmp
            ByteString.writeFile (tmp </> "tool.pgpass") "*:*:*:tool_a:pw\n"
            _ <- runUp (App.connstringFile paths setup)
            setMode (paths.connstringPath "t") 0o644
            result <- checkOf paths setup
            assertBool (show' result) (isFailure result)
    , testCase "a missing passfile refuses, naming the path only" $
        withSystemTempDirectory "app-instance" $ \tmp -> do
            let (paths, setup) = inTemp tmp
            ok <- runUp (App.connstringFile paths setup)
            assertBool "up refused" (not ok)
            exists <- doesFileExist (paths.connstringPath "t")
            assertBool "nothing written" (not exists)
            result <- checkOf paths setup
            case result of
                Failure why -> assertBool (Text.unpack why) ("tool.pgpass" `Text.isInfixOf` why)
                other -> assertFailure (show' other)
    , testCase "down removes it, twice" $
        withSystemTempDirectory "app-instance" $ \tmp -> do
            let (paths, setup) = inTemp tmp
            ByteString.writeFile (tmp </> "tool.pgpass") "*:*:*:tool_a:pw\n"
            _ <- runUp (App.connstringFile paths setup)
            _ <- runDown (App.connstringFile paths setup)
            _ <- runDown (App.connstringFile paths setup)
            exists <- doesFileExist (paths.connstringPath "t")
            assertBool "" (not exists)
    ]
  where
    inTemp tmp =
        ( App.FilePaths
            { App.runDir = \n -> tmp </> "run" </> Text.unpack n
            , App.binPath = \n -> tmp </> "run" </> Text.unpack n </> "bin" </> "app"
            , App.connstringPath = \n -> tmp </> "run" </> Text.unpack n </> "connstring"
            }
        , setup0
            { App.app_setup_name = "t"
            , App.app_setup_connection = connection0{Postgres.connstring_user_pass = tmp </> "tool.pgpass"}
            }
        )
    checkOf paths setup =
        let o = App.connstringFile paths setup
            dag = foldOf o
         in (extOf dag (mkRef "app-instance-connstring" (paths.connstringPath "t"))).check
    isFailure (Failure _) = True
    isFailure _ = False

-------------------------------------------------------------------------------

replicaTests :: [TestTree]
replicaTests =
    [ testCase "absent: the directive's JSON has no key for it, and reads back without one" $ do
        case Aeson.toJSON setup0 of
            Aeson.Object o -> assertEqual "" ["app_setup_args", "app_setup_connection", "app_setup_connstringFlag", "app_setup_localBinPath", "app_setup_name"] (map Key.toText (KeyMap.keys o))
            other -> assertFailure (show other)
        assertBool "no key in the encoding" (not ("replica" `ByteString.isInfixOf` ByteString.toStrict (Aeson.encode setup0)))
        assertEqual "" (Just (Aeson.encode setup0)) (Aeson.encode <$> (Aeson.decode (Aeson.encode setup0) :: Maybe App.AppInstanceSetup))
    , testCase "present: the unit hands the program the second path after the first, with its own flag" $ do
        let unit = Systemd.render_config (App.unitConfig App.defaultFilePaths replicaSetup0)
        assertBool
            (Text.unpack unit)
            ("ExecStart=/opt/rundir/app-instance/internaltool.a.0/bin/app --port 8080 --db-uri-file /opt/rundir/app-instance/internaltool.a.0/connstring --read-db-uri-file=/opt/rundir/app-instance/internaltool.a.0/replica-connstring" `Text.isInfixOf` unit)
        assertEqual "" "/opt/rundir/app-instance/internaltool.a.0/replica-connstring" (App.replicaConnstringPath App.defaultFilePaths "internaltool.a.0" replica0)
    , testCase "present: the target writes both strings before the unit" $ do
        let dag = foldOf (App.systemdAppInstance silent App.defaultFilePaths replicaSetup0)
            setupNode = refOf "app-instance-systemd" "internaltool.a.0"
            cs = mkRef "app-instance-connstring" ("/opt/rundir/app-instance/internaltool.a.0/connstring" :: FilePath)
            rcs = mkRef "app-instance-connstring" ("/opt/rundir/app-instance/internaltool.a.0/replica-connstring" :: FilePath)
        assertBool (show (Dag.dependenciesOf dag setupNode)) (all (`elem` Dag.dependenciesOf dag setupNode) [cs, rcs])
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        assertBool "read-only in its help" ("read-only" `Text.isInfixOf` (extOf dag rcs).help)
        assertBool "the first's help unchanged" (not ("read-only" `Text.isInfixOf` (extOf dag cs).help))
    , testCase "present: the push says where it reads, with no password" $ do
        let cfg = either (error . show) id (App.configOnPair pair instance0)
            o = App.setupAppInstance silent Ssh.preExistingRemoteMachine (Track (const pairStandIn)) (Self.SelfPath "/bin/salmon") id (App.uploadBinary silent "/build/internaltool") cfg{App.app_cfg_replica = Just replica0}
            ext = extOf (foldOf o) (refOf "app-instance" "internaltool.a.0")
        assertBool (show ext.notes) ("reads (--read-db-uri-file=) from postgresql://tool_a@10.0.0.3:6433/app_replica" `elem` ext.notes)
    , testCase "absent: the push's notes are what they were" $ do
        let cfg = either (error . show) id (App.configOnPair pair instance0)
            o = App.setupAppInstance silent Ssh.preExistingRemoteMachine (Track (const pairStandIn)) (Self.SelfPath "/bin/salmon") id (App.uploadBinary silent "/build/internaltool") cfg
            ext = extOf (foldOf o) (refOf "app-instance" "internaltool.a.0")
        assertEqual "" 3 (length ext.notes)
    , testCase "refused: an empty flag, the first's flag, a bad host or database" $ do
        let problems r = App.setupProblems setup0{App.app_setup_replica = Just r}
        assertEqual "" [] (problems replica0)
        assertBool "empty" (any ("flag is empty" `Text.isInfixOf`) (problems replica0{App.replica_connstring_flag = ""}))
        assertBool "same flag" (any ("is the first connection string's" `Text.isInfixOf`) (problems replica0{App.replica_connstring_flag = "--db-uri-file"}))
        assertBool "host" (any ("read-only connection: the bouncer host" `Text.isInfixOf`) (problems replica0{App.replica_connection = connection0{Postgres.connstring_server = Postgres.Server "a b" 6433}}))
        assertBool "database" (any ("read-only connection: the database" `Text.isInfixOf`) (problems replica0{App.replica_connection = connection0{Postgres.connstring_db = Postgres.Database "a b"}}))
    , testCase "run: the second string is written 0600 from its passfile, to its alias, then satisfied" $
        withSystemTempDirectory "app-instance" $ \tmp -> do
            let paths =
                    App.FilePaths
                        { App.runDir = \n -> tmp </> "run" </> Text.unpack n
                        , App.binPath = \n -> tmp </> "run" </> Text.unpack n </> "bin" </> "app"
                        , App.connstringPath = \n -> tmp </> "run" </> Text.unpack n </> "connstring"
                        }
                passfile = tmp </> "tool.pgpass"
                r = replica0{App.replica_connection = (App.replica_connection replica0){Postgres.connstring_user_pass = passfile}}
                setup = setup0{App.app_setup_name = "t", App.app_setup_connection = connection0{Postgres.connstring_user_pass = passfile}, App.app_setup_replica = Just r}
                target = App.replicaConnstringPath paths "t" r
                node = App.replicaConnstringFile paths setup r
                ext = extOf (foldOf node) (mkRef "app-instance-connstring" target)
            ByteString.writeFile passfile "*:*:*:tool_a:p@ss\n"
            before <- ext.check
            assertBool (show' before) (isFailure' before)
            ok <- runUp node
            assertBool "up" ok
            written <- ByteString.readFile target
            assertEqual "" "postgresql://tool_a:p%40ss@10.0.0.3:6433/app_replica" written
            mode <- intersectFileModes accessModes . fileMode <$> getFileStatus target
            assertEqual "" 0o600 mode
            after <- ext.check
            assertEqual "" "Success" (show' after)
    , testCase "named: the file name is where the string is written, what the unit hands over and watches, and in the directive" $ do
        let named = replica0{App.replica_connstring_file = Just "read-connstring"}
            setup = setup0{App.app_setup_replica = Just named}
            unit = Systemd.render_config (App.unitConfig App.defaultFilePaths setup)
            dag = foldOf (App.systemdAppInstance silent App.defaultFilePaths setup)
            rcs = mkRef "app-instance-connstring" ("/opt/rundir/app-instance/internaltool.a.0/read-connstring" :: FilePath)
        assertEqual "" "/opt/rundir/app-instance/internaltool.a.0/read-connstring" (App.replicaConnstringPath App.defaultFilePaths "internaltool.a.0" named)
        assertBool (Text.unpack unit) ("--read-db-uri-file=/opt/rundir/app-instance/internaltool.a.0/read-connstring" `Text.isInfixOf` unit)
        assertBool (Text.unpack unit) (not ("replica-connstring" `Text.isInfixOf` unit))
        assertBool (show (Dag.dependenciesOf dag (refOf "app-instance-systemd" "internaltool.a.0"))) (rcs `elem` Dag.dependenciesOf dag (refOf "app-instance-systemd" "internaltool.a.0"))
        assertEqual "" 0 (length (Dag.dagConflicts dag))
        assertEqual "" [] (App.setupProblems setup)
        assertBool "the key when named" ("replica_connstring_file" `ByteString.isInfixOf` ByteString.toStrict (Aeson.encode setup))
        assertBool "no key when not" (not ("replica_connstring_file" `ByteString.isInfixOf` ByteString.toStrict (Aeson.encode replicaSetup0)))
        assertEqual "" (Just (Aeson.encode setup)) (Aeson.encode <$> (Aeson.decode (Aeson.encode setup) :: Maybe App.AppInstanceSetup))
    , testCase "refused: a file name that is not a plain one, or one the instance already keeps" $ do
        let problems f = App.setupProblems setup0{App.app_setup_replica = Just replica0{App.replica_connstring_file = Just f}}
        assertEqual "" [] (problems "read-connstring")
        mapM_
            (\(f, needle) -> assertBool (f <> ": " <> show (problems f)) (any (needle `Text.isInfixOf`) (problems f)))
            [ ("connstring", "is the first connection string's file")
            , ("bin", "is the directory of the instance's binary")
            , ("", "is not a plain file name")
            , (".", "is not a plain file name")
            , ("..", "is not a plain file name")
            , ("a/b", "is not a plain file name")
            , ("/etc/x", "is not a plain file name")
            , ("-x", "is not a plain file name")
            , ("a b", "is not a plain file name")
            ]
    , testCase "present: the directive reads back as written" $
        assertEqual "" (Just (Aeson.encode replicaSetup0)) (Aeson.encode <$> (Aeson.decode (Aeson.encode replicaSetup0) :: Maybe App.AppInstanceSetup))
    ]
  where
    isFailure' (Failure _) = True
    isFailure' _ = False

replica0 :: App.ReplicaConnection
replica0 =
    App.ReplicaConnection
        { App.replica_connection = connection0{Postgres.connstring_db = Postgres.Database "app_replica"}
        , App.replica_connstring_flag = "--read-db-uri-file="
        , App.replica_connstring_file = Nothing
        }

replicaSetup0 :: App.AppInstanceSetup
replicaSetup0 = setup0{App.app_setup_replica = Just replica0}

-------------------------------------------------------------------------------

propertyTests :: [TestTree]
propertyTests =
    [ testProperty "percent-encoding round-trips, and leaves nothing a URL would read" $
        forAll genPassword $ \pw ->
            let enc = App.percentEncode pw
             in counterexample (Text.unpack enc) $
                    percentDecode enc === Just pw
                        .&&. Text.all (\c -> c `notElem` (":@/?#[] " :: String)) enc
    , testProperty "a .pgpass line written with libpq's escapes gives back its password" $
        forAll genPassword $ \pw ->
            not (Text.null pw) && Text.all (`notElem` ("\n\r" :: String)) pw ==>
                App.pgpassPassword ("*:*:*:tool_a:" <> pgpassEscape pw <> "\n") === Just pw
    , testProperty "the connection string's password field is the encoded password, and nothing else moved" $
        forAll genPassword $ \pw ->
            let full = App.renderConnstring connection0 pw
                public = App.publicConnstring connection0
             in Text.replace (":" <> App.percentEncode pw <> "@") "@" full === public
    , testProperty "no node of either graph renders a password it was never given, whatever the declaration" $
        forAll genInstance $ \app ->
            case App.configOnPair pair app of
                Left _ -> counterexample "refused" True
                Right cfg ->
                    let setup = setup0{App.app_setup_name = cfg.app_cfg_name, App.app_setup_connection = cfg.app_cfg_connection, App.app_setup_args = cfg.app_cfg_args}
                        texts = concatMap (\e -> e.help : e.notes) (allExts (foldOf (App.systemdAppInstance silent App.defaultFilePaths setup)))
                     in counterexample (show texts) (not (any (secretText `Text.isInfixOf`) texts))
    , testProperty "instanceProblems is empty exactly when configOnPair resolves" $
        forAll genInstance $ \app ->
            null (App.instanceProblems pair app) === isRight (App.configOnPair pair app)
    , testProperty "what is rendered is a function of the declaration: built twice, the same refs, notes and unit" $
        forAll genInstance $ \app ->
            case App.configOnPair pair app of
                Left _ -> counterexample "refused" True
                Right cfg ->
                    let setup = setup0{App.app_setup_name = cfg.app_cfg_name, App.app_setup_args = cfg.app_cfg_args}
                        once = summary (foldOf (App.systemdAppInstance silent App.defaultFilePaths setup))
                        twice = summary (foldOf (App.systemdAppInstance silent App.defaultFilePaths setup))
                     in once === twice
    , testProperty "two instance names never share a unit or a run directory" $
        forAll ((,) <$> genName <*> genName) $ \(a, b) ->
            a /= b ==>
                App.unitTarget a /= App.unitTarget b
                    && App.defaultFilePaths.runDir a /= App.defaultFilePaths.runDir b
                    && App.defaultFilePaths.connstringPath a /= App.defaultFilePaths.connstringPath b
    ]
  where
    summary :: Dag.Dag Extension -> [(Ref, Text, [Text])]
    summary dag = [(r, e.help, e.notes) | (r, e) <- Map.toList (Map.map extension (Dag.dagNodes dag))]

genPassword :: Gen Text
genPassword = Text.pack <$> listOf (oneof [elements "abcXYZ019-._~", elements ":@/\\%? #[]'\"$", choose ('\x80', '\x2FFF')])

genName :: Gen Text
genName = Text.pack <$> ((:) <$> elements ['a' .. 'z'] <*> listOf (elements ("abz09._-" :: String)))

genInstance :: Gen App.AppInstance
genInstance = do
    name <- oneof [genName, Text.pack <$> listOf1 (elements ("a b'\n" :: String))]
    bouncerName <- elements ["bouncer-1", "nope"]
    db <- elements [Nothing, Just "app", Just "reports", Just "other"]
    host <- elements [Nothing, Just "bouncer.internal", Just "fd00::3", Just "bad host"]
    args <- listOf (elements ["--port", "8080", "$HOME", "a b", "x\ny"])
    pure instance0{App.app_name = name, App.app_bouncer = bouncerName, App.app_database = db, App.app_bouncer_host = host, App.app_args = args}

-- | libpq's escapes in a @.pgpass@ field: a backslash before @:@ and before @\\@.
pgpassEscape :: Text -> Text
pgpassEscape = Text.concatMap (\c -> if c == ':' || c == '\\' then Text.pack ['\\', c] else Text.singleton c)

percentDecode :: Text -> Maybe Text
percentDecode t = either (const Nothing) Just . Text.decodeUtf8' . ByteString.pack =<< go (Text.unpack t)
  where
    go [] = Just []
    go ('%' : a : b : rest) = (:) <$> hexByte a b <*> go rest
    go ('%' : _) = Nothing
    go (c : rest)
        | fromEnum c < 128 = (fromIntegral (fromEnum c) :) <$> go rest
        | otherwise = Nothing
    hexByte a b = (\x y -> fromIntegral (x * 16 + y)) <$> hexDigit a <*> hexDigit b
    hexDigit c = lookup c (zip "0123456789ABCDEF" [0 :: Int ..])

-------------------------------------------------------------------------------

-- | Not a password anybody declared: the graphs are never given one.
secretText :: Text
secretText = "s3cret"

foldOf :: Op -> Dag.Dag Extension
foldOf = Dag.foldDag Dag.sameRepresentative . evalDeps

extOf :: Dag.Dag Extension -> Ref -> Extension
extOf dag r = maybe (error ("no node " <> show r)) extension (Map.lookup r (Dag.dagNodes dag))

allExts :: Dag.Dag Extension -> [Extension]
allExts dag = map extension (Map.elems (Dag.dagNodes dag))

refOf :: Text -> Text -> Ref
refOf = mkRef

show' :: CheckResult -> String
show' Success = "Success"
show' (Failure why) = "Failure " <> Text.unpack why
show' _ = "other"

setMode :: FilePath -> Int -> IO ()
setMode path m = Posix.setFileMode path (fromIntegral m)

-------------------------------------------------------------------------------

instance0 :: App.AppInstance
instance0 =
    App.AppInstance
        { App.app_name = "internaltool.a.0"
        , App.app_ssh_user = "admin"
        , App.app_ssh_host = "10.0.1.10"
        , App.app_bouncer = "bouncer-1"
        , App.app_bouncer_host = Nothing
        , App.app_database = Nothing
        , App.app_role = "tool_a"
        , App.app_passfile = "/run/secrets/tool.pgpass"
        , App.app_args = ["--port", "8080"]
        , App.app_connstring_flag = "--db-uri-file"
        }

connection0 :: Postgres.ConnString FilePath
connection0 =
    Postgres.ConnString
        { Postgres.connstring_server = Postgres.Server "10.0.0.3" 6433
        , Postgres.connstring_user = Postgres.User "tool_a"
        , Postgres.connstring_user_pass = "/run/secrets/tool.pgpass"
        , Postgres.connstring_db = Postgres.Database "app"
        }

setup0 :: App.AppInstanceSetup
setup0 =
    App.AppInstanceSetup
        { App.app_setup_name = "internaltool.a.0"
        , App.app_setup_localBinPath = "tmp/internaltool"
        , App.app_setup_connection = connection0
        , App.app_setup_args = ["--port", "8080"]
        , App.app_setup_connstringFlag = "--db-uri-file"
        , App.app_setup_replica = Nothing
        }

pair :: Pair.Pair
pair =
    Pair.Pair
        { Pair.pair_name = "app"
        , Pair.pair_a = member "10.0.0.1"
        , Pair.pair_b = member "10.0.0.2"
        , Pair.pair_primary = Pair.A
        , Pair.pair_seed = Nothing
        , Pair.pair_bouncers = [bouncer]
        , Pair.pair_may_discard = Nothing
        , Pair.pair_reseed = Nothing
        , Pair.pair_conn_security = Nothing
        , Pair.pair_keep_lost_member_slot = Nothing
        , Pair.pair_server_settings = Nothing
        , Pair.pair_start_at_boot = Nothing
        , Pair.pair_repl_role = "replicator"
        , Pair.pair_repl_passfile = "/etc/postgresql/repl.pgpass"
        , Pair.pair_rewind_role = "rewinder"
        , Pair.pair_rewind_passfile = "/etc/postgresql/rewind.pass"
        , Pair.pair_ssh_known_hosts = Nothing
        , Pair.pair_catch_up_seconds = 60
        }
  where
    member host = Pair.Member "root" host "main" 5432 Nothing Nothing

bouncer :: Pair.Bouncer
bouncer =
    Pair.Bouncer
        { Pair.bouncer_name = "bouncer-1"
        , Pair.bouncer_ssh_user = "root"
        , Pair.bouncer_ssh_host = "10.0.0.3"
        , Pair.bouncer_ssh_identity = Nothing
        , Pair.bouncer_console_user = "router"
        , Pair.bouncer_console_port = 6432
        , Pair.bouncer_console_passfile = "/etc/pgbouncer/console.pgpass"
        , Pair.bouncer_alias = "app"
        , Pair.bouncer_dbname = "app"
        , Pair.bouncer_more_databases = Just [Pair.RoutedDatabase "reports" "reports"]
        , Pair.bouncer_default_pool_size = Nothing
        , Pair.bouncer_max_client_conn = Nothing
        , Pair.bouncer_server_login_retry = Nothing
        , Pair.bouncer_routing_path = "/etc/pgbouncer/routing.ini"
        , Pair.bouncer_config_dir = "/etc/pgbouncer"
        , Pair.bouncer_listen_port = 6433
        }
