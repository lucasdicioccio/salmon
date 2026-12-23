{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | "SreBox.BucketteNotifier".

'tests' is Layer 0: the image's recipe and the two quadlets as rendered, what
is refused, the environment file and its refusals (real files in a temp
directory, no container), and the graph's shape.

'userTests' is Layer 2: the recipe itself against the real notifier, its
quadlets in this user's systemd and rootless podman, with a Postgres
container, a network and secrets of the test's own. The image takes tens of
minutes to build, so it is skipped loudly unless the image of
'Notifier.pinnedSource' is on the machine already, or
@SALMON_TEST_BUCKETTE_NOTIFIER_BUILD@ is set, in which case the recipe's own
first pass builds it (and it stays). Nothing is sent to a real Slack, Discord or
PagerDuty: no forwarder is made.
-}
module Test.BucketteNotifierSpec (tests, userTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, bracket_, finally, try)
import Control.Monad (forM_, unless, void, when)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Base64.URL as Base64Url
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Network.HTTP.Client as HTTP
import qualified Network.Socket as Net
import Network.HTTP.Types.Header (HeaderName)
import Network.HTTP.Types.Status (statusCode)
import Numeric (showHex)
import System.Directory (XdgDirectory (XdgConfig), createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, getXdgDirectory, listDirectory, removeFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (fileMode, getFileStatus, intersectFileModes, setFileMode)
import System.Posix.Process (getProcessID)
import System.Posix.User (getRealUserID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, testCaseSteps)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import Salmon.Builtin.Nodes.RunAs.Env (inheritEnv, settingEnv)
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import SreBox.BucketteNotifier (ImageSource (..), Notifier (..), NotifierRefused (..), Provided (..), SourcePin (..))
import qualified SreBox.BucketteNotifier as Notifier
import Test.Harness (capture, runDownCapturing, runUpCapturing, withTempDir)

tests :: TestTree
tests =
    testGroup
        "SreBox.BucketteNotifier"
        [ testCase "the service's quadlet: published on loopback, hardened, its secrets in no line" $
            assertEqual
                ""
                ( Text.unlines
                    [ "[Unit]"
                    , "Description=buckette notifier buckette-notifier (salmon)"
                    , "After=network-online.target"
                    , ""
                    , "[Container]"
                    , "ContainerName=buckette-notifier"
                    , "Image=" <> Notifier.imageReference (BuildFrom Notifier.pinnedSource)
                    , "EnvironmentFile=/var/lib/salmon-buckette-notifier/env"
                    , "PublishPort=127.0.0.1:8095:8095/tcp"
                    , "DropCapability=ALL"
                    , "ReadOnly=true"
                    , "NoNewPrivileges=true"
                    , ""
                    , "[Service]"
                    , "Restart=on-failure"
                    , ""
                    , "[Install]"
                    , "WantedBy=multi-user.target"
                    ]
                )
                (Quadlet.renderContainer (Notifier.serviceContainer base))
        , testCase "the migration is a stamped job of the same image and environment, wanted by nothing" $ do
            let c = Notifier.migrateContainer base{notifier_network = Just "apps", notifier_user_unit_dir = Just "/home/op/.config/containers/systemd"}
                rendered = Quadlet.renderContainer c
            assertEqual "" [] (Quadlet.containerProblems c)
            forM_
                [ "Exec=\"migrate\""
                , "Type=oneshot"
                , "Network=apps"
                , "EnvironmentFile=/var/lib/salmon-buckette-notifier/env"
                , "/var/lib/salmon-buckette-notifier/migrated"
                ]
                $ \line -> assertBool (Text.unpack (line <> " is not in\n" <> rendered)) (Text.filter (/= '"') line `Text.isInfixOf` Text.filter (/= '"') rendered)
            assertBool "a job is started at boot" (not ("WantedBy" `Text.isInfixOf` rendered))
        , testCase "the image: the commit is checked, both bases are digests, and either moves the tag" $ do
            let pin = Notifier.pinnedSource
                file = Notifier.containerfile pin
                tag = Notifier.imageReference . BuildFrom
            assertBool "the commit is not checked" (("test \"$(git rev-parse HEAD)\" = " <> pin.source_commit) `Text.isInfixOf` file)
            assertEqual "" ["FROM " <> pin.source_builder_image <> " AS build", "FROM " <> pin.source_runtime_image] (filter ("FROM " `Text.isPrefixOf`) (Text.lines file))
            assertBool "another commit, same tag" (tag pin{source_commit = Text.replicate 40 "a"} /= tag pin)
            assertBool "another base, same tag" (tag pin{source_runtime_image = "docker.io/library/debian@sha256:" <> Text.replicate 64 "b"} /= tag pin)
        , testCase "what is refused" $ do
            assertEqual "the defaults" [] (Notifier.notifierProblems base)
            assertEqual "a pulled digest" [] (Notifier.notifierProblems base{notifier_image = Prebuilt ("ghcr.io/me/notifier@sha256:" <> Text.replicate 64 "0")})
            let one n = assertEqual (show (Notifier.notifierProblems n)) 1 (length (Notifier.notifierProblems n))
                pin = Notifier.pinnedSource
            one base{notifier_name = "a b"}
            one base{notifier_publish_address = "localhost"}
            one base{notifier_publish_address = "127.0.0.256"}
            one base{notifier_port = 0}
            one base{notifier_database_port = 65536}
            one base{notifier_network = Just "host"}
            one base{notifier_network = Just "container:other"}
            one base{notifier_database_host = "db/x"}
            one base{notifier_database = "Notifier"}
            one base{notifier_role = "a;b"}
            one base{notifier_database_passfile = "password"}
            one base{notifier_admin_secret_file = Just ""}
            one base{notifier_master_key_file = Just "/a b"}
            one base{notifier_ready_seconds = 0}
            one base{notifier_image = Prebuilt "ghcr.io/me/notifier:latest"}
            one base{notifier_image = BuildFrom pin{source_commit = "2042263"}}
            one base{notifier_image = BuildFrom pin{source_repository = "https://x.example/a b"}}
            one base{notifier_image = BuildFrom pin{source_builder_image = "docker.io/library/haskell:9.10.3"}}
        , testCase "no admin secret: accepted on loopback, rootless or a system service, on any podman network" $
            forM_ [f scope | scope <- [open, openSystem], f <- [id, \n -> n{notifier_publish_address = "127.1.2.3"}, \n -> n{notifier_network = Just "apps"}]] $ \n -> do
                assertEqual "" [] (Notifier.reachableFromElsewhere n)
                assertEqual "" [] (Notifier.notifierProblems n)
        , testCase "no admin secret: refused on any other address in either scope, and each is fine with one" $
            forM_
                [ (scopeName <> what, n{notifier_publish_address = address})
                | (scopeName, n) <- [("rootless, ", open), ("a system service, ", openSystem), ("a system service on a network, ", openSystem{notifier_network = Just "apps"})]
                , (what, address) <-
                    [ ("every address", "0.0.0.0")
                    , ("a private address", "192.168.1.2")
                    , ("an address that only looks like loopback", "12.7.0.1")
                    ]
                ]
                $ \(what, n) -> do
                    assertEqual (what <> show (Notifier.notifierProblems n)) 1 (length (Notifier.notifierProblems n))
                    assertEqual (what <> ", with a secret") [] (Notifier.notifierProblems n{notifier_admin_secret_file = base.notifier_admin_secret_file})
        , testCase "no admin secret: the host's network stays refused, declared or from podman's configuration" $ do
            forM_ [open, openSystem] $ \n ->
                assertBool "host" (not (null (Notifier.notifierProblems n{notifier_network = Just "host"})))
            let networks n = filter ("Network=" `Text.isPrefixOf`) (Text.lines (Quadlet.renderContainer (Notifier.serviceContainer n)))
            assertEqual "" ["Network=private"] (networks open)
            assertEqual "" ["Network=private"] (networks openSystem)
            assertEqual "" [] (Quadlet.containerProblems (Notifier.serviceContainer openSystem))
            assertEqual "" ["Network=apps"] (networks open{notifier_network = Just "apps"})
            assertEqual "" [] (Quadlet.containerProblems (Notifier.serviceContainer open))
        , testCase "a declaration with an admin secret renders what it did when the secret was mandatory" $ do
            -- the hashes are of the module before the secret became optional
            let user = base{notifier_user_unit_dir = open.notifier_user_unit_dir}
                shown n =
                    Text.unlines $
                        concat
                            [ [Text.pack (show r), act.shorthand, act.extension.help] <> act.extension.notes
                            | (r, act) <- Map.toList (Dag.dagNodes (foldOp (Notifier.bucketteNotifier silent provided{provided_database = ignoreTrack} n)))
                            ]
                            <> [Quadlet.renderContainer (Notifier.serviceContainer n), Quadlet.renderContainer (Notifier.migrateContainer n)]
            assertEqual "" ["N6k3jt9asati", "DXhtOgGpr2Cb", "MjELxAIol0t_"] (map (FS.hashBytes . Text.encodeUtf8 . shown) [base, user, user{notifier_network = Just "apps"}])
        , testCase "a JSON declaration with an admin secret's path still reads as it did" $ do
            assertEqual "" (Just base) (Aeson.decode (Aeson.encode base))
            assertBool "the path is not a plain string" ("\"notifier_admin_secret_file\":\"/etc/salmon-buckette-notifier/admin-secret\"" `Text.isInfixOf` Text.decodeUtf8 (LByteString.toStrict (Aeson.encode base)))
        , testCase "a refused declaration is one node that says why and throws" $ do
            let bad = base{notifier_network = Just "host"}
                acts = Map.elems (Dag.dagNodes (foldOp (recipe bad)))
            assertEqual "" 1 (length acts)
            forM_ acts $ \act -> do
                assertEqual "" (Notifier.notifierProblems bad) act.extension.notes
                outcome <- try act.extension.up
                either (\(NotifierRefused _) -> pure ()) (const (assertFailure "it went up")) outcome
        , testCase "the order: image, environment, database, migration, service, /health" $ do
            let dag = foldOp (recipe base)
                file name = mkRef "file-contents" (name :: FilePath)
                health = mkRef "wait-until" ("buckette-notifier" :: Text)
                service = mkRef "systemd-unit" ("buckette-notifier.service" :: Text)
                serviceFile = file "/etc/containers/systemd/buckette-notifier.container"
                migrated = mkRef "systemd-job-run" ("buckette-notifier-migrate.service" :: Text)
                migrateFile = file "/etc/containers/systemd/buckette-notifier-migrate.container"
                database = mkRef "test-database" ()
                environment = file "/var/lib/salmon-buckette-notifier/env"
                image = mkRef "podman-build" (Notifier.imageReference (BuildFrom Notifier.pinnedSource))
                chain = [(health, service), (service, serviceFile), (serviceFile, migrated), (migrated, migrateFile), (migrateFile, database), (migrateFile, environment), (migrateFile, image)]
            assertEqual "" 0 (length (Dag.dagConflicts dag))
            forM_ (zip [0 :: Int ..] chain) $ \(i, (later, earlier)) ->
                assertBool ("link " <> show i <> " is missing") (earlier `Set.member` reachable dag later)
        , testCase "localDatabase: the role after the environment file's refusals, then the database, and no down" $ do
            let psql = Binary.asSelf ignoreTrack
                dag = foldOp (Notifier.bucketteNotifier silent provided{provided_database = Notifier.localDatabase silent ignoreTrack psql 5432} base)
                acts = Dag.dagNodes dag
                named what = [r | (r, act) <- Map.toList acts, act.shorthand == what]
            assertEqual "" 0 (length (Dag.dagConflicts dag))
            assertEqual "" [1, 1, 1] (map (length . named) ["pg-user", "pg-database", "pg-member"])
            forM_ (named "pg-user") $ \role ->
                assertBool "the role does not wait for the environment file" (mkRef "file-contents" ("/var/lib/salmon-buckette-notifier/env" :: FilePath) `Set.member` reachable dag role)
        , testCase "DATABASE_URL carries no password" $ do
            assertEqual "" "postgresql://buckette_notifier@host.containers.internal:5432/buckette_notifier" (Notifier.databaseUrl base)
            assertEqual
                ""
                [ "DATABASE_URL=postgresql://buckette_notifier@host.containers.internal:5432/buckette_notifier"
                , "PGPASSWORD=p@ss word"
                , "NOTIFIER_PORT=8095"
                , "LC_ALL=C.UTF-8"
                , "NOTIFIER_ADMIN_SECRET=adm"
                ]
                (Text.lines (Notifier.renderEnvironment base (Notifier.Secrets "p@ss word" (Just "adm") Nothing)))
        , testCase "the environment file: 0600, satisfied once written, stale after a rotation" $ withSecrets $ \n -> do
            env <- environmentNode n
            env.up
            mode <- intersectFileModes 0o777 . fileMode <$> getFileStatus (Notifier.environmentPath n)
            assertEqual "" 0o600 mode
            written <- C8.readFile (Notifier.environmentPath n)
            assertBool "the master key is not in it" (keyA `C8.isInfixOf` written)
            isSuccess env.check >>= assertBool "unsatisfied right after up"
            forM_ n.notifier_admin_secret_file $ \path -> C8.writeFile path "another-admin-secret"
            isSuccess env.check >>= assertBool "a rotated admin secret goes unseen" . not
            env.up
            isSuccess env.check >>= assertBool "unsatisfied after the rotation"
        , testCase "the environment file: a missing, empty or unusable secret is refused without quoting it" $ withSecrets $ \n -> do
            env <- environmentNode n
            let refusedWith path bytes = do
                    before <- C8.readFile path
                    C8.writeFile path bytes
                    why <- refusal env
                    unless (C8.null bytes) $ assertBool ("it quotes the secret: " <> why) (not (C8.unpack (C8.strip bytes) `elem` words why))
                    assertBool ("it does not name the file: " <> why) (path `elem` words (map (\c -> if c == ':' || c == ';' then ' ' else c) why))
                    there <- doesFileExist (Notifier.environmentPath n)
                    assertBool "something was written" (not there)
                    C8.writeFile path before
            forM_ n.notifier_admin_secret_file $ \path -> do
                refusedWith path ""
                refusedWith path "\n"
                refusedWith path "one\ntwo"
            refusedWith n.notifier_database_passfile "with-a-line-break\n"
            forM_ n.notifier_master_key_file $ \path -> do
                refusedWith path "tooshort"
                removeFile path
                why <- refusal env
                assertBool why ("salmon does not make one" `Text.isInfixOf` Text.pack why)
                present <- doesFileExist path
                assertBool "a master key was made" (not present)
        , testCase "the environment file without an admin secret: no such line, and a note that says who gets in" $ withSecrets $ \n -> do
            env <- environmentNode n{notifier_admin_secret_file = Nothing}
            let saysRouted = any (\t -> "no admin secret" `Text.isPrefixOf` t && "able to route to the container's own address" `Text.isInfixOf` t)
            assertBool "no note says it" (any ("no admin secret" `Text.isPrefixOf`) env.notes)
            system <- environmentNode n{notifier_admin_secret_file = Nothing, notifier_user_unit_dir = Nothing}
            rootless <- environmentNode n{notifier_admin_secret_file = Nothing, notifier_user_unit_dir = open.notifier_user_unit_dir}
            assertBool "a system service's exposure is not in its notes" (saysRouted system.notes)
            assertBool "a rootless one claims it" (not (saysRouted rootless.notes))
            env.up
            written <- C8.readFile (Notifier.environmentPath n)
            assertBool "the variable is there" (not ("NOTIFIER_ADMIN_SECRET" `C8.isInfixOf` written))
            isSuccess env.check >>= assertBool "unsatisfied right after up"
        , testCase "the environment file: another master key is refused, and so is none, leaving the file" $ withSecrets $ \n -> do
            env <- environmentNode n
            env.up
            before <- C8.readFile (Notifier.environmentPath n)
            forM_ n.notifier_master_key_file $ \path -> C8.writeFile path keyB
            why <- refusal env
            assertBool why (not (C8.unpack keyA `elem` words why) && not (C8.unpack keyB `elem` words why))
            isSuccess env.check >>= assertBool "the check is satisfied by another key" . not
            without <- environmentNode n{notifier_master_key_file = Nothing}
            _ <- refusal without
            C8.readFile (Notifier.environmentPath n) >>= assertEqual "the file moved" before
        , testCase "no secret and no plain digest of one in any help, note, quadlet or fingerprint" $ withSecrets $ \n -> do
            createDirectoryIfMissing True (n.notifier_state_dir </> "units")
            let n' = n{notifier_user_unit_dir = Just (n.notifier_state_dir </> "units")}
                c = Notifier.serviceContainer n'
            environmentNode n' >>= up
            Quadlet.ensureWatchKey c
            rendered <- Quadlet.renderQuadlet c
            fingerprint <- Quadlet.quadletFingerprint c
            environment <- C8.readFile (Notifier.environmentPath n')
            let acts = Map.elems (Dag.dagNodes (foldOp (recipe n')))
                public = Text.unlines (rendered : fingerprint : concatMap (\act -> act.extension.help : act.extension.notes) acts)
            forM_ [passwordBytes, adminBytes, keyA, environment] $ \secret ->
                forM_ [Text.decodeUtf8 secret, Text.decodeUtf8 (Base64.encode (SHA256.hash secret)), FS.hashBytes secret] $ \t ->
                    assertBool "a secret or its digest is public" (not (t `Text.isInfixOf` public))
        ]

base :: Notifier
base = Notifier.notifierDefaults

-- | Without an admin secret, rootless on loopback.
open :: Notifier
open = base{notifier_admin_secret_file = Nothing, notifier_user_unit_dir = Just "/home/op/.config/containers/systemd"}

-- | The same as a system service.
openSystem :: Notifier
openSystem = open{notifier_user_unit_dir = Nothing}

provided :: Provided
provided =
    Provided
        { provided_podman = ignoreTrack
        , provided_systemctl = ignoreTrack
        , provided_database = Track $ \_ -> op "test-database" nodeps $ \actions -> actions{ref = mkRef "test-database" ()}
        }

recipe :: Notifier -> Op
recipe = Notifier.bucketteNotifier silent provided

foldOp :: Op -> Dag.Dag Extension
foldOp = Dag.foldDag Dag.sameRepresentative . evalDeps

-- | Every node this one waits for, transitively.
reachable :: Dag.Dag Extension -> Ref -> Set.Set Ref
reachable dag = go Set.empty . pure
  where
    go seen [] = seen
    go seen (r : rest)
        | r `Set.member` seen = go seen rest
        | otherwise = go (Set.insert r seen) (toList (Map.findWithDefault mempty r (Dag.dagDependencies dag)) <> rest)

passwordBytes, adminBytes, keyA, keyB :: C8.ByteString
passwordBytes = "p@ss:w/\"o'r#d$ %x\\y=1"
adminBytes = "adm-7Hq2Zr9vN3xK"
keyA = Base64Url.encodeUnpadded (C8.replicate 32 'A')
keyB = Base64Url.encodeUnpadded (C8.replicate 32 'B')

-- | A notifier whose secrets are files in a temp directory.
withSecrets :: (Notifier -> IO a) -> IO a
withSecrets act = withTempDir $ \tmp -> do
    C8.writeFile (tmp </> "password") passwordBytes
    C8.writeFile (tmp </> "admin") (adminBytes <> "\n")
    C8.writeFile (tmp </> "key") (keyA <> "\n")
    let state = tmp </> "state"
    createDirectoryIfMissing True state
    act
        base
            { notifier_database_passfile = tmp </> "password"
            , notifier_admin_secret_file = Just (tmp </> "admin")
            , notifier_master_key_file = Just (tmp </> "key")
            , notifier_state_dir = state
            }

environmentNode :: Notifier -> IO Extension
environmentNode n =
    maybe (assertFailure "no environment file node") (pure . extension) $
        Map.lookup (mkRef "file-contents" (Notifier.environmentPath n)) (Dag.dagNodes (foldOp (Notifier.environmentFile n)))

refusal :: Extension -> IO String
refusal e = try e.up >>= either (\(NotifierRefused why) -> pure (Text.unpack (Text.unlines why))) (const (assertFailure "it was not refused"))

-- | A check that throws is not satisfied.
isSuccess :: IO CheckResult -> IO Bool
isSuccess ask = do
    verdict <- try ask
    pure $ case verdict of
        Right Success -> True
        Right _ -> False
        Left (NotifierRefused _) -> False

-------------------------------------------------------------------------------
-- Layer 2

userTests :: TestTree
userTests =
    testCaseSteps "SreBox.BucketteNotifier: the real notifier, up, used, rotated, down and up again (user scope, podman)" $ \step ->
        withMachine $ \unitDir -> withTempDir $ \tmp -> withPostgres tmp $ \pg -> do
            C8.writeFile (tmp </> "password") passwordBytes
            C8.writeFile (tmp </> "admin") adminBytes
            keyBytes <- randomKey
            C8.writeFile (tmp </> "key") keyBytes
            port <- freePort
            let n =
                    base
                        { notifier_name = pg.pgName <> "-notifier"
                        , notifier_port = port
                        , notifier_network = Just pg.pgName
                        , notifier_database_host = pg.pgName <> "-pg"
                        , notifier_database_passfile = tmp </> "password"
                        , notifier_admin_secret_file = Just (tmp </> "admin")
                        , notifier_master_key_file = Just (tmp </> "key")
                        , notifier_state_dir = tmp </> "state"
                        , notifier_user_unit_dir = Just unitDir
                        }
                psql = Binary.withEnvPolicy (settingEnv [("PGHOST", "127.0.0.1"), ("PGUSER", "postgres"), ("PGPASSFILE", pg.pgPassfile)] inheritEnv) (Binary.asSelf ignoreTrack)
                service = Quadlet.serviceTarget (Notifier.serviceContainer n)
                passes = passesAs n
                passesAs declared what run = do
                    (r, readReports) <- capture
                    reports <- run (Notifier.bucketteNotifier r provided{provided_database = Notifier.localDatabase r ignoreTrack psql pg.pgPort} declared)
                    printed <- (show reports <>) . show <$> readReports
                    forM_ [passwordBytes, adminBytes, keyBytes] $ \secret ->
                        assertBool (what <> ": a secret is in the reports") (not (C8.unpack secret `isIn` printed))
                    pure reports
                goesUp = goesUpAs n
                goesUpAs declared what = do
                    reports <- passesAs declared what runUpCapturing
                    assertEqual (what <> " failed") [] (failures reports)
                    assertEqual (what <> " blocked") 0 (length [() | UpDown.Blocked _ <- reports])
                    pure reports
                evaluated reports = [act.shorthand | UpDown.Eval act <- reports]
                channels = adminSql pg "buckette_notifier" "SELECT count(*) FROM channels"
            flip finally (cleanup unitDir n) $ do
                step "up"
                _ <- goesUp "the first pass"
                code <- request n "GET" "/health" [] ""
                assertEqual "/health" 200 code
                adminSql pg "postgres" "SELECT pg_get_userbyid(datdba) FROM pg_database WHERE datname = 'buckette_notifier'" >>= assertEqual "the owner" "buckette_notifier"

                step "channels need the admin secret; a signed one needs the master key"
                request n "POST" "/channels" [] "{}" >>= assertEqual "no secret" 403
                request n "POST" "/channels" [adminHeader adminBytes] "{}" >>= assertEqual "a plain channel" 200
                request n "POST" "/channels" [adminHeader adminBytes] "{\"ccrqKind\":\"buckette\",\"ccrqSecret\":\"throwaway-signing-secret\"}" >>= assertEqual "a signed channel" 200
                channels >>= assertEqual "" "2"

                step "no process of the container has the password in its arguments"
                (_, inspected, _) <- readProcessWithExitCode "podman" ["exec", Text.unpack n.notifier_name, "sh", "-c", "for p in /proc/[0-9]*; do tr '\\0' ' ' < $p/cmdline; done; echo; echo $DATABASE_URL"] ""
                assertBool "the program is not in the list" ("notifier" `isIn` inspected)
                assertBool "the password is in it" (not (C8.unpack passwordBytes `isIn` inspected))

                step "a second pass restarts nothing and migrates nothing"
                before <- invocation service
                again <- goesUp "the second pass"
                assertEqual "" [] (filter (`elem` ["podman-quadlet", "systemd-job-completed", "podman-build", "wait-until", "pg-user", "file-contents"]) (evaluated again))
                invocation service >>= assertEqual "it was restarted" before

                step "another master key is refused and the running notifier left alone"
                C8.writeFile (tmp </> "key") =<< randomKey
                refused <- passes "another master key" runUpCapturing
                assertEqual "" 1 (length (failures refused))
                invocation service >>= assertEqual "it was restarted" before
                request n "GET" "/health" [] "" >>= assertEqual "/health" 200
                C8.writeFile (tmp </> "key") keyBytes

                step "a rotated password and admin secret: the role, a restart, and the old secret refused"
                C8.writeFile (tmp </> "password") "rotated-pw-4e1"
                C8.writeFile (tmp </> "admin") "rotated-admin-9c2"
                _ <- goesUp "the rotation"
                after <- invocation service
                assertBool "it was not restarted" (after /= before)
                request n "GET" "/health" [] "" >>= assertEqual "/health" 200
                request n "POST" "/channels" [adminHeader adminBytes] "{}" >>= assertEqual "the old secret" 403
                request n "POST" "/channels" [adminHeader "rotated-admin-9c2"] "{}" >>= assertEqual "the new secret" 200

                step "down stops it in a few seconds and keeps the database"
                started <- getPOSIXTime
                downs <- passes "down" runDownCapturing
                stopped <- getPOSIXTime
                assertEqual "down failed" [] (failures downs)
                assertBool ("down took " <> show (stopped - started)) (stopped - started < 9)
                (_, _, _) <- readProcessWithExitCode "systemctl" ["--user", "is-active", Text.unpack service] ""
                exists <- readProcessWithExitCode "podman" ["container", "exists", Text.unpack n.notifier_name] ""
                assertEqual "the container is still there" (ExitFailure 1) ((\(c, _, _) -> c) exists)
                there <- doesFileExist (Notifier.environmentPath n)
                assertBool "the environment file is still there" (not there)
                channels >>= assertEqual "the channels are gone" "3"

                step "up again, over the kept database"
                _ <- goesUp "the last pass"
                request n "GET" "/health" [] "" >>= assertEqual "/health" 200
                channels >>= assertEqual "" "3"

                step "without the admin secret: a restart, channels open on loopback, and nothing on the machine's other addresses"
                let unlocked = n{notifier_admin_secret_file = Nothing}
                _ <- goesUpAs unlocked "the pass without an admin secret"
                request n "GET" "/health" [] "" >>= assertEqual "/health" 200
                request n "POST" "/channels" [] "{}" >>= assertEqual "a channel without a secret" 200
                listening <- readProcessWithExitCode "ss" ["-Hltn", "sport = :" <> show port] ""
                assertEqual "what listens on the port" ["127.0.0.1:" <> show port] ((\(_, out, _) -> [w | l <- lines out, w <- take 1 (drop 3 (words l))]) listening)

                step "and with the secret again: channels need it"
                _ <- goesUp "the pass with the admin secret back"
                request n "POST" "/channels" [] "{}" >>= assertEqual "no secret" 403
                void (passes "the last down" runDownCapturing)
  where
    isIn needle hay = Text.pack needle `Text.isInfixOf` Text.pack hay
    adminHeader s = ("X-Notifier-Admin-Secret", s)
    randomKey = Base64Url.encodeUnpadded . SHA256.hash . C8.pack . show <$> ((,) <$> getPOSIXTime <*> getProcessID)

    failures reports = [Text.unpack act.shorthand <> ": " <> show e | UpDown.Failed act e <- reports]

    invocation service = do
        (_, out, _) <- readProcessWithExitCode "systemctl" ["--user", "show", Text.unpack service, "--property=InvocationID", "--value"] ""
        pure (Text.strip (Text.pack out))

    request :: Notifier -> C8.ByteString -> String -> [(HeaderName, C8.ByteString)] -> C8.ByteString -> IO Int
    request n method path headers body = do
        manager <- HTTP.newManager HTTP.defaultManagerSettings
        req <- HTTP.parseRequest ("http://127.0.0.1:" <> show n.notifier_port <> path)
        response <-
            HTTP.httpLbs
                req{HTTP.method = method, HTTP.requestHeaders = ("Content-Type", "application/json") : headers, HTTP.requestBody = HTTP.RequestBodyLBS (LByteString.fromStrict body)}
                manager
        pure (statusCode (HTTP.responseStatus response))

    -- whatever the case did, and without trusting the recipe's own down
    cleanup unitDir n = do
        let quiet cmd args = void (readProcessWithExitCode cmd args "")
        forM_ [Notifier.serviceContainer n, Notifier.migrateContainer n] $ \c -> do
            quiet "systemctl" ["--user", "stop", Text.unpack (Quadlet.serviceTarget c)]
            let file = unitDir </> takeName (Quadlet.quadletPath c)
            present <- doesFileExist file
            when present (removeFile file)
            quiet "podman" ["rm", "--force", "--ignore", Text.unpack (Text.dropEnd 8 (Quadlet.serviceTarget c))]
        quiet "systemctl" ["--user", "daemon-reload"]
        forM_ [Notifier.serviceContainer n, Notifier.migrateContainer n] $ \c ->
            quiet "systemctl" ["--user", "reset-failed", Text.unpack (Quadlet.serviceTarget c)]
    takeName = reverse . takeWhile (/= '/') . reverse

data Pg = Pg
    { pgName :: Text
    -- ^ the network; the container is NAME-pg
    , pgPort :: Int
    -- ^ on the host's loopback
    , pgPassfile :: FilePath
    }

adminSql :: Pg -> String -> String -> IO Text
adminSql pg db sql = do
    (code, out, err) <- readProcessWithExitCode "podman" ["exec", Text.unpack pg.pgName <> "-pg", "psql", "-U", "postgres", "-d", db, "-tAXc", sql] ""
    case code of
        ExitSuccess -> pure (Text.strip (Text.pack out))
        _ -> assertFailure ("psql: " <> err)

-- | A network and a Postgres on it, both under a name nothing real has, removed afterwards.
withPostgres :: FilePath -> (Pg -> IO a) -> IO a
withPostgres tmp act = do
    now <- getPOSIXTime
    pid <- getProcessID
    port <- freePort
    let name = "salmon-notifier-test-" <> showHex (floor (now * 1000000) :: Integer) "" <> "-" <> show pid
        super = "throwaway-superuser"
        passfile = tmp </> "pgpass"
        pg = Pg{pgName = Text.pack name, pgPort = port, pgPassfile = passfile}
    writeFile passfile ("*:*:*:postgres:" <> super <> "\n")
    setFileMode passfile 0o600
    bracket_ (must "podman" ["network", "create", name]) (quiet "podman" ["network", "rm", "--force", name]) $
        bracket_
            (must "podman" ["run", "--detach", "--pull=never", "--name", name <> "-pg", "--network", name, "--publish", "127.0.0.1:" <> show port <> ":5432", "--env", "POSTGRES_PASSWORD=" <> super, Text.unpack postgresImage])
            (quiet "podman" ["rm", "--force", "--volumes", "--ignore", name <> "-pg"])
            (waitFor (120 :: Int) name >> act pg)
  where
    quiet cmd args = void (readProcessWithExitCode cmd args "")
    must cmd args = do
        (code, _, err) <- readProcessWithExitCode cmd args ""
        when (code /= ExitSuccess) $ assertFailure (unwords (cmd : take 2 args) <> ": " <> err)
    -- over TCP: the image's first start answers on its socket only, then restarts
    waitFor 0 _ = assertFailure "the throwaway Postgres never answered"
    waitFor k name = do
        (code, _, _) <- readProcessWithExitCode "podman" ["exec", name <> "-pg", "pg_isready", "-q", "-h", "127.0.0.1"] ""
        when (code /= ExitSuccess) $ threadDelay 500000 >> waitFor (k - 1) name

-- | A loopback port that was free a moment ago.
freePort :: IO Int
freePort = bracket (Net.socket Net.AF_INET Net.Stream Net.defaultProtocol) Net.close $ \sock -> do
    Net.bind sock (Net.SockAddrInet 0 (Net.tupleToHostAddress (127, 0, 0, 1)))
    fromIntegral <$> Net.socketPort sock

postgresImage :: Text
postgresImage = "docker.io/library/postgres:16-alpine"

-- | The user's quadlet directory, or a loud skip when the machine lacks something.
withMachine :: (FilePath -> IO ()) -> IO ()
withMachine act = do
    uid <- getRealUserID
    tools <- mapM findExecutable ["podman", "psql"]
    generator <- doesFileExist "/usr/lib/systemd/user-generators/podman-user-generator"
    (code, out, _) <- readProcessWithExitCode "systemctl" ["--user", "is-system-running"] ""
    let manager = code == ExitSuccess || Text.strip (Text.pack out) `elem` ["degraded", "starting"]
        notifierImage = Notifier.imageReference (BuildFrom Notifier.pinnedSource)
    mayBuild <- lookupEnv "SALMON_TEST_BUCKETTE_NOTIFIER_BUILD"
    missing <- if any (== Nothing) tools then pure [] else filterMissing (postgresImage : [notifierImage | mayBuild == Nothing])
    case () of
        _
            | uid == 0 -> skip "running as root; this test is a user-scope one"
            | any (== Nothing) tools -> skip "`podman` or `psql` not found on PATH"
            | not generator -> skip "podman's quadlet user generator is not installed"
            | not manager -> skip "no `systemd --user` manager is answering"
            | image : _ <- missing -> skip (Text.unpack image <> " is not on this machine (this test pulls nothing, and builds only with SALMON_TEST_BUCKETTE_NOTIFIER_BUILD=1)")
            | otherwise -> do
                dir <- getXdgDirectory XdgConfig ("containers" </> "systemd")
                present <- doesDirectoryExist dir
                createDirectoryIfMissing True dir
                let key = Quadlet.watchKeyPath (Quadlet.container (Podman.ContainerName "any") notifierImage){Quadlet.containerUnitDir = dir}
                keyed <- doesFileExist key
                act dir `finally` do
                    unless keyed $ doesFileExist key >>= \made -> when made (removeFile key)
                    unless present $ listDirectory dir >>= \left -> when (null left) (void (readProcessWithExitCode "rmdir" [dir] ""))
  where
    skip why = hPutStrLn stderr ("SKIPPED: " <> why <> "; SreBox.BucketteNotifier was not run against a real notifier")
    filterMissing = fmap concat . mapM (\i -> (\(c, _, _) -> [i | c /= ExitSuccess]) <$> readProcessWithExitCode "podman" ["image", "exists", Text.unpack i] "")
