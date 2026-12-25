{- | "SreBox.OpenBao" and agents-exe's keys from it.

__Layer 0__: the declaration, its refusals, the policies, what is rendered.

__Layer 2__ ('serverTests'): a real OpenBao, as its image, in a rootless
container of this user's own systemd, with key pairs made for the run. Its
quadlet is in a directory of its own below the user's, so that no other test's
quadlets, nor their digest key, are touched. The life of a store: initialised,
opened, set up, restarted, its clients changed, backed up, taken down, lost,
restored; with agents-exe's key file put together from it, and a search for
every secret of the run in all that was said and written. Skipped loudly
without podman, its user generator, a user systemd, @gpg@ or the image.
-}
module Test.OpenBaoSpec (tests, serverTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forM, forM_, unless, void, when)
import Data.Aeson (Value (..), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Crypto.Hash.SHA256 as SHA256
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isLeft, isRight)
import Data.Functor.Identity (runIdentity)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.HTTP.Types as HTTP
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import System.Directory (XdgDirectory (XdgConfig), createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, getXdgDirectory, listDirectory, removePathForcibly, renameDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import System.Posix.User (getRealUserID)
import System.Process (CreateProcess (cwd, env), proc)
import System.Process.ByteString (readCreateProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, testCaseSteps)
import Test.Tasty.QuickCheck (Gen, chooseInt, counterexample, elements, forAll, listOf, oneof, sublistOf, testProperty, vectorOf, (===), (.&&.))

import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Eval (expand)
import Salmon.Reporter (silent)
import qualified SreBox.AgentsExe as AgentsExe
import SreBox.OpenBao
import qualified SreBox.OpenBao.Client as Client

import Test.Harness (freeTcpPort, runDownCapturing, runUpCapturing, withTempDir)

-------------------------------------------------------------------------------

-- | Not a key: the first byte says "public key packet", which is all salmon looks at.
aPublicKey, aPrivateKey :: ByteString
aPublicKey = "\x98\x33" <> C8.replicate 60 'k'
aPrivateKey = "\x94\x33" <> "zq-private" <> C8.replicate 60 'k'

declared :: Bao
declared =
    Bao
        { bao_name = "openbao"
        , bao_image = defaultImage
        , bao_listen = "127.0.0.1"
        , bao_port = 8200
        , bao_holders = [holder n | n <- ["alice", "bob", "carol"]]
        , bao_threshold = 2
        , bao_root_holder = "alice"
        , bao_clients = [Client "agents-exe" ["agents-exe/*"] [], Client "operator" [] ["agents-exe/*", "backup/key"]]
        }

holder :: Text -> Holder
holder n = Holder n Nothing (Just (Text.decodeUtf8 (Base64.encode aPublicKey)))

extensions :: Place -> Bao -> [Act Extension]
extensions p = Map.elems . Dag.dagNodes . Dag.foldDag Dag.sameRepresentative . runIdentity . expand . baoOpAt silent p

tests :: TestTree
tests =
    testGroup
        "SreBox.OpenBao (Layer 0)"
        [ testCase "a declaration needs holders and says the rest itself; an unknown field is refused" $ do
            let given = "{\"holders\":[{\"name\":\"alice\",\"key_file\":\"a.pub\"}],\"threshold\":1,\"root_holder\":\"alice\",\"clients\":[{\"name\":\"a\",\"reads\":[\"x/y\"]}]}"
            case Aeson.eitherDecode given of
                Left why -> assertFailure why
                Right b -> do
                    assertEqual "" ("openbao", defaultImage, "127.0.0.1", 8200) (b.bao_name, b.bao_image, b.bao_listen, b.bao_port)
                    assertEqual "" [Client "a" ["x/y"] []] b.bao_clients
                    assertBool "its key was not read" (any ("a.pub was not read" `Text.isInfixOf`) (baoProblems b))
            forM_ ["{\"holders\":[],\"threshold\":1,\"root_holder\":\"a\",\"root_token\":\"x\"}", "{\"threshold\":1}"] $ \s ->
                assertBool (show s) (isLeft (Aeson.eitherDecode s :: Either String Bao))
        , testProperty "a declaration survives its JSON" $ forAll anyBao $ \b -> baoProblems b === [] .&&. Aeson.decode (Aeson.encode b) === Just b
        , testCase "what cannot work, or would give somebody more than declared, is refused" $ do
            assertEqual "" [] (baoProblems declared)
            let bad what f = assertBool what (not (null (baoProblems (f declared))))
                client c = \b -> b{bao_clients = c : b.bao_clients}
            bad "another service's directories" (\b -> b{bao_name = "nginx"})
            bad "a path for a name" (\b -> b{bao_name = "openbao/../x"})
            bad "an image without a tag" (\b -> b{bao_image = "ghcr.io/openbao/openbao"})
            bad "a line in the unit" (\b -> b{bao_image = "ghcr.io/a/b:1\nExec=x"})
            bad "every address" (\b -> b{bao_listen = "0.0.0.0"})
            bad "a name for an address" (\b -> b{bao_listen = "localhost"})
            bad "no holder" (\b -> b{bao_holders = []})
            bad "a holder twice" (\b -> b{bao_holders = [holder "alice", holder "alice"]})
            bad "a holder without a key" (\b -> b{bao_holders = Holder "dan" Nothing Nothing : b.bao_holders})
            bad "one of three opens it" (\b -> b{bao_threshold = 1})
            bad "four of three" (\b -> b{bao_threshold = 4})
            bad "a root token for nobody" (\b -> b{bao_root_holder = "dan"})
            bad "the keeper's name" (client (Client "keeper" ["x"] []))
            bad "a client for nothing" (client (Client "x" [] []))
            forM_ ["*", "a/*/b", "+/a", "a\" { }", "../a", "a/../b", "/a", "a/", "a//b", "", "a b", "a?x"] $ \p -> do
                bad (Text.unpack p) (client (Client "x" [p] []))
                bad (Text.unpack p) (client (Client "x" [] [p]))
            assertEqual "one holder alone" [] (baoProblems declared{bao_holders = [holder "alice"], bao_threshold = 1})
        , testCase "a public key in any of gpg's forms is the same one, and a private one is not taken nor repeated" $ do
            let there = Right (Text.decodeUtf8 (Base64.encode aPublicKey))
                armour kind raw = C8.unlines (["-----BEGIN PGP " <> kind <> " KEY BLOCK-----", "Comment: x", ""] <> linesOf (Base64.encode raw) <> ["=abcd", "-----END PGP " <> kind <> " KEY BLOCK-----"])
                linesOf b = if ByteString.null b then [] else let (x, y) = ByteString.splitAt 64 b in x : linesOf y
            forM_ [aPublicKey, Base64.encode aPublicKey, Base64.encode aPublicKey <> "\n", armour "PUBLIC" aPublicKey] $ \form -> assertEqual (show form) there (publicKeyText form)
            forM_ [aPrivateKey, Base64.encode aPrivateKey, armour "PRIVATE" aPrivateKey, armour "PUBLIC" aPrivateKey, "", "zq", C8.replicate 100 'z'] $ \form ->
                case publicKeyText form of
                    Right _ -> assertFailure (show form)
                    Left why -> assertBool (Text.unpack why) (not ("zq" `Text.isInfixOf` why || Text.decodeUtf8 (Base64.encode "zq-private") `Text.isInfixOf` why))
        , testProperty "a policy has the declared paths, reading apart from writing, and no other" $ forAll anyBao $ \b ->
            let rules :: Client -> [(Text, [Text])]
                rules c = [(Text.takeWhile (/= '"') p, words' (Text.dropWhile (/= '[') p)) | l <- Text.lines (policyOf c), Just p <- [Text.stripPrefix "path \"" l]]
                words' = filter (Text.any (`elem` ['a' .. 'z'])) . Text.split (not . (`elem` ['a' .. 'z']))
                secrets, wanted :: Client -> Map.Map Text [Text]
                secrets c = Map.fromList [(p, sort w) | (at, w) <- rules c, Just p <- [Text.stripPrefix "kv/data/" at]]
                others :: Client -> [Text]
                others c = sort [at | (at, _) <- rules c, not ("kv/" `Text.isPrefixOf` at)]
                wanted c = Map.map sort (Map.fromListWith (\x y -> nub (x <> y)) ([(p, ["read"]) | p <- c.client_reads] <> [(p, ["create", "patch", "update"]) | p <- c.client_writes]))
             in counterexample (show (map policyOf b.bao_clients)) $
                    map secrets b.bao_clients === map wanted b.bao_clients
                        .&&. map others b.bao_clients === [sort ["auth/approle/role/salmon-" <> c.client_name, "auth/token/revoke-self", "sys/policies/acl/salmon-" <> c.client_name] | c <- b.bao_clients]
        , testCase "the keeper reads no secret, and its tokens like all others are short" $ do
            let policy = maybe "" id (lookup keeper (allClients declared))
            assertBool (Text.unpack policy) (not ("kv/" `Text.isInfixOf` policy) && not ("sudo" `Text.isInfixOf` policy))
            assertBool "" ("generate-root-token" `Text.isInfixOf` policy)
            forM_ [("token_ttl", Number 120), ("token_max_ttl", Number 120), ("token_no_default_policy", Bool True)] $ \(k, v) -> assertEqual (show k) (Just v) (field [k] (roleOf "x"))
        , testCase "TLS and the audit log are always on, and nothing is reachable from elsewhere" $ do
            let c = serverConfig declared
                unit = Quadlet.renderContainer (containerOf (systemPlace "openbao") declared)
                has t = assertBool (Text.unpack t <> "\nis not in\n" <> Text.unpack unit) (t `elem` Text.lines unit)
            assertBool "" (not ("tls_disable" `isInfixOf` show c) && "tls_key_file" `isInfixOf` show c && "/openbao/logs/audit.log" `isInfixOf` show c)
            mapM_ has ["PublishPort=127.0.0.1:8200:8200/tcp", "DropCapability=ALL", "ReadOnly=true", "NoNewPrivileges=true", "Volume=/var/lib/openbao/store:/openbao/file:rw", "Volume=/var/lib/openbao/tls:/openbao/tls:ro"]
        , testCase "run down keeps the store, the log, the certificate, the credentials and the record" $ withTempDir $ \dir -> do
            let p = placeIn dir "openbao-x"
                kept = [clientsDir p </> "a.json", handoverDir p </> "a", recordPath p, auditPath p, dir </> "state/store/x", dir </> "state/tls/key.pem"]
            forM_ [clientsDir p, handoverDir p, dir </> "state/audit", dir </> "state/store", dir </> "state/tls"] (createDirectoryIfMissing True)
            forM_ kept $ \f -> writeFile f "x"
            forM_ (extensions p declared) $ \act -> unless (act.shorthand `elem` ["podman-quadlet", "file-contents"]) act.extension.down
            left <- mapM doesFileExist kept
            assertEqual "" (map (const True) kept) left
        , testCase "nothing private is asked for, and the steps name no secret" $ do
            let texts = [t | act <- extensions (systemPlace "openbao") declared, t <- act.extension.help : act.extension.notes]
            assertBool "the shares are encrypted, as said" (any ("encrypted by OpenBao to its holder's public key" `Text.isInfixOf`) texts)
            assertBool "" (not (any ("asks for" `Text.isPrefixOf`) texts))
        , testCase "an invalid declaration is one node that throws" $ do
            let acts = extensions (systemPlace "openbao") declared{bao_holders = []}
            assertEqual "" 1 (length acts)
            r <- try (mapM_ (.extension.up) acts) :: IO (Either SomeException ())
            assertBool "" (isLeft r)
        , testCase "a credential does not show, and a refusal says nothing of the file" $ withTempDir $ \dir -> do
            let c = Client.Credential (Client.Server "https://127.0.0.1:1" "x") "zq-role" "zq-secret"
            assertBool (show c) (not ("zq" `isInfixOf` show c))
            assertBool "" (not ("zq" `isInfixOf` show (Client.token "zq-token")))
            ByteString.writeFile (dir </> "c.json") (Client.credentialBytes c)
            assertEqual "" (Right c) =<< Client.readCredential (dir </> "c.json")
            writeFile (dir </> "d.json") "{\"secret_id\":\"zq-secret\"}"
            got <- Client.readCredential (dir </> "d.json")
            assertBool (show got) (isLeft got && not ("zq" `isInfixOf` show got))
            assertEqual "" [Nothing, Nothing, Nothing] (map (fmap Client.tokenBytes . Client.token) ["", " \n", "a b"])
        ]

placeIn :: FilePath -> FilePath -> Place
placeIn dir units = Place Systemd.User units (dir </> "etc") (dir </> "state") (dir </> "run")

field :: [Text] -> Value -> Maybe Value
field path v = foldl (\x k -> case x of Just (Object o) -> KeyMap.lookup (Key.fromText k) o; _ -> Nothing) (Just v) path

anyBao :: Gen Bao
anyBao = do
    n <- chooseInt (1, 5)
    threshold <- chooseInt (min 2 n, n)
    let names = take n ["alice", "bob", "carol", "dan", "eve"]
    root <- elements names
    clients <- sublistOf ["agents-exe", "operator", "ci", "x1"]
    made <- forM clients $ \c -> do
        reads_ <- listOf secret
        writes <- if null reads_ then (:) <$> secret <*> listOf secret else listOf secret
        pure (Client c reads_ writes)
    pure declared{bao_holders = map holder names, bao_threshold = threshold, bao_root_holder = root, bao_clients = made}
  where
    secret = do
        path <- Text.intercalate "/" <$> (chooseInt (1, 3) >>= \k -> vectorOf k (elements ["a", "b", "llm-1", "x.y", "K_2"]))
        oneof [pure path, pure (path <> "/*")]

-------------------------------------------------------------------------------

serverTests :: TestTree
serverTests =
    testCaseSteps "SreBox.OpenBao (Layer 2, a real server in a rootless container): opened, set up, restarted, changed, backed up, lost, restored; agents-exe's keys from it" $ \step ->
        withUnits $ \fresh -> withTempDir $ \dir -> life step fresh dir

life :: (String -> IO ()) -> IO (FilePath, Text) -> FilePath -> IO ()
life step fresh dir = do
    said <- newIORef []
    let gpgHome = dir </> "gpg"
        gpg args input = do
            (code, out, err) <- readCreateProcessWithExitCode (proc "gpg" (["--homedir", gpgHome, "--batch", "--quiet"] <> args)) input
            assertBool ("gpg " <> unwords args <> ": " <> C8.unpack err) (code == ExitSuccess)
            pure out
        people = ["alice", "bob", "carol"] :: [Text]
        opened file = ByteString.readFile file >>= gpg ["--decrypt"]
        up p b = do
            reports <- runUpCapturing (baoOpAt silent p b)
            modifyIORef' said (map show reports <>)
            pure reports
        good reports = assertEqual "" [] (failures reports <> waits reports)
        waitsFor what reports = do
            assertEqual "nothing failed" [] (failures reports)
            assertBool (show (waits reports)) (any (what `isInfixOf`) (waits reports) && length (waits reports) == 1)
        telling result = do
            modifyIORef' said (show result :)
            pure result
        ok result = either (assertFailure . Text.unpack) (const (pure ())) =<< telling =<< result
        no result = (\got -> assertBool (show got) (isLeft got)) =<< telling =<< result
        shareOf from who = opened (from </> Text.unpack who <> ".share.gpg")
        openWith p from whos = do
            answers <- forM whos $ \who -> telling =<< giveShare p =<< shareOf from who
            assertEqual "" (Right "OpenBao is open") (last answers)
        -- the token of the handover, given to the next run
        rootFrom p = do
            t <- opened (handoverDir p </> "root-token.gpg")
            ok (giveSetupToken p t)
            pure t
        newRoot p shares whos = do
            ok (startRootToken p)
            forM_ whos $ \who -> ok (giveRootShare p =<< shareOf shares who)
            rootFrom p

    createDirectory gpgHome
    setFileMode gpgHome 0o700
    keys <- forM people $ \who -> do
        _ <- gpg ["--passphrase", "", "--quick-gen-key", Text.unpack who <> "@example.org", "default", "default", "never"] ""
        either (assertFailure . Text.unpack) pure . publicKeyText =<< gpg ["--armor", "--export", Text.unpack who <> "@example.org"] ""

    (units, name) <- fresh
    port <- read . Text.unpack <$> freeTcpPort
    let p = placeIn (dir </> "one") units
        first =
            declared
                { bao_name = name
                , bao_port = port
                , bao_holders = [Holder who Nothing (Just k) | (who, k) <- zip people keys]
                }
        credential = credentialPath p
        fromBao c path = AgentsExe.FromOpenBao (AgentsExe.BaoSecret (credential c) path "value")
        reading c path = telling =<< AgentsExe.readKey (fromBao c path)
        llmKey = "zq-llm-key-4711" :: ByteString
        otherKey = "zq-other-key-0815" :: ByteString

    step "first run: initialised, every share and the root token encrypted, and it waits for the holders"
    waitsFor "holders give their shares" =<< up p first
    shares <- pure (dir </> "taken-home")
    files <- sort <$> listDirectory (handoverDir p)
    assertEqual "" ["alice.share.gpg", "bob.share.gpg", "carol.share.gpg", "root-token.gpg"] files
    forM_ files $ \f -> assertEqual f 0o600 . (`mod` 0o1000) . fileMode =<< getFileStatus (handoverDir p </> f)
    -- each holder takes theirs away
    createDirectory shares
    forM_ people $ \who -> let f = Text.unpack who <> ".share.gpg" in ByteString.readFile (handoverDir p </> f) >>= ByteString.writeFile (shares </> f)

    step "opened by two of three; what is no share, or a wrong one, does not"
    no (giveShare p "a b")
    ok (giveShare p =<< shareOf shares "alice")
    no (giveShare p (C8.replicate 66 'a'))
    waitsFor "holders give their shares" =<< up p first
    openWith p shares ["carol", "alice"]

    before <- containerId name

    step "set up with the root token, which is then revoked and in no file"
    waitsFor "a root token to set them up with" =<< up p first
    no (giveSetupToken p "zq-not-a-token")
    root <- rootFrom p
    good =<< up p first
    server <- either (assertFailure . Text.unpack) (pure . (.credential_server)) =<< Client.readCredential (credential "keeper")
    session <- either (assertFailure . show) pure =<< Client.connect server
    let asks t = Client.ask session (Client.token t) Client.GET "auth/token/lookup-self" Nothing
    assertEqual "" (Left (Client.Refused 403)) =<< asks (C8.strip root)
    gone <- mapM doesFileExist [setupTokenPath p, handoverDir p </> "root-token.gpg"]
    assertEqual "" [False, False] gone

    step "a second run does nothing"
    again <- up p first
    good again
    assertEqual "" [] [s | UpDown.Eval act <- again, let s = show act.shorthand, any (`isInfixOf` s) ["openbao", "question", "quadlet"], s `notElem` ["\"openbao-files\"", "\"podman-quadlet-dir\""]]
    assertEqual "" before =<< containerId name

    step "a writer writes and does not read, a reader reads its own paths and nothing else"
    ok (putValue (credential "operator") "agents-exe/main" "value" "zq-first-value")
    ok (putValue (credential "operator") "agents-exe/main" "note" "kept")
    ok (putValue (credential "operator") "agents-exe/main" "value" (llmKey <> "\n"))
    ok (putValue (credential "operator") "backup/key" "value" otherKey)
    assertEqual "" (Right llmKey) =<< reading "agents-exe" "agents-exe/main"
    noted <- AgentsExe.readKey (AgentsExe.FromOpenBao (AgentsExe.BaoSecret (credential "agents-exe") "agents-exe/main" "note"))
    assertEqual "the other field is still there" (Right "kept") noted
    forM_ [("agents-exe", "backup/key"), ("agents-exe", "agents-exe/missing"), ("operator", "agents-exe/main"), ("keeper", "agents-exe/main"), ("nobody", "agents-exe/main")] $ \(c, path) -> no (AgentsExe.readKey (fromBao c path))
    no (putValue (credential "agents-exe") "agents-exe/main" "value" "zq-mine")
    no (putValue (credential "operator") "elsewhere/x" "value" "zq-mine")
    no (putValue (credential "operator") "agents-exe/../backup/key" "value" "zq-mine")

    step "agents-exe's key file, put together from it"
    let agents = [AgentsExe.Key "main" (fromBao "agents-exe" "agents-exe/main")]
    assembled <- AgentsExe.keyFileBytes <$> forM agents (\k -> AgentsExe.readKey k.key_from >>= either (assertFailure . Text.unpack) (pure . (,) k.key_id))
    assertEqual "" (Just (Aeson.object ["keys" .= [Aeson.object ["id" .= ("main" :: Text), "value" .= Text.decodeUtf8 llmKey]]])) (Aeson.decodeStrict assembled)
    askedWith (dir </> "agents") assembled step

    step "a restart seals it: agents-exe's key is refused with the reason, and a run waits for the holders"
    (code, _, _) <- readCreateProcessWithExitCode (proc "systemctl" ["--user", "restart", Text.unpack name <> ".service"]) ""
    assertEqual "" ExitSuccess code
    sealedNow <- until' (either (const False) ((.seal_sealed)) <$> Client.sealOf session)
    assertBool "it came back open" sealedNow
    refused <- reading "agents-exe" "agents-exe/main"
    assertBool (show refused) (either ("sealed" `Text.isInfixOf`) (const False) refused)
    waitsFor "holders give their shares" =<< up p first
    openWith p shares ["bob", "carol"]
    good =<< up p first
    assertEqual "" (Right llmKey) =<< reading "agents-exe" "agents-exe/main"

    step "other clients take another root token, which two holders make; who is left out is shut out"
    old <- ByteString.readFile (credential "operator")
    let second = first{bao_clients = [Client "agents-exe" ["agents-exe/main"] [], Client "ci" ["backup/key"] []]}
    waitsFor "a root token to set them up with" =<< up p second
    no (giveRootShare p =<< shareOf shares "alice")
    root2 <- newRoot p shares ["alice", "bob"]
    good =<< up p second
    assertEqual "" (Left (Client.Refused 403)) =<< asks (C8.strip root2)
    ByteString.writeFile (dir </> "operator.json") old
    no (putValue (dir </> "operator.json") "agents-exe/main" "value" "zq-mine")
    assertBool "its file is gone" . not =<< doesFileExist (credential "operator")
    assertEqual "" (Right otherKey) =<< reading "ci" "backup/key"
    assertEqual "" (Right llmKey) =<< reading "agents-exe" "agents-exe/main"

    step "a root token given with nothing to change is revoked and removed all the same"
    idle <- newRoot p shares ["carol", "bob"]
    good =<< up p second
    assertEqual "" (Left (Client.Refused 403)) =<< asks (C8.strip idle)
    assertEqual "" [False, False] =<< mapM doesFileExist [setupTokenPath p, handoverDir p </> "root-token.gpg"]

    step "a backup; run down, and up again: the same store, sealed"
    ok (takeBackup p (dir </> "backup"))
    no (takeBackup p (dir </> "backup"))
    down <- runDownCapturing (baoOpAt silent p second)
    modifyIORef' said (map show down <>)
    assertEqual "" [] (failures down)
    assertEqual "" "" =<< containerId name
    waitsFor "holders give their shares" =<< up p second
    openWith p shares ["alice", "bob"]
    good =<< up p second

    step "its data lost: refused, and not initialised again"
    _ <- runDownCapturing (baoOpAt silent p second)
    renameDirectory (dir </> "one/state/store") (dir </> "one/state/store.lost")
    lost <- up p second
    assertBool (show (failures lost)) (any ("Nothing is initialised again" `isInfixOf`) (failures lost))
    assertEqual "" (Right False) . fmap (.seal_initialised) =<< Client.sealOf session
    _ <- runDownCapturing (baoOpAt silent p second)

    step "on another machine: initialised, opened, and the backup restored; the old shares open it"
    (units2, name2) <- fresh
    port2 <- read . Text.unpack <$> freeTcpPort
    let q = placeIn (dir </> "two") units2
        third = second{bao_name = name2, bao_port = port2}
    waitsFor "holders give their shares" =<< up q third
    openWith q (handoverDir q) ["alice", "bob"]
    no (restoreBackup q (dir </> "backup"))
    _ <- rootFrom q
    ok (restoreBackup q (dir </> "backup"))
    -- at once: it is sealed when restoreBackup says so
    openWith q shares ["alice", "carol"]
    waitsFor "a root token to set them up with" =<< up q third
    root3 <- newRoot q shares ["bob", "carol"]
    good =<< up q third
    assertEqual "" (Right llmKey) =<< AgentsExe.readKey (AgentsExe.FromOpenBao (AgentsExe.BaoSecret (credentialPath q "agents-exe") "agents-exe/main" "value"))
    -- a store with something in it is not written over
    no (restoreBackup q (dir </> "backup"))

    step "no secret of all this in what was said, in the units, the containers' logs, the audit log or another file"
    alice <- shareOf shares "alice"
    credentials <- mapM (fmap (either (const "") (Text.encodeUtf8 . (.credential_secret))) . Client.readCredential) ([credentialPath q c | c <- ["agents-exe", "ci", "keeper"]] <> [credential "agents-exe", dir </> "operator.json"])
    logs <- forM [name, name2] $ \n -> (\(_, out, err) -> out <> err) <$> readCreateProcessWithExitCode (proc "journalctl" ["--user", "--no-pager", "-u", Text.unpack n <> ".service"]) ""
    unitFiles <- mapM ByteString.readFile . filter (not . ("salmon-watch" `isInfixOf`)) =<< filesBelow units2
    inOne <- filesBelow (dir </> "one")
    inTwo <- filesBelow (dir </> "two")
    contents <- mapM ByteString.readFile [f | f <- inOne <> inTwo, not ("/clients/" `isInfixOf` f)]
    audited <- mapM (ByteString.readFile . auditPath) [p, q]
    assertBool "the audit log is empty" (all ((> 1000) . ByteString.length) audited)
    -- the search is over what it says it is over
    assertBool "the containers' logs were not read" (all ("core: " `ByteString.isInfixOf`) logs)
    assertBool "the units were not read" (any ("ReadOnly=true" `ByteString.isInfixOf`) unitFiles)
    heard <- C8.pack . unlines <$> readIORef said
    let secrets = filter (not . ByteString.null) ([llmKey, otherKey, "zq-first-value", "zq-mine", "zq-not-a-token", C8.strip root, C8.strip root2, C8.strip root3, C8.strip idle, C8.strip alice] <> credentials)
        forms s = [s, Base64.encode s, Base16.encode s, SHA256.hash s, Base16.encode (SHA256.hash s), Base64.encode (SHA256.hash s)]
        everything = heard : logs <> unitFiles <> contents
    assertEqual "one role, one token, one share each at least" True (length secrets >= 14)
    forM_ (zip [1 :: Int ..] secrets) $ \(i, s) -> forM_ (zip ["itself", "base64", "hex", "sha256", "sha256 hex", "sha256 base64"] (forms s)) $ \(form, f) ->
        -- the readers' answers above are in what the test heard, not in what salmon said
        assertBool ("secret " <> show i <> " as " <> form <> " is somewhere") (not (any (f `ByteString.isInfixOf`) (if i <= 2 && form == "itself" then logs <> unitFiles <> contents else everything)))
  where
    until' probe = go (100 :: Int)
      where
        go 0 = pure False
        go n = probe >>= \yes -> if yes then pure True else threadDelay 200000 >> go (n - 1)

{- | The real agents-exe, if there is one, against a stand-in for an LLM
service: the key it sends is the one of the store, and an endpoint declared
without one is asked without authentication.
-}
askedWith :: FilePath -> ByteString -> (String -> IO ()) -> IO ()
askedWith dir assembled step = do
    found <- findExecutable "agents-exe"
    case found of
        Nothing -> hPutStrLn stderr "SKIPPED: no agents-exe on PATH; the key file was not read by it"
        Just exe -> do
            sent <- newIORef []
            let service request respond = do
                    _ <- Wai.strictRequestBody request
                    modifyIORef' sent (lookup HTTP.hAuthorization (Wai.requestHeaders request) :)
                    respond (Wai.responseLBS HTTP.status200 [(HTTP.hContentType, "application/json")] "{\"id\":\"x\",\"object\":\"chat.completion\",\"created\":1,\"model\":\"m\",\"choices\":[{\"index\":0,\"finish_reason\":\"stop\",\"message\":{\"role\":\"assistant\",\"content\":\"hello\"}}],\"usage\":{\"prompt_tokens\":1,\"completion_tokens\":1,\"total_tokens\":2}}")
            createDirectoryIfMissing True (dir </> "home/.config/agents-exe/sessions")
            ByteString.writeFile (dir </> "keys.json") assembled
            Warp.testWithApplication (pure service) $ \port ->
                forM_ [Just "main", Nothing] $ \key -> do
                    let agent = AgentsExe.Agent "chat" "answers" ["You answer."] "llm" "m" Nothing Nothing Nothing Nothing
                        a = AgentsExe.Agents "agents-exe" "https://agents.example.org" exe 8377 "www-data" [AgentsExe.Endpoint "llm" (Text.pack ("http://127.0.0.1:" <> show port <> "/v1")) key Nothing] [] [agent] Nothing
                    ByteString.writeFile (dir </> "chat.tramaj") (Text.encodeUtf8 (AgentsExe.templateOf agent))
                    LByteString.writeFile (dir </> "params.json") (Aeson.encode (AgentsExe.paramsValue a))
                    (code, out, err) <- readCreateProcessWithExitCode (proc exe ["--api-keys", dir </> "keys.json", "--agent-file", dir </> "chat.tramaj", "--params-file", dir </> "params.json", "run", "-p", "hi"]){env = Just [("HOME", dir </> "home"), ("PATH", "/usr/bin:/bin")], cwd = Just dir} ""
                    assertBool (C8.unpack (out <> err)) (code == ExitSuccess && "hello" `ByteString.isInfixOf` out)
            got <- reverse <$> readIORef sent
            step "agents-exe sent the store's key, and none for an endpoint without one"
            assertEqual "" [Just "Bearer zq-llm-key-4711", Nothing] got

failures, waits :: [UpDown.Report Extension] -> [String]
failures reports = [show act.shorthand <> ": " <> show e | UpDown.Failed act e <- reports]
waits reports = [show act.shorthand <> ": " <> show w | UpDown.Waiting act w <- reports]

containerId :: Text -> IO ByteString
containerId name = (\(_, out, _) -> C8.strip out) <$> readCreateProcessWithExitCode (proc "podman" ["ps", "--quiet", "--no-trunc", "--filter", "name=^" <> Text.unpack name <> "$"]) ""

filesBelow :: FilePath -> IO [FilePath]
filesBelow dir = do
    names <- map (dir </>) <$> listDirectory dir
    concat <$> forM names (\n -> doesDirectoryExist n >>= \d -> if d then filesBelow n else (\f -> [n | f]) <$> doesFileExist n)

{- | Gives directories for quadlets and the names of their containers, or skips
loudly. Everything under those names is stopped and removed at the end.
-}
withUnits :: (IO (FilePath, Text) -> IO ()) -> IO ()
withUnits act = do
    uid <- getRealUserID
    found <- mapM findExecutable ["podman", "gpg", "openssl"]
    generator <- doesFileExist "/usr/lib/systemd/user-generators/podman-user-generator"
    (_, manager, _) <- run "systemctl" ["--user", "is-system-running"]
    (image, _, _) <- if isJust (head' found) then run "podman" ["image", "exists", Text.unpack defaultImage] else pure (ExitFailure 1, "", "")
    let missing =
            ["not as root" | uid == 0]
                <> ["no " <> what | (what, Nothing) <- zip ["podman", "gpg", "openssl"] found]
                <> ["no podman-user-generator" | not generator]
                <> ["no `systemd --user`" | C8.strip manager `notElem` ["running", "degraded", "starting"]]
                <> [Text.unpack defaultImage <> " is not on this machine (`podman pull` it to run this test)" | image /= ExitSuccess]
    if not (null missing)
        then hPutStrLn stderr ("SKIPPED: " <> unwords missing <> "; OpenBao was not run")
        else do
            base <- (</> "containers" </> "systemd") <$> getXdgDirectory XdgConfig ""
            there <- doesDirectoryExist base
            made <- newIORef []
            bracket (pure ()) (const (cleanup made >> unless there (removeIfEmpty base))) $ \() -> act $ do
                Right port <- pure . Right =<< freeTcpPort
                let name = "openbao-test-" <> port
                    dir = base </> Text.unpack name
                createDirectoryIfMissing True dir
                modifyIORef' made ((dir, name) :)
                pure (dir, name)
  where
    head' = maybe Nothing id . foldr (\x _ -> Just x) Nothing
    run cmd args = do
        got <- try (readCreateProcessWithExitCode (proc cmd args) "") :: IO (Either IOError (ExitCode, ByteString, ByteString))
        pure (either (const (ExitFailure 127, "", "")) id got)
    cleanup made = do
        all' <- readIORef made
        forM_ all' $ \(dir, name) -> do
            void (run "systemctl" ["--user", "stop", Text.unpack name <> ".service"]) `finally` removePathForcibly dir
            void (run "podman" ["rm", "--force", "--ignore", Text.unpack name])
        void (run "systemctl" ["--user", "daemon-reload"])
        forM_ all' $ \(_, name) -> run "systemctl" ["--user", "reset-failed", Text.unpack name <> ".service"]
    removeIfEmpty dir = do
        there <- doesDirectoryExist dir
        when there $ listDirectory dir >>= \xs -> when (null xs) (removePathForcibly dir)
