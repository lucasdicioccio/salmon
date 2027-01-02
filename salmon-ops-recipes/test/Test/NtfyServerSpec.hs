{-# LANGUAGE OverloadedStrings #-}

{- | "SreBox.NtfyServer".

Layer 0: the two files as rendered, what is refused, the graph, and the logins:
made once, kept, never said.

__Layer 2__ ('serverTests'): a real ntfy, the pinned image, in a rootless
container of this user's own systemd. Who may do what, over HTTP; the request
that goes upstream, seen by a stand-in for ntfy.sh; a restart; and a search for
the secrets in the reports, the unit, the journal and @podman inspect@. Skipped loudly
without podman, its user generator, a user systemd or the image.
-}
module Test.NtfyServerSpec (tests, serverTests) where

import Control.Exception (IOException, SomeException, bracket, finally, try)
import Control.Monad (forM_, unless, void)
import Crypto.KDF.BCrypt (validatePassword)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isLeft)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Types as HTTP
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import System.Directory (XdgDirectory (XdgConfig), createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, getXdgDirectory, listDirectory, removeFile, removePathForcibly)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import System.Posix.User (getEffectiveGroupID, getEffectiveUserID, getGroupEntryForID, getRealUserID, getUserEntryForID, groupName, userName)
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (proc)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, testCaseSteps)
import Test.Tasty.QuickCheck (Gen, choose, counterexample, elements, forAll, listOf1, resize, suchThat, testProperty, vectorOf, (===), (.&&.))

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)
import SreBox.NtfyServer
import Test.Harness (freeTcpPort, runDown, runUp, runUpCapturing, withTempDir)

declared :: Ntfy
declared =
    Ntfy
        { ntfy_name = "ntfy"
        , ntfy_image = pinned
        , ntfy_base_url = "https://ntfy.example.org"
        , ntfy_loopback_port = 9020
        , ntfy_topics = "alerts-"
        , ntfy_reader = "phone"
        , ntfy_writer = "watcher"
        , ntfy_upstream = Just "https://ntfy.sh"
        }

-- v2.41.0
pinned :: Text
pinned = "docker.io/binwiederhier/ntfy:v2.41.0@sha256:08ef0c00ff7d0d6b2bbd706944fdd3e0da30f317905426ffbc76c3d73d33cb90"

logins :: Logins
logins = Logins (hashOf 'a') (hashOf 'b') ("tk_" <> Text.replicate 29 "t")

hashOf :: Char -> Text
hashOf c = "$2b$10$" <> Text.replicate 53 (Text.singleton c)

tests :: TestTree
tests =
    testGroup
        "SreBox.NtfyServer"
        [ testCase "the configuration" $
            assertEqual
                ""
                ( Text.unlines
                    [ "# written by salmon (SreBox.NtfyServer); edits are overwritten"
                    , "base-url: \"https://ntfy.example.org\""
                    , "listen-http: \":8080\""
                    , "behind-proxy: true"
                    , "cache-file: \"/var/lib/ntfy/cache.db\""
                    , "cache-duration: \"12h\""
                    , "auth-file: \"/var/lib/ntfy/user.db\""
                    , "auth-default-access: \"deny-all\""
                    , "auth-users:"
                    , "  - \"phone:" <> hashOf 'a' <> ":user\""
                    , "  - \"watcher:" <> hashOf 'b' <> ":user\""
                    , "auth-access:"
                    , "  - \"phone:alerts-*:read-only\""
                    , "  - \"watcher:alerts-*:write-only\""
                    , "auth-tokens:"
                    , "  - \"watcher:tk_ttttttttttttttttttttttttttttt:salmon\""
                    , "web-root: \"disable\""
                    , "enable-signup: false"
                    , "enable-login: false"
                    , "enable-reservations: false"
                    , "upstream-base-url: \"https://ntfy.sh\""
                    ]
                )
                (settings declared logins)
        , testCase "without an upstream nothing says one" $
            assertBool "" (not ("upstream" `Text.isInfixOf` settings declared{ntfy_upstream = Nothing} logins))
        , testCase "the quadlet: the account's own, on the loopback, with nothing it does not need" $ do
            let c = containerOf (machinePlaces declared) declared
            assertEqual "" [] (Quadlet.containerProblems c)
            assertEqual "a changed configuration restarts it" ["/etc/ntfy/server.yml"] (Quadlet.watchedFiles c)
            assertEqual "" "/var/lib/ntfy/.config/containers/systemd/ntfy.container" (Quadlet.quadletPath c)
            assertEqual "the one directory it makes" ["/var/lib/ntfy/server"] [Quadlet.bindHostPath b | b <- Quadlet.containerBinds c, Just _ <- [Quadlet.bindCreate b]]
            assertEqual
                ""
                ( Text.unlines
                    [ "[Unit]"
                    , "Description=container ntfy (salmon)"
                    , ""
                    , "[Container]"
                    , "ContainerName=ntfy"
                    , "Image=" <> pinned
                    , "Exec=serve"
                    , "PublishPort=127.0.0.1:9020:8080/tcp"
                    , "Volume=/etc/ntfy/server.yml:/etc/ntfy/server.yml:ro"
                    , "Volume=/var/lib/ntfy/server:/var/lib/ntfy:rw"
                    , "UserNS=keep-id"
                    , "DropCapability=ALL"
                    , "ReadOnly=true"
                    , "NoNewPrivileges=true"
                    , ""
                    , "[Service]"
                    , "Restart=always"
                    , ""
                    , "[Install]"
                    , "WantedBy=default.target"
                    ]
                )
                (Quadlet.renderContainer c)
        , testCase "what is refused, each for one reason" $ do
            assertEqual "" [] (ntfyProblems declared)
            assertEqual "" [] (ntfyProblems declared{ntfy_upstream = Nothing})
            let one n = assertEqual (show n) 1 (length (ntfyProblems n))
            forM_ ["", "Ntfy", "1ntfy", "a b", "a/b", "../etc", Text.replicate 32 "a", "root", "www-data"] $ \x -> one declared{ntfy_name = x}
            forM_ ["docker.io/binwiederhier/ntfy:v2.41.0", "docker.io/binwiederhier/ntfy@sha256:08ef", "ntfy@sha256:" <> digest, "docker.io/a b@sha256:" <> digest, ""] $ \x -> one declared{ntfy_image = x}
            forM_ ["http://ntfy.example.org", "https://", "https://ntfy.example.org/", "https://ntfy.example.org/x", "https://a\"b", "https://u:p@h", "https://a..b"] $ \x -> do
                one declared{ntfy_base_url = x}
                one declared{ntfy_upstream = Just x}
            forM_ [0, 443, 1023, 65536] $ \x -> one declared{ntfy_loopback_port = x}
            forM_ ["", "*", "a*", "a:b", "a\"", "a_", "a b", Text.replicate 41 "a"] $ \x -> one declared{ntfy_topics = x}
            forM_ ["", "*", "everyone", "a:b", "a\nb", "Phone"] $ \x -> do
                one declared{ntfy_reader = x}
                one declared{ntfy_writer = x}
            one declared{ntfy_reader = "watcher"}
            one declared{ntfy_upstream = Just "https://ntfy.example.org"}
        , testCase "a wrong declaration is one node that throws, also as the account" $
            forM_ [OnMachine, InAccount] $ \how -> do
                let acts = actsOf (directiveOp silent (how declared{ntfy_topics = ""}))
                assertEqual "" ["ntfy-refused"] (map (.shorthand) acts)
                assertEqual "" False =<< runUp (directiveOp silent (how declared{ntfy_topics = ""}))
        , testCase "a field that nobody knows is refused, and the rest is read back" $ do
            assertEqual "" (Just declared) (Aeson.decode (Aeson.encode declared))
            assertEqual "" (Just (InAccount declared)) (Aeson.decode (Aeson.encode (InAccount declared)))
            case Aeson.toJSON declared of
                Aeson.Object o -> do
                    assertEqual "" (Aeson.Success declared) (Aeson.fromJSON (Aeson.Object o))
                    case Aeson.fromJSON (Aeson.Object (KeyMap.insert "signup" (Aeson.Bool True) o)) :: Aeson.Result Ntfy of
                        Aeson.Error _ -> pure ()
                        Aeson.Success _ -> assertFailure "taken"
                _ -> assertFailure "not an object"
        , testCase "the order: account, logins and this program, then the container, then the question" $ do
            let dag = Dag.foldDag Dag.sameRepresentative (evalDeps (ntfyOp silent declared))
                under ref = [maybe "" (.shorthand) (Map.lookup r (Dag.dagNodes dag)) | r <- Map.findWithDefault [] ref (Dag.dagDependencies dag)]
            assertEqual "" ["ntfy-container"] (under (mkRef "wait-until" ("ntfy-ntfy" :: Text)))
            let below = under (mkRef "ntfy-container" ("ntfy" :: Text))
            forM_ ["agents-podman-account", "ntfy-credentials", "file-copy"] $ \x -> assertBool (show below) (x `elem` below)
        , testCase "the logins: made once, each file its owner's, kept, and the configuration follows them" $ withTempDir $ \dir -> do
            p <- placesIn dir
            let node = credentials p declared
                up_ = assertBool "up" =<< runUp node
                asks = (.extension.check) (only node)
                files = mapM ByteString.readFile [passwordPath p, tokenPath p, configPath p]
            assertBool "nothing there" . (/= Success) =<< asks
            up_
            assertEqual "" Success =<< asks
            made <- files
            forM_ [(passwordPath p, 0o600), (tokenPath p, 0o600), (configPath p, 0o440)] $ \(f, m) -> assertEqual f m . (`mod` 0o1000) . fileMode =<< getFileStatus f
            password <- either (assertFailure . Text.unpack) pure . passwordIn =<< ByteString.readFile (passwordPath p)
            token <- either (assertFailure . Text.unpack) pure . tokenIn =<< ByteString.readFile (tokenPath p)
            config <- ByteString.readFile (configPath p)
            assertBool "the password is not in the configuration" (not (password `ByteString.isInfixOf` config))
            assertBool "the token is" (token `ByteString.isInfixOf` config)
            (h1, h2) <- maybe (assertFailure "no hashes") pure (hashesIn declared (Text.decodeUtf8 config))
            assertBool "" (validatePassword password (Text.encodeUtf8 h1))
            assertBool "the writer's is another" (not (validatePassword password (Text.encodeUtf8 h2)))
            up_
            assertEqual "a second time changes nothing" made =<< files
            -- a wider mode is seen and put right
            setFileMode (passwordPath p) 0o644
            assertBool "seen" . (/= Success) =<< asks
            up_
            assertEqual "" made =<< files
            assertEqual "" Success =<< asks
            -- a password taken away is another one, and the token stays
            removeFile (passwordPath p)
            assertBool "seen" . (/= Success) =<< asks
            up_
            again <- files
            assertEqual "" Success =<< asks
            assertEqual "" [False, True, False] (zipWith (==) made again)
            -- the configuration of another declaration is not this one's
            assertBool "seen" . (/= Success) =<< (.extension.check) (only (credentials p declared{ntfy_topics = "other-"}))
            assertBool "down" =<< runDown node
            assertEqual "" [True, True, False] =<< mapM doesFileExist [passwordPath p, tokenPath p, configPath p]
        , testCase "a file that cannot be used is left as it is, and not repeated" $ withTempDir $ \dir -> do
            p <- placesIn dir
            forM_ [(passwordPath p, "zq-short"), (passwordPath p, "zq with spaces in it, long"), (tokenPath p, "zq-not-a-token-zq-not-a-token"), (tokenPath p, "tk_zqzqzqzqzqzqzqzqzqzqzqzqzq\"z")] $ \(f, bytes) -> do
                ByteString.writeFile f bytes
                let node = credentials p declared
                said <- (.extension.check) (only node)
                reports <- runUpCapturing node
                assertBool "refused" (said /= Success && not (null (failuresOf reports)))
                assertBool (show said <> show reports) (not ("zq" `isInfixOf` (show said <> show reports)))
                assertEqual "" bytes =<< ByteString.readFile f
                assertEqual "no configuration" False =<< doesFileExist (configPath p)
                removeFile f
        , testCase "run down leaves the directories of what is kept, and does not fail over them" $ withTempDir $ \dir -> do
            let node = keptDir FS.noOwnership{FS.ownershipMode = Just 0o700} (dir </> "etc")
            assertBool "up" =<< runUp node
            writeFile (dir </> "etc" </> "reader-password") "x"
            assertBool "down" =<< runDown node
            assertEqual "" True =<< doesFileExist (dir </> "etc" </> "reader-password")
            let dirs = [act | act <- actsOf (ntfyOp silent declared), act.shorthand == "directory", "kept by run down" `elem` act.extension.notes]
            assertEqual "" (sort [mkRef "directory" ("/etc/ntfy" :: FilePath), mkRef "directory" ("/var/lib/ntfy" :: FilePath)]) (sort (map (.extension.ref) dirs))
        , testCase "a server that lets a stranger read is not one that is up" $
            forM_ [(200, 403, Success), (200, 200, Unknown), (500, 403, Unknown)] $ \(health, stranger, wanted) -> do
                let answer req respond = respond (Wai.responseLBS (HTTP.mkStatus (if Wai.rawPathInfo req == "/v1/health" then health else stranger) "") [] "")
                Warp.withApplication (pure answer) $ \port ->
                    assertEqual (show (health, stranger)) wanted =<< (.extension.check) (only (closedToStrangers declared{ntfy_loopback_port = port}))
        , testCase "an account that is there for something else is refused" $ do
            let account = [act | act <- actsOf (ntfyOp silent declared{ntfy_name = "daemon"}), act.shorthand == "ntfy-account"]
            assertEqual "" 1 (length account)
            r <- try (mapM_ (.extension.up) account) :: IO (Either IOException ())
            assertBool (show r) (isLeft r)
        , testCase "nothing that is made is in a report or in the graph" $ withTempDir $ \dir -> do
            p <- placesIn dir
            reports <- runUpCapturing (credentials p declared)
            secrets <- mapM (fmap (C8.unpack . C8.strip) . ByteString.readFile) [passwordPath p, tokenPath p]
            hashes <- maybe (assertFailure "no hashes") pure . hashesIn declared . Text.decodeUtf8 =<< ByteString.readFile (configPath p)
            let said = show reports <> concat [Text.unpack t | act <- actsOf (credentials p declared), t <- act.extension.help : act.extension.notes]
            forM_ (secrets <> [Text.unpack (fst hashes), Text.unpack (snd hashes)]) $ \s -> assertBool "said" (not (s `isInfixOf` said))
            assertEqual "" "Logins" (show logins)
        , testProperty "any random bytes make a token that ntfy takes, and a password that can be typed" $
            forAll (vectorOf 29 (choose (0, 255))) $ \ws ->
                let made = secretText (ByteString.pack ws)
                 in counterexample (show made) $
                        (either (const False) (== "tk_" <> made) (tokenIn ("tk_" <> made <> "\n")) && either (const False) (== made) (passwordIn made))
                            .&&. C8.all (`notElem` ("lo01" :: String)) made
        , testProperty "any declaration that is taken gives two rights below its topics and no others, and reads its hashes back" $
            forAll anyNtfy $ \n ->
                let text = Text.lines (settings n logins)
                    section name = takeWhile ("  - " `Text.isPrefixOf`) (drop 1 (dropWhile (/= name) text))
                 in counterexample (show n) $
                        ntfyProblems n === []
                            .&&. section "auth-access:"
                            === ["  - \"" <> n.ntfy_reader <> ":" <> n.ntfy_topics <> "*:read-only\"", "  - \"" <> n.ntfy_writer <> ":" <> n.ntfy_topics <> "*:write-only\""]
                            .&&. length (section "auth-users:")
                            === 2
                            .&&. length (section "auth-tokens:")
                            === 1
                            .&&. filter ("auth-default" `Text.isPrefixOf`) text
                            === ["auth-default-access: \"deny-all\""]
                            .&&. hashesIn n (settings n logins)
                            === Just (hashOf 'a', hashOf 'b')
        , testProperty "a character that would mean something in the configuration is refused wherever it is" $
            forAll ((,,) <$> anyNtfy <*> elements (":\"*\\\n#%{ _" :: String) <*> choose (0, 4 :: Int)) $ \(n, c, field) ->
                let put t = let (a, b) = Text.splitAt (Text.length t `div` 2) t in a <> Text.singleton c <> b
                    bad = case field of
                        0 -> n{ntfy_reader = put n.ntfy_reader}
                        1 -> n{ntfy_writer = put n.ntfy_writer}
                        2 -> n{ntfy_topics = put n.ntfy_topics}
                        3 -> n{ntfy_base_url = n.ntfy_base_url <> Text.singleton c}
                        _ -> n{ntfy_upstream = Just ("https://up" <> Text.singleton c <> "stream.example")}
                 in counterexample (show bad) (not (null (ntfyProblems bad)))
        ]
  where
    digest = Text.replicate 64 "0"

anyNtfy :: Gen Ntfy
anyNtfy = do
    reader_ <- user
    writer_ <- user `suchThat` (/= reader_)
    topics <- Text.pack <$> resize 20 (listOf1 (elements (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "-")))
    upstream <- elements [Nothing, Just "https://ntfy.sh"]
    port <- choose (1024, 65535)
    pure declared{ntfy_reader = reader_, ntfy_writer = writer_, ntfy_topics = topics, ntfy_upstream = upstream, ntfy_loopback_port = port}
  where
    user = (\c cs -> Text.pack (c : cs)) <$> elements ['a' .. 'z'] <*> resize 20 (listOf1 (elements (['a' .. 'z'] <> ['0' .. '9'] <> "-"))) `suchThat` (/= "veryone")

actsOf :: Op -> [Act Extension]
actsOf o = Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps o)))

-- | The extension of the one node.
only :: Op -> Act Extension
only o = case actsOf o of
    [a] -> a
    as -> error (show (map (.shorthand) as))

failuresOf :: [UpDown.Report Extension] -> [String]
failuresOf rs = [show r | r@UpDown.Failed{} <- rs]

placesIn :: FilePath -> IO Places
placesIn dir = do
    me <- Text.pack . userName <$> (getUserEntryForID =<< getEffectiveUserID)
    mine <- Text.pack . groupName <$> (getGroupEntryForID =<< getEffectiveGroupID)
    createDirectoryIfMissing True (dir </> "etc")
    createDirectoryIfMissing True (dir </> "home")
    pure (Places (dir </> "etc") (dir </> "home") (dir </> "units") me mine)

-------------------------------------------------------------------------------

serverTests :: TestTree
serverTests =
    testCaseSteps "SreBox.NtfyServer (Layer 2, a real server in a rootless container): who may do what, what goes upstream, a restart, and no secret said" $ \step ->
        withUnit $ \units name -> withTempDir $ \dir -> do
            got <- newIORef []
            Warp.withApplication (pure (standIn got)) $ \upstreamPort -> do
                port <- freeTcpPort
                places <- placesIn dir
                let p = places{place_units = units}
                    n = declared{ntfy_name = name, ntfy_loopback_port = read (Text.unpack port), ntfy_upstream = Just ("http://127.0.0.1:" <> tshow upstreamPort)}
                    -- the container's own loopback leads to the stand-in's port, and to no other
                    c = (containerOf p n){Quadlet.containerNetwork = Just ("pasta:-T," <> tshow upstreamPort)}
                    container = Quadlet.quadletContainer silent Debian.systemctl ignoreTrack c
                    unit = Text.unpack name <> ".service"
                manager <- HTTP.newManager HTTP.defaultManagerSettings
                let ask method login path headers body = do
                        base <- HTTP.parseRequest ("http://127.0.0.1:" <> Text.unpack port <> path)
                        resp <- HTTP.httpLbs (login base{HTTP.method = method, HTTP.requestHeaders = headers, HTTP.requestBody = HTTP.RequestBodyBS body}) manager
                        pure (HTTP.statusCode (HTTP.responseStatus resp), LByteString.toStrict (HTTP.responseBody resp))
                    reads_ login topic = ask "GET" login ("/" <> topic <> "/json?poll=1") [] ""
                    writes login topic = ask "POST" login ("/" <> topic) [("Title", "zq-title")] "zq-text"
                    coded what wanted act = assertEqual what wanted . fst =<< act

                step "the logins and the container"
                first <- runUpCapturing (credentials p n)
                second <- runUpCapturing container
                third <- runUpCapturing (closedToStrangers n)
                assertEqual "" [] (concatMap failuresOf [first, second, third])
                password <- C8.strip <$> ByteString.readFile (passwordPath p)
                token <- C8.strip <$> ByteString.readFile (tokenPath p)
                let nobody = id
                    phone = HTTP.applyBasicAuth "phone" password
                    watcher = HTTP.applyBearerAuth token
                    rights = do
                        coded "nobody reads" 403 (reads_ nobody "alerts-a")
                        coded "nobody writes" 403 (writes nobody "alerts-a")
                        coded "the watcher writes" 200 (writes watcher "alerts-a")
                        coded "and does not read" 403 (reads_ watcher "alerts-a")
                        coded "the phone does not write" 403 (writes phone "alerts-a")
                        forM_ ["other", "alerts", "ALERTS-a", "x-alerts-a"] $ \t -> do
                            coded ("the phone, " <> t) 403 (reads_ phone t)
                            coded ("the watcher, " <> t) 403 (writes watcher t)

                step "who may do what"
                rights
                (code, body) <- reads_ phone "alerts-a"
                assertEqual "the phone reads" 200 code
                assertBool (C8.unpack body) ("zq-text" `ByteString.isInfixOf` body && "zq-title" `ByteString.isInfixOf` body)
                coded "no sign-up" 400 (ask "POST" nobody "/v1/account" [] "{\"username\":\"zq\",\"password\":\"zq-password-zq\"}")
                coded "no web page" 404 (ask "GET" nobody "/" [] "")
                coded "no attachment" 400 (ask "PUT" watcher "/alerts-a" [("Filename", "a.txt")] "zq-file")

                step "what goes upstream"
                coded "one more" 200 (writes watcher "alerts-b")
                sent <- waitFor (\rs -> length rs >= 2) (readIORef got)
                assertEqual "one request for each message" 2 (length sent)
                forM_ sent $ \(method, path, headers, sentBody) -> do
                    assertEqual "" ("POST", "") (method, sentBody)
                    assertEqual "a hash, no topic" 65 (ByteString.length path)
                    assertEqual "" ["Accept-Encoding", "Content-Length", "Host", "User-Agent", "X-Poll-ID"] (sort (map fst headers))
                    assertBool (show headers) (not ("zq" `isInfixOf` show headers) && not ("alerts" `isInfixOf` show headers))

                step "a second time, and a restart"
                started <- startOf unit
                again <- (<>) <$> runUpCapturing (credentials p n) <*> runUpCapturing container
                assertEqual "" [] (failuresOf again)
                assertEqual "not restarted" started =<< startOf unit
                _ <- run "systemctl" ["--user", "restart", unit]
                assertBool "answers again" =<< runUp (closedToStrangers n)
                rights
                coded "the phone reads" 200 (reads_ phone "alerts-a")

                step "no secret is said"
                (_, journal, _) <- run "journalctl" ["--user", "--no-pager", "-o", "cat", "-u", unit]
                (_, inspected, _) <- run "podman" ["inspect", Text.unpack name]
                (_, shown, _) <- run "systemctl" ["--user", "show", unit]
                quadlet <- ByteString.readFile (Quadlet.quadletPath c)
                assertBool "there is a journal" ("Listening on" `ByteString.isInfixOf` journal)
                assertBool "there is a container" (Text.encodeUtf8 name `ByteString.isInfixOf` inspected)
                Just (h1, h2) <- hashesIn n . Text.decodeUtf8 <$> ByteString.readFile (configPath p)
                forM_ [password, token, Text.encodeUtf8 h1, Text.encodeUtf8 h2] $ \s ->
                    forM_ [journal, inspected, shown, quadlet, C8.pack (show [first, second, third, again])] $ \said ->
                        assertBool "a secret is said" (not (s `ByteString.isInfixOf` said))

                step "a new password, and away"
                removeFile (passwordPath p)
                assertBool "" =<< runUp (credentials p n)
                assertBool "" =<< runUp container
                assertBool "" =<< runUp (closedToStrangers n)
                coded "the old one is not taken" 401 (reads_ phone "alerts-a")
                renewed <- C8.strip <$> ByteString.readFile (passwordPath p)
                coded "the new one is" 200 (reads_ (HTTP.applyBasicAuth "phone" renewed) "alerts-a")
                coded "the token is the same" 200 (writes watcher "alerts-a")
                assertBool "" =<< runDown container
                gone <- try (reads_ nobody "alerts-a") :: IO (Either SomeException (Int, ByteString))
                assertBool "stopped" (isLeft gone)
                assertEqual "the databases stay" True =<< doesFileExist (place_home p </> "server" </> "user.db")
  where
    standIn got req respond = do
        body <- Wai.strictRequestBody req
        modifyIORef' got ((Wai.requestMethod req, Wai.rawPathInfo req, [(k, v) | (k, v) <- Wai.requestHeaders req], LByteString.toStrict body) :)
        respond (Wai.responseLBS HTTP.status200 [] "{}")
    startOf unit = (\(_, out, _) -> out) <$> run "systemctl" ["--user", "show", "-p", "ExecMainStartTimestampMonotonic", unit]
    waitFor ok act = go (50 :: Int)
      where
        go k = act >>= \x -> if ok x || k <= 0 then pure x else run "sleep" ["0.1"] >> go (k - 1)

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

run :: FilePath -> [String] -> IO (ExitCode, ByteString, ByteString)
run cmd args = either failed id <$> try (readCreateProcessWithExitCode (proc cmd args) "")
  where
    failed :: IOException -> (ExitCode, ByteString, ByteString)
    failed _ = (ExitFailure 127, "", "")

{- | A directory for the quadlet and its container's name, or skips loudly.
What is under that name is stopped and removed at the end.
-}
withUnit :: (FilePath -> Text -> IO ()) -> IO ()
withUnit act = do
    uid <- getRealUserID
    podman <- findExecutable "podman"
    generator <- doesFileExist "/usr/lib/systemd/user-generators/podman-user-generator"
    (_, manager, _) <- run "systemctl" ["--user", "is-system-running"]
    (there', _, _) <- run "podman" ["image", "exists", Text.unpack pinned]
    (image, _, why) <- if there' == ExitSuccess then pure (there', "", "") else run "podman" ["pull", "--quiet", Text.unpack pinned]
    let missing =
            ["not as root" | uid == 0]
                <> ["no podman" | Nothing <- [podman]]
                <> ["no podman-user-generator" | not generator]
                <> ["no `systemd --user`" | C8.strip manager `notElem` ["running", "degraded", "starting"]]
                <> ["ntfy's image cannot be had: " <> C8.unpack (C8.takeWhileEnd (/= '\n') (C8.strip why)) | image /= ExitSuccess]
    if not (null missing)
        then hPutStrLn stderr ("SKIPPED: " <> unwords missing <> "; ntfy was not run")
        else do
            base <- (</> "containers" </> "systemd") <$> getXdgDirectory XdgConfig ""
            there <- doesDirectoryExist base
            name <- ("ntfy-test-" <>) <$> freeTcpPort
            let dir = base </> Text.unpack name
            bracket (createDirectoryIfMissing True dir) (const (cleanup dir name `finally` unless there (removeIfEmpty base))) $ \() -> act dir name
  where
    cleanup dir name = do
        void (run "systemctl" ["--user", "stop", Text.unpack name <> ".service"]) `finally` removePathForcibly dir
        void (run "podman" ["rm", "--force", "--ignore", Text.unpack name])
        void (run "systemctl" ["--user", "daemon-reload"])
        void (run "systemctl" ["--user", "reset-failed", Text.unpack name <> ".service"])
    removeIfEmpty dir = do
        xs <- either (const [""] :: IOException -> [FilePath]) id <$> try (listDirectory dir)
        if null xs then removePathForcibly dir else pure ()
