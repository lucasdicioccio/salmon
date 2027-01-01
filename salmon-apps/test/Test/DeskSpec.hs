{-# LANGUAGE RankNTypes #-}

{- | @salmon-desk@: its command line, and section 8's test of
@specs\/tunnel-desk.md@ with the program itself, rootless podman and the
user's systemd (Layer 2): the laptop's real gateway, a stand-in for the
tunnel's kit (an image made here, which sleeps), containers made as agents-exe
makes them, and a stand-in for its socket. The visitor is curl on the
gateway's loopback, where the kit would be. No agents-exe, no tunnel and no
sign-in. What is pure is "Test.TunnelDeskSpec" in @salmon-ops-recipes@.
-}
module Test.DeskSpec (tests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (IOException, bracket, bracket_, try)
import Control.Monad (forM, forM_, forever, void)
import Data.Aeson (Value (..), eitherDecodeStrict, encode, object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.ByteString.Lazy.Char8 as LC8
import Data.Functor.Identity (Identity, runIdentity)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, partition, sort)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as Socket
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, fullDesc, info)
import System.Directory (createDirectory, doesDirectoryExist, findExecutable, getHomeDirectory, listDirectory, removeFile)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (Handle, hGetLine, hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Process (getProcessID)
import System.Posix.Signals (Signal, sigCONT, sigKILL, sigSTOP, sigTERM, signalProcess)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, getPid, getProcessExitCode, proc, readProcessWithExitCode)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, testCaseSteps)

import Desk (Command (..), parser)
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import Salmon.Reporter (Reporter, ReporterM (..), silent)
import SreBox.Experiments
import SreBox.Experiments.Names (Access (..))
import SreBox.TunnelDesk (addressKeyPath)
import SreBox.TunnelJoin (JoinDoc (..))

tests :: TestTree
tests =
    testGroup
        "salmon-desk"
        [ testCase "the words agents-exe and the operator write" $ do
            let read' ws = case execParserPure defaultPrefs (info parser fullDesc) ws of
                    Success x -> Just x
                    _ -> Nothing
            assertEqual "" (Just (Nothing, Describe)) (read' ["describe"])
            assertEqual "" (Just (Nothing, Show "8000" "sales" Nothing)) (read' ["run", "--port", "8000", "--name", "sales"])
            assertEqual "the same" (read' ["run", "--port", "1", "--name", "a", "--hours", "2"]) (read' ["show", "--name", "a", "--hours", "2", "--port", "1"])
            assertEqual "a value that looks like an option stays a value" (Just (Nothing, Show "--name" "--public" Nothing)) (read' ["run", "--port", "--name", "--name", "--public"])
            forM_ [["run", "--port", "1", "--name", "a", "--public"], ["run", "--port", "1"], ["run", "--port", "1", "--name", "a", "--session", "b"], []] $ \ws ->
                assertEqual (show ws) Nothing (read' ws)
        , testCase "without settings, or outside agents-exe: it fails and says why" $ withSystemTempDirectory "salmon-desk" $ \tmp -> do
            (code, _, err) <- readProcessWithExitCode "salmon-desk" ["--config", tmp </> "none.json", "describe"] ""
            assertBool err (code == ExitFailure 1 && "agents_socket" `isInfixOf` err)
            writeFile (tmp </> "desk.json") "{\"agents_socket\": \"/nowhere.sock\", \"pages\": 3}"
            (code', _, err') <- readProcessWithExitCode "salmon-desk" ["--config", tmp </> "desk.json", "describe"] ""
            assertBool err' (code' == ExitFailure 1 && "pages is 1 or 2" `isInfixOf` err')
        , testCaseSteps "Layer 2: pages of sessions, from the first address to nothing left" deskRun
        ]

nginx, alpine :: String
nginx = "docker.io/library/nginx:alpine"
alpine = "docker.io/library/alpine:3"

-- | A running @show@, and its next line.
data Shower = Shower {shower_process :: ProcessHandle, shower_out :: Handle, shower_err :: Handle}

{- | Not 'waitForProcess': this suite's runtime has one thread of the system's,
which that call would keep, and the stand-in for agents-exe would not answer.
-}
finished :: Shower -> IO ExitCode
finished s = getProcessExitCode s.shower_process >>= maybe (threadDelay 50000 >> finished s) pure

deskRun :: (String -> IO ()) -> IO ()
deskRun step = do
    tools <- mapM findExecutable ["podman", "systemctl"]
    images <- if all isJust tools then mapM (\i -> podmanSays ["image", "exists", i]) [nginx, alpine] else pure []
    (manager, _, _) <- if all isJust tools then readProcessWithExitCode "systemctl" ["--user", "show-environment"] "" else pure (ExitFailure 1, "", "")
    if not (all isJust tools) || any (\(c, _, _) -> c /= ExitSuccess) images || manager /= ExitSuccess
        then hPutStrLn stderr "SKIPPED: salmon-desk's Layer 2 test needs podman with nginx:alpine and alpine:3, and a user systemd"
        else withSystemTempDirectory "salmon-desk" $ \tmp -> do
            home <- getHomeDirectory
            pid <- getProcessID
            let prefix = "deskt" <> show pid
                kit = "localhost/" <> prefix <> "-kit:1"
                l =
                    Laptop
                        { laptop_name = "anna"
                        , laptop_domain = "proj.lab.example.org"
                        , laptop_join = JoinDoc "192.0.2.1:51820" (Text.replicate 43 "A" <> "=") "10.99.0.2" "10.99.0.0/24" 25 [(8080, 8080)]
                        , laptop_gateway_image = Text.pack nginx
                        , laptop_kit_image = Text.pack kit
                        , laptop_state_dir = tmp </> "state"
                        , laptop_quadlet_dir = home </> ".config/containers/systemd"
                        , laptop_systemd_dir = home </> ".config/systemd/user"
                        , laptop_prefix = Text.pack prefix
                        , laptop_networks = "10.233.0.0/16"
                        }
            sessions <- forM [1 .. 4 :: Int] (const newSession)
            LByteString.writeFile (tmp </> "laptop.json") (encode l)
            LByteString.writeFile (tmp </> "desk.json") (encode (object ["agents_socket" .= (tmp </> "a.sock"), "laptop_file" .= (tmp </> "laptop.json")]))
            createDirectory (tmp </> "kit")
            -- a shell, which ignores the kit's arguments
            writeFile (tmp </> "kit/Containerfile") ("FROM " <> alpine <> "\nENTRYPOINT [\"sh\", \"-c\", \"trap 'exit 0' TERM; sleep infinity & wait\"]\n")
            let clean = do
                    mapM_ (\s -> podmanSays ["rm", "-f", "-t", "1", box s]) sessions
                    left <- lines . (\(_, out, _) -> out) <$> podmanSays ["ps", "-a", "--format={{.Names}}", "--filter", "name=^" <> prefix <> "-"]
                    mapM_ (\c -> podmanSays ["rm", "-f", "-t", "1", c]) left
                    void (pass UpDown.downTree (laptopOp silent l))
                    void (podmanSays ["rmi", kit])
            bracket_ (pure ()) clean $ do
                podman_ ["build", "--pull=never", "--tag", kit, tmp </> "kit"]
                withAgentsExe (tmp </> "a.sock") sessions $ life step tmp l sessions
  where
    newSession = filter (/= '\n') <$> readFile "/proc/sys/kernel/random/uuid"

life :: (String -> IO ()) -> FilePath -> Laptop -> [String] -> IO ()
life _ _ _ sessions | length sessions /= 4 = assertFailure "four sessions"
life step tmp l sessions = do
    let (a, b, c, d) = case sessions of
            [w, x, y, z] -> (w, x, y, z)
            _ -> error "four sessions"
        gateway = Text.unpack (gatewayName l)
        prefix = Text.unpack l.laptop_prefix
        start session more = do
            inherited <- getEnvironment
            (_, o, e, h) <-
                createProcess
                    (proc "salmon-desk" (["--config", tmp </> "desk.json", "run"] <> more))
                        { env = Just (("AGENT_SESSION_ID", session) : filter ((/= "AGENT_SESSION_ID") . fst) inherited)
                        , std_in = NoStream
                        , std_out = CreatePipe
                        , std_err = CreatePipe
                        , create_group = True
                        }
            maybe (assertFailure "no pipes") (pure . uncurry (Shower h)) ((,) <$> o <*> e)
        on port = ["--port", show (port :: Int), "--name", "sales"]
        address :: Shower -> IO String
        address s = do
            line <- within "an address" 80 (C8.hGetLine s.shower_out)
            case eitherDecodeStrict line of
                Right (Object o) | Just (String u) <- KeyMap.lookup "url" o, Just (String _) <- KeyMap.lookup "open_until" o -> pure (Text.unpack u)
                _ -> assertFailure ("not an address: " <> C8.unpack line)
        opened session more = start session more >>= \s -> (,) s <$> address s
        refused why session more = do
            s <- start session more
            code <- within "a refusal" 80 (finished s)
            said <- C8.unpack <$> ByteString.hGetContents s.shower_err
            assertBool (show (code, said)) (code == ExitFailure 1 && why `isInfixOf` said)
            pure said
        ends :: String -> Shower -> IO ()
        ends why s = do
            code <- within "the end" 60 (finished s)
            said <- C8.unpack <$> ByteString.hGetContents s.shower_out
            assertEqual said ExitSuccess code
            assertBool said (why `isInfixOf` said)
        signal :: Signal -> Shower -> IO ()
        signal sig s = getPid s.shower_process >>= maybe (assertFailure "it ended") (signalProcess sig)
        ask address' = do
            (_, out, _) <- podmanSays ["exec", gateway, "curl", "-s", "-m", "8", "-w", "\n%{http_code}", "-H", "Host: " <> drop 8 address', "http://127.0.0.1:8080/"]
            pure out
        answers what address' = ask address' >>= \out -> assertBool out (what `isInfixOf` out && "200" `isInfixOf` out)
        -- the gateway takes a new configuration a moment after it was told
        nobody = nobodyBy (20 :: Int)
        nobodyBy n address' =
            ask address' >>= \out -> case () of
                _
                    | "404" `isInfixOf` out && "No such experiment" `isInfixOf` out -> pure ()
                    | n <= 0 -> assertFailure out
                    | otherwise -> threadDelay 250000 >> nobodyBy (n - 1) address'
        helpers = sort . filter ((prefix <> "-") `isPrefixOf`) . lines . (\(_, out, _) -> out) <$> podmanSays ["ps", "-a", "--format={{.Names}}"]
        -- what a page leaves on the disk of the laptop
        files = fmap concat . forM ["published", "ports", "gateway/routes", "gateway/names", "helpers", "desk"] $ \f -> do
            there <- doesDirectoryExist (l.laptop_state_dir </> f)
            if there then map ((f <> "/") <>) . filter (`notElem` ["address.key", "log"]) <$> listDirectory (l.laptop_state_dir </> f) else pure []
        nothingLeft = do
            assertEqual "helpers" [] =<< helpers
            assertEqual "files" [] =<< files
        desk args = readProcessWithExitCode "salmon-desk" (["--config", tmp </> "desk.json"] <> args) ""

    step "before the laptop is set up: it says what to do, and leaves nothing"
    makeBox a []
    startApp a "app-a"
    void (refused "laptop up" a (on 8000))
    nothingLeft

    step "the gateway, and a page: its app under its address, a 404 under another"
    assertEqual "" [] =<< pass UpDown.upTree (laptopOp silent l)
    threadDelay 500000
    listening <- podmanOut ["exec", box a, "cat", "/proc/net/tcp", "/proc/net/tcp6"]
    (showA, urlA) <- opened a (on 8000)
    assertBool urlA ("https://sales-" `isPrefixOf` urlA && "-anna.proj.lab.example.org" `isInfixOf` urlA)
    answers "app-a" urlA
    nobody "https://sales-anna.proj.lab.example.org"
    void (refused "already shows a page" a ["--port", "8000", "--name", "other"])

    step "from inside the container: no socket, key or file of the desk"
    makeBox b []
    startApp b "app-b"
    key <- C8.unpack . C8.strip <$> ByteString.readFile (addressKeyPath l)
    tunnel <- C8.unpack . C8.strip <$> ByteString.readFile (keyPath l)
    let secrets = [key, tunnel]
        -- files and environments of every process, and the secrets on standard input alone
        search = "cat > /dev/shm/wanted; find / -xdev -type f ! -path '/proc/*' ! -path '/sys/*' -exec grep -lFf /dev/shm/wanted {} + 2>/dev/null; cat /proc/[0-9]*/environ /proc/[0-9]*/cmdline 2>/dev/null | tr '\\0' '\\n' | grep -Ff /dev/shm/wanted; rm /dev/shm/wanted"
        find' session = (\(_, out, _) -> out) <$> readProcessWithExitCode "podman" ["exec", "-i", box session, "sh", "-c", search] (unlines secrets)
    void (readProcessWithExitCode "podman" ["exec", "-i", box b, "sh", "-c", "cat > /work/planted"] key)
    assertEqual "the search finds one that is there" "/work/planted\n" =<< find' b
    assertEqual "a secret of the desk" "" =<< find' a
    named <- podmanOut ["exec", box a, "sh", "-c", "find / \\( -path /proc -o -path /sys \\) -prune -o \\( -name '*.sock' -o -name '*.key' -o -name 'desk*' -o -name '" <> prefix <> "*' -o -type s \\) -print; env; cat /proc/mounts"]
    assertBool named (not (any (`isInfixOf` named) ["page.sock", ".key", "desk", prefix, tmp]))
    assertEqual "nothing new listens in its network" (ports listening) . ports =<< podmanOut ["exec", box a, "cat", "/proc/net/tcp", "/proc/net/tcp6"]
    sockets <- podmanOut ["exec", box a, "cat", "/proc/net/unix"]
    assertBool sockets (not (tmp `isInfixOf` sockets))

    step "the app stops: a clear page; it is back: so is the page"
    podman_ ["exec", box a, "sh", "-c", "kill $(cat /work/pid)"]
    threadDelay 1000000
    gone <- ask urlA
    assertBool gone ("Not running" `isInfixOf` gone && "503" `isInfixOf` gone)
    startApp a "app-a again"
    answers "app-a again" urlA

    step "a second session has another address; a third has to wait"
    (showB, urlB) <- opened b (on 8000)
    assertBool urlB (urlB /= urlA)
    answers "app-b" urlB
    answers "app-a" urlA
    makeBox c []
    startApp c "app-c"
    void (refused "already shows 2 pages" c (on 8000))

    step "agents-exe asks it to stop: nothing of it is left, and the other page stays"
    signal sigTERM showB
    ends "asked to stop" showB
    nobody urlB
    answers "app-a" urlA
    assertEqual "one helper" 1 . length =<< helpers

    step "the container is removed under the page: at once, and the page goes"
    removed <- within "podman rm" 20 (podmanSays ["rm", "-f", "-t", "2", box a])
    assertEqual (show removed) ExitSuccess ((\(x, _, _) -> x) removed)
    ends "the session's container is gone" showA
    nobody urlA
    nothingLeft

    step "the container made again: the same address"
    makeBox a []
    startApp a "app-a new"
    (showA', urlA') <- opened a (on 8000)
    assertEqual "" urlA urlA'
    answers "app-a new" urlA

    step "killed: the page stays until one sweep, which takes this one only"
    (showB', urlB') <- opened b (on 8000)
    assertEqual "" urlB urlB'
    signal sigKILL showA'
    void (finished showA')
    answers "app-a new" urlA
    (_, listed, _) <- desk ["list"]
    assertEqual listed (1, 1) (length (filter ("left over" `isInfixOf`) (lines listed)), length (filter ("open " `isPrefixOf`) (lines listed)))
    (swept, sweptOut, sweptErr) <- desk ["sweep"]
    assertEqual sweptErr (ExitSuccess, "removed " <> urlA <> "\n") (swept, sweptOut)
    nobody urlA
    answers "app-b" urlB
    assertEqual "one helper" 1 . length =<< helpers

    step "the operator ends a page"
    (_, asJson, _) <- desk ["list", "--json"]
    assertBool asJson (urlB `isInfixOf` asJson && "\"alive\":true" `isInfixOf` asJson)
    (unknown, _, _) <- desk ["remove", "sales"]
    assertEqual "no page of that name" (ExitFailure 1) unknown
    (ended, _, endedErr) <- desk ["remove", urlB]
    assertEqual endedErr ExitSuccess ended
    nobody urlB
    ends "removed by the operator" showB'
    nothingLeft

    step "removed while its process sleeps, and another thing published under its name: that one stays"
    (showB'', _) <- opened b (on 8000)
    signal sigSTOP showB''
    (ended', _, endedErr') <- desk ["remove", urlB]
    assertEqual endedErr' ExitSuccess ended'
    let other = Experiment (Text.pack (takeWhile (/= '.') (drop 8 (Text.unpack (Text.replace "-anna." "." (Text.pack urlB)))))) SignedIn (LocalPort 1) 0
    LByteString.writeFile (recordPath l other) (encode other)
    signal sigCONT showB''
    ends "removed by the operator" showB''
    assertEqual "" [other] =<< published l
    removeFile (recordPath l other)
    nothingLeft

    step "the time limit"
    (showC, urlC) <- opened c (on 8000 <> ["--hours", "0.003"])
    answers "app-c" urlC
    ends "the time is over" showC
    nobody urlC
    nothingLeft

    step "three at once: two pages, one refusal"
    three <- forM [a, b, c] (`start` on 8000)
    done <- within "three answers" 120 . forM three $ \s -> do
        line <- timeout 100000000 (hGetLineMaybe s.shower_out)
        pure (maybe False (maybe False ("https://" `isInfixOf`)) line)
    let (up', down') = partition snd (zip three done)
    assertEqual "" (2, 1) (length up', length down')
    forM_ up' (signal sigTERM . fst)
    forM_ up' (ends "asked to stop" . fst)
    nothingLeft

    step "a container that is there under the helper's name and is not ours is left alone"
    let theirs = prefix <> "-" <> takeWhile (/= '.') (drop 8 (Text.unpack (Text.replace "-anna." "." (Text.pack urlC))))
    podman_ ["create", "--name", theirs, alpine, "true"]
    void (refused "was not made for this page" c (on 8000))
    assertEqual "" [theirs] =<< helpers
    podman_ ["rm", theirs]
    nothingLeft

    step "refused: a port nobody listens on, one that is not HTTP, the machine's network, a container of another session"
    void (refused "nothing answers on port 8001" a (on 8001))
    podman_ ["exec", "-d", box a, "sh", "-c", "while true; do echo hello | nc -l -p 8002; done"]
    void (refused "does not speak HTTP" a (on 8002))
    makeBox d ["--network", "host"]
    void (refused "the machine's own network" d (on 8000))
    podman_ ["rm", "-f", "-t", "1", box d]
    podman_ ["create", "--name", box d, "--label", "agents-exe.session=" <> a, nginx, "sleep", "infinity"]
    podman_ ["start", box d]
    void (refused "does not carry this session's label" d (on 8000))
    void (refused "no container for this session" "00000000-0000-4000-8000-000000000000" (on 8000))
    void (refused "AGENT_SESSION_ID is not a session" "" (on 8000))
    nothingLeft

    step "no secret in what the desk wrote for the operator"
    log' <- readFile (l.laptop_state_dir </> "desk/log")
    assertBool log' (all (not . (`isInfixOf` log')) secrets && "why=the time is over" `isInfixOf` log')
  where
    ports text = sort [w !! 1 | t <- lines text, let w = words t, length w > 3, w !! 3 == "0A"]

hGetLineMaybe :: Handle -> IO (Maybe String)
hGetLineMaybe h = either (const Nothing :: IOException -> Maybe String) Just <$> try (hGetLine h)

box :: String -> String
box session = "agents-" <> session

-- | As agents-exe makes it, with nginx's image for the app to come.
makeBox :: String -> [String] -> IO ()
makeBox session more = do
    podman_ (["create", "--init", "--name", box session, "--label", "agents-exe.session=" <> session, "--memory", "128m"] <> more <> [nginx, "sh", "-c", "mkdir -p /work && exec sleep infinity"])
    podman_ ["start", box session]
    podman_ ["exec", box session, "mkdir", "-p", "/work"]

-- | A web server on the container's loopback, which says one thing.
startApp :: String -> String -> IO ()
startApp session says = do
    (code, _, err) <- readProcessWithExitCode "podman" ["exec", "-i", box session, "sh", "-c", "cat > /work/app.conf"] (unlines ["daemon off;", "pid /work/pid;", "error_log stderr;", "events {}", "http { access_log off; server { listen 127.0.0.1:8000; location / { return 200 \"" <> says <> "\"; } } }"])
    assertEqual err ExitSuccess code
    podman_ ["exec", "-d", box session, "nginx", "-c", "/work/app.conf"]

{- | The one route the desk asks, over HTTP on a unix socket. It answers for
each session with the container of that name, as agents-exe does.
-}
withAgentsExe :: FilePath -> [String] -> IO a -> IO a
withAgentsExe path sessions act =
    bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close $ \s -> do
        Socket.withFdSocket s Socket.setCloseOnExecIfNeeded
        Socket.bind s (Socket.SockAddrUnix path)
        Socket.listen s 16
        bracket (forkIO (forever (serve s))) killThread (const act)
  where
    serve s = bracket (fst <$> Socket.accept s) Socket.close $ \c -> do
        asked <- C8.unpack <$> Socket.recv c 4096
        let session = takeWhile (/= '/') (drop (length ("GET /v1/sessions/" :: String)) asked)
            known = session `elem` sessions && ("GET /v1/sessions/" <> session <> "/sandbox HTTP/1.1") `isPrefixOf` asked
            body
                | known =
                    encode . object $
                        [ "record" .= object ["backend" .= ("podman" :: Text), "state" .= ("running" :: Text), "instance" .= object ["backend" .= ("podman" :: Text), "host" .= ("test" :: Text), "name" .= box session]]
                        , "owner_session_id" .= session
                        , "snapshots" .= ([] :: [Int])
                        ]
                | otherwise = "{\"error\":\"no_sandbox\"}"
        Socket.sendAll c (LByteString.toStrict ("HTTP/1.1 " <> (if known then "200 OK" else "404 Not Found") <> "\r\nContent-Type: application/json\r\nContent-Length: " <> LC8.pack (show (LByteString.length body)) <> "\r\nConnection: close\r\n\r\n" <> body))

-- | A pass over nodes, and what failed.
pass :: (Reporter (UpDown.Report Extension) -> (forall a. Identity a -> IO a) -> Op -> IO Bool) -> Op -> IO [String]
pass drive o = do
    failures <- newIORef []
    ok <- drive (ReporterM (\report -> case report of UpDown.Failed _ e -> modifyIORef' failures (show e :); _ -> pure ())) (pure . runIdentity) o
    (\whys -> whys <> ["not done" | not ok, null whys]) <$> readIORef failures

podmanSays :: [String] -> IO (ExitCode, String, String)
podmanSays args = readProcessWithExitCode "podman" args ""

podman_ :: [String] -> IO ()
podman_ = void . podmanOut

podmanOut :: [String] -> IO String
podmanOut args = podmanSays args >>= \(code, out, err) -> out <$ assertEqual (unwords args <> ": " <> err) ExitSuccess code

within :: String -> Int -> IO a -> IO a
within what seconds act = timeout (seconds * 1000000) act >>= maybe (assertFailure (what <> ": not within " <> show seconds <> " seconds")) pure
