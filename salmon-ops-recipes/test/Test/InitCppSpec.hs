{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The example of @resources\/init-cpp-service.md@ (@examples\/salmon-init-cpp@)
without a machine: what is refused of an image that has PID 1 and a program and
nothing else ('plainImage'), the graph the service is a node of, and the service
itself, compiled and asked here. The boots are "Test.InitCppVmSpec".
-}
module Test.InitCppSpec (
    tests,

    -- * For "Test.InitCppVmSpec"
    example,
    compiled,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try)
import Control.Monad (forM_, unless)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import Data.Either (isLeft)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import GHC.Clock (getMonotonicTime)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import System.Directory (makeAbsolute)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Signals (sigTERM, signalProcess)
import System.Process (CreateProcess (..), getPid, getProcessExitCode, proc, readCreateProcessWithExitCode, terminateProcess, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import Test.QuickCheck (Args (..), Gen, Property, arbitrary, chooseInt, counterexample, elements, forAll, ioProperty, isSuccess, listOf, oneof, output, quickCheckWithResult, resize, stdArgs, (.&&.), (=/=), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension (..), evalDeps)
import Salmon.Builtin.Nodes.Binary (detachedStdin)
import qualified Salmon.Builtin.Nodes.InitImage as InitImage
import Salmon.Builtin.Nodes.NetInterface (Care (..), Selector (..))
import Salmon.Builtin.Nodes.SalmonInit (newClient)
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Configure (gen)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import SreBox.MinimalImage
import qualified SreBox.SmallMachine as SmallMachine
import Test.Harness (freeTcpPort, kvmUsable, podmanTrack, requireExecutable, withTempDir, writeExecutable)

tests :: TestTree
tests =
    testGroup
        "a C++ service under salmon-init: the example without a machine"
        [ testGroup
            "an image of PID 1 and a program (Layer 0)"
            [ testCase "it has these files, beside the other images of the name" plainHas
            , testCase "what would start nothing, or hide a file, is refused" plainRefuses
            , testProperty "the supervisor's words are found as PID 1 finds them" propCommand
            , testProperty "an image that starts one of its programs has no problem; any other command is one" propStarts
            , testProperty "nothing goes where PID 1 mounts, nor over its own files" propPlaces
            , testCase "its configuration is in the node's notes" plainNotes
            ]
        , testGroup
            "the example's files (Layer 0)"
            [ testCase "each of the three machines can be made of them" exampleFits
            , testCase "the graph: the service stands on address and route, they on the card" exampleGraph
            , testCase "salmon-machine reads the declaration, whole or its decl_spec" declarations
            , testCase "start.sh gives qemu the arguments of the tests" startScript
            ]
        , testGroup
            "the service, compiled here (Layer 1)"
            [ testCase "its answers" (withHello answers)
            , testCase "a request cut anywhere has the same answer; 100 cuts" (withHello (holds . propCut))
            , testCase "whatever is sent, it stays well; 100 tries" (withHello (holds . propNoise))
            , testCase "a hundred silent clients do not keep the health check out" (withHello silentClients)
            , testCase "SIGTERM ends it at once, with a client waiting" (withHello ends)
            , testCase "words that it does not know are refused" refusesWords
            ]
        ]

example :: FilePath
example = "../examples/salmon-init-cpp"

{- | Compiles a source as the guide does. What it does not do is a failure: a
machine without @g++@ was skipped before.
-}
compiled :: FilePath -> FilePath -> Assertion
compiled source out = do
    (code, _, err) <- readCreateProcessWithExitCode (proc "g++" ["-std=c++17", "-O2", "-Wall", "-Wextra", "-Werror", "-static", "-o", out, source]) ""
    unless (code == ExitSuccess) $ assertFailure ("g++: " <> err)

-------------------------------------------------------------------------------

build :: Build
build = Build "/src" "/out"

plain :: PlainImage
plain = PlainImage "hello" "[slot.supervisor]\ncommand = /sbin/hello 8080\n" [ImageFile "/sbin/hello" "/here/hello" "ours" True]

target :: GuestFile -> FilePath
target g = g.g_placement.placementTarget

plainHas :: Assertion
plainHas = do
    assertEqual "no problem" [] (plainProblems plain)
    assertEqual "its files" ["/etc/salmon-init.conf", "/sbin/hello", "/sbin/salmon-init"] (sort (map target (plainFiles build plain)))
    assertEqual "the text" [plain.plain_conf] [t | g <- plainFiles build plain, InitImage.Literal t <- [g.g_placement.placementSource]]
    let dirs = [plainImageDir build "hello", imageDir build "hello", imageDirWith (RunBySalmon "/s") build "hello"]
    assertEqual "three places" 3 (Set.size (Set.fromList dirs))

plainRefuses :: Assertion
plainRefuses =
    forM_
        [ ("no command", plain{plain_conf = "[slot.console]\ncommand = none\n"})
        , ("a command outside its section", plain{plain_conf = "command = /sbin/hello\n"})
        , ("a relative command", plain{plain_conf = "[slot.supervisor]\ncommand = hello\n"})
        , ("a command that is commented out", plain{plain_conf = "[slot.supervisor]\n# command = /sbin/hello\n"})
        , ("a program that is not there", plain{plain_files = []})
        , ("one that cannot be executed", plain{plain_files = [f{file_executable = False} | f <- plain.plain_files]})
        , ("a name with a slash", plain{plain_name = "a/b"})
        , ("the same place twice", plain{plain_files = plain.plain_files <> plain.plain_files})
        , ("a file below a file", more "/sbin/hello/x")
        , ("no origin", plain{plain_files = [f{file_origin = " "} | f <- plain.plain_files]})
        ]
        $ \(why, x) -> assertEqual (why <> ": " <> show (plainProblems x)) 1 (length (plainProblems x))
  where
    more p = plain{plain_files = plain.plain_files <> [ImageFile p "/x" "ours" False]}

word :: Gen Text
word = Text.pack <$> ((:) <$> elements ['a' .. 'z'] <*> resize 6 (listOf (elements (['a' .. 'z'] <> "0-"))))

{- | Lines that PID 1 skips or that say something else, around the ones that
count; the last of these is the answer.
-}
propCommand :: Property
propCommand = forAll ((,,) <$> commands <*> listOf noise <*> listOf noise) $ \(argvs, before, after) ->
    let line argv = "  command =  " <> Text.intercalate "  " argv <> "   # command = /not/this"
        conf = Text.unlines (before <> ["[slot.console]", "command = none", "[slot.supervisor]"] <> map line argvs <> after <> ["[slot.web]", "command = /sbin/other"])
     in supervisorCommand conf === (if null argvs then Nothing else Just (last argvs))
  where
    commands = resize 3 (listOf ((:) <$> (("/" <>) <$> word) <*> resize 3 (listOf word)))
    noise = elements ["", "# a comment", "initial_delay = 1s", "command", "command = relative", "command =", "#command = /x", "commands = /x"]

propStarts :: Property
propStarts = forAll ((,) <$> (Set.toList . Set.fromList . (<> ["one"]) <$> resize 5 (listOf word)) <*> word) $ \(names, other) ->
    let files = [ImageFile ("/sbin/" <> Text.unpack n) "/x" "ours" True | n <- names]
        starting n = plainProblems (PlainImage "x" ("[slot.supervisor]\ncommand = /sbin/" <> n <> " word\n") files)
     in map starting names === map (const []) names .&&. (starting other == []) === (other `elem` names)

propPlaces :: Property
propPlaces = forAll ((,) <$> elements (map Text.pack plainMounts <> ["/etc/salmon-init.conf", "/sbin/salmon-init"]) <*> resize 3 (listOf word)) $ \(top, below) ->
    let at p = plainProblems plain{plain_files = plain.plain_files <> [ImageFile (Text.unpack p) "/x" "ours" False]}
     in counterexample "there" (at (Text.intercalate "/" (top : below)) =/= []) .&&. at (Text.intercalate "/" ("/srv" : "x" : below)) === []

plainNotes :: Assertion
plainNotes = do
    let notesOf x = concat [e.notes | e <- nodes x]
        nodes x = [n.extension | n <- Map.elems (Dag.dagNodes (dag x))]
        dag x = Dag.foldDag Dag.sameRepresentative (evalDeps (plainImage silent podmanTrack build x))
    assertEqual "no conflict" 0 (length (Dag.dagConflicts (dag plain)))
    assertBool "the command" ("PID 1 is told: command = /sbin/hello 8080" `elem` notesOf plain)
    assertBool "another one is another image" (notesOf plain /= notesOf plain{plain_conf = Text.replace "8080" "8081" plain.plain_conf})

-------------------------------------------------------------------------------

declaration :: IO Declaration
declaration = either assertFailure pure =<< Aeson.eitherDecodeFileStrict (example </> "hello.json")

exampleFits :: Assertion
exampleFits = do
    d <- declaration
    assertEqual "in the minimal image" [] (problems d)
    assertEqual "run by salmon" [] (SmallMachine.programProblems d.decl_spec)
    conf <- Text.readFile (example </> "salmon-init.conf")
    assertEqual "alone" [] (plainProblems plain{plain_conf = conf})
    assertEqual "what is started" (Just (Text.words "/sbin/hello 8080 --address 10.0.2.15/24 --gateway 10.0.2.2")) (supervisorCommand conf)

network :: SmallMachine.NetworkSeed
network = SmallMachine.NetworkSeed (ByName "eth0") ["10.0.2.15/24"] (Just "10.0.2.2") [] Nothing Nothing Careful 10000

exampleGraph :: Assertion
exampleGraph = do
    spec <- gen SmallMachine.configure (SmallMachine.SeedProgram (example </> "hello.json") network)
    client <- newClient (fail "no PID 1 here")
    let dag = Dag.foldDag Dag.sameRepresentative (evalDeps (run (SmallMachine.program Nothing silent silent client) spec))
        names = Map.map (.shorthand) (Dag.dagNodes dag)
        below r = let ds = foldMap id (Map.lookup r onto) in Set.unions (Set.fromList ds : map below ds)
        onto = Map.map (foldr (:) []) (Dag.dagDependencies dag)
        under name = Set.fromList [n | (r, x) <- Map.toList names, x == name, d <- Set.toList (below r), Just n <- [Map.lookup d names]]
    assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
    forM_ ["net-link", "net-address", "net-default-route"] $ \n -> assertBool (Text.unpack n <> " is not under the service, but " <> show (under "program")) (n `Set.member` under "program")
    forM_ ["net-address", "net-default-route"] $ \n -> assertBool (Text.unpack n <> " is not on the card") ("net-link" `Set.member` under n)

declarations :: Assertion
declarations = withTempDir $ \dir -> do
    d <- declaration
    Aeson.encodeFile (dir </> "spec.json") d.decl_spec
    writeFile (dir </> "neither.json") "{\"decl_spec\": {}, \"decl_files\": []}"
    let from file = gen SmallMachine.configure (SmallMachine.SeedProgram file network)
    whole <- from (example </> "hello.json")
    alone <- from (dir </> "spec.json")
    assertEqual "the same directive" alone whole
    assertEqual "of this program" (SmallMachine.ProgramSpec (SmallMachine.networkOf network Nothing) d.decl_spec) whole
    r <- try (from (dir </> "neither.json"))
    assertBool "a declaration of nothing" (isLeft (r :: Either IOException SmallMachine.Spec))

-- | With a qemu that says what it was told.
startScript :: Assertion
startScript = withTempDir $ \dir -> do
    writeExecutable (dir </> "qemu-system-x86_64") "#!/bin/sh\nprintf '%s\\n' \"$@\"\n"
    kvm <- kvmUsable
    script <- makeAbsolute (example </> "start.sh")
    path <- maybe "" (":" <>) <$> lookupEnv "PATH"
    let told args = do
            (code, out, err) <- readCreateProcessWithExitCode (proc script args){env = Just [("PATH", dir <> path)]} ""
            assertEqual err ExitSuccess code
            pure (map Text.pack (lines out))
        wanted disk = startArgs (Start "hello" "a/image.raw" "kernel/OVMF.fd" disk Nothing 256 [(8080, 8080)] kvm "stdio")
    told ["a/image.raw"] >>= assertEqual "without a disk" (wanted Nothing)
    told ["a/image.raw", "m y.img"] >>= assertEqual "with one" (wanted (Just "m y.img"))

-------------------------------------------------------------------------------

data Hello = Hello
    { h_port :: Int
    , h_end :: IO (Maybe ExitCode)
    -- ^ asks it to end; how it did, within two seconds
    }

withHello :: (Hello -> Assertion) -> Assertion
withHello act = requireExecutable "g++" . withTempDir $ \dir -> do
    compiled (example </> "hello.cpp") (dir </> "hello")
    port <- read . Text.unpack <$> freeTcpPort
    detachedStdin (proc (dir </> "hello") [show port]){close_fds = True} $ \cp -> withCreateProcess cp $ \_ _ _ ph -> do
        let hello = Hello port $ do
                getPid ph >>= mapM_ (signalProcess sigTERM)
                timeout 2000000 (waitForProcess ph)
            up n = do
                r <- get hello "/health"
                gone <- getProcessExitCode ph
                unless (status r == "200") $ if n <= (0 :: Int) || gone /= Nothing then assertFailure "it does not start" else threadDelay 20000 >> up (n - 1)
        up 200
        act hello
        terminateProcess ph

-- | What comes back to these pieces, sent one by one; nothing when it hangs up.
talk :: Int -> [ByteString.ByteString] -> IO ByteString.ByteString
talk port pieces = fmap (either (\(_ :: IOException) -> "") (maybe "" id)) . try . timeout 3000000 $
    connected port $ \s -> do
        Socket.setSocketOption s Socket.NoDelay 1
        forM_ pieces $ \p -> SocketBS.sendAll s p >> threadDelay 200
        everything s
  where
    everything s = SocketBS.recv s 65536 >>= \x -> if ByteString.null x then pure "" else (x <>) <$> everything s

connected :: Int -> (Socket.Socket -> IO a) -> IO a
connected port = bracket (client port) Socket.close

client :: Int -> IO Socket.Socket
client port = do
    s <- Socket.socket Socket.AF_INET Socket.Stream 0
    Socket.withFdSocket s Socket.setCloseOnExecIfNeeded
    Socket.connect s (Socket.SockAddrInet (fromIntegral port) (Socket.tupleToHostAddress (127, 0, 0, 1)))
    pure s

get :: Hello -> ByteString.ByteString -> IO ByteString.ByteString
get h path = talk h.h_port ["GET " <> path <> " HTTP/1.1\r\nHost: x\r\n\r\n"]

status :: ByteString.ByteString -> ByteString.ByteString
status = ByteString.take 3 . ByteString.drop 9

answers :: Hello -> Assertion
answers h = do
    get h "/health" >>= assertEqual "health" "HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: 3\r\nConnection: close\r\n\r\nok\n"
    page <- get h "/?x=1"
    assertBool (show page) (all (`ByteString.isInfixOf` page) ["200 OK", "Hello from C++.", "user ", ", page 1\n"])
    get h "/" >>= assertBool "it counts" . (", page 2\n" `ByteString.isInfixOf`)
    forM_
        [ ("404", "GET /x HTTP/1.1\r\n\r\n")
        , ("405", "POST / HTTP/1.1\r\n\r\n")
        , ("400", "GET /\r\n\r\n")
        , ("400", "\r\n\r\n")
        , ("431", ByteString.replicate 9000 65)
        ]
        $ \(code, request) -> talk h.h_port [request] >>= assertEqual (show (ByteString.take 40 request)) code . status

holds :: Property -> Assertion
holds p = quickCheckWithResult stdArgs{chatty = False} p >>= \r -> unless (isSuccess r) (assertFailure (output r))

propCut :: Hello -> Property
propCut h = forAll ((,) <$> elements [("/health", "200"), ("/", "200"), ("/no", "404")] <*> resize 6 (listOf (chooseInt (0, 60)))) $ \((path, code), cuts) -> ioProperty $ do
    let request = "GET " <> path <> " HTTP/1.1\r\nHost: x\r\nUser-Agent: a test of cuts\r\n\r\n"
        at = sort cuts
        pieces = filter (not . ByteString.null) (zipWith (\a b -> ByteString.take (b - a) (ByteString.drop a request)) (0 : at) (at <> [ByteString.length request]))
    got <- talk h.h_port pieces
    pure (counterexample (show got) (ByteString.concat pieces === request .&&. status got === code))

-- | Random bytes, and requests with some of their bytes changed.
propNoise :: Hello -> Property
propNoise h = forAll (oneof [ByteString.pack <$> listOf arbitrary, changed]) $ \bytes -> ioProperty $ do
    -- half of them hang up without waiting for an answer
    if even (ByteString.length bytes) then connected h.h_port (\s -> SocketBS.sendAll s bytes) else () <$ talk h.h_port [bytes <> "\r\n\r\n"]
    status <$> get h "/health" >>= \s -> pure (s === "200")
  where
    changed = do
        i <- chooseInt (0, 20)
        b <- arbitrary
        let whole = "GET / HTTP/1.1\r\n\r\n"
        pure (ByteString.take i whole <> ByteString.pack b <> ByteString.drop (i + length b) whole)

-- | More than it keeps, half of them in the middle of a word.
silentClients :: Hello -> Assertion
silentClients h = bracket (mapM (const (client h.h_port)) [1 :: Int .. 100]) (mapM_ Socket.close) $ \ss -> do
    forM_ (zip [1 :: Int ..] ss) $ \(i, s) -> if even i then (try (SocketBS.sendAll s "GET /hea") :: IO (Either IOException ())) >>= const (pure ()) else pure ()
    forM_ [1 :: Int .. 5] $ \_ -> do
        begun <- getMonotonicTime
        get h "/health" >>= assertEqual "well" "200" . status
        took <- subtract begun <$> getMonotonicTime
        assertBool ("in time: " <> show took) (took < 1)

ends :: Hello -> Assertion
ends h = connected h.h_port $ \_ -> h.h_end >>= assertEqual "by itself, with 0" (Just ExitSuccess)

refusesWords :: Assertion
refusesWords = requireExecutable "g++" . withTempDir $ \dir -> do
    compiled (example </> "hello.cpp") (dir </> "hello")
    forM_ ["", "0", "65536", "80x", "8080 --address", "8080 --address 10.0.2.15", "8080 --address 10.0.2/24", "8080 --address 10.0.2.15/33", "8080 --gateway 10.0.2.2", "8080 --user 0"] $ \ws -> do
        r <- timeout 2000000 (readCreateProcessWithExitCode (proc (dir </> "hello") (words ws)) "")
        assertEqual ws (Just (ExitFailure 2)) (fmap (\(code, _, _) -> code) r)
