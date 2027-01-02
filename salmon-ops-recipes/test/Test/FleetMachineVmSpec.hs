{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 3: the machines of "SreBox.FleetMachine" in qemu, seven of them from
one disk, which read what they run from one registry: a front, five web servers
and a sixth that follows a label of its own.

Asked for with @SALMON_TEST_VMS=1@. It needs the directory that @image@ makes,
with the key that signs in it, named by @SALMON_FLEET_MACHINE@, and
@salmon-init@ and @salmon-fleet-machine@ beside it in @programs@.
@scripts\/remote-build.sh --init-tests fleet@ makes them, by the commands of the guide.

The cases are one story of one fleet, in their order. All the while a client
sends requests through the front and notes who answered, or what went wrong.
Registry, disks and start are those of the guide: @registry.py@ and @start.sh@.
-}
module Test.FleetMachineVmSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, async, cancel, forConcurrently)
import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, readMVar, swapMVar)
import Control.Exception (IOException, bracket, finally, onException, try)
import Control.Monad (forM, forM_, forever, unless, void, when)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import Data.Time.Clock (UTCTime, addUTCTime, getCurrentTime)
import GHC.Clock (getMonotonicTime)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist, findExecutable, removePathForcibly, renameFile)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), hPutStrLn, stderr, withFile)
import System.IO.Temp (createTempDirectory, getCanonicalTemporaryDirectory)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createPipe, createProcess, interruptProcessGroupOf, proc, readCreateProcessWithExitCode, terminateProcess, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Actions.Fleet as Fleet
import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Follow.Signature as Signature
import Salmon.Actions.Follow.Switch (Named (..), binaryMember)
import Salmon.Actions.Query (digestBytes)
import Salmon.Actions.Serve (AppliedDocument (..), RefusedDocument (..))
import Salmon.Actions.Serve.StatusSink (Document (..))
import qualified Salmon.Builtin.Nodes.Qemu as Qemu
import Test.Harness (vmTierOptInSkip, vmTierOptedIn)
import Test.MinimalImageVmSpec (decode, field, quietPorts, until')

tests :: TestTree
tests =
    sequentialTestGroup
        "a fleet of machines under salmon-init (Layer 3, qemu)"
        AllFinish
        [ testCase "the guide: its commands, as they are written there" guide
        , withResource open (either (const (pure ())) close) $ \got ->
            let case' name act = testCase name (got >>= either skipped (`watched` act))
             in sequentialTestGroup
                    "one fleet"
                    AllFinish
                    [ case' "it starts: seven machines of one disk, each with what its label says" starts
                    , case' "1. a changed web server: only the machines of that label change" changedWeb
                    , case' "1. a changed front: the web servers go on" changedFront
                    , case' "2. documents that are broken or not ours: refused, the services stay, the status says why" refused
                    , case' "3. a new supervisor: every machine switches, and no service is started again" newSupervisor
                    , case' "3. one that fails its own check is not taken" badSupervisor
                    , case' "4. the registry is away and machines start again: from what they kept, and they catch up" registryAway
                    , case' "4. a reset just after a document: the machine has it" resetAfterDocument
                    , case' "5. reset, powered off or cut off while a change goes out: each has it in the end" duringRollout
                    , case' "6. a change for all at once, five times" allAtOnce
                    , case' "6. the canary first, then the others, three times" canaryFirst
                    ]
        ]
  where
    skipped = hPutStrLn stderr . ("SKIPPED: fleet: " <>)

note :: Text -> IO ()
note = hPutStrLn stderr . Text.unpack . ("fleet: " <>)

-------------------------------------------------------------------------------
-- The fleet

data Machine = Machine
    { m_label :: Text
    , m_n :: Int
    , m_port :: Int
    -- ^ of its web server, on this computer
    }
    deriving (Eq, Ord, Show)

m_name :: Machine -> Text
m_name m = m.m_label <> "-" <> tshow m.m_n

data Fleet' = Fleet'
    { f_dir :: FilePath
    , f_key :: Signature.PrivateKey
    , f_machines :: [Machine]
    , f_running :: MVar (Map Text ProcessHandle)
    , f_registry :: MVar (Maybe ProcessHandle)
    , f_samples :: IORef [Sample]
    -- ^ newest first
    , f_client :: MVar [Async ()]
    , f_published :: IORef (Map Text Value)
    -- ^ per label, the document in the registry
    }

-- | The machines of a label; 'front' is the one front.
of' :: Fleet' -> Text -> [Machine]
of' f l = [m | m <- f.f_machines, m.m_label == l]

front :: Fleet' -> Machine
front f = case of' f "front" of
    m : _ -> m
    [] -> error "no front"

webs :: Fleet' -> [Machine]
webs f = of' f "web" <> of' f "web-canary"

-- | Where the image's programs and the directory are; 'Left' without them.
given :: IO (Either String FilePath)
given = do
    optedIn <- vmTierOptedIn
    from <- lookupEnv "SALMON_FLEET_MACHINE"
    tools <- mapM findExecutable ["qemu-system-x86_64", "qemu-img", "python3"]
    pure $ case from of
        _ | not optedIn -> Left vmTierOptInSkip
        Nothing -> Left "SALMON_FLEET_MACHINE is not set to the directory of a fleet"
        _ | any isNothing tools -> Left "no qemu-system-x86_64, qemu-img or python3"
        Just d -> Right d

-- | The disk is shared, not copied: no machine writes to it.
beside :: FilePath -> FilePath -> IO ()
beside from dir = do
    createDirectoryIfMissing True (dir </> "registry" </> "binaries")
    createDirectoryIfMissing True (dir </> "statuses")
    forM_ ["vmlinuz", "initrd.img", "start.sh", "registry.py", "key"] $ \n -> copyFile (from </> n) (dir </> n)
    (code, _, err) <- readCreateProcessWithExitCode (proc "ln" ["-s", from </> "disk.img", dir </> "disk.img"]) ""
    assertEqual err ExitSuccess code

open :: IO (Either String Fleet')
open = do
    found <- given
    forM found $ \from -> do
        tmp <- getCanonicalTemporaryDirectory
        dir <- createTempDirectory tmp "salmon-fleet"
        flip onException (removePathForcibly dir) $ do
            beside from dir
            key <- either (assertFailure . Text.unpack) pure =<< Signature.readPrivateKeyFile (dir </> "key")
            let who = [("front", 11), ("web-canary", 21)] <> [("web", n) | n <- [22 .. 26]]
            ports <- quietPorts (length who)
            Fleet' dir key [Machine l n p | ((l, n), p) <- zip who ports]
                <$> newMVar Map.empty
                <*> newMVar Nothing
                <*> newIORef []
                <*> newMVar []
                <*> newIORef Map.empty

close :: Fleet' -> IO ()
close f = do
    mapM_ cancel =<< readMVar f.f_client
    registryOff f
    mapM_ (powerCut f) f.f_machines
    removePathForcibly f.f_dir

-- | On a failure, what the machines said last.
watched :: Fleet' -> (Fleet' -> Assertion) -> Assertion
watched f act =
    act f `onException` do
        ls <- statuses f
        note ("the statuses:\n" <> Text.unlines [Text.unwords [d.docHost, tshow d.docWritten, tshow (map (.appliedDocId) d.docLabels), tshow d.docRefused, tshow d.docBinary, tshow d.docLastFollow] | d <- Map.elems ls])
        forM_ f.f_machines $ \m -> says m >>= \ws -> note (m_name m <> " says: " <> Text.unwords ws)
        forM_ f.f_machines $ \m -> do
            text <- consoleOf f m
            note ("the end of the console of " <> m_name m <> ":\n" <> decode (ByteString.takeEnd 4000 text))

registryOn :: Fleet' -> IO ()
registryOn f = readMVar f.f_registry >>= \on -> unless (isJust on) $ do
    (_, _, _, ph) <- createProcess (proc "python3" [f.f_dir </> "registry.py"]){close_fds = True, std_in = NoStream}
    modifyMVar_ f.f_registry (const (pure (Just ph)))
    until' "the registry listens" 20 (either (const False) (const True) <$> ask 1000 8090 "/")

registryOff :: Fleet' -> IO ()
registryOff f = swapMVar f.f_registry Nothing >>= mapM_ (\ph -> terminateProcess ph >> waitForProcess ph)

powerOn :: Fleet' -> Machine -> IO ()
powerOn f m = do
    env' <- getEnvironment
    -- each start has a console of its own; what came before is added to the log
    old <- consoleOf f m
    ByteString.appendFile (f.f_dir </> (Text.unpack (m_name m) <> ".before")) old
    let args = [Text.unpack m.m_label, show m.m_n, show m.m_port, "-monitor", "unix:" <> monitorOf f m <> ",server=on,wait=off"]
    (_, _, _, ph) <- createProcess (proc (f.f_dir </> "start.sh") args){close_fds = True, std_in = NoStream, env = Just (("CONSOLE", "file:" <> consoleFile f m) : env')}
    modifyMVar_ f.f_running (pure . Map.insert (m_name m) ph)

powerCut :: Fleet' -> Machine -> IO ()
powerCut f m = do
    running <- readMVar f.f_running
    forM_ (Map.lookup (m_name m) running) $ \ph -> terminateProcess ph >> waitForProcess ph
    modifyMVar_ f.f_running (pure . Map.delete (m_name m))

monitorOf, consoleFile :: Fleet' -> Machine -> FilePath
monitorOf f m = f.f_dir </> (Text.unpack (m_name m) <> ".monitor")
consoleFile f m = f.f_dir </> (Text.unpack (m_name m) <> ".console")

consoleOf :: Fleet' -> Machine -> IO ByteString.ByteString
consoleOf f m = either (\(_ :: IOException) -> "") id <$> try (ByteString.readFile (consoleFile f m))

keys :: Fleet' -> Machine -> Text -> Assertion
keys f m what = Qemu.monitorCommand (monitorOf f m) what >>= assertBool "qemu's monitor"

-------------------------------------------------------------------------------
-- What is published

{- | Signed, then in place whole; back is when. The time in a document is its
order, so each is later than the last.
-}
publishWith :: Fleet' -> Signature.PrivateKey -> Text -> Text -> Value -> IO Double
publishWith f key forLabel at doc = do
    lbl <- either (assertFailure . Text.unpack) pure (Follow.mkLabel forLabel)
    signed <- either (assertFailure . Text.unpack) pure =<< Signature.signDocumentFor key (Just lbl) (Aeson.encode doc)
    place f at (LByteString.toStrict signed)

place :: Fleet' -> Text -> ByteString.ByteString -> IO Double
place f at bytes = do
    let path = f.f_dir </> "registry" </> (Text.unpack at <> ".json")
    ByteString.writeFile (path <> ".new") bytes
    renameFile (path <> ".new") path
    getMonotonicTime

document :: UTCTime -> Text -> [[Text]] -> Maybe Named -> Value
document at ident seeds binary =
    object $
        ["salmon" .= (1 :: Int), "id" .= ident, "published" .= at, "seeds" .= [object ["seed" .= s] | s <- seeds]]
            <> ["binary" .= binaryMember (Map.fromList [("linux-x86_64", b)]) | Just b <- [binary]]

publish :: Fleet' -> Text -> Text -> [Text] -> Maybe Named -> IO Double
publish f label ident seed binary = do
    now <- getCurrentTime
    let doc = document now ident [seed] binary
    atomicModifyIORef' f.f_published (\p -> (Map.insert label doc p, ()))
    publishWith f f.f_key label label doc

web :: Text -> [Text]
web v = ["web", "--version", v]

-- | The front before these machines.
before :: [Machine] -> [Text]
before ms = "front" : concat [["--backend", "10.77.0." <> tshow m.m_n] | m <- ms]

-------------------------------------------------------------------------------
-- What answers

data Sample = Sample
    { s_at :: Double
    , s_took :: Double
    , s_answer :: Either Text Text
    -- ^ what went wrong, or the body
    }

-- | The body of a 200.
ask :: Int -> Int -> Text -> IO (Either Text Text)
ask ms port path = fmap (either (\(e :: IOException) -> Left (Text.takeWhileEnd (/= ':') (tshow e))) (fromMaybe (Left "no answer in time"))) . try . timeout (ms * 1000) $
    bracket (Socket.socket Socket.AF_INET Socket.Stream 0) Socket.close $ \s -> do
        Socket.withFdSocket s Socket.setCloseOnExecIfNeeded
        Socket.connect s (Socket.SockAddrInet (fromIntegral port) (Socket.tupleToHostAddress (127, 0, 0, 1)))
        SocketBS.sendAll s (Text.encodeUtf8 ("GET " <> path <> " HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n"))
        t <- everything s []
        let (h, body) = ByteString.breakSubstring "\r\n\r\n" t
        pure $ case C8.words (C8.takeWhile (/= '\r') h) of
            _ : "200" : _ -> Right (decode (ByteString.drop 4 body))
            _ : code : _ -> Left (decode code)
            _ -> Left "closed without an answer"
  where
    everything s acc = SocketBS.recv s 65536 >>= \x -> if ByteString.null x then pure (ByteString.concat (reverse acc)) else everything s (x : acc)

-- | The words of a machine's own web server: for @web@ its version, name and process.
says :: Machine -> IO [Text]
says m = either (const []) Text.words <$> ask 1000 m.m_port (if m.m_label == "front" then "/front" else "/")

-- | Four at a time, each after a pause of 20 ms.
clientOn :: Fleet' -> IO ()
clientOn f = do
    going <- forM [1 :: Int .. 4] $ \_ -> async . forever $ do
        begun <- getMonotonicTime
        answer <- ask 10000 (front f).m_port "/"
        done <- getMonotonicTime
        atomicModifyIORef' f.f_samples (\ss -> (Sample begun (done - begun) answer : ss, ()))
        threadDelay 20000
    modifyMVar_ f.f_client (pure . (going <>))

-- | What the client saw while this ran: requests, those that failed by reason, the longest.
seen :: Fleet' -> Text -> IO a -> IO (a, [Sample])
seen f what act = do
    begun <- getMonotonicTime
    a <- act
    ended <- getMonotonicTime
    threadDelay 300000
    ss <- filter (\s -> s.s_at >= begun && s.s_at <= ended) <$> readIORef f.f_samples
    let failures = [(why, 1 :: Int) | Sample _ _ (Left why) <- ss]
        late = length [() | s <- ss, s.s_took > 0.5]
    note $
        what <> ": " <> seconds (ended - begun) <> ", " <> tshow (length ss) <> " requests, " <> tshow (length failures) <> " failed"
            <> foldMap (\(w, n) -> " (" <> tshow n <> " x " <> w <> ")") (Map.toList (Map.fromListWith (+) failures))
            <> ", " <> tshow late <> " took more than 0.5 s, the longest "
            <> seconds (maximum (0 : map (.s_took) ss))
            <> case [s.s_at | s@(Sample _ _ (Left _)) <- ss] of
                [] -> ""
                ts -> "; failures between " <> seconds (minimum ts - begun) <> " and " <> seconds (maximum ts - begun)
    assertBool "the client was there" (not (null ss))
    pure (a, ss)

failed :: [Sample] -> Int
failed ss = length [() | Sample _ _ (Left _) <- ss]

{- | When each machine first answered so, since the time given; none may take
longer than the limit.
-}
reached :: String -> Double -> Double -> [Machine] -> (Machine -> [Text] -> Bool) -> IO [(Machine, Double)]
reached what limit begun ms good = forConcurrently ms $ \m -> do
    until' (Text.unpack (m_name m) <> ": " <> what) limit (good m <$> says m)
    now <- getMonotonicTime
    pure (m, now - begun)

-- | A web server of this version, or the front.
version :: Text -> Machine -> [Text] -> Bool
version v m ws = case ws of
    ["web", v', host, _] -> v' == v && host == m_name m
    _ -> False

times :: [(Machine, Double)] -> Text
times ts = "first " <> seconds (minimum all') <> ", last " <> seconds (maximum all') <> " (" <> Text.intercalate ", " [m_name m <> " " <> seconds t | (m, t) <- ts] <> ")"
  where
    all' = map snd ts

-- | The process that answers, of each.
processes :: [Machine] -> IO (Map Text Text)
processes ms = Map.fromList <$> forM ms (\m -> (,) (m_name m) . fromMaybe "" . lastOf <$> says m)
  where
    lastOf ws = if null ws then Nothing else Just (last ws)

-- | How often PID 1 started the service since power-on.
startsOf :: Fleet' -> Machine -> IO Int
startsOf f m = length . filter (Text.encodeUtf8 ("salmon-init: " <> service <> ": started") `ByteString.isInfixOf`) . C8.lines <$> consoleOf f m
  where
    service = if m.m_label == "front" then "front" else "web"

-- | The newest status of each machine, as the fold of @salmon-fleet status@ reads them.
statuses :: Fleet' -> IO (Map Text Document)
statuses f = Map.fromList . map (\(_, d) -> (d.docHost, d)) . fst <$> Fleet.readStatusDir (f.f_dir </> "statuses")

rows :: Fleet' -> IO (Map Text Fleet.Row)
rows f = do
    (docs, _) <- Fleet.readStatusDir (f.f_dir </> "statuses")
    now <- getCurrentTime
    pure (Map.fromList [(r.rowHost, r) | r <- Fleet.fold Fleet.defaultOptions now docs])

-- | The status of each says that it has this document, and that all is well.
converged :: Fleet' -> [Machine] -> Text -> IO Bool
converged f ms ident = do
    rs <- rows f
    pure (and [maybe False good (Map.lookup (m_name m) rs) | m <- ms])
  where
    good :: Fleet.Row -> Bool
    good r = map (.appliedDocId) r.rowLabels == [ident] && r.rowNodes > 0 && r.rowConverged == r.rowNodes && null r.rowRefused && not r.rowStale

seconds :: Double -> Text
seconds s = tshow (fromIntegral (round (s * 10) :: Int) / 10 :: Double) <> " s"

-------------------------------------------------------------------------------

starts :: Fleet' -> Assertion
starts f = do
    registryOn f
    _ <- publish f "web" "web@1" (web "1") Nothing
    _ <- publish f "web-canary" "web-canary@1" (web "1") Nothing
    _ <- publish f "front" "front@1" (before (webs f)) Nothing
    begun <- getMonotonicTime
    mapM_ (powerOn f) f.f_machines
    at <- reached "it answers" 180 begun f.f_machines $ \m ws -> version "1" m ws || take 3 ws == ["front", "6", m_name m]
    note ("power-on of all seven to each answering: " <> times at)
    until' "the front reaches each of them" 30 $ do
        hosts <- forM [1 :: Int .. 18] $ \_ -> either (const "") id <$> ask 2000 (front f).m_port "/"
        pure (sort (foldr (\h hs -> if h `elem` hs then hs else h : hs) [] [Text.unwords (take 1 (drop 2 (Text.words h))) | h <- hosts]) == sort (map m_name (webs f)))
    forM_ [("web", "web@1"), ("web-canary", "web-canary@1"), ("front", "front@1")] $ \(l, d) ->
        until' ("the statuses of " <> Text.unpack l) 60 (converged f (of' f l) d)
    forM_ f.f_machines $ \m -> do
        startsOf f m >>= assertEqual (Text.unpack (m_name m) <> ": its service was started once") 1
        text <- consoleOf f m
        assertBool "it is PID 1 that started it" ("salmon-init" `ByteString.isInfixOf` text)
    clientOn f
    threadDelay 2000000

changedWeb :: Fleet' -> Assertion
changedWeb f = do
    let others = front f : of' f "web-canary"
    was <- processes f.f_machines
    (at, ss) <- seen f "1. a changed web server" $ do
        begun <- publish f "web" "web@2" (web "2") Nothing
        at <- reached "the new version" 60 begun (of' f "web") (version "2")
        until' "the statuses" 30 (converged f (of' f "web") "web@2")
        pure at
    note ("1. publishing to each web server's new version: " <> times at)
    assertEqual "the front asks the next one" 0 (failed ss)
    assertBool "the client sees it, through a front that was not told" (or ["web 2 " `Text.isPrefixOf` a | Sample _ _ (Right a) <- ss])
    threadDelay 6000000
    now <- processes f.f_machines
    forM_ others $ \m -> assertEqual (Text.unpack (m_name m) <> " goes on") (Map.lookup (m_name m) was) (Map.lookup (m_name m) now)
    forM_ others $ \m -> startsOf f m >>= assertEqual (Text.unpack (m_name m) <> " restarted nothing") 1
    forM_ (of' f "web") $ \m -> startsOf f m >>= assertEqual (Text.unpack (m_name m) <> " restarted it once") 2
    forM_ (of' f "web-canary") $ \m -> says m >>= assertBool "the canary has the old one" . version "1" m

changedFront :: Fleet' -> Assertion
changedFront f = do
    was <- processes (webs f)
    let fewer = drop 1 (webs f)
    _ <- seen f "1. a changed front" $ do
        begun <- publish f "front" "front@2" (before fewer) Nothing
        at <- reached "five behind it" 60 begun [front f] (\m ws -> take 3 ws == ["front", "5", m_name m])
        note ("1. publishing to the front's new list: " <> times at)
    asked <- forM [1 :: Int .. 15] $ \_ -> ask 2000 (front f).m_port "/"
    assertBool "the one that is not in the list is not asked" (and [maybe True (not . (`Text.isInfixOf` a)) (m_name <$> firstOf (webs f)) | Right a <- asked])
    _ <- publish f "front" "front@3" (before (webs f)) Nothing
    _ <- getMonotonicTime >>= \t -> reached "all six behind it" 60 t [front f] (\m ws -> take 3 ws == ["front", "6", m_name m])
    processes (webs f) >>= assertEqual "the web servers go on" was
  where
    firstOf ms = case ms of
        m : _ -> Just m
        [] -> Nothing

refused :: Fleet' -> Assertion
refused f = do
    was <- processes f.f_machines
    stranger <- Signature.generateKeyPair
    good <- Map.lookup "web" <$> readIORef f.f_published >>= maybe (assertFailure "no document") pure
    now <- getCurrentTime
    let doc ident seeds = document (addUTCTime 1 now) ident seeds Nothing
        ours = publishWith f f.f_key "web" "web"
        each =
            [ ("no document at all", "not even JSON", place f "web" "{\"salmon\": 1, \"id\": \"web@")
            , ("another's signature", "no signature verifies", publishWith f stranger "web" "web" (doc "web@strange" [web "66"]))
            , ("nobody's signature", "unsigned document", place f "web" (LByteString.toStrict (Aeson.encode (doc "web@unsigned" [web "66"]))))
            , ("another label's", "web-canary", publishWith f f.f_key "web-canary" "web" (doc "web@canary" [web "66"]))
            , ("words that nobody knows", "colour", ours (doc "web@words" [["web", "--colour", "blue"]]))
            , ("a version that would be configuration", "a version is 1 to 40", ours (doc "web@injected" [web "1; }"]))
            , ("a network for the machine", "nothing else", ours (doc "web@base" [["base", "--name", "x", "--address", "10.77.0.99"]]))
            , ("two services", "one of them", ours (doc "web@two" [web "66", before (webs f)]))
            , ("an older one", "before the one in force", ours (document (addUTCTime (-86400) now) "web@old" [web "66"] Nothing))
            ]
    (_, ss) <- seen f "2. nine documents that are refused" . forM_ each $ \(what, why, put) -> do
        begun <- put
        until' (what <> ": the status of each says why") 90 $ do
            ds <- statuses f
            pure (and [maybe False (\d -> any ((why `Text.isInfixOf`) . (.refusedDocWhy)) (d.docRefused)) (Map.lookup (m_name m) ds) | m <- of' f "web"])
        told <- getMonotonicTime
        ds <- statuses f
        note ("2. " <> Text.pack what <> ": each says so after " <> seconds (told - begun) <> ": " <> Text.take 200 (Text.unwords (Text.words (foldMap (.refusedDocWhy) (take 1 (foldMap (.docRefused) (Map.lookup "web-22" ds)))))))
        -- what the next one has to differ from
        forgotten
    assertEqual "no request failed" 0 (failed ss)
    processes f.f_machines >>= assertEqual "every service goes on" was
    until' "the table says so, of these alone" 60 $ do
        rs <- rows f
        pure (and [(("refused" `Text.isSuffixOf`) . Fleet.renderRow <$> Map.lookup (m_name m) rs) == Just (m.m_label == "web") | m <- f.f_machines])
    begun <- publishWith f f.f_key "web" "web" good
    until' "the good one again: nothing is refused any more" 90 (converged f (of' f "web") "web@2")
    ended <- getMonotonicTime
    note ("2. the good document is back: the statuses are clean after " <> seconds (ended - begun))
    processes f.f_machines >>= assertEqual "and every service goes on" was
  where
    -- a status of before must not pass for the next document's
    forgotten = forM_ (of' f "web") $ \m -> do
        let path = f.f_dir </> "statuses" </> (Text.unpack (m_name m) <> ".json")
        there <- doesFileExist path
        when there (removePathForcibly path)

-- | The program with a word after its end: another digest, and it runs as before.
another :: Fleet' -> Text -> ByteString.ByteString -> IO Named
another f name bytes = do
    ByteString.writeFile (f.f_dir </> "registry" </> "binaries" </> Text.unpack name) bytes
    pure (Named ("http://10.0.2.2:8090/binaries/" <> name) (digestBytes (LByteString.fromStrict bytes)) (ByteString.length bytes))

programOf :: FilePath -> IO ByteString.ByteString
programOf name = either (assertFailure . ("no " <>)) (\d -> ByteString.readFile (d </> "programs" </> name)) =<< given

binaryOf :: Text -> Document -> Maybe Text
binaryOf k d = case d.docBinary >>= field [k] of
    Just (String t) -> Just t
    _ -> Nothing

newSupervisor :: Fleet' -> Assertion
newSupervisor f = do
    was <- processes f.f_machines
    told <- statuses f
    old <- digestBytes . LByteString.fromStrict <$> programOf "salmon-fleet-machine"
    forM_ f.f_machines $ \m -> assertEqual "the disk's program runs" (Just old) (binaryOf "running" =<< Map.lookup (m_name m) told)
    new <- another f "second" . (<> "\nthe second one") =<< programOf "salmon-fleet-machine"
    (_, ss) <- seen f "3. a new supervisor for all" $ do
        begun <- publish f "web" "web@3" (web "2") (Just new)
        _ <- publish f "web-canary" "web-canary@3" (web "1") (Just new)
        _ <- publish f "front" "front@4" (before (webs f)) (Just new)
        at <- forConcurrently f.f_machines $ \m -> do
            until' (Text.unpack (m_name m) <> " runs the new one") 180 $ do
                d <- Map.lookup (m_name m) <$> statuses f
                pure ((d >>= binaryOf "running") == Just new.namedDigest && (d >>= binaryOf "state") == Just "running")
            now <- getMonotonicTime
            pure (m, now - begun)
        note ("3. publishing to each machine saying that it runs the new supervisor (" <> tshow (new.namedSize `div` 1000000) <> " MB): " <> times at)
    assertEqual "no request failed" 0 (failed ss)
    until' "the statuses" 60 (and <$> sequence [converged f (of' f "web") "web@3", converged f [front f] "front@4"])
    processes f.f_machines >>= assertEqual "every service is the process it was" was

badSupervisor :: Fleet' -> Assertion
badSupervisor f = do
    was <- processes f.f_machines
    running <- Map.map (binaryOf "running") <$> statuses f
    -- a static program for this machine, that is no salmon
    bad <- another f "bad" =<< programOf "salmon-init"
    (_, ss) <- seen f "3. a supervisor that fails its own check" $ do
        begun <- publish f "web" "web@4" (web "67") (Just bad)
        until' "each web server says why not" 90 $ do
            ds <- statuses f
            pure . and $ [maybe False (\d -> binaryOf "state" d == Just "kept" && binaryOf "wanted" d == Just bad.namedDigest && maybe False (not . Text.null) (binaryOf "why" d)) (Map.lookup (m_name m) ds) | m <- of' f "web"]
        now <- getMonotonicTime
        ds <- statuses f
        note ("3. each says so after " <> seconds (now - begun) <> ": " <> Text.take 200 (fromMaybe "" (binaryOf "why" =<< Map.lookup "web-22" ds)))
    assertEqual "no request failed" 0 (failed ss)
    forM_ (of' f "web") $ \m -> do
        now <- Map.lookup (m_name m) <$> statuses f
        assertEqual "the same supervisor" (Map.lookup (m_name m) running) (binaryOf "running" <$> now)
        says m >>= assertBool "and not the version of its document" . version "2" m
    processes f.f_machines >>= assertEqual "every service goes on" was
    begun <- publish f "web" "web@5" (web "3") Nothing
    at <- reached "the next good document" 90 begun (of' f "web") (version "3")
    note ("3. after that, the next good document: " <> times at)
    until' "the refusal is over" 60 (converged f (of' f "web") "web@5")

registryAway :: Fleet' -> Assertion
registryAway f = case of' f "web" of
    reset : rebooted : off : rest -> flip finally (registryOn f) $ do
        before' <- processes (front f : rest)
        registryOff f
        newest <- statuses f
        let wanted = binaryOf "running" =<< Map.lookup (m_name reset) newest
        (_, ss) <- seen f "4. no registry, and three machines start again" $ do
            begun <- getMonotonicTime
            keys f reset "system_reset"
            keys f rebooted "sendkey ctrl-alt-delete"
            powerCut f off
            threadDelay 3000000
            powerOn f off
            forM_ [reset, rebooted, off] $ \m -> until' "it is down" 40 (null <$> says m) >> pure ()
            at <- reached "it serves what it kept" 120 begun [reset, rebooted, off] (version "3")
            note ("4. from a reset, a reboot and a power cut to serving again, without a registry: " <> times at)
        note ("4. failed in that time: " <> tshow (failed ss))
        forM_ [reset, rebooted, off] $ \m -> do
            text <- consoleOf f m
            assertBool "it says that it goes by what it kept" ("replaying the cached document" `ByteString.isInfixOf` text)
        -- the next documents wait where nobody can read them yet
        _ <- publish f "web" "web@6" (web "4") Nothing
        threadDelay 15000000
        says reset >>= assertBool "nothing changes" . version "3" reset
        processes (front f : rest) >>= assertEqual "the others never stopped" before'
        begun <- getMonotonicTime
        registryOn f
        at <- reached "it catches up" 90 begun (of' f "web") (version "4")
        note ("4. from the registry's return to the document that waited there: " <> times at)
        until' "the statuses" 60 (converged f (of' f "web") "web@6")
        now <- statuses f
        forM_ [reset, rebooted, off] $ \m -> assertEqual "with the supervisor of the document, not the disk's" wanted (binaryOf "running" =<< Map.lookup (m_name m) now)
    _ -> assertFailure "too few web servers"

{- | The machine answers with the new version, so it has the document, and its
power goes at that moment, with no registry to ask.
-}
resetAfterDocument :: Fleet' -> Assertion
resetAfterDocument f = case of' f "web" of
    m : _ -> do
        begun <- publish f "web" "web@7" (web "5") Nothing
        _ <- reached "the new version" 60 begun [m] (version "5")
        keys f m "system_reset"
        registryOff f
        until' "it is down" 20 (null <$> says m)
        back <- getMonotonicTime
        flip finally (registryOn f) $ do
            at <- reached "it serves the new version from what it kept" 90 back [m] (version "5")
            note ("4. reset at the first answer of a new version, no registry: " <> times at)
        _ <- reached "the others" 60 begun (of' f "web") (version "5")
        pure ()
    _ -> assertFailure "no web server"

duringRollout :: Fleet' -> Assertion
duringRollout f = case of' f "web" of
    reset : off : unplugged : alone : rest -> do
        -- its way to the registry, or to the front, is cut before the change
        keys f unplugged "set_link host off"
        keys f alone "set_link fleet off"
        _ <- seen f "5. a change while four machines are in trouble" $ do
            begun <- publish f "web" "web@8" (web "6") Nothing
            keys f reset "system_reset"
            powerCut f off
            at <- reached "the new version" 60 begun rest (version "6")
            note ("5. the machine without trouble: " <> times at)
            again <- getMonotonicTime
            powerOn f off
            at' <- reached "the new version" 90 again [reset, off] (version "6")
            note ("5. the reset one and the one that was off, from the power-on of the latter: " <> times at')
            until' "the fleet's network is not needed for a change" 60 (version "6" alone <$> says alone)
        -- by the front, since the cable cut is also the one to this computer
        let through = [["web", "5", m_name unplugged]]
        ss <- forM [1 :: Int .. 30] $ \_ -> either (const []) (take 3 . Text.words) <$> ask 2000 (front f).m_port "/"
        assertBool ("cut off from the registry it goes on with what it has: " <> show ss) (any (`elem` through) ss)
        assertBool "the one without the fleet's network is not asked" (not (any ((== [m_name alone]) . drop 2) ss))
        begun <- getMonotonicTime
        keys f unplugged "set_link host on"
        keys f alone "set_link fleet on"
        at <- reached "the new version" 90 begun [unplugged] (version "6")
        note ("5. the one that was cut off, from the cable's return: " <> times at)
        until' "the front asks each again" 60 $ do
            hosts <- forM [1 :: Int .. 18] $ \_ -> either (const "") (Text.unwords . take 1 . drop 2 . Text.words) <$> ask 2000 (front f).m_port "/"
            pure (all ((`elem` hosts) . m_name) (webs f))
        until' "the statuses" 60 (converged f (of' f "web") "web@8")
    _ -> assertFailure "too few web servers"

-- | The canary and the others have one version when this is over.
allAtOnce :: Fleet' -> Assertion
allAtOnce f = do
    rounds <- forM ["7", "8", "9", "10", "11"] $ \v -> do
        (at, ss) <- seen f ("6. all at once, version " <> v) $ do
            begun <- publish f "web" ("web@v" <> v) (web v) Nothing
            _ <- publish f "web-canary" ("web-canary@v" <> v) (web v) Nothing
            at <- reached "the new version" 60 begun (webs f) (version v)
            until' "the statuses" 30 ((&&) <$> converged f (of' f "web") ("web@v" <> v) <*> converged f (of' f "web-canary") ("web-canary@v" <> v))
            pure at
        note ("6. all at once, version " <> v <> ": " <> times at)
        pure (maximum (map snd at), failed ss, length ss)
    note ("6. all at once: to the last machine " <> Text.intercalate ", " [seconds t | (t, _, _) <- rounds] <> "; failed " <> Text.intercalate ", " [tshow a <> " of " <> tshow b | (_, a, b) <- rounds])

canaryFirst :: Fleet' -> Assertion
canaryFirst f = do
    rounds <- forM ["12", "13", "14"] $ \v -> do
        ((canary, all'), ss) <- seen f ("6. the canary first, version " <> v) $ do
            begun <- publish f "web-canary" ("web-canary@v" <> v) (web v) Nothing
            until' "the canary's status" 60 (converged f (of' f "web-canary") ("web-canary@v" <> v))
            seenAt <- getMonotonicTime
            says' <- concat <$> mapM says (of' f "web-canary")
            assertBool "and it is as it says" (take 2 says' == ["web", v])
            _ <- publish f "web" ("web@v" <> v) (web v) Nothing
            at <- reached "the new version" 60 begun (of' f "web") (version v)
            until' "the statuses" 30 (converged f (of' f "web") ("web@v" <> v))
            pure (seenAt - begun, maximum (map snd at))
        pure (canary, all', failed ss, length ss)
    note ("6. the canary first: its status says so after " <> Text.intercalate ", " [seconds t | (t, _, _, _) <- rounds] <> "; the last machine after " <> Text.intercalate ", " [seconds t | (_, t, _, _) <- rounds] <> "; failed " <> Text.intercalate ", " [tshow a <> " of " <> tshow b | (_, _, a, b) <- rounds])

-------------------------------------------------------------------------------

{- | Its blocks of commands but the ones that build and make the disk, which
@--init-tests fleet@ runs, with a home of the test's own.
-}
guide :: Assertion
guide =
    given >>= \found -> case found of
        Left why -> hPutStrLn stderr ("SKIPPED: fleet: " <> why)
        Right from -> do
            text <- Text.readFile "../resources/machine-fleet.md"
            tool <- lookupEnv "SALMON_FLEET_TOOL"
            tmp <- getCanonicalTemporaryDirectory
            home <- createTempDirectory tmp "salmon-fleet-guide"
            flip finally (removePathForcibly home) $ do
                createDirectoryIfMissing True (home </> "fleet")
                beside from (home </> "fleet")
                env' <- filter ((`notElem` ["HOME", "f"]) . fst) <$> getEnvironment
                let blocks = [fst (Text.breakOn "```" x) | x <- drop 1 (Text.splitOn "```sh\n" text)]
                    with' needle = [b | b <- blocks, needle `Text.isInfixOf` b]
                    bash script = (proc "bash" ["-euo", "pipefail", "-c", Text.unpack script]){env = Just (env' <> [("HOME", home), ("f", fromMaybe "" tool)])}
                    done script = do
                        (code, out, err) <- readCreateProcessWithExitCode (bash script) ""
                        unless (code == ExitSuccess) $ assertFailure ("the guide's " <> Text.unpack script <> ": " <> show code <> "\n" <> out <> err)
                        pure out
                    going name script act = withFile (home </> name) WriteMode $ \h -> do
                        (nothing, _keep) <- createPipe
                        withCreateProcess (bash script){std_in = UseHandle nothing, std_out = UseHandle h, std_err = UseHandle h, create_group = True} $ \_ _ _ ph ->
                            flip finally (interruptProcessGroupOf ph >> terminateProcess ph >> waitForProcess ph) act
                assertBool "a built salmon-fleet" (isJust tool)
                case (with' "registry.py", with' "publish()", with' "start.sh", with' "curl", with' "version 2", with' ".pid") of
                    ([serve], [first], [run'], [look], [change], [stop]) ->
                        going "registry.log" serve $ do
                            until' "the guide's registry" 20 (either (const False) (const True) <$> ask 1000 8090 "/")
                            _ <- done first
                            flip finally (void (readCreateProcessWithExitCode (bash stop) "")) $ do
                              -- the machines hold its output open
                              going "start.log" run' $ do
                                until' "the guide's fleet answers" 180 (either (const False) ("web 1 " `Text.isPrefixOf`) <$> ask 1000 8080 "/")
                                until' "each has said how it is" 60 ((\(code, out, _) -> code == ExitSuccess && length (filter ("following" `isInfixOf`) (lines out)) == 4) <$> readCreateProcessWithExitCode (bash look) "")
                                out <- done look
                                note ("the guide's look:\n" <> Text.pack out)
                                -- the change is published with the function of the first block
                                _ <- done (first <> change)
                                until' "the guide's change" 60 (either (const False) ("web 2 " `Text.isPrefixOf`) <$> ask 1000 8080 "/")
                    (a, b, c, d, e, g) -> assertFailure ("the guide has " <> show (map length [a, b, c, d, e, g]) <> " blocks that serve, publish, start, look, change and stop")

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
