{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | "Salmon.Builtin.Nodes.SalmonInit": the @SalmonInit.service@ node.

Layer 0: the node's shape ('Ref', @help@, @notes@ with environment names
but never values, the keyed fingerprint of the values (pinned), @up@
refusing, the 'Reattach' marker) and the exit-status mapping, with QuickCheck
properties.

Layer 1: the node's @check@, @managed@ action and @down@ against a fake PID 1 that
speaks the spawn protocol over real @SOCK_SEQPACKET@ socketpairs (and once
over a listening socket, through 'connectControl'), including a lost
connection and cancellation; then the node under "Salmon.Actions.Upkeep",
which is what holds it under @run serve@. The fake keeps PID 1's state
(slots, subscriptions per connection) but starts no process: an exit is
something the test makes happen. The real PID 1 is tested on its own side
(@rs\/salmon-init\/tests@); both read the same protocol fixture.
-}
module Test.SalmonInitServiceSpec (tests) where

import Control.Concurrent (forkIO, myThreadId, threadDelay)
import Control.Concurrent.Async (async, cancel, wait, waitCatch, withAsync)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM
import Control.Exception (SomeException, bracket, fromException, throwIO, try)
import Control.Monad (forM_, forever, unless, void, when)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isLeft)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import System.Directory (doesFileExist, doesPathExist)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process (CreateProcess (..), StdStream (..), createProcess, getPid, terminateProcess, waitForProcess)
import System.Exit (ExitCode (..))
import System.Timeout (timeout)
import Test.QuickCheck (Gen, Property, chooseInt, counterexample, elements, forAll, ioProperty, listOf, listOf1, (===), (=/=), (.&&.))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Actions.Upkeep as Upkeep
import Salmon.Builtin.Extension (Extension, Op, amendNode, check, down, dynamics, evalDeps, help, managed, notes, ref, up)
import qualified Salmon.Builtin.Nodes.Daemon as Daemon
import Salmon.Builtin.Nodes.SalmonInit
import Salmon.Builtin.Nodes.SalmonInit.Protocol (Answer (..), Event (..), Message (..), Reply (..), Request (..), Slot, SlotReport (..), Spawn (..))
import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as P
import Salmon.Builtin.Nodes.User (Group (..), User (..))
import Salmon.Op.Actions (Act (..), Actions (..))
import qualified Salmon.Op.OpGraph as OpGraph
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Reattach (Reattach (..), isReattachDynamic, reattaches)
import Salmon.Op.Status (Direction (..))
import Salmon.Op.Supervision (millis)
import Salmon.Reporter (ReporterM (..), silent)
import System.Process (proc)
import Test.Harness (withSocketDir)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.SalmonInit"
        [ testGroup
            "Layer 0"
            [ testCase "help, ref and notes" shape
            , testCase "up refuses, down needs PID 1, and the node re-attaches" oneShot
            , testCase "an environment under a key: names and an HMAC, pinned" keyedShape
            , testProperty "no environment renders the same with or without a key" noEnvUnchanged
            , testProperty "a keyed fingerprint follows the values and shows none of them" envFingerprintFollowsValues
            , testProperty "the fingerprint depends on the key" envFingerprintKeyed
            , testCase "a Daemon does not carry the re-attach marker" daemonUnmarked
            , testProperty "the ref is the slot's alone" refIsSlot
            , testProperty "a shorthand changes the shorthand only; none is salmon-init-service" shorthandOnly
            , testProperty "notes name environment variables but never show their values" envValuesHidden
            , testProperty "notes follow the command: a changed argv is a changed node" notesFollowArgv
            , testProperty "exit statuses read as a Daemon's exit codes" exitCodes
            ]
        , testGroup
            "Layer 1 (fake PID 1 over SOCK_SEQPACKET)"
            [ testCase "check is query: running, deferred, idle, unreachable" checks
            , testCase "managed spawns and returns the exit" spawnsAndExits
            , testCase "managed over a listening control socket" overControlSocket
            , testCase "a running slot is attached, not started again" attachesRunning
            , testCase "a deferred start is waited for" deferredThenStarted
            , testCase "a deferred start that fails is thrown" deferredThenFailed
            , testCase "cancelling signals the slot and waits for its exit" cancelSignals
            , testCase "a service ignoring the stop signal is killed" cancelKills
            , testCase "cancelling a deferred start withdraws it" cancelWithdraws
            , testCase "a lost connection re-attaches and keeps following" reconnects
            , testCase "a slot that ended while disconnected is LostExit" lostExit
            , testCase "nodes share one connection" sharesConnection
            , testCase "closing the client shuts the socket down; its reader closes it, on its own thread" closeIsReaders
            , testCase "down stops a running slot" downStops
            , testCase "down on an idle slot only asks" downIdle
            , testCase "down withdraws a deferred start" downWithdraws
            , testCase "down kills a service ignoring the stop signal" downKills
            , testCase "down throws when the stop is not seen" downNotStopped
            , testCase "managed refuses an environment without a key" refusesUnkeyedEnv
            ]
        , testGroup
            "Layer 1, under Upkeep"
            [ testCase "a supervisor finding the slot running subscribes, and restarts it on exit" upkeepReattaches
            , testCase "without the marker the same node is only polled" upkeepWithoutMarker
            ]
        , testGroup
            "Layer 2 (the real salmon-init under --pretend; SALMON_INIT_BIN)"
            [ testCase "spawn, exit status, cancel, down, and a new supervisor re-attaching" realPretend
            ]
        ]

-------------------------------------------------------------------------------
-- Layer 0

svc :: Spawn -> Service
svc = defaultService

sample :: Service
sample =
    svc
        (P.spawn "web" ["/usr/bin/web", "--port", "8080", "two words"])
            { spawn_env = Just ["PORT=8080", "TOKEN=hunter2"]
            , spawn_cwd = Just "/srv/web"
            , spawn_user = Just (User "web")
            , spawn_group = Just (Group "www")
            , spawn_umask = Just 0o027
            }

node :: Client -> Service -> Op
node = service silent

dagOf :: Op -> Dag.Dag Extension
dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps

-- | The node's own extension (it has no dependencies).
extOf :: Op -> Extension
extOf o = case Map.elems (Dag.dagNodes (dagOf o)) of
    [n] -> n.extension
    ns -> error ("expected one node, got " <> show (length ns))

offline :: IO Client
offline = newClient (throwIO (userError "no PID 1 here"))

shape :: IO ()
shape = do
    c <- offline
    let e = extOf (node c sample)
    assertEqual "help" "keeps web running under salmon-init" e.help
    assertEqual
        "notes"
        [ "argv: /usr/bin/web --port 8080 \"two words\""
        , "cwd: /srv/web"
        , "user: web"
        , "group: www"
        , "umask: 0o27"
        , "env: PORT, TOKEN"
        ]
        e.notes
    assertEqual "ref" (serviceRef sample) e.ref
    assertEqual "shorthand: the default, unchanged" "salmon-init-service" (shorthandOf (node c sample))
    assertEqual "a bare spawn notes only its argv" ["argv: /bin/true"] (serviceNotes (svc (P.spawn "t" ["/bin/true"])))

oneShot :: IO ()
oneShot = do
    c <- offline
    let e = extOf (node c sample)
    r <- try e.up
    case r of
        Left (_ :: Daemon.NeedsSupervisor) -> pure ()
        Right () -> assertFailure "up returned"
    d <- try e.down
    assertBool "down with no PID 1 to ask throws" (isLeft (d :: Either SomeException ()))
    assertBool "managed" (isJust e.managed)
    assertBool "carries Reattach" (reattaches e)
    v <- e.check
    assertEqual "an unreachable PID 1 is Unknown" Unknown v

testKey :: EnvKey
testKey = envKey "0123456789abcdef0123456789abcdef"

keyedShape :: IO ()
keyedShape = do
    let keyed = sample{service_envKey = Just testKey}
    assertEqual
        "notes: the names, then the HMAC (pinned)"
        [ "argv: /usr/bin/web --port 8080 \"two words\""
        , "cwd: /srv/web"
        , "user: web"
        , "group: www"
        , "umask: 0o27"
        , "env: PORT, TOKEN"
        , "env-values: hmac-sha256:" <> pinnedHmac
        ]
        (serviceNotes keyed)
    assertEqual "ref unchanged by the key" (serviceRef sample) (serviceRef keyed)
    c <- offline
    let e = extOf (node c keyed)
    assertEqual "help unchanged by the key" "keeps web running under salmon-init" e.help
    let public = Text.unlines (e.help : e.notes)
        plain = Text.decodeUtf8 (Base64.encode (SHA256.hash "hunter2"))
    assertBool "no value in public text" (not ("hunter2" `Text.isInfixOf` public))
    assertBool "no plain digest of a value" (not (plain `Text.isInfixOf` public))
    assertBool "the key's Show shows nothing" (not ("0123" `Text.isInfixOf` Text.pack (show testKey)))
  where
    pinnedHmac = Text.decodeUtf8 (Base64.encode (SHA256.hmac "0123456789abcdef0123456789abcdef" "salmon-init-env\0\&9:PORT=808013:TOKEN=hunter2"))

noEnvUnchanged :: Property
noEnvUnchanged =
    forAll (genSpawn "s") $ \sp ->
        let s = svc sp
         in (serviceNotes s{service_envKey = Just testKey} === serviceNotes s)
                .&&. (serviceNotes s === ["argv: " <> Text.unwords (fmap quoteArg sp.spawn_argv)])
  where
    quoteArg a
        | Text.null a || Text.any (\c -> c == ' ' || c == '"' || c == '\t') a = "\"" <> Text.replace "\"" "\\\"" a <> "\""
        | otherwise = a

genEnv :: Gen [Text]
genEnv = listOf1 ((\k n -> k <> "=s3cr3t-" <> Text.pack (show n)) <$> genKey <*> chooseInt (0, 1000000))
  where
    genKey = Text.pack <$> listOf1 (elements ("ABCXYZ_" :: String))

keyedWith :: EnvKey -> [Text] -> Service
keyedWith k env = (svc (P.spawn "svc" ["/bin/svc"]){spawn_env = Just env}){service_envKey = Just k}

envFingerprintFollowsValues :: Property
envFingerprintFollowsValues =
    forAll genEnv $ \a -> forAll genEnv $ \b ->
        let na = serviceNotes (keyedWith testKey a)
            nb = serviceNotes (keyedWith testKey b)
            public = Text.unlines na
            values = fmap (Text.drop 1 . Text.dropWhile (/= '=')) a
            plains = fmap (\v -> Text.decodeUtf8 (Base64.encode (SHA256.hash (Text.encodeUtf8 v)))) (a <> values)
         in counterexample (Text.unpack public) $
                ((a == b) === (na == nb))
                    .&&. all (\v -> not (v `Text.isInfixOf` public)) values
                    .&&. all (\d -> not (d `Text.isInfixOf` public)) plains

envFingerprintKeyed :: Property
envFingerprintKeyed =
    forAll genEnv $ \env ->
        serviceNotes (keyedWith testKey env) =/= serviceNotes (keyedWith (envKey "another key, another digest....") env)

daemonUnmarked :: IO ()
daemonUnmarked = do
    let e = extOf (Daemon.daemon silent (Daemon.defaultDaemon "d" (proc "/bin/true" [])))
    assertBool "no marker" (not (reattaches e))
    assertBool "and no such dynamic" (not (any isReattachDynamic e.dynamics))

genSlot :: Gen Slot
genSlot = Text.pack <$> (chooseInt (1, 12) >>= \n -> sequence (replicate n (elements ("abcz09_-" :: String))))

genWord :: Gen Text
genWord = Text.pack <$> listOf1 (elements ("abc/=-. xyz" :: String))

genSpawn :: Slot -> Gen Spawn
genSpawn slot = do
    argv <- listOf genWord
    pure (P.spawn slot ("/bin/x" : argv))

refIsSlot :: Property
refIsSlot =
    forAll genSlot $ \slot -> forAll (genSpawn slot) $ \a -> forAll (genSpawn slot) $ \b ->
        serviceRef (svc a) === serviceRef (svc b)

shorthandOf :: Op -> Text
shorthandOf o = case OpGraph.node o of
    Actions (Act sh _) -> sh
    Actionless -> error "an Actionless node"

{- | A 'service_shorthand' renames the node and nothing else: the same 'Ref',
@help@ and @notes@ as with none; with none the shorthand is the builtin's.
-}
shorthandOnly :: Property
shorthandOnly =
    forAll genSlot $ \slot -> forAll (genSpawn slot) $ \sp -> forAll genSlot $ \name -> ioProperty $ do
        c <- offline
        let plain = svc sp
            named = plain{service_shorthand = Just ("svc-" <> name)}
            pe = extOf (node c plain)
            ne = extOf (node c named)
        pure $
            counterexample (show (slot, name)) $
                (shorthandOf (node c plain) === "salmon-init-service")
                    .&&. (serviceShorthand plain === "salmon-init-service")
                    .&&. (shorthandOf (node c named) === "svc-" <> name)
                    .&&. (ne.ref === pe.ref)
                    .&&. (ne.help === pe.help)
                    .&&. (ne.notes === pe.notes)
                    .&&. (serviceNotes named === serviceNotes plain)
                    .&&. (serviceRef named === serviceRef plain)

envValuesHidden :: Property
envValuesHidden =
    forAll (listOf1 ((,) <$> genKey <*> chooseInt (0, 1000000))) $ \kvs ->
        let values = ["s3cr3t-" <> Text.pack (show n) | (_, n) <- kvs]
            env = [k <> "=" <> v | ((k, _), v) <- zip kvs values]
            s = svc (P.spawn "svc" ["/bin/svc"]){spawn_env = Just env}
            public = Text.unlines (serviceNotes s)
         in counterexample (Text.unpack public) $
                all (\v -> not (v `Text.isInfixOf` public)) values
                    && all (\(k, _) -> k `Text.isInfixOf` public) kvs
  where
    genKey = Text.pack <$> listOf1 (elements ("ABCXYZ_" :: String))

notesFollowArgv :: Property
notesFollowArgv =
    forAll (genSpawn "s") $ \a -> forAll (genSpawn "s") $ \b ->
        counterexample (show (a, b)) $
            (a.spawn_argv == b.spawn_argv) === (serviceNotes (svc a) == serviceNotes (svc b))

exitCodes :: Property
exitCodes =
    forAll (chooseInt (0, 255)) $ \c -> forAll (chooseInt (1, 64)) $ \n -> forAll (chooseInt (-5, 70000)) $ \w ->
        (exitCodeOf (P.Exited c) === (if c == 0 then ExitSuccess else ExitFailure c))
            .&&. (exitCodeOf (P.Signaled n) === ExitFailure (negate n))
            .&&. ((exitCodeOf (P.WaitStatus w) /= ExitSuccess) === True)

-------------------------------------------------------------------------------
-- The fake PID 1

data FSlot = FIdle | FRunning !Int | FDeferred
    deriving (Show, Eq)

data FConn = FConn
    { fcSock :: !Socket.Socket
    , fcLock :: !(MVar ())
    -- ^ held for every send, and by the serving thread while it closes
    , fcCloseLock :: !(MVar ())
    -- ^ held for a shutdown and for the close
    , fcSubs :: !(TVar [Slot])
    }

data Fake = Fake
    { fSlots :: !(TVar (Map Slot FSlot))
    , fConns :: !(TVar [FConn])
    , fLog :: !(TVar [P.Op])
    , fNextPid :: !(TVar Int)
    , fDeferNext :: !(TVar Bool)
    , fObeys :: !(TVar (Int -> Bool))
    -- ^ which signals end a running process
    , fConnects :: !(TVar Int)
    }

newFake :: IO Fake
newFake =
    Fake
        <$> newTVarIO Map.empty
        <*> newTVarIO []
        <*> newTVarIO []
        <*> newTVarIO 100
        <*> newTVarIO False
        <*> newTVarIO (const True)
        <*> newTVarIO 0

{- | Hang up on every connection still open; each serving thread closes its
own socket. Closing here instead, while that thread may be about to wait
on the socket, is what loses one of GHC 9.10.3's IO-manager locks for the
rest of the suite (feature @9648d3ab@, as @QemuShutdownSpec@ did in
@c71d641a@).
-}
closeFake :: Fake -> IO ()
closeFake = dropAll

withFake :: (Fake -> IO a) -> IO a
withFake = bracket newFake closeFake

-- | A connection: a socketpair, one end served by the fake.
fakeConnect :: Fake -> IO Transport
fakeConnect f = do
    (a, b) <- Socket.socketPair Socket.AF_UNIX Socket.SeqPacket Socket.defaultProtocol
    forM_ [a, b] $ \s -> Socket.withFdSocket s Socket.setCloseOnExecIfNeeded
    serveConn f b
    pure (socketTransport a)

serveConn :: Fake -> Socket.Socket -> IO ()
serveConn f sock = do
    c <- FConn sock <$> newMVar () <*> newMVar () <*> newTVarIO []
    atomically $ do
        modifyTVar' f.fConns (c :)
        modifyTVar' f.fConnects (+ 1)
    void $ forkIO $ do
        _ <- try @SomeException (loop c)
        atomically (modifyTVar' f.fConns (filter (\x -> x.fcSock /= sock)))
        -- shut down first so a send blocked on the socket returns, then
        -- close under the send lock: no send is about to wait on it
        hangUp c
        void (try @SomeException (withMVar c.fcLock (\_ -> withMVar c.fcCloseLock (\_ -> Socket.close sock))))
  where
    loop c = do
        bytes <- SocketBS.recv sock 70000
        unless (ByteString.null bytes) $ do
            case P.decodeFrame bytes >>= either (Left . Text.pack) Right . Aeson.eitherDecodeStrict of
                Left e -> sendTo c (MsgReply (Reply Nothing (AnswerError e)))
                Right (Request i o) -> do
                    (ans, after) <- atomically (answer f c o)
                    sendTo c (MsgReply (Reply (Just i) ans))
                    after
            loop c

sendTo :: FConn -> Message -> IO ()
sendTo c m = withMVar c.fcLock $ \_ ->
    void (SocketBS.send c.fcSock (P.encodeFrame (LByteString.toStrict (Aeson.encode m))))

report :: FSlot -> SlotReport
report = \case
    FIdle -> Idle
    FRunning p -> Running p
    FDeferred -> Deferred 1000 500

-- | PID 1's answer, and what happens after it is sent.
answer :: Fake -> FConn -> P.Op -> STM (Answer, IO ())
answer f c o = do
    modifyTVar' f.fLog (o :)
    slots <- readTVar f.fSlots
    let at s = Map.findWithDefault FIdle s slots
        subscribe s = modifyTVar' c.fcSubs (\ss -> if s `elem` ss then ss else s : ss)
    case o of
        P.OpSpawn sp -> do
            let s = sp.spawn_slot
            subscribe s
            case at s of
                FIdle -> do
                    defer <- readTVar f.fDeferNext
                    if defer
                        then do
                            writeTVar f.fDeferNext False
                            setSlot f s FDeferred
                            pure (AnswerReport (report FDeferred), pure ())
                        else do
                            p <- startPid f s
                            pure (AnswerStarted p, pure ())
                other -> pure (AnswerReport (report other), pure ())
        P.OpAttach s -> subscribe s >> pure (AnswerReport (report (at s)), pure ())
        P.OpQuery (Just s) -> pure (AnswerReport (report (at s)), pure ())
        P.OpQuery Nothing -> pure (AnswerSlots [(s, report x) | (s, x) <- Map.toList slots], pure ())
        P.OpSignal s n -> case at s of
            FRunning p -> do
                obeys <- readTVar f.fObeys
                pure (AnswerSignalled p, when (obeys n) (threadDelay 20000 >> fakeEvent f s (\p' -> P.Signaled n <$ guardPid p p')))
            FDeferred -> setSlot f s FIdle >> pure (AnswerWithdrawn, pure ())
            FIdle -> pure (AnswerReport Idle, pure ())
        P.OpShutdown _ -> pure (AnswerShuttingDown, pure ())
  where
    guardPid p p' = if p == p' then Just () else Nothing

setSlot :: Fake -> Slot -> FSlot -> STM ()
setSlot f s x = modifyTVar' f.fSlots (Map.insert s x)

startPid :: Fake -> Slot -> STM Int
startPid f s = do
    p <- readTVar f.fNextPid
    writeTVar f.fNextPid (p + 1)
    setSlot f s (FRunning p)
    pure p

-- | Send an event to every connection subscribed to the slot.
broadcast :: Fake -> Slot -> Event -> IO ()
broadcast f s e = do
    cs <- readTVarIO f.fConns
    forM_ cs $ \c -> do
        subs <- readTVarIO c.fcSubs
        when (s `elem` subs) $ void (try @SomeException (sendTo c (MsgEvent e)))

-- | End the slot's running process (if the function agrees), as PID 1 would see it.
fakeEvent :: Fake -> Slot -> (Int -> Maybe P.ExitStatus) -> IO ()
fakeEvent f s decide = do
    ended <- atomically $ do
        slots <- readTVar f.fSlots
        case Map.lookup s slots of
            Just (FRunning p) | Just st <- decide p -> setSlot f s FIdle >> pure (Just (p, st))
            _ -> pure Nothing
    forM_ ended $ \(p, st) -> broadcast f s (EventExited s p st)

fakeExit :: Fake -> Slot -> P.ExitStatus -> IO ()
fakeExit f s st = fakeEvent f s (const (Just st))

-- | The deferred start happening.
fakeStart :: Fake -> Slot -> IO Int
fakeStart f s = do
    p <- atomically (startPid f s)
    broadcast f s (EventStarted s p)
    pure p

-- | Hang up on every connection, as PID 1 does on a client that is not reading.
dropAll :: Fake -> IO ()
dropAll f = do
    cs <- readTVarIO f.fConns
    forM_ cs hangUp

-- | Shut a connection down; its serving thread then reads end of file and closes it.
hangUp :: FConn -> IO ()
hangUp c = void (try @SomeException (withMVar c.fcCloseLock (\_ -> Socket.shutdown c.fcSock Socket.ShutdownBoth)))

awaitSlot :: Fake -> Slot -> (FSlot -> Bool) -> IO ()
awaitSlot f s p = within 10 $ atomically $ do
    slots <- readTVar f.fSlots
    unless (p (Map.findWithDefault FIdle s slots)) retry

awaitLog :: Fake -> ([P.Op] -> Bool) -> IO ()
awaitLog f p = within 10 $ atomically $ readTVar f.fLog >>= \l -> unless (p (reverse l)) retry

isRunning :: FSlot -> Bool
isRunning = \case FRunning _ -> True; _ -> False

within :: Int -> IO a -> IO a
within secs act = timeout (secs * 1000000) act >>= maybe (fail ("timed out after " <> show secs <> "s")) pure

withClient :: Fake -> (Client -> IO a) -> IO a
withClient f = bracket (newClient (fakeConnect f)) closeClient

collecting :: IO (TVar [Report], ReporterM IO Report)
collecting = do
    v <- newTVarIO []
    pure (v, ReporterM (\x -> atomically (modifyTVar' v (x :))))

awaitReport :: TVar [Report] -> (Report -> Bool) -> IO ()
awaitReport v p = within 10 $ atomically $ readTVar v >>= \rs -> unless (any p rs) retry

quick :: Spawn -> Service
quick sp = (svc sp){service_stop = Daemon.Stop 15 (millis 300)}

webSpawn :: Spawn
webSpawn = P.spawn "web" ["/usr/bin/web"]

isSpawn :: P.Op -> Bool
isSpawn = \case P.OpSpawn _ -> True; _ -> False

-------------------------------------------------------------------------------
-- Layer 1

checks :: IO ()
checks = withFake $ \f -> withClient f $ \c -> do
    let s = svc webSpawn
    v0 <- checkService c s
    assertEqual "idle" (Failure "web is not running") v0
    atomically (setSlot f "web" (FRunning 7))
    v1 <- checkService c s
    assertEqual "running" Success v1
    atomically (setSlot f "web" FDeferred)
    v2 <- checkService c s
    assertEqual "deferred" Unknown v2
    l <- readTVarIO f.fLog
    assertEqual "three queries" (replicate 3 (P.OpQuery (Just "web"))) l
    cOff <- offline
    v3 <- checkService cOff s
    assertEqual "unreachable" Unknown v3

spawnsAndExits :: IO ()
spawnsAndExits = withFake $ \f -> withClient f $ \c -> do
    (reps, r) <- collecting
    withAsync (runService r c (svc webSpawn) (const (pure ()))) $ \a -> do
        awaitSlot f "web" isRunning
        fakeExit f "web" (P.Exited 3)
        code <- within 10 (wait a)
        assertEqual "exit code" (ExitFailure 3) code
    l <- readTVarIO f.fLog
    assertEqual "one spawn, as declared" [P.OpSpawn webSpawn] l
    rs <- readTVarIO reps
    assertEqual "reports" [Spawned "web" 100, Exited "web" 100 (P.Exited 3)] (reverse rs)

overControlSocket :: IO ()
overControlSocket = withFake $ \f -> withSocketDir $ \dir -> do
    let path = dir </> "control"
    bracket (Socket.socket Socket.AF_UNIX Socket.SeqPacket Socket.defaultProtocol) Socket.close $ \l -> do
        Socket.withFdSocket l Socket.setCloseOnExecIfNeeded
        Socket.bind l (Socket.SockAddrUnix path)
        Socket.listen l 4
        -- withAsync: the acceptor is gone before the listener is closed,
        -- on the failure path too (see 'closeFake')
        let acceptor = forever $ do
                (s, _) <- Socket.accept l
                Socket.withFdSocket s Socket.setCloseOnExecIfNeeded
                serveConn f s
        withAsync acceptor $ \_ ->
            bracket (newClient (connectControl path)) closeClient $ \c ->
                withAsync (runService silent c (svc webSpawn) (const (pure ()))) $ \a -> do
                    awaitSlot f "web" isRunning
                    fakeExit f "web" (P.Exited 0)
                    code <- within 10 (wait a)
                    assertEqual "exit code" ExitSuccess code

attachesRunning :: IO ()
attachesRunning = withFake $ \f -> withClient f $ \c -> do
    atomically (setSlot f "web" (FRunning 42))
    (reps, r) <- collecting
    withAsync (runService r c (svc webSpawn) (const (pure ()))) $ \a -> do
        awaitReport reps (== Attached "web" 42)
        fakeExit f "web" (P.Signaled 9)
        code <- within 10 (wait a)
        assertEqual "a signal reads as a Daemon's" (ExitFailure (-9)) code
    next <- readTVarIO f.fNextPid
    assertEqual "nothing started" 100 next

deferredThenStarted :: IO ()
deferredThenStarted = withFake $ \f -> withClient f $ \c -> do
    atomically (writeTVar f.fDeferNext True)
    (reps, r) <- collecting
    withAsync (runService r c (svc webSpawn) (const (pure ()))) $ \a -> do
        awaitReport reps (== Deferring "web" 500)
        p <- fakeStart f "web"
        awaitReport reps (== Started "web" p)
        fakeExit f "web" (P.Exited 0)
        code <- within 10 (wait a)
        assertEqual "exit code" ExitSuccess code

deferredThenFailed :: IO ()
deferredThenFailed = withFake $ \f -> withClient f $ \c -> do
    atomically (writeTVar f.fDeferNext True)
    (reps, r) <- collecting
    withAsync (runService r c (svc webSpawn) (const (pure ()))) $ \a -> do
        awaitReport reps (== Deferring "web" 500)
        atomically (setSlot f "web" FIdle)
        broadcast f "web" (EventSpawnFailed "web" "exec: No such file or directory")
        res <- within 10 (waitCatch a)
        case res of
            Left e | Just (SpawnFailed "web" why) <- fromException e -> assertEqual "why" "exec: No such file or directory" why
            other -> assertFailure ("expected SpawnFailed, got " <> show other)

cancelSignals :: IO ()
cancelSignals = withFake $ \f -> withClient f $ \c -> do
    (reps, r) <- collecting
    a <- async (runService r c (quick webSpawn) (const (pure ())))
    awaitSlot f "web" isRunning
    within 10 (cancel a)
    l <- reverse <$> readTVarIO f.fLog
    assertEqual "spawn, then attach and SIGTERM on cancel" [P.OpSpawn webSpawn, P.OpAttach "web", P.OpSignal "web" 15] l
    slots <- readTVarIO f.fSlots
    assertEqual "gone" (Just FIdle) (Map.lookup "web" slots)
    rs <- readTVarIO reps
    assertBool ("reaped: " <> show rs) (Reaped "web" `elem` rs && Killing "web" `notElem` rs)

cancelKills :: IO ()
cancelKills = withFake $ \f -> withClient f $ \c -> do
    atomically (writeTVar f.fObeys (== 9))
    (reps, r) <- collecting
    a <- async (runService r c (quick webSpawn) (const (pure ())))
    awaitSlot f "web" isRunning
    within 10 (cancel a)
    l <- reverse <$> readTVarIO f.fLog
    assertEqual "SIGTERM, then SIGKILL" [P.OpSignal "web" 15, P.OpSignal "web" 9] [o | o@(P.OpSignal _ _) <- l]
    rs <- readTVarIO reps
    assertBool ("killed: " <> show rs) (Killing "web" `elem` rs && Reaped "web" `elem` rs)

cancelWithdraws :: IO ()
cancelWithdraws = withFake $ \f -> withClient f $ \c -> do
    atomically (writeTVar f.fDeferNext True)
    (reps, r) <- collecting
    a <- async (runService r c (quick webSpawn) (const (pure ())))
    awaitReport reps (== Deferring "web" 500)
    within 10 (cancel a)
    slots <- readTVarIO f.fSlots
    assertEqual "nothing pending" (Just FIdle) (Map.lookup "web" slots)
    rs <- readTVarIO reps
    assertBool ("withdrawn: " <> show rs) (Withdrawn "web" `elem` rs)
    next <- readTVarIO f.fNextPid
    assertEqual "never started" 100 next

reconnects :: IO ()
reconnects = withFake $ \f -> withClient f $ \c -> do
    (reps, r) <- collecting
    withAsync (runService r c (svc webSpawn) (const (pure ()))) $ \a -> do
        awaitSlot f "web" isRunning
        dropAll f
        awaitLog f (elem (P.OpAttach "web"))
        awaitReport reps (== Attached "web" 100)
        fakeExit f "web" (P.Exited 4)
        code <- within 10 (wait a)
        assertEqual "the exit, seen on the new connection" (ExitFailure 4) code
    n <- readTVarIO f.fConnects
    assertEqual "two connections" 2 n
    l <- readTVarIO f.fLog
    assertEqual "one spawn only" 1 (length (filter isSpawn l))

lostExit :: IO ()
lostExit = withFake $ \f -> withClient f $ \c ->
    withAsync (runService silent c (svc webSpawn) (const (pure ()))) $ \a -> do
        awaitSlot f "web" isRunning
        -- it ends while nobody is connected to hear it
        atomically (setSlot f "web" FIdle)
        dropAll f
        res <- within 10 (waitCatch a)
        case res of
            Left e | Just (LostExit "web") <- fromException e -> pure ()
            other -> assertFailure ("expected LostExit, got " <> show other)

sharesConnection :: IO ()
sharesConnection = withFake $ \f -> withClient f $ \c -> do
    let one = svc (P.spawn "one" ["/bin/one"])
        two = svc (P.spawn "two" ["/bin/two"])
    withAsync (runService silent c one (const (pure ()))) $ \a ->
        withAsync (runService silent c two (const (pure ()))) $ \b -> do
            awaitSlot f "one" isRunning
            awaitSlot f "two" isRunning
            _ <- checkService c one
            fakeExit f "two" (P.Exited 2)
            fakeExit f "one" (P.Exited 1)
            ca <- within 10 (wait a)
            cb <- within 10 (wait b)
            assertEqual "each its own exit" (ExitFailure 1, ExitFailure 2) (ca, cb)
    n <- readTVarIO f.fConnects
    assertEqual "one connection" 1 n

{- | 'closeClient' (and every other way a connection is lost) only shuts the
socket down; the reader, woken by that, is what closes it. A close from the
thread losing the connection could land while the reader is between
reading the descriptor and waiting on it, which GHC 9.10.3's IO manager
does not survive (feature @9648d3ab@). The race itself cannot be shown
in-process without poisoning the suite's IO manager; this pins the order.
-}
closeIsReaders :: IO ()
closeIsReaders = withFake $ \f -> do
    me <- myThreadId
    seen <- newTVarIO []
    let mark what = do
            t <- myThreadId
            atomically (modifyTVar' seen (++ [(what, t == me)]))
        connect = do
            t <- fakeConnect f
            pure
                t
                    { transportShutdown = mark "shutdown" >> transportShutdown t
                    , transportClose = mark "close" >> transportClose t
                    }
    c <- newClient connect
    _ <- within 10 (request c (P.OpQuery Nothing))
    closeClient c
    events <- within 10 $ atomically $ do
        es <- readTVar seen
        unless (any ((== "close") . fst) es) retry
        pure es
    assertEqual "the test thread shuts down; the reader shuts down again and closes" [("shutdown", True), ("shutdown", False), ("close", False)] (events :: [(String, Bool)])
    within 10 $ atomically $ readTVar f.fConns >>= \cs -> unless (null cs) retry

-- | The node's @down@, as a one-shot @run down@ calls it.
downOf :: Client -> Service -> IO ()
downOf c s = (extOf (node c s)).down

downStops :: IO ()
downStops = withFake $ \f -> withClient f $ \c -> do
    atomically (setSlot f "web" (FRunning 42))
    within 10 (downOf c (quick webSpawn))
    l <- reverse <$> readTVarIO f.fLog
    assertEqual "query, attach, SIGTERM" [P.OpQuery (Just "web"), P.OpAttach "web", P.OpSignal "web" 15] l
    slots <- readTVarIO f.fSlots
    assertEqual "gone" (Just FIdle) (Map.lookup "web" slots)
    -- a second down: idempotent, it only asks
    within 10 (downOf c (quick webSpawn))
    l' <- reverse <$> readTVarIO f.fLog
    assertEqual "then one query only" (l <> [P.OpQuery (Just "web")]) l'

downIdle :: IO ()
downIdle = withFake $ \f -> withClient f $ \c -> do
    within 10 (downOf c (quick webSpawn))
    l <- readTVarIO f.fLog
    assertEqual "one query, no signal" [P.OpQuery (Just "web")] l

downWithdraws :: IO ()
downWithdraws = withFake $ \f -> withClient f $ \c -> do
    atomically (setSlot f "web" FDeferred)
    within 10 (downOf c (quick webSpawn))
    slots <- readTVarIO f.fSlots
    assertEqual "nothing pending" (Just FIdle) (Map.lookup "web" slots)
    next <- readTVarIO f.fNextPid
    assertEqual "never started" 100 next

downKills :: IO ()
downKills = withFake $ \f -> withClient f $ \c -> do
    atomically (writeTVar f.fObeys (== 9) >> setSlot f "web" (FRunning 42))
    (reps, r) <- collecting
    within 10 ((extOf (service r c (quick webSpawn))).down)
    l <- reverse <$> readTVarIO f.fLog
    assertEqual "SIGTERM, then SIGKILL" [P.OpSignal "web" 15, P.OpSignal "web" 9] [o | o@(P.OpSignal _ _) <- l]
    rs <- readTVarIO reps
    assertBool ("killed: " <> show rs) (Killing "web" `elem` rs && Reaped "web" `elem` rs)

downNotStopped :: IO ()
downNotStopped = withFake $ \f -> withClient f $ \c -> do
    atomically (writeTVar f.fObeys (const False) >> setSlot f "web" (FRunning 42))
    res <- within 10 (try (downOf c (quick webSpawn)))
    case res of
        Left (NotStopped "web" _) -> pure ()
        Right () -> assertFailure "down returned with the service still running"

refusesUnkeyedEnv :: IO ()
refusesUnkeyedEnv = withFake $ \f -> withClient f $ \c -> do
    let s = svc webSpawn{spawn_env = Just ["A=1"]}
    res <- within 10 (try (runService silent c s (const (pure ()))))
    case res of
        Left (EnvWithoutKey "web") -> pure ()
        other -> assertFailure ("expected EnvWithoutKey, got " <> show other)
    l <- readTVarIO f.fLog
    assertEqual "nothing asked of PID 1" [] l
    -- under a key it runs
    withAsync (runService silent c s{service_envKey = Just testKey} (const (pure ()))) $ \a -> do
        awaitSlot f "web" isRunning
        fakeExit f "web" (P.Exited 0)
        code <- within 10 (wait a)
        assertEqual "exit code" ExitSuccess code

-------------------------------------------------------------------------------
-- Under Upkeep

supervise :: Op -> IO a -> IO a
supervise o body =
    Upkeep.withUpkeep silent (const (Just (Upkeep.Tend TurnUp Upkeep.Unsettled))) (dagOf o) (const body)

upkeepReattaches :: IO ()
upkeepReattaches = withFake $ \f -> withClient f $ \c -> do
    atomically (setSlot f "web" (FRunning 42))
    supervise (node c (quick webSpawn)) $ do
        -- the check says running, and the node still subscribes
        awaitLog f (any isSpawn)
        next0 <- readTVarIO f.fNextPid
        assertEqual "attached, nothing started" 100 next0
        fakeExit f "web" (P.Exited 1)
        -- seen at once, and the default policy (restart on failure) brings it back
        awaitSlot f "web" (== FRunning 100)
    -- leaving the supervisor cancelled the machine: PID 1 was asked to stop it
    slots <- readTVarIO f.fSlots
    assertEqual "stopped on the way out" (Just FIdle) (Map.lookup "web" slots)

upkeepWithoutMarker :: IO ()
upkeepWithoutMarker = withFake $ \f -> withClient f $ \c -> do
    atomically (setSlot f "web" (FRunning 42))
    let unmarked = amendNode (\e -> e{dynamics = filter (not . isReattachDynamic) e.dynamics}) (node c (quick webSpawn))
    supervise unmarked $ do
        awaitLog f (elem (P.OpQuery (Just "web")))
        threadDelay 500000
        l <- readTVarIO f.fLog
        assertBool ("no spawn: " <> show l) (not (any isSpawn l))

-------------------------------------------------------------------------------
-- Layer 2: the real PID 1, as an unprivileged pretend process

{- | The real @salmon-init --pretend --run-dir DIR@ (its services are its
children; it is a child subreaper, not PID 1). Opt-in: the path of a built
binary in @SALMON_INIT_BIN@ (@cargo build -p salmon-init@ in @rs\/@).
-}
realPretend :: IO ()
realPretend = do
    bin <- lookupEnv "SALMON_INIT_BIN"
    case bin of
        Nothing -> hPutStrLn stderr "SKIPPED: SALMON_INIT_BIN is not set; this Layer 2 test needs a built salmon-init (cargo build -p salmon-init)"
        Just path -> withSocketDir $ \dir -> withPretend path dir $ \control -> do
            -- an exit status travels back as the node's ExitCode
            c1 <- newClient (connectControl control)
            code <- within 20 (runService silent c1 (svc (P.spawn "once" ["/bin/sh", "-c", "exit 3"])) (const (pure ())))
            assertEqual "exit 3" (ExitFailure 3) code
            -- a long-running one: check sees it, a cancel stops it through PID 1
            let sleeper = quick (P.spawn "sleeper" ["/bin/sleep", "600"])
            a <- async (runService silent c1 sleeper (const (pure ())))
            within 20 (untilM ((== Success) <$> checkService c1 sleeper))
            within 20 (cancel a)
            v <- checkService c1 sleeper
            assertEqual "stopped" (Failure "sleeper is not running") v
            -- a one-shot down stops a running service, and a second does nothing
            _ <- request c1 (P.OpSpawn sleeper.service_spawn)
            within 20 (untilM ((== Success) <$> checkService c1 sleeper))
            within 20 ((extOf (node c1 sleeper)).down)
            vd <- checkService c1 sleeper
            assertEqual "down stopped it" (Failure "sleeper is not running") vd
            within 20 ((extOf (node c1 sleeper)).down)
            -- a supervisor that went away: the service stays with PID 1
            started <- request c1 (P.OpSpawn (P.spawn "kept" ["/bin/sleep", "600"]))
            pid0 <- case started of
                AnswerStarted p -> pure p
                other -> assertFailure ("spawn: " <> show other) >> pure 0
            closeClient c1
            -- ...and a new one, under Upkeep, re-attaches to it rather than polling
            c2 <- newClient (connectControl control)
            (reps, r) <- collecting
            let kept = quick (P.spawn "kept" ["/bin/sleep", "600"])
            Upkeep.withUpkeep silent (const (Just (Upkeep.Tend TurnUp Upkeep.Unsettled))) (dagOf (service r c2 kept)) $ \_ -> do
                awaitReport reps (== Attached "kept" pid0)
                -- killed from outside: the exit event, then the policy restarts it
                signalProcess sigKILL (fromIntegral pid0)
                awaitReport reps (== Exited "kept" pid0 (P.Signaled 9))
                awaitReport reps (\case Spawned "kept" p -> p /= pid0; _ -> False)
            -- leaving the supervisor stopped it
            after <- checkService c2 kept
            assertEqual "stopped on the way out" (Failure "kept is not running") after
            closeClient c2

untilM :: IO Bool -> IO ()
untilM act = act >>= \ok -> unless ok (threadDelay 50000 >> untilM act)

withPretend :: FilePath -> FilePath -> (FilePath -> IO a) -> IO a
withPretend bin dir body = do
    let run = dir </> "run"
        control = run </> "control"
    bracket (start run) stop $ \_ -> do
        within 10 (untilM (doesFileExist control `orIO` doesPathExist control))
        body control
  where
    orIO a b = (||) <$> a <*> b
    start run = do
        (_, _, _, ph) <-
            createProcess
                (proc bin ["--pretend", "--run-dir", run, "--", "/bin/sleep", "600"])
                    { std_in = NoStream
                    , std_out = NoStream
                    , std_err = NoStream
                    }
        pure ph
    stop ph = do
        terminateProcess ph
        done <- timeout 5000000 (waitForProcess ph)
        when (isNothing done) $ do
            mpid <- getPid ph
            forM_ mpid (signalProcess sigKILL)
            void (waitForProcess ph)
