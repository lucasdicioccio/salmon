{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | A service PID 1 holds: the @SalmonInit.service@ node of
@specs\/salmon-as-init.md@ (milestone 3, and section 1b), a sibling of
"Salmon.Builtin.Nodes.Daemon" whose 'Salmon.Builtin.Extension.managed'
action holds a /subscription/ to a slot of salmon-init rather than a process.

The process is a child of PID 1 (@rs\/salmon-init@), not of the supervisor,
so the supervisor can stop, crash or be replaced without any service
noticing. The node talks to PID 1 over its spawn protocol
("Salmon.Builtin.Nodes.SalmonInit.Protocol"):

* __@check@ is @query@.__ Running is 'Success'; deferred (PID 1's backoff
  will start it by itself) is 'Unknown', the verdict a supervisor keeps
  looking at without restarting or giving up; idle is 'Failure'. A PID 1
  that cannot be reached, or answers an error, is 'Unknown' too: the check
  ran and could not tell.
* __@managed@ is @spawn@, then block on the slot's @exited@ event__ and
  return its status as an 'ExitCode' (a signal @n@ is @ExitFailure (-n)@, as
  'System.Process.waitForProcess' says it, so a restart policy reads a
  service under PID 1 the way it reads a 'Salmon.Builtin.Nodes.Daemon').
  A spawn on a slot that is already running starts nothing and answers
  @running@: that is the re-attach of a restarted supervisor, and the
  latest request's command is the one PID 1 uses for the next start. A
  deferred answer waits for the @started@ event (or @spawn-failed@, thrown
  as 'SpawnFailed'). If the connection is lost while waiting, the action
  reconnects and sends @attach@: a slot still running is followed again; a
  slot gone idle meanwhile is 'LostExit' (its status went with the
  connection).
* __Cancelling the action is @signal@__: 'Daemon.stop_signal' to the slot's
  process group, 'Daemon.stop_grace' for its @exited@ event, then @SIGKILL@
  and as long again. A signal to a deferred slot withdraws the pending start.
* __@up@ throws 'Daemon.NeedsSupervisor'__, exactly as 'Daemon.daemon':
  only a driver that can hold a running action (@run serve@) brings this
  node up.
* __@down@ stops the slot through PID 1__ ('downService'): @query@, and if
  the slot is running or deferred, the same @signal@, grace and @SIGKILL@ as
  a cancellation (a deferred start is withdrawn). A slot already idle is
  left alone, so @down@ is idempotent; a PID 1 that cannot be reached, or a
  stop that cannot be confirmed, throws. This is what a one-shot @run down@
  does. Under @run serve@ a managed node is skipped by both passes, and the
  stop is the cancellation of its machine when the declaration goes
  (@settleManaged@), so @down@ is not called there.

The node carries 'Reattach' ("Salmon.Op.Reattach"), so
"Salmon.Actions.Upkeep" holds its action even when its check already says
running: a supervisor started over running services subscribes to each one
and sees its exit when it happens.

= One connection, shared

PID 1 accepts at most 32 connections on its control socket (the
supervisor's own channel not counted) and up to 256 slots, so a node does
not open a connection of its own: every node given one 'Client' shares that
client's connection, and a reader thread routes replies by request id and
events by slot. There is no process-wide client: a binary makes one at
start ('newSystemClient': the channel PID 1 handed this process on fd 3,
named by @SALMON_INIT_FD@, if there is one, else
@\/run\/salmon-init\/control@) and passes it to its 'Salmon.Op.Track.Track''
as an argument, which keeps the track pure. A client opens its connection on
first use, and opens a new one on the next use after it is lost.

= What is public

@help@ names the slot; @notes@ hold the argv, working directory, account,
group and umask, and the /names/ of the environment variables, never their
values: a changed command is a changed representative (and so a restart
under @run serve@). Per the repository's convention no secret is in a
declaration at all, but an environment is the first place one would be put.

So that a changed value is a changed representative too, a service with an
environment carries a keyed fingerprint of it, as
"Salmon.Builtin.Nodes.Podman.Quadlet" does for its watched files: the note
@env-values: hmac-sha256:BASE64@, an HMAC-SHA256 of the entries under an
'EnvKey' ('service_envKey', from 'loadEnvKey': 32 random bytes in an
owner-only file, made once and never replaced). A plain digest of the values
would let anyone reading the notes test guesses offline; the HMAC says
nothing without the key. A service with an environment and no key is
refused by its @managed@ action ('EnvWithoutKey') rather than run with values
no change of which would ever restart it. A service without an environment
needs no key and renders exactly as it did before the key existed.

= Its shorthand

The node's shorthand is @salmon-init-service@ unless 'service_shorthand'
names another ('serviceShorthand'). @run tree@ names a node's dependencies by
shorthand and the ref is a hash, so a role with several services sets one per
service for its tree to say which stands on which; @serve@'s report lines
name the node by it too. The shorthand is part of the representative: setting
one on a running declaration is a change (a restart under @run serve@).
Leaving it 'Nothing' renders exactly what a service rendered before the field
existed.

= Extra notes

'service_notes' are lines appended to the node's @notes@ ('serviceNotes'),
after the ones that describe the spawn. "Salmon.Builtin.Nodes.SalmonInit.FromSystemd" puts there
what a converted declaration runs differently from its unit. They are public
and part of the representative, so a caller adds only deterministic text
with no secret in it; changing them is a change (a restart under
@run serve@). @[]@ renders exactly what a service rendered before the field
existed.
-}
module Salmon.Builtin.Nodes.SalmonInit (
    -- * The node
    Service (..),
    defaultService,
    service,
    serviceShorthand,
    serviceRef,
    serviceNotes,
    EnvKey,
    envKey,
    loadEnvKey,
    EnvWithoutKey (..),
    Daemon.Stop (..),
    Daemon.defaultStop,
    Daemon.NeedsSupervisor (..),

    -- * Its actions, for building your own node on
    runService,
    checkService,
    downService,
    exitCodeOf,

    -- * Observing
    Report (..),
    SpawnFailed (..),
    LostExit (..),
    Refused (..),
    Disconnected (..),
    NotStopped (..),

    -- * The client
    Client,
    newClient,
    closeClient,
    newSystemClient,
    request,
    Transport (..),
    socketTransport,
    connectControl,
    connectChannel,
    connectDefault,
    controlPath,
) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, withMVar)
import Control.Concurrent.STM hiding (check)
import Control.Exception (Exception, SomeAsyncException, SomeException, bracket, catch, mask, onException, throwIO, try)
import Control.Monad (forM_, void, when)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as C8
import Data.Dynamic (toDyn)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Unique (Unique, newUnique)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import Numeric (showOct)
import System.Environment (lookupEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.Posix.Signals (sigKILL)
import Text.Read (readMaybe)

import Salmon.Actions.UpDown (CheckResult (..), trySync)
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Daemon as Daemon
import Salmon.Builtin.Nodes.SalmonInit.Protocol (Answer (..), Event (..), Message (..), Reply (..), Request (..), RequestId, Slot, SlotReport (..), Spawn (..))
import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as P
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Builtin.Nodes.User.Identity (Group (..), User (..))
import Salmon.Op.Reattach (Reattach (..))
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Supervision (Micros (..), millis, seconds)
import Salmon.Reporter (Reporter, runReporter)

-------------------------------------------------------------------------------
-- The node

data Service = Service
    { service_spawn :: !Spawn
    -- ^ what to start; its 'spawn_slot' names the node ('serviceRef'): the
    -- slot is the effect site.
    , service_stop :: !Daemon.Stop
    , service_envKey :: !(Maybe EnvKey)
    -- ^ the key of the environment's fingerprint; needed only when
    -- 'spawn_env' is set (see the module header).
    , service_shorthand :: !(Maybe Text)
    -- ^ the node's shorthand; 'Nothing' is @salmon-init-service@
    -- ('serviceShorthand'). Not part of the 'Ref'.
    , service_notes :: ![Text]
    -- ^ lines appended to the node's @notes@ ('serviceNotes'), last;
    -- @[]@ renders what a service rendered before the field existed. Public
    -- text, and part of the representative (see the module header).
    }

{- | 'Daemon.defaultStop': @SIGTERM@, five seconds, @SIGKILL@; no 'EnvKey';
the default shorthand; no extra notes.
-}
defaultService :: Spawn -> Service
defaultService s = Service s Daemon.defaultStop Nothing Nothing []

-- | 'service_shorthand', else @salmon-init-service@.
serviceShorthand :: Service -> Text
serviceShorthand s = fromMaybe "salmon-init-service" s.service_shorthand

{- | The key of the environment's fingerprint. Its 'Show' shows nothing of
it, and nothing derived from it but the HMAC is ever public.
-}
newtype EnvKey = EnvKey ByteString.ByteString

instance Show EnvKey where
    show _ = "EnvKey <hidden>"

-- | A key from its bytes (a test, or a key kept elsewhere).
envKey :: ByteString.ByteString -> EnvKey
envKey = EnvKey

{- | The key at this path, made first if there is none
('Systemd.ensureWatchKeyAt': 32 random bytes, @0600@, put in place so that
of two processes making it at once both read the same one; an existing key
is never replaced, since a new key is a new fingerprint, and so a restart,
for every service with an environment). A binary loads it once at start, as
it makes its 'Client', and puts it in its 'Service's; the node never reads
it. Throws 'Systemd.WatchKeyUnusable' when it cannot be read.
-}
loadEnvKey :: FilePath -> IO EnvKey
loadEnvKey path = do
    Systemd.ensureWatchKeyAt path
    EnvKey <$> Systemd.readWatchKeyAt path

-- | An environment was declared with no 'EnvKey' to fingerprint it.
newtype EnvWithoutKey = EnvWithoutKey Slot
    deriving (Show)

instance Exception EnvWithoutKey

serviceRef :: Service -> Ref
serviceRef s = mkRef "salmon-init" s.service_spawn.spawn_slot

slotOf :: Service -> Slot
slotOf s = s.service_spawn.spawn_slot

{- | What the node shows: everything that makes the command, the names of
its environment variables, and, under an 'EnvKey', a keyed fingerprint of
their values, then 'service_notes'. See the module header.
-}
serviceNotes :: Service -> [Text]
serviceNotes s =
    mconcat
        [ ["argv: " <> Text.unwords (fmap quote sp.spawn_argv)]
        , maybe [] (\c -> ["cwd: " <> c]) sp.spawn_cwd
        , maybe [] (\u -> ["user: " <> u.userName]) sp.spawn_user
        , maybe [] (\g -> ["group: " <> g.groupName]) sp.spawn_group
        , maybe [] (\m -> ["umask: 0o" <> Text.pack (showOct m "")]) sp.spawn_umask
        , maybe [] (\env -> ["env: " <> Text.intercalate ", " (fmap envName env)]) sp.spawn_env
        , case (sp.spawn_env, s.service_envKey) of
            (Just env, Just k) -> ["env-values: " <> envFingerprint k env]
            _ -> []
        , s.service_notes
        ]
  where
    sp = s.service_spawn
    envName = Text.takeWhile (/= '=')
    quote a
        | Text.null a || Text.any (\c -> c == ' ' || c == '"' || c == '\t') a =
            "\"" <> Text.replace "\"" "\\\"" a <> "\""
        | otherwise = a

{- | @hmac-sha256:BASE64@ of the entries, each framed by its length so that
no two environments frame alike, in their order (PID 1 passes them in it).
-}
envFingerprint :: EnvKey -> [Text] -> Text
envFingerprint (EnvKey k) env =
    "hmac-sha256:" <> Text.decodeUtf8 (Base64.encode (SHA256.hmac k (ByteString.concat ("salmon-init-env\0" : concatMap frame env))))
  where
    frame e = let b = Text.encodeUtf8 e in [C8.pack (show (ByteString.length b) <> ":"), b]

service :: Reporter Report -> Client -> Service -> Op
service r client s =
    op (serviceShorthand s) nodeps $ \actions ->
        actions
            { help = "keeps " <> slotOf s <> " running under salmon-init"
            , notes = serviceNotes s
            , ref = serviceRef s
            , check = checkService client s
            , managed = Just (runService r client s)
            , dynamics = toDyn Reattach : actions.dynamics
            , -- loud rather than a silent no-op, as "Salmon.Builtin.Nodes.Daemon"
              up = throwIO (Daemon.NeedsSupervisor (slotOf s))
            , -- under @run serve@ never called: cancelling the machine is
              -- the stop there (see the module header).
              down = downService r client s
            }

-------------------------------------------------------------------------------
-- Reports and failures

data Report
    = -- | PID 1 started it, with this pid.
      Spawned !Slot !Int
    | -- | it was running already: subscribed to it.
      Attached !Slot !Int
    | -- | PID 1's backoff: it starts by itself in this many milliseconds.
      Deferring !Slot !Integer
    | -- | the deferred start happened.
      Started !Slot !Int
    | Exited !Slot !Int !P.ExitStatus
    | -- | the connection went; reconnecting to attach again.
      Reconnecting !Slot !Text
    | -- | asked PID 1 to signal the slot's group.
      Signalling !Slot !Int
    | -- | the pending (deferred) start was withdrawn.
      Withdrawn !Slot
    | -- | it did not go within the grace.
      Killing !Slot
    | -- | its exit was seen after a stop.
      Reaped !Slot
    | -- | stopping it could not be completed or confirmed.
      StopFailed !Slot !Text
    deriving (Show, Eq)

-- | A deferred start failed in PID 1 (it counts on PID 1's backoff).
data SpawnFailed = SpawnFailed !Slot !Text
    deriving (Show)

instance Exception SpawnFailed

-- | The slot went idle while this client was not connected to see it go.
data LostExit = LostExit !Slot
    deriving (Show)

instance Exception LostExit

-- | PID 1 (or 'P.checkRequest', before sending) refused a request.
data Refused = Refused !Slot !Text
    deriving (Show)

instance Exception Refused

-- | The connection to PID 1 ended (or never answered) before the answer.
newtype Disconnected = Disconnected Text
    deriving (Show)

instance Exception Disconnected

-- | @down@ could not stop the slot, or could not see it stop.
data NotStopped = NotStopped !Slot !Text
    deriving (Show)

instance Exception NotStopped

{- | A status as a restart policy reads it: the same 'ExitCode' a
'Salmon.Builtin.Nodes.Daemon' would yield. A raw wait status is passed
through, except that a raw @0@ (which no exit is) is read as a failure.
-}
exitCodeOf :: P.ExitStatus -> ExitCode
exitCodeOf = \case
    P.Exited 0 -> ExitSuccess
    P.Exited c -> ExitFailure c
    P.Signaled n -> ExitFailure (negate n)
    P.WaitStatus 0 -> ExitFailure 255
    P.WaitStatus w -> ExitFailure w

-------------------------------------------------------------------------------
-- check and managed

checkService :: Client -> Service -> IO CheckResult
checkService client s = do
    r <- trySync (request client (P.OpQuery (Just (slotOf s))))
    pure $ case r of
        Right (AnswerReport (Running _)) -> Success
        Right (AnswerReport Deferred{}) -> Unknown
        Right (AnswerReport Idle) -> Failure (slotOf s <> " is not running")
        _ -> Unknown

{- | Spawn (or attach) and block until the slot's process exits; on
cancellation, stop it through PID 1. See the module header.
-}
runService :: Reporter Report -> Client -> Service -> Output -> IO ExitCode
runService r client s out =
    mask $ \restore ->
        restore (refuseUnkeyedEnv s >> current client >>= first)
            `catch` \(e :: SomeAsyncException) -> do
                stopSlot r client s
                throwIO e
  where
    slot = slotOf s
    say x = do
        runReporter r x
        out (Text.pack (show x))

    -- the spawn is sent with the subscription already in place, so an event
    -- for it cannot arrive before something is listening.
    first :: Conn -> IO ExitCode
    first conn =
        withSubscription conn slot $ \q -> do
            ans <- requestOn client conn (P.OpSpawn s.service_spawn)
            case ans of
                AnswerStarted pid -> say (Spawned slot pid) >> follow conn q pid
                AnswerReport (Running pid) -> say (Attached slot pid) >> follow conn q pid
                AnswerReport (Deferred _ inMs) -> say (Deferring slot inMs) >> awaitStart conn q
                AnswerError e -> throwIO (Refused slot e)
                other -> throwIO (Refused slot ("unexpected answer to spawn: " <> Text.pack (show other)))

    follow :: Conn -> TQueue Event -> Int -> IO ExitCode
    follow conn q pid =
        nextEvent conn q >>= \case
            Right (EventExited _ p st) | p == pid -> do
                say (Exited slot p st)
                pure (exitCodeOf st)
            Right _ -> follow conn q pid
            Left why -> reattach why

    awaitStart :: Conn -> TQueue Event -> IO ExitCode
    awaitStart conn q =
        nextEvent conn q >>= \case
            Right (EventStarted _ pid) -> say (Started slot pid) >> follow conn q pid
            Right (EventSpawnFailed _ e) -> throwIO (SpawnFailed slot e)
            Right _ -> awaitStart conn q
            Left why -> reattach why

    -- the connection went: a new one, and @attach@ rather than @spawn@, so
    -- a service that ended meanwhile is not started again behind the
    -- restart policy's back.
    reattach :: Text -> IO ExitCode
    reattach why = do
        say (Reconnecting slot why)
        threadDelay (unMicros (millis 100))
        conn <- current client
        withSubscription conn slot $ \q -> do
            ans <- requestOn client conn (P.OpAttach slot)
            case ans of
                AnswerReport (Running pid) -> say (Attached slot pid) >> follow conn q pid
                AnswerReport (Deferred _ inMs) -> say (Deferring slot inMs) >> awaitStart conn q
                AnswerReport Idle -> throwIO (LostExit slot)
                AnswerError e -> throwIO (Refused slot e)
                other -> throwIO (Refused slot ("unexpected answer to attach: " <> Text.pack (show other)))

refuseUnkeyedEnv :: Service -> IO ()
refuseUnkeyedEnv s = case (s.service_spawn.spawn_env, s.service_envKey) of
    (Just (_ : _), Nothing) -> throwIO (EnvWithoutKey (slotOf s))
    _ -> pure ()

{- | The node's @down@: stop the slot if PID 1 says it is running or
deferred, and do nothing if it is idle. Throws when PID 1 cannot be asked
('Disconnected'), refuses ('Refused'), or the stop is not confirmed
('NotStopped'): a one-shot @run down@ that leaves the service running says
so.
-}
downService :: Reporter Report -> Client -> Service -> IO ()
downService r client s =
    request client (P.OpQuery (Just slot)) >>= \case
        AnswerReport Idle -> pure ()
        AnswerError e -> throwIO (Refused slot e)
        _ -> stopping r client s >>= maybe (pure ()) (throwIO . NotStopped slot)
  where
    slot = slotOf s

{- | Signal the slot, wait out the grace for its exit, then @SIGKILL@ and
wait as long again. Best effort: a failure is reported, never thrown (this
runs while a cancellation is in flight).
-}
stopSlot :: Reporter Report -> Client -> Service -> IO ()
stopSlot r client s = void (stopping r client s)

-- | 'stopSlot', answering why the stop is not confirmed, if it is not.
stopping :: Reporter Report -> Client -> Service -> IO (Maybe Text)
stopping r client s = do
    outcome <- try @SomeException $ do
        conn <- current client
        withSubscription conn slot $ \q -> do
            -- on a fresh connection PID 1 has no subscription for this
            -- slot yet, and the exit is what tells the stop it is done.
            _ <- requestOn client conn (P.OpAttach slot)
            ans <- requestOn client conn (P.OpSignal slot sig)
            case ans of
                AnswerSignalled pid -> do
                    runReporter r (Signalling slot sig)
                    gone <- exitWithin conn q pid grace
                    if gone
                        then ok (Reaped slot)
                        else do
                            runReporter r (Killing slot)
                            _ <- requestOn client conn (P.OpSignal slot (fromIntegral sigKILL))
                            gone' <- exitWithin conn q pid grace
                            if gone' then ok (Reaped slot) else failed "no exit seen after SIGKILL"
                AnswerWithdrawn -> ok (Withdrawn slot)
                AnswerError e -> failed e
                _ -> pure Nothing -- idle: nothing to stop
    either (failed . Text.pack . show) pure outcome
  where
    ok x = runReporter r x >> pure Nothing
    failed why = runReporter r (StopFailed slot why) >> pure (Just why)
    slot = slotOf s
    sig = fromIntegral s.service_stop.stop_signal
    grace = s.service_stop.stop_grace

-- | Whether the slot's exit for this pid is seen in time.
exitWithin :: Conn -> TQueue Event -> Int -> Micros -> IO Bool
exitWithin conn q pid (Micros us) = do
    timer <- registerDelay us
    let loop = do
            e <-
                atomically $
                    (Just <$> readTQueue q)
                        `orElse` (readTVar timer >>= \t -> if t then pure Nothing else retry)
                        `orElse` (readTVar conn.connDead >>= maybe retry (const (pure Nothing)))
            case e of
                Just (EventExited _ p _) | p == pid -> pure True
                Just _ -> loop
                Nothing -> pure False
    loop

-------------------------------------------------------------------------------
-- The client

{- | One message out, one in, closing. 'transportRecv' answers 'Nothing' once
the peer has closed, or once 'transportShutdown' has run. A record is a
whole @SOCK_SEQPACKET@ record (length prefix included).

'transportShutdown' ends the connection without freeing the descriptor:
a 'transportRecv' or 'transportSend' waiting on it returns. Only the
connection's reader calls 'transportClose', once nothing can be waiting on
the descriptor or about to (see 'reader'). Closing a socket that another
thread may be about to wait on is what GHC 9.10.3's IO manager cannot
take: the wait registers on a closed descriptor, and the next descriptor
given that number can never be closed (feature @9648d3ab@,
@resources/module-notes.md@).
-}
data Transport = Transport
    { transportSend :: ByteString.ByteString -> IO ()
    , transportRecv :: IO (Maybe ByteString.ByteString)
    , transportShutdown :: IO ()
    , transportClose :: IO ()
    }

data Conn = Conn
    { connTransport :: !Transport
    , connSendLock :: !(MVar ())
    -- ^ held for every send, and by the reader while it closes
    , connCloseLock :: !(MVar ())
    -- ^ held for a shutdown and for the close, so a shutdown never reaches
    -- a descriptor number the close has freed and something else reused
    , connPending :: !(TVar (Map RequestId (TMVar Answer)))
    , connSubs :: !(TVar (Map Slot (Map Unique (TQueue Event))))
    , connDead :: !(TVar (Maybe Text))
    }

data Client = Client
    { clientConnect :: IO Transport
    , clientConn :: !(MVar (Maybe Conn))
    , clientNext :: !(TVar RequestId)
    , clientAnswerWithin :: !Micros
    }

{- | A client that connects with this on first use, and again on the next
use after its connection is lost. A request PID 1 has not answered within
ten seconds counts as a lost connection (PID 1 answers every request
synchronously, so that is a PID 1 that is not serving).
-}
newClient :: IO Transport -> IO Client
newClient connect = do
    conn <- newMVar Nothing
    next <- newTVarIO 1
    pure (Client connect conn next (seconds 10))

-- | Close the current connection, if any. The next use opens another.
closeClient :: Client -> IO ()
closeClient c = modifyMVar c.clientConn $ \mc -> do
    forM_ mc (\conn -> loseConn conn "closed by this client")
    pure (Nothing, ())

{- | This process's client: 'connectDefault'. Make one at start and give
the same one to every node, so one supervisor holds one connection however
many services it keeps (PID 1 accepts 32). Call it once: the fd-3 channel
can be taken by one client only.
-}
newSystemClient :: IO Client
newSystemClient = connectDefault >>= newClient

-- | Where PID 1 listens: @\/run\/salmon-init\/control@ (root only).
controlPath :: FilePath
controlPath = "/run/salmon-init/control"

{- | The supervisor's channel ('P.channelEnv', 'P.channelFd') the first
time, if this process was given one; @\/run\/salmon-init\/control@ every
other time (the channel cannot be reopened once lost). Taking the channel
unsets 'P.channelEnv', so a child of this process does not read it as its
own, and marks the fd close-on-exec.
-}
connectDefault :: IO (IO Transport)
connectDefault = do
    taken <- newIORef False
    pure (go taken)
  where
    go :: IORef Bool -> IO Transport
    go taken = do
        already <- readIORef taken
        env <- if already then pure Nothing else lookupEnv P.channelEnv
        case env >>= readMaybe of
            Just (fd :: Int) | not already -> do
                writeIORef taken True
                unsetEnv P.channelEnv
                connectChannel fd
            _ -> connectControl controlPath

-- | A connection to a listening control socket.
connectControl :: FilePath -> IO Transport
connectControl path = do
    sock <- Socket.socket Socket.AF_UNIX Socket.SeqPacket Socket.defaultProtocol
    Socket.withFdSocket sock Socket.setCloseOnExecIfNeeded
    Socket.connect sock (Socket.SockAddrUnix path) `onException` Socket.close sock
    pure (socketTransport sock)

-- | An already connected @SOCK_SEQPACKET@ fd (the supervisor's channel).
connectChannel :: Int -> IO Transport
connectChannel fd = do
    sock <- Socket.mkSocket (fromIntegral fd)
    Socket.withFdSocket sock $ \f -> do
        Socket.setCloseOnExecIfNeeded f
        Socket.setNonBlockIfNeeded f
    pure (socketTransport sock)

socketTransport :: Socket.Socket -> Transport
socketTransport sock =
    Transport
        { transportSend = \bytes -> do
            n <- SocketBS.send sock bytes
            when (n /= ByteString.length bytes) $
                throwIO (Disconnected "a record was sent in part")
        , transportRecv = do
            -- one more than a frame may be, so an oversized record is
            -- refused by 'P.decodeFrame' rather than read as a short one.
            bytes <- SocketBS.recv sock (P.maxFrame + 1)
            pure (if ByteString.null bytes then Nothing else Just bytes)
        , transportShutdown = Socket.shutdown sock Socket.ShutdownBoth
        , transportClose = Socket.close sock
        }

-- | The live connection, opened if there is none.
current :: Client -> IO Conn
current c = modifyMVar c.clientConn $ \mc -> do
    alive <- case mc of
        Just conn -> isNothing <$> readTVarIO conn.connDead
        Nothing -> pure False
    case mc of
        Just conn | alive -> pure (mc, conn)
        _ -> do
            t <- c.clientConnect
            conn <- open t
            pure (Just conn, conn)

open :: Transport -> IO Conn
open t = do
    conn <- Conn t <$> newMVar () <*> newMVar () <*> newTVarIO Map.empty <*> newTVarIO Map.empty <*> newTVarIO Nothing
    _ <- forkIO (reader conn)
    pure conn

{- | Route every record: replies to their request, events to the slot's
subscribers. Anything PID 1 sends that cannot be routed (an unreadable
record, a reply with no id) ends the connection, so that nothing waits on
an answer that will not come.

The reader is the only thread that closes the socket, and it does so last:
it shuts the socket down first (which wakes a sender blocked on a full
socket), then closes under the send lock, so no send is between reading
the descriptor and waiting on it. Every other thread that ends the
connection ('loseConn') only shuts it down, which wakes this thread's
receive with end of file.
-}
reader :: Conn -> IO ()
reader conn = do
    outcome <- try @SomeException loop
    let why = either (Text.pack . show) id outcome
    atomically (modifyTVar' conn.connDead (maybe (Just why) Just))
    shutdownConn conn
    void . try @SomeException $
        withMVar conn.connSendLock $ \_ ->
            withMVar conn.connCloseLock (\_ -> conn.connTransport.transportClose)
  where
    loop :: IO Text
    loop =
        conn.connTransport.transportRecv >>= \case
            Nothing -> pure "closed by PID 1"
            Just record -> case P.decodeMessage record of
                Left e -> pure ("unreadable record from PID 1: " <> e)
                Right (MsgReply (Reply Nothing a)) -> pure ("PID 1 could not read a request: " <> Text.pack (show a))
                Right (MsgReply (Reply (Just i) a)) -> do
                    atomically $ do
                        pending <- readTVar conn.connPending
                        forM_ (Map.lookup i pending) $ \v -> void (tryPutTMVar v a)
                        writeTVar conn.connPending (Map.delete i pending)
                    loop
                Right (MsgEvent e) -> do
                    atomically $ do
                        subs <- readTVar conn.connSubs
                        forM_ (Map.findWithDefault Map.empty (eventSlot e) subs) $ \q -> writeTQueue q e
                    loop

eventSlot :: Event -> Slot
eventSlot = \case
    EventStarted s _ -> s
    EventSpawnFailed s _ -> s
    EventExited s _ _ -> s

-- | Ask PID 1 on the client's connection (opened if need be).
request :: Client -> P.Op -> IO Answer
request c o = do
    conn <- current c
    requestOn c conn o

requestOn :: Client -> Conn -> P.Op -> IO Answer
requestOn c conn o = do
    i <- atomically (stateTVar c.clientNext (\n -> (n, if n >= maxBound - 1 then 1 else n + 1)))
    record <- either (throwIO . Refused (opSlot o)) pure (P.encodeRequest (Request i o))
    v <- newEmptyTMVarIO
    atomically (modifyTVar' conn.connPending (Map.insert i v))
    let forget = atomically (modifyTVar' conn.connPending (Map.delete i))
    sent <- trySync (withMVar conn.connSendLock (\_ -> conn.connTransport.transportSend record))
    case sent of
        Left e -> do
            forget
            loseConn conn ("send: " <> Text.pack (show e))
            throwIO (Disconnected ("send: " <> Text.pack (show e)))
        Right () -> pure ()
    timer <- registerDelay (unMicros c.clientAnswerWithin)
    answer <-
        atomically
            ( (Right <$> takeTMVar v)
                `orElse` (readTVar conn.connDead >>= maybe retry (pure . Left))
                `orElse` (readTVar timer >>= \t -> if t then pure (Left "no answer from PID 1 in time") else retry)
            )
            `onException` forget
    case answer of
        Right a -> pure a
        Left why -> do
            forget
            loseConn conn why
            throwIO (Disconnected why)
  where
    opSlot = \case
        P.OpSpawn sp -> sp.spawn_slot
        P.OpAttach s -> s
        P.OpSignal s _ -> s
        P.OpQuery s -> maybe "" id s
        P.OpShutdown _ -> ""

{- | Mark the connection dead and shut it down: the next use opens another.
The reader, woken by the shutdown, closes it ('reader').
-}
loseConn :: Conn -> Text -> IO ()
loseConn conn why = do
    atomically (modifyTVar' conn.connDead (maybe (Just why) Just))
    shutdownConn conn

-- | 'transportShutdown', never throwing (a socket already closed is fine).
shutdownConn :: Conn -> IO ()
shutdownConn conn =
    void . try @SomeException $
        withMVar conn.connCloseLock (\_ -> conn.connTransport.transportShutdown)

-- | A local queue for the slot's events on this connection, for the body.
withSubscription :: Conn -> Slot -> (TQueue Event -> IO a) -> IO a
withSubscription conn slot body = do
    key <- newUnique
    bracket (subscribe key) (const (unsubscribe key)) body
  where
    subscribe key = do
        q <- newTQueueIO
        atomically (modifyTVar' conn.connSubs (Map.insertWith Map.union slot (Map.singleton key q)))
        pure q
    unsubscribe key =
        atomically (modifyTVar' conn.connSubs (Map.update (\m -> let m' = Map.delete key m in if Map.null m' then Nothing else Just m') slot))

{- | The next event, or why there will be none: events that arrived before
the connection went are still read first.
-}
nextEvent :: Conn -> TQueue Event -> IO (Either Text Event)
nextEvent conn q =
    atomically $
        (Right <$> readTQueue q)
            `orElse` (readTVar conn.connDead >>= maybe retry (pure . Left))
