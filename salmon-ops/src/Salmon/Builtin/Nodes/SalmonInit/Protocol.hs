{-# LANGUAGE LambdaCase #-}

{- | The Haskell side of salmon-init's spawn protocol
(@rs\/salmon-init\/src\/protocol.rs@, @specs\/salmon-as-init.md@ milestone 2):
the messages a supervisor exchanges with PID 1, their JSON, and their framing.
Types and codecs only: no socket is opened here. The node that talks to PID 1
(@SalmonInit.service@, a sibling of "Salmon.Builtin.Nodes.Daemon") is the
spec's milestone 3.

__Frames.__ One message is one @SOCK_SEQPACKET@ record: a 4-byte big-endian
length, then that many bytes of JSON, at most 'maxFrame' in all. PID 1's JSON
has no floats: every number is an integer.

__Requests__ carry an id the client chooses, echoed as @reply@:

* 'OpSpawn': start a process in a slot (its own session, @\/dev\/null@ on
  stdin, @\/run\/salmon-init\/log\/\<slot\>@ on stdout and stderr). Answered
  'AnswerStarted', or 'AnswerReport' with 'Running' (already running: nothing
  started) or 'Deferred' (PID 1's backoff: it starts by itself at that time,
  with no second request; PID 1 defers, it never refuses).
* 'OpAttach': subscribe to a slot's events without starting anything (a
  restarted supervisor re-adopting the services PID 1 kept running).
* 'OpSignal': signal the slot's process group; on a 'Deferred' slot it
  withdraws the pending start ('AnswerWithdrawn').
* 'OpQuery': one slot, or every slot ('AnswerSlots').
* 'OpShutdown': reboot, power off or halt, as the signals do.

__Events__ ('Message' 'MsgEvent') go to every connection that spawned or
attached to the slot: 'EventStarted' (a deferred start happening),
'EventSpawnFailed', 'EventExited'.

The supervisor PID 1 starts gets a connected socket on fd 'channelFd', named
by 'channelEnv' in its environment; anything else (as root) connects to
@\/run\/salmon-init\/control@.

The wire shapes are pinned on both sides by @rs\/fixtures\/init-protocol.json@.
-}
module Salmon.Builtin.Nodes.SalmonInit.Protocol (
    -- * Slots
    Slot,
    validSlotName,
    reservedSlots,

    -- * Requests
    RequestId,
    Request (..),
    Op (..),
    Spawn (..),
    spawn,
    spawnAs,
    Shutdown (..),
    checkRequest,

    -- * Replies and events
    Message (..),
    Reply (..),
    Answer (..),
    SlotReport (..),
    Event (..),
    ExitStatus (..),

    -- * Frames
    maxFrame,
    encodeFrame,
    decodeFrame,
    encodeRequest,
    decodeMessage,

    -- * The supervisor's channel
    channelEnv,
    channelFd,
    deadlineEnv,
) where

import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), Object, ToJSON (..), Value (..), object, withObject, (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser, Pair)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Maybe (catMaybes, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word8)

import Salmon.Builtin.Nodes.RunAs.Core (Mechanism (..), RunAs (..))
import Salmon.Builtin.Nodes.User.Identity (Group (..), User (..))

-------------------------------------------------------------------------------

-- | A slot name: @[a-z0-9_-]{1,32}@ ('validSlotName').
type Slot = Text

validSlotName :: Text -> Bool
validSlotName t =
    not (Text.null t)
        && Text.length t <= 32
        && Text.all (\c -> (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '_' || c == '-') t

-- | PID 1's own slots: a spawn or a signal naming one is refused.
reservedSlots :: [Slot]
reservedSlots = ["console", "supervisor"]

-- | Chosen by the client, echoed in the reply. Non-negative.
type RequestId = Int

data Request = Request
    { request_id :: !RequestId
    , request_op :: !Op
    }
    deriving (Show, Eq)

data Op
    = OpSpawn !Spawn
    | OpAttach !Slot
    | -- | The signal number (1-64).
      OpSignal !Slot !Int
    | -- | 'Nothing' is every slot.
      OpQuery !(Maybe Slot)
    | OpShutdown !Shutdown
    deriving (Show, Eq)

data Shutdown = Reboot | PowerOff | Halt
    deriving (Show, Eq, Ord, Enum, Bounded)

{- | What to start. Everything but the slot and argv is optional and, absent,
renders nothing: PID 1's defaults (its environment, @\/@, root, its umask).
-}
data Spawn = Spawn
    { spawn_slot :: !Slot
    , spawn_argv :: ![Text]
    -- ^ The first is an absolute path: PID 1 does not search @PATH@.
    , spawn_env :: !(Maybe [Text])
    -- ^ @KEY=VALUE@ entries, replacing PID 1's environment.
    , spawn_cwd :: !(Maybe Text)
    -- ^ Absolute; entered after the identity switch.
    , spawn_user :: !(Maybe User)
    , spawn_group :: !(Maybe Group)
    -- ^ Only with a user: instead of the account's primary group.
    , spawn_umask :: !(Maybe Int)
    }
    deriving (Show, Eq)

-- | A spawn with nothing but a slot and an argv.
spawn :: Slot -> [Text] -> Spawn
spawn slot argv = Spawn slot argv Nothing Nothing Nothing Nothing Nothing

{- | The 'RunAs' vocabulary of @specs\/multi-user-privilege-separation.md@
applied at spawn: only the names travel. The 'Mechanism' says how a /wrapper/
switches identity (@runuser@, @sudo@, @setpriv@); under salmon-init there is no
wrapper, PID 1 calls @setgroups@, @setgid@, @setuid@ itself in the forked child,
so the mechanism is dropped, except that 'ViaSetpriv' names a group, which is
kept. 'RunAsSelf' is PID 1's own identity (root).
-}
spawnAs :: RunAs -> Spawn -> Spawn
spawnAs r s = case r of
    RunAsSelf -> s{spawn_user = Nothing, spawn_group = Nothing}
    RunAsUser (ViaSetpriv g) u -> s{spawn_user = Just u, spawn_group = Just g}
    RunAsUser _ u -> s{spawn_user = Just u, spawn_group = Nothing}

{- | The checks PID 1 makes on a request before acting on it, so a client can
refuse to send what would be refused (and so the decoder here refuses what
PID 1 refuses).
-}
checkRequest :: Request -> Either Text ()
checkRequest (Request i op) = do
    unless (i >= 0) $ Left "a request id is non-negative"
    case op of
        OpSpawn s -> do
            slot s.spawn_slot
            case s.spawn_argv of
                p : _ | "/" `Text.isPrefixOf` p -> pure ()
                _ -> Left "argv[0] must be an absolute path (PID 1 does not search PATH)"
            when (any (Text.elem '\0') s.spawn_argv) $ Left "argv holds a NUL byte"
            when (length s.spawn_argv > 1024) $ Left "argv has more than 1024 entries"
            case s.spawn_env of
                Nothing -> pure ()
                Just env -> do
                    when (length env > 1024) $ Left "env has more than 1024 entries"
                    when (any (\kv -> not ("=" `Text.isInfixOf` kv) || "=" `Text.isPrefixOf` kv || Text.elem '\0' kv) env) $
                        Left "an env entry is not KEY=VALUE"
            case s.spawn_cwd of
                Just c | not ("/" `Text.isPrefixOf` c) || Text.elem '\0' c -> Left "cwd must be an absolute path"
                _ -> pure ()
            let name t = when (Text.null t || Text.elem '\0' t) $ Left "an empty account or group name"
            mapM_ (name . (.userName)) s.spawn_user
            mapM_ (name . (.groupName)) s.spawn_group
            when (isJust s.spawn_group && isNothing s.spawn_user) $ Left "a group without a user"
            case s.spawn_umask of
                Just m | m < 0 || m > 0o777 -> Left "umask is not from 0 to 0o777"
                _ -> pure ()
        OpAttach s -> slot s
        OpSignal s n -> do
            slot s
            unless (n >= 1 && n <= 64) $ Left "not a signal number (1-64)"
        OpQuery s -> mapM_ slot s
        OpShutdown _ -> pure ()
  where
    slot s = unless (validSlotName s) $ Left "not a slot name ([a-z0-9_-]{1,32})"

-------------------------------------------------------------------------------

-- | What a client reads: the answer to one of its requests, or an event.
data Message
    = MsgReply !Reply
    | MsgEvent !Event
    deriving (Show, Eq)

data Reply = Reply
    { reply_id :: !(Maybe RequestId)
    -- ^ 'Nothing' when the request was not readable enough to have one.
    , reply_answer :: !Answer
    }
    deriving (Show, Eq)

data Answer
    = AnswerStarted !Int
    | AnswerReport !SlotReport
    | AnswerSignalled !Int
    | AnswerWithdrawn
    | AnswerSlots ![(Slot, SlotReport)]
    | AnswerShuttingDown
    | AnswerError !Text
    deriving (Show, Eq)

data SlotReport
    = Running !Int
    | {- | Not running; PID 1 starts it by itself at @until_ms@
      (@CLOCK_MONOTONIC@, milliseconds), @in_ms@ after it answered.
      A @check@ maps this to 'Salmon.Builtin.Extension.Unknown' (the spec):
      keep looking, neither restart nor give up.
      -}
      Deferred {deferred_untilMs :: !Integer, deferred_inMs :: !Integer}
    | -- | Not running and nobody asked for it since it last ended.
      Idle
    deriving (Show, Eq)

data Event
    = EventStarted !Slot !Int
    | EventSpawnFailed !Slot !Text
    | EventExited !Slot !Int !ExitStatus
    deriving (Show, Eq)

data ExitStatus
    = Exited !Int
    | Signaled !Int
    | -- | Anything else @waitpid@ reported, raw.
      WaitStatus !Int
    deriving (Show, Eq)

-------------------------------------------------------------------------------
-- JSON

shutdownWord :: Shutdown -> Text
shutdownWord = \case
    Reboot -> "reboot"
    PowerOff -> "poweroff"
    Halt -> "halt"

instance ToJSON Request where
    toJSON (Request i op) = object (("id" .= i) : opPairs op)
      where
        opPairs = \case
            OpSpawn s ->
                ["op" .= ("spawn" :: Text), "slot" .= s.spawn_slot, "argv" .= s.spawn_argv]
                    <> catMaybes
                        [ ("env" .=) <$> s.spawn_env
                        , ("cwd" .=) <$> s.spawn_cwd
                        , ("user" .=) . (.userName) <$> s.spawn_user
                        , ("group" .=) . (.groupName) <$> s.spawn_group
                        , ("umask" .=) <$> s.spawn_umask
                        ]
            OpAttach s -> ["op" .= ("attach" :: Text), "slot" .= s]
            OpSignal s n -> ["op" .= ("signal" :: Text), "slot" .= s, "signal" .= n]
            OpQuery s -> ("op" .= ("query" :: Text)) : maybe [] (\x -> ["slot" .= x]) s
            OpShutdown w -> ["op" .= shutdownWord w]

-- | As strict as PID 1: unknown fields and 'checkRequest' failures are refused.
instance FromJSON Request where
    parseJSON = withObject "Request" $ \o -> do
        i <- o .: "id"
        op <- o .: "op"
        allowed <- case (op :: Text) of
            "spawn" -> pure ["slot", "argv", "env", "cwd", "user", "group", "umask"]
            "attach" -> pure ["slot"]
            "signal" -> pure ["slot", "signal"]
            "query" -> pure ["slot"]
            w | w `elem` fmap shutdownWord [minBound ..] -> pure []
            other -> fail ("unknown op " <> Text.unpack other)
        let unknown = [k | k <- KeyMap.keys o, Key.toText k `notElem` ("id" : "op" : allowed)]
        unless (null unknown) $ fail ("unknown fields " <> show unknown)
        parsed <- case op of
            "spawn" ->
                fmap OpSpawn $
                    Spawn
                        <$> o .: "slot"
                        <*> o .: "argv"
                        <*> o .:? "env"
                        <*> o .:? "cwd"
                        <*> (fmap User <$> o .:? "user")
                        <*> (fmap Group <$> o .:? "group")
                        <*> o .:? "umask"
            "attach" -> OpAttach <$> o .: "slot"
            "signal" -> OpSignal <$> o .: "slot" <*> o .: "signal"
            "query" -> OpQuery <$> o .:? "slot"
            w -> case [s | s <- [minBound ..], shutdownWord s == w] of
                s : _ -> pure (OpShutdown s)
                [] -> fail ("unknown op " <> Text.unpack w)
        let r = Request i parsed
        either (fail . Text.unpack) (const (pure r)) (checkRequest r)

reportPairs :: SlotReport -> [Pair]
reportPairs = \case
    Running p -> ["state" .= ("running" :: Text), "pid" .= p]
    Deferred u n -> ["state" .= ("deferred" :: Text), "until_ms" .= u, "in_ms" .= n]
    Idle -> ["state" .= ("idle" :: Text)]

parseReport :: Object -> Text -> Parser SlotReport
parseReport o = \case
    "running" -> Running <$> o .: "pid"
    "deferred" -> Deferred <$> o .: "until_ms" <*> o .: "in_ms"
    "idle" -> pure Idle
    other -> fail ("unknown state " <> Text.unpack other)

instance ToJSON Reply where
    toJSON (Reply i a) = object (("reply" .= i) : answer)
      where
        answer = case a of
            AnswerStarted p -> ["state" .= ("started" :: Text), "pid" .= p]
            AnswerReport r -> reportPairs r
            AnswerSignalled p -> ["state" .= ("signalled" :: Text), "pid" .= p]
            AnswerWithdrawn -> ["state" .= ("withdrawn" :: Text)]
            AnswerSlots ss ->
                [ "state" .= ("slots" :: Text)
                , "slots" .= [object (("slot" .= s) : reportPairs r) | (s, r) <- ss]
                ]
            AnswerShuttingDown -> ["state" .= ("shutting-down" :: Text)]
            AnswerError e -> ["error" .= e]

instance FromJSON Reply where
    parseJSON = withObject "Reply" $ \o -> do
        i <- o .: "reply"
        err <- o .:? "error"
        fmap (Reply i) $ case err of
            Just e -> pure (AnswerError e)
            Nothing ->
                o .: "state" >>= \case
                    "started" -> AnswerStarted <$> o .: "pid"
                    "signalled" -> AnswerSignalled <$> o .: "pid"
                    "withdrawn" -> pure AnswerWithdrawn
                    "shutting-down" -> pure AnswerShuttingDown
                    "slots" -> do
                        items <- o .: "slots"
                        AnswerSlots
                            <$> mapM
                                (withObject "slot" $ \s -> (,) <$> s .: "slot" <*> (s .: "state" >>= parseReport s))
                                items
                    st -> AnswerReport <$> parseReport o st

instance ToJSON Event where
    toJSON = \case
        EventStarted s p -> object ["event" .= ("started" :: Text), "slot" .= s, "pid" .= p]
        EventSpawnFailed s e -> object ["event" .= ("spawn-failed" :: Text), "slot" .= s, "error" .= e]
        EventExited s p st ->
            object $
                ["event" .= ("exited" :: Text), "slot" .= s, "pid" .= p] <> case st of
                    Exited c -> ["exited" .= c]
                    Signaled n -> ["signaled" .= n]
                    WaitStatus w -> ["wait_status" .= w]

instance FromJSON Event where
    parseJSON = withObject "Event" $ \o ->
        o .: "event" >>= \case
            "started" -> EventStarted <$> o .: "slot" <*> o .: "pid"
            "spawn-failed" -> EventSpawnFailed <$> o .: "slot" <*> o .: "error"
            "exited" -> do
                s <- o .: "slot"
                p <- o .: "pid"
                st <-
                    o .:? "exited" >>= \case
                        Just c -> pure (Exited c)
                        Nothing ->
                            o .:? "signaled" >>= \case
                                Just n -> pure (Signaled n)
                                Nothing -> WaitStatus <$> o .: "wait_status"
                pure (EventExited s p st)
            other -> fail ("unknown event " <> Text.unpack other)

instance ToJSON Message where
    toJSON = \case
        MsgReply r -> toJSON r
        MsgEvent e -> toJSON e

instance FromJSON Message where
    parseJSON v@(Object o)
        | KeyMap.member "event" o = MsgEvent <$> parseJSON v
        | otherwise = MsgReply <$> parseJSON v
    parseJSON _ = fail "a message is a JSON object"

-------------------------------------------------------------------------------
-- Frames

-- | The largest record, length prefix included.
maxFrame :: Int
maxFrame = 64 * 1024

-- | A 4-byte big-endian length, then the bytes.
encodeFrame :: ByteString.ByteString -> ByteString.ByteString
encodeFrame body = ByteString.pack (be32 (ByteString.length body)) <> body
  where
    be32 :: Int -> [Word8]
    be32 n = [fromIntegral ((n `shiftR` s) .&. 0xff) | s <- [24, 16, 8, 0]]

-- | The bytes of one record: the length prefix must match it exactly.
decodeFrame :: ByteString.ByteString -> Either Text ByteString.ByteString
decodeFrame record
    | ByteString.length record > maxFrame = Left "frame larger than 64 KiB"
    | ByteString.length record < 4 = Left "frame shorter than its length prefix"
    | len /= ByteString.length body = Left "the length prefix does not match the record"
    | otherwise = Right body
  where
    (hdr, body) = ByteString.splitAt 4 record
    len = ByteString.foldl' (\acc b -> (acc `shiftL` 8) .|. fromIntegral b) 0 hdr

-- | One request as a record, after 'checkRequest'.
encodeRequest :: Request -> Either Text ByteString.ByteString
encodeRequest r = do
    checkRequest r
    let rec = encodeFrame (LByteString.toStrict (Aeson.encode r))
    when (ByteString.length rec > maxFrame) $ Left "request larger than 64 KiB"
    pure rec

-- | One record from PID 1.
decodeMessage :: ByteString.ByteString -> Either Text Message
decodeMessage record = do
    body <- decodeFrame record
    either (Left . Text.pack) Right (Aeson.eitherDecodeStrict body)

-------------------------------------------------------------------------------

-- | The environment variable naming the supervisor's channel fd.
channelEnv :: String
channelEnv = "SALMON_INIT_FD"

-- | The fd PID 1 puts the supervisor's channel on.
channelFd :: Int
channelFd = 3

{- | The environment variable in which PID 1 tells the supervisor its
@shutdown_deadline@, in whole milliseconds (@rs\/salmon-init@'s
@protocol::DEADLINE_ENV@): how long a shutdown waits for the supervisor to
stand down before every process is signalled.
-}
deadlineEnv :: String
deadlineEnv = "SALMON_INIT_SHUTDOWN_DEADLINE_MS"
