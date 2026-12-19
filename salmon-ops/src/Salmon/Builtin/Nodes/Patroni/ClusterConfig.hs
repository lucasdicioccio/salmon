{-# LANGUAGE OverloadedStrings #-}

{- | The __cluster-wide configuration__ of a Patroni cluster
(@specs\/pg-patroni.md@, "The cluster-wide config node"): @ALTER SYSTEM@'s
replacement. Patroni keeps @postgresql.parameters@ and its own timings
(@loop_wait@, @ttl@, ...) in the DCS and applies them on every member; this
module declares some of those keys.

__Only the declared keys.__ The check compares the keys this node declares
and nothing else, so other declarations, or an operator with
@patronictl edit-config@, can own the other keys. A key declared 'Null'
('absent') must be absent, and is removed by the patch.

__Three nodes__, so that the owner's decision (2026-09-26: restart the members
that have @pending_restart@, replicas first, the leader behind a maintenance
window) is ordinary edges and an ordinary gate:

1. @patroni-cluster-config-patch@: @check@ is @GET \/config@ from the first
   declared member that answers; @up@ is one @PATCH \/config@ with the
   declared keys (the DCS is shared, any member will do), then a wait of
   @loop_wait@ plus two seconds for the members to apply it (the Zalando
   operator's @syncPatroniConfig@), then a read-back.
2. "Salmon.Builtin.Nodes.Patroni.RollingMaintenance", after the patch
   ('rollingMaintenanceAfter'): the replicas with @pending_restart@ one at a
   time, then the leader by a switchover and a restart as a replica, that
   last part 'Window.disruptive'.
3. @patroni-cluster-config@ on top: @check@ is the declared keys in place
   /and/ no member reporting @pending_restart@ (the same move as
   @checkService@ reading @NeedDaemonReload@); @up@ only verifies. It is
   marked 'Window.disruptive' too, so that outside a window it is held with
   the leader's restart rather than failed for it.

__Nothing names a primary.__ The patch goes to whichever declared member
answers first; which member leads is read by the rolling nodes on every turn.

__Decreases a standby must not fall below__ (@max_connections@,
@max_prepared_transactions@, @max_locks_per_transaction@,
@max_worker_processes@, @max_wal_senders@: the Zalando operator's
@requirePrimaryRestartWhenDecreased@) need the /leader/ restarted first, in
place. Nothing here restarts a leader in place, so a declaration that lowers
one of them is refused by @up@ with nothing sent ('ConfigRefused'), and the
operator does that change by hand. A value that cannot be compared (not an
integer) is refused the same way: guessing is the unsafe direction.

__A member answering an empty configuration__ is not initialised yet: the
check is 'Unknown' and @up@ sends nothing ('ConfigHeld').

__Public text.__ The declared values are in @notes@ (so a changed value is a
changed representative) and in failure text. The DCS configuration is not a
place for a secret; do not declare one here. @PATCH \/config@ is an unsafe
endpoint: 'rm_credentials_file' (the rolling nodes' @user:password@ file) is
read at @up@ time and never shown.

__Values are compared as Patroni shows them__: a scalar by its text, so
@\"200\"@ and @200@ are the same, but @\"on\"@ and @true@ are not.
-}
module Salmon.Builtin.Nodes.Patroni.ClusterConfig (
    ClusterConfig (..),
    Setting (..),
    parameter,
    dcsKey,
    absent,
    failsafeMode,
    clusterConfig,
    clusterConfigAfter,
    configPatch,
    configPatchAfter,

    -- * Pure parts
    settingKey,
    renderSetting,
    lookupPath,
    sameValue,
    differences,
    patchBody,
    isUninitialised,
    primaryFirstWhenDecreased,
    decreases,
    loopWait,
    configVerdict,
    appliedVerdict,

    -- * Errors
    ConfigHeld (..),
    ConfigRefused (..),
    ConfigNotApplied (..),
) where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception, throwIO, try)
import Data.Aeson (Value (..), eitherDecodeStrict, encode)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as LByteString
import Data.List (sort)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Network.HTTP.Client (
    HttpException,
    Manager,
    Request,
    RequestBody (..),
    applyBasicAuth,
    defaultManagerSettings,
    httpLbs,
    managerResponseTimeout,
    method,
    newManager,
    parseRequest,
    requestBody,
    requestHeaders,
    responseBody,
    responseStatus,
    responseTimeoutMicro,
 )
import Network.HTTP.Types.Status (statusCode)
import Text.Read (readMaybe)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Patroni.PreferredLeader (parseCredentials)
import Salmon.Builtin.Nodes.Patroni.RollingMaintenance (
    MemberStatus (..),
    RollingMaintenance (..),
    parseMemberStatus,
    rollingMaintenanceAfter,
 )
import Salmon.Op.Ref
import qualified Salmon.Op.Window as Window

-------------------------------------------------------------------------------

-- | One key of the DCS configuration, by its path, and the value it must have; 'Null' is "absent".
data Setting
    = Setting
    { set_path :: [Text]
    , set_value :: Value
    }
    deriving (Eq, Show)

data ClusterConfig
    = ClusterConfig
    { cc_settings :: [Setting]
    -- ^ the keys this node owns; every other key is left alone
    , cc_restarts :: RollingMaintenance
    -- ^ the scope, every member's REST address, the credentials file and the settle time; pass the same value as any 'rollingMaintenance' declared for this scope, so the two fold into one
    }
    deriving (Eq, Show)

-- | @postgresql.parameters.NAME@, as text (Patroni hands parameters to Postgres as text).
parameter :: Text -> Text -> Setting
parameter k v = Setting ["postgresql", "parameters", k] (String v)

-- | A top-level DCS key, e.g. @loop_wait@ or @synchronous_mode@.
dcsKey :: Text -> Value -> Setting
dcsKey k = Setting [k]

{- | @failsafe_mode@ (@specs\/pg-patroni.md@, T5): with it on, a leader that
loses the DCS keeps its role for as long as every member listed in the DCS's
@\/failsafe@ key answers its @POST \/failsafe@; with it off, the leader demotes
itself when it cannot update its lease, and the cluster is read-only until the
DCS is back.

__Off is the default__, Patroni's own: "Salmon.Builtin.Nodes.Patroni" renders
no @failsafe_mode@, so nothing turns it on unless a cluster config declares
@failsafeMode True@. @failsafeMode False@ is not the same declaration as
declaring nothing: it writes the key, and owns it.
-}
failsafeMode :: Bool -> Setting
failsafeMode = dcsKey "failsafe_mode" . Bool

-- | The key must not be in the DCS configuration; the patch removes it.
absent :: [Text] -> Setting
absent p = Setting p Null

settingKey :: Setting -> Text
settingKey s = Text.intercalate "." s.set_path

renderValue :: Value -> Text
renderValue = Text.decodeUtf8 . LByteString.toStrict . encode

renderSetting :: Setting -> Text
renderSetting s = case s.set_value of
    Null -> settingKey s <> " absent"
    v -> settingKey s <> " = " <> renderValue v

-------------------------------------------------------------------------------

lookupPath :: [Text] -> Value -> Maybe Value
lookupPath [] v = Just v
lookupPath (k : ks) (Object o) = KeyMap.lookup (Key.fromText k) o >>= lookupPath ks
lookupPath _ _ = Nothing

-- | A scalar by its text (@\"200\"@ is @200@), objects and arrays structurally.
sameValue :: Value -> Value -> Bool
sameValue (Object a) (Object b) =
    sort (KeyMap.keys a) == sort (KeyMap.keys b)
        && and [maybe False (sameValue v) (KeyMap.lookup k b) | (k, v) <- KeyMap.toList a]
sameValue (Array a) (Array b) = length a == length b && and (zipWith sameValue (foldr (:) [] a) (foldr (:) [] b))
sameValue Null Null = True
sameValue a b = case (scalarText a, scalarText b) of
    (Just x, Just y) -> x == y
    _ -> False

scalarText :: Value -> Maybe Text
scalarText (String t) = Just t
scalarText v@(Number _) = Just (renderValue v)
scalarText (Bool b) = Just (if b then "true" else "false")
scalarText _ = Nothing

-- | Every declared key that the configuration does not satisfy, as public text.
differences :: [Setting] -> Value -> [Text]
differences settings cfg = mapMaybe diff settings
  where
    diff :: Setting -> Maybe Text
    diff s = case (s.set_value, lookupPath s.set_path cfg) of
        (Null, Nothing) -> Nothing
        (Null, Just Null) -> Nothing
        (Null, Just w) -> Just (settingKey s <> ": declared absent, is " <> renderValue w)
        (v, Nothing) -> Just (settingKey s <> ": declared " <> renderValue v <> ", absent")
        (v, Just w)
            | sameValue v w -> Nothing
            | otherwise -> Just (settingKey s <> ": declared " <> renderValue v <> ", is " <> renderValue w)

{- | The @PATCH \/config@ body: the declared keys as nested objects. Patroni
merges it into what is there, and removes a key patched to @null@.
-}
patchBody :: [Setting] -> Value
patchBody = foldl insert (Object KeyMap.empty)
  where
    insert :: Value -> Setting -> Value
    insert acc s = case s.set_path of
        [] -> acc
        p -> go p s.set_value acc
    go [] v _ = v
    go (k : ks) v (Object o) =
        let here = fromMaybe (Object KeyMap.empty) (KeyMap.lookup (Key.fromText k) o)
         in Object (KeyMap.insert (Key.fromText k) (go ks v (asObject here)) o)
    go ks v _ = go ks v (Object KeyMap.empty)
    asObject o@(Object _) = o
    asObject _ = Object KeyMap.empty

-- | An empty configuration: the member is not initialised yet.
isUninitialised :: Value -> Bool
isUninitialised Null = True
isUninitialised (Object o) = KeyMap.null o
isUninitialised _ = False

{- | The parameters a standby must not run below the primary's value, with
Patroni's own default for each (what the cluster runs when the DCS does not
say).
-}
primaryFirstWhenDecreased :: [(Text, Integer)]
primaryFirstWhenDecreased =
    [ ("max_connections", 100)
    , ("max_prepared_transactions", 0)
    , ("max_locks_per_transaction", 64)
    , ("max_worker_processes", 8)
    , ("max_wal_senders", 10)
    ]

{- | Every declared change that would need the leader restarted first, or that
cannot be told apart from one. Empty means the replicas-first order is safe.
-}
decreases :: [Setting] -> Value -> [Text]
decreases settings cfg = mapMaybe check settings
  where
    check :: Setting -> Maybe Text
    check s = case s.set_path of
        ["postgresql", "parameters", k] | Just dflt <- lookup k primaryFirstWhenDecreased -> do
            let current = maybe (Just dflt) (orDefault dflt) (lookupPath s.set_path cfg)
                declared = orDefault dflt s.set_value
            case (declared, current) of
                (Just d, Just c)
                    | d < c ->
                        Just
                            ( k
                                <> " goes down from "
                                <> Text.pack (show c)
                                <> " to "
                                <> Text.pack (show d)
                                <> ": a standby must not run below the leader, so the leader restarts first, in place; this node does not do that"
                            )
                    | otherwise -> Nothing
                _ -> Just (k <> ": cannot tell whether " <> renderValue s.set_value <> " is lower than what runs; refusing rather than guessing")
        _ -> Nothing
    orDefault :: Integer -> Value -> Maybe Integer
    orDefault dflt Null = Just dflt
    orDefault _ v = scalarText v >>= readMaybe . Text.unpack

-- | @loop_wait@ from the configuration, Patroni's default (10) when it is not there or not a number.
loopWait :: Value -> Int
loopWait cfg = fromMaybe 10 (lookupPath ["loop_wait"] cfg >>= scalarText >>= readMaybe . Text.unpack)

-- | The patch node's check: are the declared keys in place?
configVerdict :: [Setting] -> Value -> CheckResult
configVerdict settings cfg
    | isUninitialised cfg = Unknown
    | otherwise = case differences settings cfg of
        [] -> Success
        ds -> Failure (Text.take 400 (Text.intercalate "; " ds))

{- | The top node's check: the declared keys in place, and every declared
member read and not pending a restart. A member that cannot be read is
'Unknown', not a failure: nothing decides a machine is dead.
-}
appliedVerdict :: [Setting] -> Value -> [(Text, Either Text Bool)] -> CheckResult
appliedVerdict settings cfg members = case configVerdict settings cfg of
    Success
        | any (either (const True) (const False) . snd) members -> Unknown
        | pending@(_ : _) <- [n | (n, Right True) <- members] -> Failure ("pending_restart on " <> Text.intercalate ", " pending)
        | otherwise -> Success
    v -> v

-------------------------------------------------------------------------------

-- | Thrown by @up@ when the configuration cannot be read, or reads empty; nothing was sent.
newtype ConfigHeld = ConfigHeld Text

instance Show ConfigHeld where
    show (ConfigHeld why) = "patroni: cluster configuration not patched, nothing sent: " <> Text.unpack why

instance Exception ConfigHeld

-- | Thrown by @up@ for a change this node does not make (a decrease the leader must restart for first); nothing was sent.
newtype ConfigRefused = ConfigRefused Text

instance Show ConfigRefused where
    show (ConfigRefused why) = "patroni: cluster configuration change refused, nothing sent: " <> Text.unpack why

instance Exception ConfigRefused

-- | Thrown when Patroni refused the patch, or the configuration (or a member) still disagrees afterwards.
newtype ConfigNotApplied = ConfigNotApplied Text

instance Show ConfigNotApplied where
    show (ConfigNotApplied why) = "patroni: cluster configuration not applied: " <> Text.unpack why

instance Exception ConfigNotApplied

-------------------------------------------------------------------------------

{- | The whole declaration: the patch, the rolling restarts after it, and the
top node that is satisfied once the keys are in place and nothing is pending.
-}
clusterConfig :: ClusterConfig -> Op
clusterConfig = clusterConfigAfter []

{- | 'clusterConfig' with the patch (so every node of it) after the given
nodes: what a deployment uses so that the members exist before their
configuration is read. With @[]@ it is 'clusterConfig', node for node.
-}
clusterConfigAfter :: [Op] -> ClusterConfig -> Op
clusterConfigAfter before cc =
    op "patroni-cluster-config" (deps [rollingMaintenanceAfter [configPatchAfter before cc] cc.cc_restarts]) $ \actions ->
        Window.disruptive
            actions
                { help = "Patroni scope " <> scope cc <> ": the declared DCS keys in place, and no member left with pending_restart"
                , notes =
                    settingNotes cc
                        <> [ "restarts: members with pending_restart, replicas first, the leader by a switchover behind the maintenance window"
                           , "disruptive only so that it waits with the leader's restart, outside a window, instead of failing"
                           ]
                , ref = mkRef "patroni-cluster-config" (scope cc, keys cc)
                , check = do
                    mgr <- newManager'
                    observed <- readConfig mgr cc
                    case observed of
                        Left _ -> pure Unknown
                        Right (_, cfg) -> appliedVerdict cc.cc_settings cfg <$> readPending mgr cc
                , up = do
                    mgr <- newManager'
                    observed <- readConfig mgr cc
                    case observed of
                        Left why -> throwIO (ConfigNotApplied why)
                        Right (_, cfg) -> do
                            v <- appliedVerdict cc.cc_settings cfg <$> readPending mgr cc
                            case v of
                                Success -> pure ()
                                Failure why -> throwIO (ConfigNotApplied why)
                                _ -> throwIO (ConfigNotApplied "a member could not be read, or the configuration is empty")
                , down = pure ()
                }

-- | The patch alone: @GET \/config@ to check, one @PATCH \/config@ to apply.
configPatch :: ClusterConfig -> Op
configPatch = configPatchAfter []

-- | 'configPatch' after the given nodes.
configPatchAfter :: [Op] -> ClusterConfig -> Op
configPatchAfter before cc =
    op "patroni-cluster-config-patch" (deps before) $ \actions ->
        actions
            { help = "Patroni scope " <> scope cc <> ": PATCH /config with the declared keys"
            , notes =
                settingNotes cc
                    <> [ "only the declared keys are compared; the others are left to their owners"
                       , "a decrease of " <> Text.intercalate ", " (fmap fst primaryFirstWhenDecreased) <> " is refused"
                       ]
            , ref = mkRef "patroni-cluster-config-patch" (scope cc, keys cc)
            , check = do
                mgr <- newManager'
                either (const Unknown) (configVerdict cc.cc_settings . snd) <$> readConfig mgr cc
            , up = applyPatch cc
            , down = pure ()
            }

scope :: ClusterConfig -> Text
scope cc = cc.cc_restarts.rm_scope

keys :: ClusterConfig -> [Text]
keys cc = sort (fmap settingKey cc.cc_settings)

settingNotes :: ClusterConfig -> [Text]
settingNotes cc =
    fmap renderSetting cc.cc_settings
        <> ["members: " <> Text.intercalate ", " [n <> " at " <> a | (n, a) <- cc.cc_restarts.rm_members]]

-------------------------------------------------------------------------------

newManager' :: IO Manager
newManager' = newManager defaultManagerSettings{managerResponseTimeout = responseTimeoutMicro 30000000}

httpError :: HttpException -> Text
httpError e = "REST API not answering: " <> Text.take 150 (Text.pack (show e))

-- | @GET \/config@ from the first declared member that answers it, with that member's address.
readConfig :: Manager -> ClusterConfig -> IO (Either Text (Text, Value))
readConfig mgr cc = go cc.cc_restarts.rm_members []
  where
    go [] errs = pure (Left ("configuration not readable from any member: " <> Text.intercalate "; " (reverse errs)))
    go ((n, a) : rest) errs = do
        r <- try $ do
            req <- parseRequest (Text.unpack ("http://" <> a <> "/config"))
            rsp <- httpLbs req mgr
            pure (statusCode (responseStatus rsp), LByteString.toStrict (responseBody rsp))
        case r of
            Left e -> go rest ((n <> ": " <> httpError e) : errs)
            Right (s, body)
                | s /= 200 -> go rest ((n <> ": GET /config answers " <> Text.pack (show s)) : errs)
                | otherwise -> case eitherDecodeStrict body of
                    Left e -> go rest ((n <> ": GET /config not understood: " <> Text.take 120 (Text.pack e)) : errs)
                    Right v
                        -- an empty configuration is a member not initialised yet; another may know better
                        | isUninitialised v, not (null rest) -> go rest ((n <> ": empty configuration") : errs)
                        | otherwise -> pure (Right (a, v))

-- | Every declared member's @pending_restart@, or why it could not be read.
readPending :: Manager -> ClusterConfig -> IO [(Text, Either Text Bool)]
readPending mgr cc = traverse one cc.cc_restarts.rm_members
  where
    one (n, a) = do
        r <- try $ do
            req <- parseRequest (Text.unpack ("http://" <> a <> "/patroni"))
            rsp <- httpLbs req mgr
            pure (statusCode (responseStatus rsp), LByteString.toStrict (responseBody rsp))
        pure . (,) n $ case r of
            Left e -> Left (httpError e)
            Right (s, body)
                | s /= 200 -> Left ("GET /patroni answers " <> Text.pack (show s))
                | otherwise -> either (Left . ("GET /patroni not understood: " <>) . Text.take 120) (Right . (.ms_pending_restart)) (parseMemberStatus body)

applyPatch :: ClusterConfig -> IO ()
applyPatch cc = do
    mgr <- newManager'
    observed <- readConfig mgr cc
    (addr, cfg) <- either (throwIO . ConfigHeld) pure observed
    if isUninitialised cfg
        then throwIO (ConfigHeld "the configuration is empty: the cluster is not initialised yet")
        else pure ()
    case decreases cc.cc_settings cfg of
        [] -> pure ()
        ds -> throwIO (ConfigRefused (Text.intercalate "; " ds))
    case differences cc.cc_settings cfg of
        [] -> pure ()
        _ -> do
            send mgr addr
            -- the members apply the DCS on their next loop; pending_restart shows after that
            threadDelay ((loopWait cfg + 2) * 1000000)
            after <- readConfig mgr cc
            case after of
                Left why -> throwIO (ConfigNotApplied ("after the patch: " <> why))
                Right (_, cfg') -> case differences cc.cc_settings cfg' of
                    [] -> pure ()
                    ds -> throwIO (ConfigNotApplied ("after the patch: " <> Text.intercalate "; " ds))
  where
    send mgr addr = do
        auth <- credentials
        req0 <- parseRequest (Text.unpack ("http://" <> addr <> "/config"))
        let req =
                auth
                    req0
                        { method = "PATCH"
                        , requestHeaders = [("Content-Type", "application/json")]
                        , requestBody = RequestBodyLBS (encode (patchBody cc.cc_settings))
                        }
        r <- try (httpLbs req mgr)
        case r of
            Left e -> throwIO (ConfigNotApplied ("PATCH /config: " <> httpError e))
            Right rsp -> do
                let s = statusCode (responseStatus rsp)
                if s >= 200 && s < 300
                    then pure ()
                    else throwIO (ConfigNotApplied ("PATCH /config on " <> addr <> " answers " <> Text.pack (show s) <> ": " <> Text.take 200 (Text.pack (Char8.unpack (LByteString.toStrict (responseBody rsp))))))

    credentials :: IO (Request -> Request)
    credentials = case cc.cc_restarts.rm_credentials_file of
        Nothing -> pure id
        Just path -> do
            bs <- ByteString.readFile path
            either (throwIO . ConfigNotApplied) (pure . uncurry applyBasicAuth) (parseCredentials bs)
