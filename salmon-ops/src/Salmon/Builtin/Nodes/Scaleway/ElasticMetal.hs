{- | Scaleway's Elastic Metal servers: one that is there ('server'), one that
is ordered and deleted by its declaration ('orderedServer'), and an operating
system on one ('installedServer').

__Run once against Scaleway__ (2026-12-29: one server, ordered, installed over
and deleted, with no failure on the way); the rest is Layer 0. The guide, with
what was seen and what stays open, is @resources\/scaleway.md@.

A server is ready here when Scaleway says so, and that is __before its system
answers__: ssh came one to three minutes later. Wait for it
("Salmon.Builtin.Nodes.Readiness") before using the machine.

What these nodes do not do, whatever is declared:

* order a second server for a declaration, or go on after an unclear answer
  ("Salmon.Builtin.Nodes.Scaleway.Guard");
* delete or take over a server that does not carry the declaration's mark;
* install over anything without an 'Erase' that names the server and what is
  on it, or install twice for one such declaration;
* reinstall, or touch Scaleway's copy, because a cloud-init document, a
  hostname or a key changed. The difference is reported ('LeftAlone').
-}
module Salmon.Builtin.Nodes.Scaleway.ElasticMetal (
    -- * A server that is there
    ServerId (..),
    ServerRef (..),
    server,
    serverAddress,

    -- * An operating system
    Os (..),
    OsInstall (..),
    Erase (..),
    Discard (..),
    ServerInstall (..),
    installedServer,

    -- * Ordering one
    Billing (..),
    ServerOrder (..),
    orderedServer,
    orderedServerAddress,

    -- * Reports
    Report (..),

    -- * What Scaleway says
    Server (..),
    Installed (..),
    parseServer,
    Phase (..),
    phase,
    Verdict (..),
    judgeInstall,
    installRecord,
    serverGoods,
    serverOrder,
) where

import Control.Exception (mask, onException)
import Control.Monad (forM_, unless, when)
import Data.Aeson (Value (..), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.Types as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import Data.List (sort)
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Scaleway.CloudInit (CloudInit)
import qualified Salmon.Builtin.Nodes.Scaleway.CloudInit as CloudInit
import Salmon.Builtin.Nodes.Scaleway.Core
import Salmon.Builtin.Nodes.Scaleway.Guard
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter

-------------------------------------------------------------------------------

newtype ServerId = ServerId {serverIdText :: Text}
    deriving (Eq, Ord, Show)

-- | A server by its id. Names are not unique at Scaleway.
data ServerRef = ServerRef
    { refProject :: Project
    , refZone :: Zone
    , refServer :: ServerId
    }
    deriving (Eq, Show)

-- | An operating system image, by its id. The ids differ between zones.
newtype Os = Os {osId :: Text}
    deriving (Eq, Show)

data OsInstall = OsInstall
    { installOs :: Os
    , installHostname :: Text
    , installSshKeys :: [Text]
    -- ^ ids of keys registered in the Project (IAM). At least one: with
    -- none, nobody could log in
    , installUser :: Maybe Text
    -- ^ for the images that let one choose; 'Nothing' is the image's own
    , installCloudInit :: Maybe CloudInit
    }
    deriving (Eq, Show)

-- | What is on the server's disks, as far as the person declaring knows.
data Discard
    = -- | the system Scaleway lists for the server
      ListedOs Os
    | -- | Scaleway lists none, and the server answers no ping as far as Scaleway
      -- says, which can be minutes behind. One installed
      -- by hand (rescue mode, remote console) is not listed either: this
      -- says that there is none, or that it may go
      NoListedOs
    | -- | Scaleway lists none and the server answers ping all the same, or is
      -- in rescue mode
      UnlistedOs
    deriving (Eq, Show)

{- | The permission to erase, for one server and for what is on it now. After
the install it no longer describes the server, and so allows nothing more.
-}
data Erase = Erase ServerId Discard
    deriving (Eq, Show)

data ServerInstall = ServerInstall
    { installServer :: ServerRef
    , installWhat :: OsInstall
    , installErase :: Maybe Erase
    -- ^ 'Nothing' only looks, and fails unless it is installed already
    , installRecordFile :: FilePath
    -- ^ see "Salmon.Builtin.Nodes.Scaleway.Guard". Its directory must exist
    , installPace :: Pace
    }

data Billing = Hourly | Monthly
    deriving (Eq, Show)

billingText :: Billing -> Text
billingText b = case b of
    Hourly -> "hourly"
    Monthly -> "monthly"

data ServerOrder = ServerOrder
    { orderKey :: Text
    -- ^ names this order in the Project, for ever: the mark is made of it
    , orderProject :: Project
    , orderZone :: Zone
    , orderOffer :: Text
    -- ^ the offer's name
    , orderBilling :: Billing
    , orderServerName :: Text
    , orderFirstInstall :: Maybe OsInstall
    -- ^ part of the order itself, on a machine nobody had before, so there
    -- is nothing to erase. Changed later, it installs nothing
    , orderRecordFile :: FilePath
    -- ^ see "Salmon.Builtin.Nodes.Scaleway.Guard". Its directory must exist
    , orderPace :: Pace
    }

data Report
    = -- | the offer, the billing period and Scaleway's price for it
      OrderingAt Text Text Text
    | HasServer Text
    | -- | a server and what Scaleway says it is doing
      Waiting Text Text
    | Installing Text Text
    | -- | what differs from the declaration and is not acted upon
      LeftAlone Text [Text]
    | DeletedServer Text
    deriving (Eq, Show)

-------------------------------------------------------------------------------
-- What Scaleway says

data Server = Server
    { srvId :: Text
    , srvName :: Text
    , srvProject :: Text
    , srvStatus :: Text
    , srvOffer :: Text
    , srvOfferName :: Text
    , srvTags :: [Text]
    , srvInstall :: Maybe Installed
    , srvAddresses :: [(Text, Text)]
    -- ^ version and address
    , srvRescue :: Bool
    , srvPings :: Bool
    , srvProtected :: Bool
    , srvCommitted :: Bool
    , srvLeaving :: Bool
    -- ^ its deletion is scheduled
    , srvUserData :: Maybe ByteString
    }
    deriving (Eq)

-- | Without its cloud-init document.
instance Show Server where
    show s = "server " <> Text.unpack (s.srvId <> " (" <> s.srvStatus <> ")")

data Installed = Installed
    { insOs :: Text
    , insHostname :: Text
    , insSshKeys :: [Text]
    , insStatus :: Text
    }
    deriving (Eq, Show)

{- | Reads what decides something strictly: a server whose tags or whose
install cannot be read is no server without tags, or without a system.
-}
parseServer :: Value -> Aeson.Parser Server
parseServer = Aeson.withObject "server" $ \o -> do
    installed <- o .: "install"
    ips <- o .:? "ips"
    boot <- o .: "boot_type"
    ping <- o .: "ping_status"
    commitment <- o .:? "commitment" :: Aeson.Parser (Maybe Value)
    protected <- o .:? "protected"
    leaving <- o .:? "scheduled_deletion"
    given <- o .:? "user_data"
    Server
        <$> o .: "id"
        <*> o .: "name"
        <*> o .: "project_id"
        <*> o .: "status"
        <*> o .: "offer_id"
        <*> o .: "offer_name"
        <*> o .: "tags"
        <*> traverse install installed
        <*> traverse address (fromMaybe [] ips)
        <*> pure (boot == ("rescue" :: Text))
        <*> pure (ping == ("ping_status_up" :: Text))
        <*> pure (fromMaybe False protected)
        <*> pure (isJust commitment)
        <*> pure (fromMaybe False leaving)
        <*> traverse bytes given
  where
    install = Aeson.withObject "install" $ \o -> Installed <$> o .: "os_id" <*> o .: "hostname" <*> o .: "ssh_key_ids" <*> o .: "status"
    address = Aeson.withObject "ip" $ \o -> (,) <$> o .: "version" <*> o .: "address"
    bytes t = either (const (fail "not base64")) pure (Base64.decode (Text.encodeUtf8 t))

-- | What a server's status means for salmon.
data Phase
    = Settled
    | -- | on its way to something else, or a status this salmon does not know
      Moving
    | -- | it stays like that until somebody does something
      Stuck
    deriving (Eq, Show)

phase :: Server -> Phase
phase s
    | s.srvLeaving = Stuck
    | s.srvStatus == "ready" = Settled
    | s.srvStatus `elem` ["stopped", "error", "locked", "out_of_stock", "deleting"] = Stuck
    | otherwise = Moving

path :: Zone -> [Text] -> [Text]
path z rest = ["baremetal", "v1", "zones", z.zoneName] <> rest

readServer :: Api -> Zone -> Text -> IO (Answer Server)
readServer api z i = sameServer i . parsed "a server" parseServer <$> api.apiSend (call GET (path z ["servers", i]))

-- | An answer about another server is no answer.
sameServer :: Text -> Answer Server -> Answer Server
sameServer i a = case a of
    Answered s | s.srvId /= i -> Unclear "the answer is about another server"
    _ -> a

readRef :: Api -> ServerRef -> IO (Answer Server)
readRef api r = do
    got <- readServer api r.refZone r.refServer.serverIdText
    pure $ case got of
        Answered s | s.srvProject /= r.refProject.projectId -> Refused "the server is in another Project"
        _ -> got

-- | Looks until it is over, or for as long as the pace says.
awaiting :: Reporter Report -> Pace -> Text -> IO (Answer Server) -> (Server -> IO (Either Text a)) -> IO a
awaiting r pace i look decide = go pace.paceAttempts
  where
    go n = do
        got <- look
        case got of
            Answered s ->
                decide s >>= \d -> case d of
                    Right a -> pure a
                    Left doing -> do
                        runReporter r (Waiting i doing)
                        again n (i <> " is still busy (" <> doing <> "); the next pass goes on waiting")
            Unclear _ -> again n (whyNot got)
            NotSent _ -> again n (whyNot got)
            _ -> refuse (i <> ": " <> whyNot got)
    again n why
        | n <= 1 = refuse why
        | otherwise = pace.paceSleep pace.paceDelay >> go (n - 1 :: Int)

refProblems :: ServerRef -> [Text]
refProblems r =
    catMaybes
        [ idProblem "the Project" r.refProject.projectId
        , zoneProblem r.refZone
        , idProblem "the server" r.refServer.serverIdText
        ]

-- | Fails a node whose declaration could not be sent as it is.
unlessProblems :: [Text] -> IO a -> IO a
unlessProblems problems act = if null problems then act else refuse (Text.intercalate "; " problems)

-------------------------------------------------------------------------------

{- | A server that is there, however it came to be. @up@ waits for it to be
ready and changes nothing; @down@ does nothing.

@check@: ready is 'Success'; being delivered, installed, started, stopped or
migrated is 'Unknown', and so is no clear answer.
-}
server :: Reporter Report -> Api -> Pace -> ServerRef -> Op
server r api pace ref' =
    op "scaleway-server" nodeps $ \actions ->
        actions
            { help = "an Elastic Metal server that is there"
            , notes = refNotes api ref'
            , ref = mkRef "scaleway-server" i
            , check = if null problems then judged <$> readRef api ref' else pure (Failure (Text.intercalate "; " problems))
            , up = unlessProblems problems . awaiting r pace i (readRef api ref') $ \s -> case usable s of
                Success -> pure (Right ())
                Failure why -> refuse why
                _ -> pure (Left (doingNow s))
            }
  where
    i = ref'.refServer.serverIdText
    problems = refProblems ref'
    judged got = case got of
        Answered s -> usable s
        Missing -> Failure (i <> " is not there")
        Refused _ -> Failure (whyNot got)
        _ -> Unknown

refNotes :: Api -> ServerRef -> [Text]
refNotes api r =
    [ "server: " <> r.refServer.serverIdText <> " in " <> r.refZone.zoneName
    , "Project: " <> r.refProject.projectId
    , "API key read from " <> Text.pack api.apiCredential
    ]

doingNow :: Server -> Text
doingNow s = case s.srvInstall of
    Just x | s.srvStatus == "ready" -> "install: " <> x.insStatus
    _ -> s.srvStatus

usable :: Server -> CheckResult
usable s = case phase s of
    Moving -> Unknown
    Stuck
        | s.srvLeaving -> Failure (s.srvId <> " is to be deleted")
        | otherwise -> Failure (s.srvId <> " is " <> s.srvStatus)
    Settled
        | s.srvRescue -> Failure (s.srvId <> " is in rescue mode")
        | Just x <- s.srvInstall, x.insStatus == "error" -> Failure ("the last install on " <> s.srvId <> " failed")
        | Just x <- s.srvInstall, x.insStatus /= "completed" -> Unknown
        | otherwise -> Success

{- | Where to reach it, its first IPv4 address before any IPv6 one, for
'Salmon.Builtin.Nodes.Deferred.deferredRead'. 'Nothing' if it is gone or has
none yet; throws when Scaleway does not say.
-}
serverAddress :: Api -> ServerRef -> IO (Maybe Text)
serverAddress api r = unlessProblems (refProblems r) $ do
    got <- readRef api r
    case got of
        Answered s -> pure (addressOf s)
        Missing -> pure Nothing
        _ -> refuse (whyNot got)

addressOf :: Server -> Maybe Text
addressOf s = listToMaybe ([a | ("IPv4", a) <- s.srvAddresses] <> map snd s.srvAddresses)

-------------------------------------------------------------------------------

data Verdict
    = -- | installed as declared, but for these things
      InPlace [Text]
    | Underway Text
    | -- | to be installed, with the permission to erase
      MayInstall
    | Forbidden Text
    deriving (Eq, Show)

-- | What the record of an install is for.
installRecord :: ServerInstall -> Record
installRecord d = Record (installing d.installWhat.installOs.osId d.installServer.refServer.serverIdText) Nothing

installing :: Text -> Text -> Text
installing os on = "installing " <> os <> " on " <> on

{- | What to do about a server, given the record and the document to compare
with (or why it cannot be read). Installs only on a ready server, with an
'Erase' for it that describes what is on it, and once.
-}
judgeInstall :: ServerInstall -> Either Text (Maybe Record) -> Maybe (Either Text ByteString) -> Server -> Verdict
judgeInstall d record doc s = case (phase s, s.srvInstall) of
    (Stuck, _) -> Forbidden (s.srvId <> " is " <> (if s.srvLeaving then "to be deleted" else s.srvStatus))
    (Moving, _) -> Underway s.srvStatus
    (Settled, Just x)
        | x.insStatus `elem` ["to_install", "installing"] -> Underway ("install: " <> x.insStatus)
        | x.insStatus `notElem` ["completed", "error"] -> Underway "install: in a state this salmon does not know"
        | x.insStatus == "completed" && x.insOs == wanted -> InPlace (installDifferences d.installWhat doc s x)
        | otherwise -> permitted (ListedOs (Os x.insOs)) ("the operating system " <> x.insOs <> (if x.insStatus == "error" then ", whose install failed" else ""))
    (Settled, Nothing)
        | s.srvPings || s.srvRescue -> permitted UnlistedOs "something that answers and that Scaleway does not list"
        | otherwise -> permitted NoListedOs "no operating system that Scaleway lists, which does not say that there is none"
  where
    wanted = d.installWhat.installOs.osId
    permitted there what = case d.installErase of
        Nothing -> Forbidden (s.srvId <> " has " <> what <> ". Installing erases it, and nothing in the declaration allows that")
        Just (Erase (ServerId i) discards)
            | i /= s.srvId -> Forbidden ("the permission to erase is for the server " <> i <> ", not for " <> s.srvId)
            | discards /= there -> Forbidden (s.srvId <> " has " <> what <> ", which is not what the declaration allows to erase")
            | otherwise -> case record of
                Left why -> Forbidden why
                Right (Just r)
                    | r.recordFor == (installRecord d).recordFor -> Forbidden ("this install was sent once already, or was about to be. Look at the server in Scaleway's console; to erase it again, remove " <> Text.pack d.installRecordFile)
                    -- one that is on the server by now has been answered
                    | Nothing <- r.recordId
                    , Just r.recordFor /= fmap (\x -> installing x.insOs s.srvId) s.srvInstall ->
                        Forbidden (Text.pack d.installRecordFile <> " says that nobody knows what came of " <> r.recordFor)
                _ -> MayInstall

installDifferences :: OsInstall -> Maybe (Either Text ByteString) -> Server -> Installed -> [Text]
installDifferences w doc s x =
    ["the hostname given at install was " <> x.insHostname | x.insHostname /= w.installHostname]
        <> ["the ssh keys given at install were others" | sort x.insSshKeys /= sort w.installSshKeys]
        <> case doc of
            Nothing -> []
            Just (Left why) -> [why]
            Just (Right bytes) -> ["the cloud-init document is not the one Scaleway holds; it is not sent again, and would change nothing on a machine that is installed" | s.srvUserData /= Just bytes]

osProblems :: OsInstall -> [Text]
osProblems w =
    catMaybes (idProblem "the operating system" w.installOs.osId : map (idProblem "an ssh key") w.installSshKeys)
        <> ["no ssh key: nobody could log in" | null w.installSshKeys]
        <> ["the hostname is empty" | Text.null w.installHostname]

osNotes :: OsInstall -> [Text]
osNotes w =
    [ "operating system: " <> w.installOs.osId <> ", hostname " <> w.installHostname
    , "ssh keys: " <> Text.intercalate ", " w.installSshKeys
    ]
        <> ["login: " <> u | Just u <- [w.installUser]]
        <> maybe [] (pure . CloudInit.describe) w.installCloudInit

{- | An operating system on a server that is there.

__Installing erases the server's disks.__ It happens once, on a ready server,
if 'installErase' names this server and what is on it. Everything else is
refused, or left alone and reported. @down@ does nothing.
-}
installedServer :: Reporter Report -> Api -> ServerInstall -> Op
installedServer r api d =
    op "scaleway-server-install" nodeps $ \actions ->
        actions
            { help = "an operating system on an Elastic Metal server"
            , notes =
                refNotes api d.installServer
                    <> osNotes d.installWhat
                    <> [ maybe "erases nothing: fails unless the system is there" erases d.installErase
                       , "record: " <> Text.pack d.installRecordFile
                       ]
            , ref = mkRef "scaleway-server-install" i
            , check = if null problems then look >>= verdict else pure (Failure (Text.intercalate "; " problems))
            , up = unlessProblems problems install
            }
  where
    i = d.installServer.refServer.serverIdText
    w = d.installWhat
    problems = refProblems d.installServer <> osProblems w
    records = recordFile d.installRecordFile
    erases (Erase (ServerId on) what) =
        "ERASES the disks of " <> on <> ", once, if it has " <> case what of
            ListedOs o -> "the operating system " <> o.osId
            NoListedOs -> "no operating system that Scaleway lists"
            UnlistedOs -> "something running that Scaleway does not list"

    look = readRef api d.installServer
    judged s = do
        record <- records.recordRead
        doc <- traverse CloudInit.document w.installCloudInit
        pure (judgeInstall d record doc s)

    verdict got = case got of
        Answered s ->
            judged s >>= \v -> case v of
                InPlace differences -> do
                    unless (null differences) $ runReporter r (LeftAlone i differences)
                    pure Success
                Underway _ -> pure Unknown
                MayInstall -> pure (Failure "not installed")
                Forbidden why -> pure (Failure why)
        Missing -> pure (Failure (i <> " is not there"))
        Refused _ -> pure (Failure (whyNot got))
        _ -> pure Unknown

    -- 'Nothing' once it is as declared, the server if it is to be installed
    settled = awaiting r d.installPace i look $ \s ->
        judged s >>= \v -> case v of
            InPlace differences -> do
                unless (null differences) $ runReporter r (LeftAlone i differences)
                pure (Right Nothing)
            Underway doing -> pure (Left doing)
            MayInstall -> pure (Right (Just s))
            Forbidden why -> refuse why

    install = do
        todo <- settled
        forM_ todo $ \s -> do
            offer <- clearly "the server's offer" =<< readOffer api d.installServer.refZone s.srvOffer
            doc <- prepareInstall api d.installServer.refProject d.installServer.refZone offer w
            when (isJust s.srvUserData && doc == Nothing) $
                refuse (i <> " has a cloud-init document that the declaration does not know of, and that the install would run")
            mask $ \restore -> do
                claim
                (`onException` unclaim) . restore $ do
                    forM_ doc $ \bytes -> do
                        patched <- sameServer i . parsed "a server" parseServer <$> api.apiSend (withholding bytes (call PATCH (path d.installServer.refZone ["servers", i]))){callBody = Just (Aeson.object ["user_data" .= base64 bytes])}
                        now <- clearly "handing over the cloud-init document" patched
                        when (now.srvUserData /= Just bytes) $ refuse "Scaleway does not show the cloud-init document it was given"
                    -- the last look before it is erased
                    fresh <- clearly i =<< look
                    let same = judgeInstall d (Right Nothing) Nothing fresh
                    when (same /= MayInstall) $ refuse (i <> " changed in the meantime: nothing was installed")
                runReporter r (Installing i w.installOs.osId)
                answer <- restore (sameServer i . parsed "a server" parseServer <$> api.apiSend (call POST (path d.installServer.refZone ["servers", i, "install"])){callBody = Just (osBody w)})
                case answer of
                    Answered _ -> records.recordSettle (installRecord d){recordId = Just i}
                    Unclear _ -> refuse ("the install may have started: " <> whyNot answer <> ". The next pass looks, and sends nothing")
                    _ -> unclaim >> refuse ("nothing was installed: " <> whyNot answer)
            after <- settled
            when (isJust after) $ refuse (i <> " does not show the install it was asked for")

    -- a record of an install before this one has served
    claim = do
        before <- either refuse pure =<< records.recordRead
        case before of
            Nothing -> records.recordClaim (installRecord d)
            Just _ -> records.recordSettle (installRecord d)
    unclaim = records.recordClear

clearly :: Text -> Answer a -> IO a
clearly what a = case a of
    Answered x -> pure x
    _ -> refuse (what <> ": " <> whyNot a)

base64 :: ByteString -> Text
base64 = Text.decodeLatin1 . Base64.encode

-- | A refusal that quotes a line of the document is not shown.
withholding :: ByteString -> Call -> Call
withholding bytes c = c{callWithheld = base64 bytes : filter ((>= 6) . Text.length) (map Text.strip (Text.lines (Text.decodeUtf8With Text.lenientDecode bytes)))}

osBody :: OsInstall -> Value
osBody w =
    Aeson.object $
        [ "os_id" .= w.installOs.osId
        , "hostname" .= w.installHostname
        , "ssh_key_ids" .= w.installSshKeys
        ]
            <> ["user" .= u | Just u <- [w.installUser]]

{- | Everything that can be found wrong with an install before it is sent: the
image exists, is allowed, fits the offer, needs neither a password nor a paid
licence, and knows cloud-init if there is a document; every key is there and
enabled. The document's bytes.
-}
prepareInstall :: Api -> Project -> Zone -> Offer -> OsInstall -> IO (Maybe ByteString)
prepareInstall api project z offer w = do
    os <- clearly "the operating system" . parsed "an operating system" parseImage =<< api.apiSend (call GET (path z ["os", w.installOs.osId]))
    let wrong =
            ["is not to be had" | not os.imgAvailable]
                <> ["does not run on " <> offer.offName | w.installOs.osId `elem` offer.offNot]
                <> ["needs a licence, which is billed apart" | os.imgLicence]
                <> ["needs a password, and salmon sends none" | os.imgPassword]
                <> ["does not let one choose the user" | isJust w.installUser && not os.imgUser]
                <> ["does not know cloud-init" | isJust w.installCloudInit && not os.imgCloudInit]
    unless (null wrong) $ refuse ("the operating system " <> w.installOs.osId <> " " <> Text.intercalate ", " wrong)
    -- Scaleway would refuse the order with a 503, which could mean anything
    when (isJust w.installCloudInit && not offer.offCloudInit) $
        refuse (offer.offName <> " takes no cloud-init document in " <> z.zoneName <> " (Scaleway does not tag the offer cloud-init)")
    forM_ w.installSshKeys $ \k -> do
        (there, disabled) <- clearly ("the ssh key " <> k) . parsed "an ssh key" parseKey =<< api.apiSend (call GET ["iam", "v1alpha1", "ssh-keys", k])
        when (there /= project.projectId) $ refuse ("the ssh key " <> k <> " is in another Project")
        when disabled $ refuse ("the ssh key " <> k <> " is disabled")
    traverse (\c -> either refuse pure =<< CloudInit.document c) w.installCloudInit
  where
    parseKey = Aeson.withObject "key" $ \o -> (,) <$> o .: "project_id" <*> (fromMaybe False <$> o .:? "disabled") :: Aeson.Parser (Text, Bool)

data Image = Image
    { imgAvailable :: Bool
    , imgLicence :: Bool
    , imgPassword :: Bool
    , imgUser :: Bool
    , imgCloudInit :: Bool
    }

parseImage :: Value -> Aeson.Parser Image
parseImage = Aeson.withObject "os" $ \o -> do
    enabled <- o .: "enabled"
    allowed <- o .: "allowed"
    passwords <- mapM (needs o) ["password", "service_password"]
    user <- maybe (pure False) (Aeson.withObject "user" (.: "editable")) =<< o .:? "user"
    Image (enabled && allowed) <$> o .: "license_required" <*> pure (or passwords) <*> pure user <*> (fromMaybe False <$> o .:? "cloud_init_supported")
  where
    needs o k = maybe (pure False) (Aeson.withObject "field" (.: "required")) =<< o .:? Key.fromText k

-------------------------------------------------------------------------------

data Offer = Offer
    { offId :: Text
    , offName :: Text
    , offPeriod :: Text
    , offAvailable :: Bool
    , offNot :: [Text]
    , offCloudInit :: Bool
    -- ^ whether it takes a cloud-init document. A tag of the offer says so,
    -- not a field; the same offer has it in one zone and not in another
    , offPrice :: Text
    }

parseOffer :: Value -> Aeson.Parser Offer
parseOffer = Aeson.withObject "offer" $ \o -> do
    period <- o .: "subscription_period"
    stock <- o .: "stock"
    enabled <- o .: "enable"
    price <- o .:? (if period == ("hourly" :: Text) then "price_per_hour" else "price_per_month")
    fee <- o .:? "fee"
    tags <- fromMaybe [] <$> o .:? "tags"
    shown <- maybe (pure "a price Scaleway does not say") money price
    once <- maybe (pure "") money fee
    Offer
        <$> o .: "id"
        <*> o .: "name"
        <*> pure period
        <*> pure (enabled && stock /= ("empty" :: Text))
        <*> o .: "incompatible_os_ids"
        <*> pure (("cloud-init" :: Text) `elem` tags)
        <*> pure (shown <> (if Text.null once || "0 " `Text.isPrefixOf` once then "" else ", and once " <> once))
  where
    money = Aeson.withObject "money" $ \m -> do
        units <- m .: "units" :: Aeson.Parser Integer
        nanos <- m .: "nanos" :: Aeson.Parser Integer
        currency <- m .: "currency_code"
        let decimals = Text.dropWhileEnd (== '0') (Text.justifyRight 9 '0' (Text.pack (show (abs nanos))))
        pure (Text.pack (show units) <> (if Text.null decimals then "" else "." <> decimals) <> " " <> currency)

readOffer :: Api -> Zone -> Text -> IO (Answer Offer)
readOffer api z i = parsed "an offer" parseOffer <$> api.apiSend (call GET (path z ["offers", i]))

-- | The servers of a Project in a zone, for the guards.
serverGoods :: Api -> Project -> Zone -> Goods Server
serverGoods api project z =
    Goods
        { goodsWhat = "server"
        , goodsWhere = z.zoneName <> " of " <> project.projectId
        , goodsId = (.srvId)
        , goodsName = (.srvName)
        , goodsTags = (.srvTags)
        , goodsList = fmap (filter inProject) <$> listAll api (call GET (path z ["servers"])){callQuery = [("project_id", project.projectId)]} "servers" parseServer (.srvId)
        , goodsRead = readServer api z
        , goodsDelete = \i -> fmap (const ()) <$> api.apiSend (call DELETE (path z ["servers", i]))
        , goodsHeld = held
        , goodsGoing = \s -> s.srvStatus == "deleting"
        }
  where
    -- filtered by Scaleway already; not taken on trust
    inProject :: Server -> Bool
    inProject s = s.srvProject == project.projectId
    held :: Server -> Maybe Text
    held s
        | not (inProject s) = Just "it is in another Project"
        | s.srvProtected = Just "it is protected (somebody set that at Scaleway)"
        | s.srvCommitted = Just "somebody subscribed it to a commitment, which this salmon knows nothing about"
        | s.srvLeaving = Just "its deletion is scheduled at Scaleway"
        | otherwise = Nothing

-- | What is ordered. Never with a commitment period.
serverOrder :: Reporter Report -> Api -> ServerOrder -> Order Server
serverOrder r api d =
    Order
        { orderMark = markFor d.orderKey
        , orderNamed = d.orderServerName
        , orderRecords = recordFile d.orderRecordFile
        , orderPrepare = do
            offers <- listAll api (call GET (path d.orderZone ["offers"])){callQuery = [("subscription_period", period)]} "offers" parseOffer (.offId)
            case offers of
                Answered os -> case filter (\o -> o.offName == d.orderOffer && o.offPeriod == period) os of
                    [o]
                        | not o.offAvailable -> pure (Left (d.orderOffer <> " is out of stock in " <> d.orderZone.zoneName))
                        | otherwise -> do
                            doc <- maybe (pure Nothing) (prepareInstall api d.orderProject d.orderZone o) d.orderFirstInstall
                            pure . Right $ do
                                runReporter r (OrderingAt d.orderOffer period o.offPrice)
                                parsed "a server" parseServer <$> api.apiSend (maybe id withholding doc (call POST (path d.orderZone ["servers"]))){callBody = Just (body o doc)}
                    [] -> pure (Left ("Scaleway has no " <> period <> " offer named " <> d.orderOffer <> " in " <> d.orderZone.zoneName))
                    _ -> pure (Left ("Scaleway has several " <> period <> " offers named " <> d.orderOffer))
                _ -> pure (Left (whyNot offers))
        }
  where
    period = billingText d.orderBilling
    body :: Offer -> Maybe ByteString -> Value
    body o doc =
        Aeson.object $
            [ "offer_id" .= o.offId
            , "project_id" .= d.orderProject.projectId
            , "name" .= d.orderServerName
            , "description" .= ("ordered by salmon" :: Text)
            , "tags" .= [(markFor d.orderKey).markText]
            , "option_ids" .= ([] :: [Text])
            , "protected" .= False
            ]
                <> ["install" .= osBody w | Just w <- [d.orderFirstInstall]]
                <> ["user_data" .= base64 bytes | Just bytes <- [doc]]

{- | A server that this declaration rents.

__@up@ orders it, which is billed__, once
("Salmon.Builtin.Nodes.Scaleway.Guard"), and waits for its delivery and its
first install. __@down@ deletes it, and its disks are wiped.__

A server that carries the mark and is of another offer fails the node; one
that is billed otherwise, or was installed otherwise, is reported and left as
it is.
-}
orderedServer :: Reporter Report -> Api -> ServerOrder -> Op
orderedServer r api d =
    op "scaleway-ordered-server" nodeps $ \actions ->
        actions
            { help = "an Elastic Metal server, rented by this declaration"
            , notes =
                [ "order: " <> d.orderKey <> ", marked " <> (markFor d.orderKey).markText
                , "server: " <> d.orderServerName <> ", " <> d.orderOffer <> " in " <> d.orderZone.zoneName
                , "Project: " <> d.orderProject.projectId
                , "API key read from " <> Text.pack api.apiCredential
                , "record: " <> Text.pack d.orderRecordFile <> ", to be kept"
                , billed
                , "down DELETES the server; its disks are wiped"
                ]
                    <> maybe [] osNotes d.orderFirstInstall
            , ref = mkRef "scaleway-ordered-server" (Text.intercalate "/" [d.orderProject.projectId, d.orderZone.zoneName, d.orderKey])
            , check = if null problems then standing goods order >>= judged else pure (Failure (Text.intercalate "; " problems))
            , up = unlessProblems problems $ do
                s <- ensureOrdered goods order
                runReporter r (HasServer s.srvId)
                awaiting r d.orderPace s.srvId (goods.goodsRead s.srvId) $ \now -> do
                    v <- delivered now
                    case v of
                        Success -> pure (Right ())
                        Failure why -> refuse why
                        _ -> pure (Left (doingNow now))
            , down = unlessProblems problems $ do
                deleted <- ensureDeleted d.orderPace goods order
                when deleted $ runReporter r (DeletedServer d.orderServerName)
            }
  where
    goods = serverGoods api d.orderProject d.orderZone
    order = serverOrder r api d
    problems = orderProblems d
    billed = case d.orderBilling of
        Hourly -> "up ORDERS it: billed by the hour from the order until it is deleted, stopped or not"
        Monthly -> "up ORDERS it: billed by the month, with a one-time fee of about one month at the order; deleting it gives no fee back"

    judged got = case got of
        Answered (Ordered s) -> delivered s
        Answered NotOrdered -> pure (Failure "not ordered")
        Answered (Doubtful why) -> pure (Failure why)
        Refused _ -> pure (Failure (whyNot got))
        _ -> pure Unknown

    delivered :: Server -> IO CheckResult
    delivered s
        | s.srvOfferName /= d.orderOffer = pure (Failure (s.srvId <> " is a " <> s.srvOfferName <> ", not a " <> d.orderOffer <> ": no other one is ordered"))
        -- a stopped server is rented all the same
        | s.srvStatus == "stopped" = differences s
        | otherwise = case usable s of
            Success -> differences s
            other -> pure other

    differences :: Server -> IO CheckResult
    differences s = do
        offer <- readOffer api d.orderZone s.srvOffer
        installed <- case (d.orderFirstInstall, s.srvInstall) of
            (Nothing, _) -> pure []
            (Just _, Nothing) -> pure ["no operating system came with the order"]
            (Just w, Just x) -> do
                doc <- traverse CloudInit.document w.installCloudInit
                pure (["the operating system is " <> x.insOs | x.insOs /= w.installOs.osId] <> installDifferences w doc s x)
        let all' = ["billed " <> o.offPeriod | Answered o <- [offer], o.offPeriod /= billingText d.orderBilling] <> installed
        unless (null all') $ runReporter r (LeftAlone s.srvId all')
        pure Success

orderProblems :: ServerOrder -> [Text]
orderProblems d =
    catMaybes [markProblem d.orderKey, idProblem "the Project" d.orderProject.projectId, zoneProblem d.orderZone]
        <> ["the server has no name" | Text.null d.orderServerName]
        <> maybe [] osProblems d.orderFirstInstall

-- | 'serverAddress' for a server known by its order.
orderedServerAddress :: Api -> ServerOrder -> IO (Maybe Text)
orderedServerAddress api d = unlessProblems (orderProblems d) $ do
    got <- standing (serverGoods api d.orderProject d.orderZone) (serverOrder silent api d)
    case got of
        Answered (Ordered s) -> pure (addressOf s)
        Answered NotOrdered -> pure Nothing
        Answered (Doubtful why) -> refuse why
        _ -> refuse (whyNot got)
