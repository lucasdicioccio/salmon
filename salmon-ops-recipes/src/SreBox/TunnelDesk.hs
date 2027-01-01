{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

{- | An agents-exe session shows the app it wrote, from a laptop where
@salmon-publish@ works ("SreBox.Experiments"); the binary is @salmon-desk@,
the design @specs\/tunnel-desk.md@.

> visitor -> server -> tunnel -> gateway -> helper -> the app in the session's container

One process shows one page, for as long as it runs: 'openPage', 'watchPage',
'closePage'. agents-exe starts it on the laptop, outside the container, as a
service tool of the session, and says in @AGENT_SESSION_ID@ which session
that is. Nothing is given to the container, and there is no server of the
desk's to be up or down.

* __Whose page.__ agents-exe says which container is the session's, and
  podman that it carries that session's label. Nothing the model writes names
  a session or a page. A helper agent that shares its caller's container is
  the caller's session: one container, one page, one address.
* __One address__ per session and name ('addressName'): a keyed fingerprint,
  so that no other session ever gets it. It is not a protection: who is signed
  in can list the pages.
* __An end, always.__ The process ends the page when the time is over, the
  container is gone or it is asked to. It holds a lock that the kernel drops
  with it, however it ends, and 'sweep' removes what nobody holds.

An app shown from a laptop can reach the laptop's network, as its container
can, and so show it to whoever is signed in.
-}
module SreBox.TunnelDesk (
    -- * Settings
    Desk (..),
    deskFromFile,
    deskProblems,

    -- * The tool
    describeTool,
    Request (..),
    readRequest,

    -- * Pure parts
    addressName,
    admit,
    Sandbox (..),
    sandboxFromAnswer,
    Box (..),
    boxesFromInspect,
    boxOf,
    Ending (..),
    Looked (..),
    ending,
    endingText,

    -- * The life of a page
    Page (..),
    openPage,
    watchPage,
    closePage,

    -- * The operator's
    sweep,
    Shown (..),
    shown,
    removePage,
    sessionPages,
    pageLock,
    addressKeyPath,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, readMVar)
import Control.Exception (IOException, SomeException, displayException, fromException, try)
import Control.Monad (forM, unless, void)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (FromJSON (..), ToJSON (..), Value, (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bits ((.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Char as Char
import Data.Functor.Identity (Identity, runIdentity)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (find)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import qualified Data.Text.Read as Text
import Data.Time (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import GHC.Generics (Generic)
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.Internal as HTTP (makeConnection)
import Network.HTTP.Types (statusCode)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as Socket
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory, removeFile)
import System.FilePath (isAbsolute, (</>))
import System.IO (Handle, IOMode (ReadMode), hClose, withBinaryFile)
import System.IO.Error (ioeGetErrorString, isUserError)
import System.Posix.Files (setFileMode)
import System.Process (proc)
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Timeout (timeout)

import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import Salmon.Reporter (Reporter, ReporterM (..), silent)

import SreBox.Experiments
import SreBox.Experiments.Names (Access (..), experimentNameProblems)

-------------------------------------------------------------------------------
-- settings

{- | The operator's file. It can lower what was decided for everybody (two
pages on a machine, 4 hours, 24 at most), and not raise it. One page per
session is not a setting, nor is the sign-in.
-}
data Desk
    = Desk
    { desk_agents_socket :: FilePath
    -- ^ where @agents-exe serve --socket@ listens
    , desk_laptop_file :: FilePath
    -- ^ @salmon-publish@'s
    , desk_pages :: Int
    , desk_hours :: Double
    -- ^ for a request that says nothing
    , desk_most_hours :: Double
    }
    deriving (Eq, Show, Generic)

deskOptions :: Aeson.Options
deskOptions = Aeson.defaultOptions{Aeson.fieldLabelModifier = drop 5, Aeson.rejectUnknownFields = True}

instance FromJSON Desk where parseJSON = Aeson.genericParseJSON deskOptions
instance ToJSON Desk where toJSON = Aeson.genericToJSON deskOptions

-- | The settings from their file, given the user's home. Only
-- @agents_socket@ has to be there.
deskFromFile :: FilePath -> LByteString.ByteString -> Either String Desk
deskFromFile home bytes = do
    o <- Aeson.eitherDecode bytes
    d <- case Aeson.fromJSON (Aeson.Object (o <> defaults)) of
        Aeson.Success d -> Right d
        Aeson.Error e -> Left e
    case deskProblems d of
        [] -> Right d
        ps -> Left (Text.unpack (Text.intercalate "; " ps))
  where
    defaults =
        KeyMap.fromList
            [ "laptop_file" .= (home </> ".config/salmon-publish/laptop.json")
            , "pages" .= (2 :: Int)
            , "hours" .= (4 :: Double)
            , "most_hours" .= (24 :: Double)
            ]

deskProblems :: Desk -> [Text]
deskProblems d =
    ["the path " <> tshow p <> " is not absolute" | p <- [d.desk_agents_socket, d.desk_laptop_file], not (isAbsolute p)]
        <> ["pages is 1 or 2, not " <> tshow d.desk_pages | d.desk_pages < 1 || d.desk_pages > 2]
        <> ["most_hours is more than 0 and at most 24, not " <> tshow d.desk_most_hours | not (d.desk_most_hours > 0 && d.desk_most_hours <= 24)]
        <> ["hours is more than 0 and at most most_hours, not " <> tshow d.desk_hours | not (d.desk_hours > 0 && d.desk_hours <= d.desk_most_hours)]

-------------------------------------------------------------------------------
-- the tool

{- | What agents-exe asks a tool for (@describe@, its protocol 2): a service,
ready with the line that has the address. That line does not come back with
the call, so the description sends the model to @processes@ for it. It is
mailed at once too (@digest@), which reaches a model that goes on working.
-}
describeTool :: Desk -> Value
describeTool d =
    Aeson.object
        [ "protocol" .= (2 :: Int)
        , "slug" .= ("show" :: Text)
        , "description"
            .= Text.unwords
                [ "Shows the web app that listens on a port of your container to the people you talk to, at an https address behind their sign-in."
                , "First start the app in the background, in a way that it goes on running after your command ends."
                , "This answers with a process handle and not with the address: to read the address, call the tool `processes` with {\"command\": \"tail\", \"process\": HANDLE} right after."
                , "Then tell the person the address and until when it is open."
                , "Changes to the app show at the same address; no need to call this again for them."
                , "You can show one page at a time: to change the port or the name, end the page first, with `processes` and {\"command\": \"stop\", \"process\": HANDLE}."
                , "The page ends by itself when its time is over; called again with the same name, this gives the same address."
                ]
        , "args"
            .= [ argument "port" "the port the app listens on in your container, HTTP, for example 8000" "single"
               , argument "name" "a short name for the address: lowercase letters, digits and inner dashes" "single"
               , argument "hours" ("for how many hours, for example 0.5; " <> number d.desk_hours <> " if left out, " <> number d.desk_most_hours <> " at most") "optional"
               ]
        , "process"
            .= Aeson.object
                [ "mode" .= ("service" :: Text)
                , "output" .= Aeson.object ["framing" .= ("jsonl" :: Text), "event" .= Aeson.object ["type" .= ("object" :: Text)]]
                , "ready" .= Aeson.object ["kind" .= ("line" :: Text), "match" .= ("https://" :: Text)]
                , "digest" .= Aeson.object ["per" .= ("events" :: Text), "n" .= (1 :: Int)]
                ]
        , "runtime"
            .= Aeson.object
                [ "timeout" .= Aeson.object ["start" .= (90 :: Int), "stop" .= (20 :: Int)]
                , "on_exit" .= ("report" :: Text)
                , "cancel" .= ("SIGTERM" :: Text)
                ]
        ]
  where
    argument :: Text -> Text -> Text -> Value
    argument name what arity =
        Aeson.object ["name" .= name, "description" .= what, "type" .= ("string" :: Text), "backing_type" .= ("string" :: Text), "arity" .= arity, "mode" .= ("dashdashspace" :: Text)]

number :: Double -> Text
number x = if x == fromIntegral (round x :: Int) then tshow (round x :: Int) else tshow x

data Request
    = Request
    { request_port :: Int
    , request_name :: Text
    , request_seconds :: Int
    }
    deriving (Eq, Show)

-- | The model's words: port, name, hours. Every problem is a sentence for it.
readRequest :: Desk -> Laptop -> Text -> Text -> Maybe Text -> Either Text Request
readRequest d l port name hours =
    case (portOf port, experimentNameProblems l.laptop_name (name <> "-" <> Text.replicate 8 "a"), secondsOf (maybe "" Text.strip hours)) of
        (Just p, [], Just s) | null (experimentNameProblems l.laptop_name name) -> Right (Request p name s)
        (p, long, s) ->
            Left . Text.intercalate "; " $
                ["\"" <> Text.take 40 port <> "\" is not a port: a number from 1 to 65535" | not (isJust p)]
                    <> (case experimentNameProblems l.laptop_name name of [] -> ["the name \"" <> Text.take 80 name <> "\" is too long" | not (null long)]; ps -> ps)
                    <> ["the hours \"" <> maybe "" (Text.take 40) hours <> "\" are not a number above 0 and up to " <> number d.desk_most_hours | not (isJust s)]
  where
    portOf t = case digits 5 (Text.strip t) of
        Just p | p >= 1, p <= 65535 -> Just (fromIntegral p)
        _ -> Nothing
    digits :: Int -> Text -> Maybe Integer
    digits most t
        | not (Text.null t), Text.length t <= most, Text.all isDigit t = either (const Nothing) (Just . fst) (Text.decimal t)
        | otherwise = Nothing
    secondsOf "" = Just (seconds d.desk_hours)
    secondsOf t
        | Text.length t <= 12, Text.all (\c -> isDigit c || c == '.') t, Right (h, "") <- Text.double t, h > 0, h <= d.desk_most_hours = Just (seconds h)
        | otherwise = Nothing
    seconds h = max 1 (floor (h * 3600))
    isDigit c = Char.isDigit c && Char.isAscii c

-------------------------------------------------------------------------------
-- pure parts

{- | The experiment a page is: the name asked for, and a fingerprint of the
session and that name under a key of the laptop. 40 bits: enough that two
sessions do not meet by chance, and if they do 'openPage' refuses.
-}
addressName :: ByteString.ByteString -> Text -> Text -> Text
addressName key session name = name <> "-" <> Text.pack (map letter (take 8 (ByteString.unpack mac)))
  where
    mac = SHA256.hmac key (Text.encodeUtf8 (session <> "/" <> name))
    letter b = Text.index "abcdefghijkmnpqrstuvwxyz23456789" (fromIntegral (b .&. 31))

-- | May this session have a page, with these there already? 'Left' says why not.
admit :: Desk -> Laptop -> Text -> [Experiment] -> Either Text ()
admit d l session pages
    | (e : _) <- [e | e <- pages, FromSession s <- [e.exp_source], s.session_id == session] =
        Left ("this session already shows a page, " <> url l e <> ": end it first, with the tool `processes` and the command stop")
    | length pages >= d.desk_pages =
        Left ("this machine already shows " <> tshow (length pages) <> (if length pages == 1 then " page" else " pages") <> ", as many as it may: try again when one has ended")
    | otherwise = Right ()

-- | The session's container, as agents-exe tells it.
data Sandbox
    = Sandbox
    { sandbox_container :: Text
    -- ^ its name
    , sandbox_owner :: Text
    -- ^ the session it was made for: another one when a helper agent shares it
    }
    deriving (Eq, Show)

-- | @GET \/v1\/sessions\/:id\/sandbox@.
sandboxFromAnswer :: LByteString.ByteString -> Either Text Sandbox
sandboxFromAnswer bytes = case Aeson.eitherDecode bytes of
    Left _ -> Left "agents-exe's answer about the session's container is not understood"
    Right (Answer Nothing _) -> Left "this session has no container at the moment: start the app first"
    Right (Answer (Just (backend, name)) owner)
        | backend /= "podman" -> Left ("the session's container is not podman's but of " <> Text.take 40 backend)
        | Text.null name || Text.head name == '-' || not (Text.all nameChar name) -> Left "agents-exe's answer has no name of a container"
        | otherwise -> Right (Sandbox name owner)
  where
    nameChar c = Char.isAscii c && (Char.isAlphaNum c || c `elem` ("-_." :: String))

data Answer = Answer (Maybe (Text, Text)) Text

instance FromJSON Answer where
    parseJSON = Aeson.withObject "sandbox" $ \o -> do
        record <- o .: "record"
        here <- record .:? "instance"
        Answer <$> traverse (\i -> (,) <$> i .: "backend" <*> i .: "name") here <*> o .: "owner_session_id"

-- | A container, as podman tells it.
data Box
    = Box
    { box_id :: Text
    , box_name :: Text
    , box_status :: Text
    , box_labels :: Map.Map Text Text
    , box_network_mode :: Text
    , box_network :: FilePath
    -- ^ empty without a network namespace of its own, or when stopped
    }
    deriving (Eq, Show)

instance FromJSON Box where
    parseJSON = Aeson.withObject "container" $ \o -> do
        labels <- o .: "Config" >>= (.:? "Labels")
        Box
            <$> o .: "Id"
            <*> o .: "Name"
            <*> (o .: "State" >>= (.: "Status"))
            <*> pure (fromMaybe Map.empty labels)
            <*> (o .: "HostConfig" >>= (.: "NetworkMode"))
            <*> (fromMaybe "" <$> (o .: "NetworkSettings" >>= (.:? "SandboxKey")))

-- | @podman container inspect@, which also lists what it found when something
-- else was not there.
boxesFromInspect :: ByteString.ByteString -> Maybe [Box]
boxesFromInspect = Aeson.decodeStrict

{- | The one container that may be shown for this session, or why there is
none. podman also finds a container by the start of its id, and the label is
what proves whose it is: agents-exe puts it there when it makes the container.
-}
boxOf :: Sandbox -> [Box] -> Either Text Box
boxOf sandbox boxes = case [b | b <- boxes, b.box_name == sandbox.sandbox_container] of
    [b]
        | Map.lookup "agents-exe.session" b.box_labels /= Just sandbox.sandbox_owner -> Left "the container agents-exe names does not carry this session's label"
        | b.box_status /= "running" -> Left ("the session's container is " <> b.box_status <> ", not running")
        | b.box_network_mode == "host" || null b.box_network -> Left "the session's container is on the machine's own network (\"net\": \"host\"): its ports are the machine's, which the desk does not show"
        | otherwise -> Right b
    _ -> Left "podman does not have the session's container"

-- | Why a page ends.
data Ending
    = AskedToStop
    | TimeOver
    | ContainerGone
    | TakenAway
    | HelperGone
    deriving (Bounded, Enum, Eq, Show)

endingText :: Ending -> Text
endingText e = case e of
    AskedToStop -> "asked to stop"
    TimeOver -> "the time is over"
    ContainerGone -> "the session's container is gone, or was started again"
    TakenAway -> "removed by the operator"
    HelperGone -> "the page's helper ended"

-- | What one look at a page found. 'Nothing' of a container: podman did not say.
data Looked
    = Looked
    { looked_ours :: Bool
    -- ^ the page's record is still the one that was written
    , looked_container :: Maybe (Maybe Box)
    , looked_helper :: Maybe (Maybe Box)
    }
    deriving (Eq, Show)

{- | Does the page end now? A podman that does not answer ends nothing: the
time limit still does. A container that is being saved is paused, and the same.
-}
ending :: UTCTime -> SessionPort -> Looked -> Maybe Ending
ending now s looked
    | now >= s.session_until = Just TimeOver
    | not looked.looked_ours = Just TakenAway
    | maybe False (not . same) looked.looked_container = Just ContainerGone
    | maybe False (maybe True ((`notElem` ["running", "paused"]) . (.box_status))) looked.looked_helper = Just HelperGone
    | otherwise = Nothing
  where
    same :: Maybe Box -> Bool
    same Nothing = False
    same (Just b) = b.box_id == s.session_container && b.box_status `elem` ["running", "paused"] && b.box_network == s.session_network

-------------------------------------------------------------------------------
-- places

deskDir, addressKeyPath :: Laptop -> FilePath
deskDir l = l.laptop_state_dir </> "desk"
addressKeyPath l = deskDir l </> "address.key"

-- | The file that the process which shows this page holds locked.
pageLock :: Laptop -> Text -> FilePath
pageLock l name = deskDir l </> Text.unpack name <> ".lock"

-- | The pages of sessions among what the laptop publishes.
sessionPages :: [Experiment] -> [(Experiment, SessionPort)]
sessionPages es = [(e, s) | e <- es, FromSession s <- [e.exp_source]]

-------------------------------------------------------------------------------
-- the life of a page

data Page
    = Page
    { page_experiment :: Experiment
    , page_port :: SessionPort
    , page_url :: Text
    , page_held :: Handle
    }

-- | How long a command waits for another one, in seconds.
patience :: Int
patience = 40

{- | Put the app on that port of this session's container at its address, or
say why not; then nothing is left of the try.
-}
openPage :: Desk -> Laptop -> Text -> Request -> IO (Either Text Page)
openPage d l caller q
    | Text.length caller /= 36 || not (Text.all (\c -> c == '-' || Char.isHexDigit c) caller) = pure (Left "AGENT_SESSION_ID is not a session: this is a tool for agents-exe to start, on the machine and not in the container (\"runs\": \"host\")")
    | otherwise = do
        asked <- askSandbox d.desk_agents_socket caller
        found <- either (pure . Left) (\sandbox -> fmap ((,) sandbox) . boxOf sandbox <$> inspected [sandbox.sandbox_container]) asked
        either (pure . Left) (fmap (fromMaybe (Left busy)) . lockLaptop l (Just patience) . begin) found
  where
    begin :: (Sandbox, Box) -> IO (Either Text Page)
    begin (sandbox, box) = do
        void (sweepLocked l)
        known <- published l
        key <- addressKey l
        now <- getCurrentTime
        let name = addressName key sandbox.sandbox_owner q.request_name
            port = SessionPort sandbox.sandbox_owner box.box_id box.box_network q.request_port (addUTCTime (fromIntegral q.request_seconds) now)
            e = Experiment name SignedIn (FromSession port) (freeSlot name known)
        case admit d l sandbox.sandbox_owner (map fst (sessionPages known)) of
            Left why -> pure (Left why)
            Right ()
                | isJust (find ((== name) . (.exp_name)) known) -> pure (Left ("the address " <> url l e <> " is taken: choose another name"))
                | otherwise ->
                    tryLockFile (pageLock l name) >>= \got -> case got of
                        Nothing -> pure (Left "another page of this name is just ending: try again")
                        Just held -> do
                            done <- drive UpDown.upTree (experimentOp silent l e) >>= \failed -> if null failed then reached e 40 else pure failed
                            case done of
                                [] -> do
                                    note l ["start", "session=" <> caller, "url=" <> url l e, "port=" <> tshow q.request_port, "until=" <> tshow port.session_until]
                                    pure (Right (Page e port (url l e) held))
                                (why : _) -> do
                                    left <- drive UpDown.downTree (experimentOp silent l e)
                                    -- with the record still there, the sweep has to find the file
                                    if null left then forget l name held else hClose held
                                    pure (Left why)

    -- the address is told once it works
    reached :: Experiment -> Int -> IO [Text]
    reached e n =
        gatewayAnswersFor l e >>= \yes -> case yes of
            True -> pure []
            False
                | n <= 0 -> pure ["the gateway does not take the new address; its words are in `podman logs " <> gatewayName l <> "`"]
                | otherwise -> threadDelay 250000 >> reached e (n - 1)

busy :: Text
busy = "another command of salmon-publish or salmon-desk has been at work on this machine for " <> tshow patience <> " seconds: try again"

-- | Look at the page every few seconds until it has to end, or until asked.
watchPage :: Laptop -> MVar () -> Page -> IO Ending
watchPage l stop p = go
  where
    go :: IO Ending
    go = do
        looked <- look
        now <- getCurrentTime
        case ending now p.page_port looked of
            Just e -> pure e
            Nothing -> do
                let left = ceiling (min 5 (diffUTCTime p.page_port.session_until now) * 1000000) :: Int
                asked <- timeout (max 1000 left) (readMVar stop)
                maybe go (const (pure AskedToStop)) asked
    look :: IO Looked
    look = do
        ours <- (Just p.page_experiment ==) . find ((== p.page_experiment.exp_name) . (.exp_name)) <$> published l
        let helper = unitName l p.page_experiment.exp_name
        (boxes, missing) <- inspect [p.page_port.session_container, helper]
        let about test = case filter test boxes of
                (b : _) -> Just (Just b)
                [] -> if missing then Just Nothing else Nothing
        pure (Looked ours (about ((== p.page_port.session_container) . (.box_id))) (about ((== helper) . (.box_name))))

{- | Take the page away, if it is still this one. What could not be done is
left to 'sweep'. The answer is why it ended: one look may fall between the two
things that somebody who removes a page takes away.
-}
closePage :: Laptop -> Page -> Ending -> IO Ending
closePage l p seen = do
    done <- lockLaptop l (Just patience) $ do
        now <- find ((== p.page_experiment.exp_name) . (.exp_name)) <$> published l
        left <- if now == Just p.page_experiment then drive UpDown.downTree (experimentOp silent l p.page_experiment) else pure []
        if null left then forget l p.page_experiment.exp_name p.page_held else hClose p.page_held
        pure (if now /= Just p.page_experiment && seen == HelperGone then TakenAway else seen, left)
    let (why, trouble) = fromMaybe (seen, ["left to the sweep: another command was at work"]) done
    unless (isJust done) $ hClose p.page_held
    note l (["end", "session=" <> p.page_port.session_id, "url=" <> p.page_url, "port=" <> tshow p.page_port.session_port, "why=" <> endingText why] <> trouble)
    pure why

-------------------------------------------------------------------------------
-- the operator's

{- | Remove every page whose process has ended, and say which; 'Left' is what
could not be removed.
-}
sweep :: Laptop -> IO (Either Text [Either Text Text])
sweep l = maybe (Left busy) Right <$> lockLaptop l (Just patience) (sweepLocked l)

sweepLocked :: Laptop -> IO [Either Text Text]
sweepLocked l = do
    createDirectoryIfMissing True (deskDir l)
    known <- published l
    swept <- forM (map fst (sessionPages known)) $ \e ->
        tryLockFile (pageLock l e.exp_name) >>= \got -> case got of
            Nothing -> pure []
            Just held -> do
                left <- drive UpDown.downTree (experimentOp silent l e)
                if null left
                    then forget l e.exp_name held >> note l ["swept", "url=" <> url l e] >> pure [Right (url l e)]
                    else hClose held >> pure [Left (url l e <> ": " <> Text.intercalate "; " left)]
    -- a process killed before it had written its record
    files <- listDirectory (deskDir l)
    sequence_
        [ tryLockFile (deskDir l </> f) >>= mapM_ (forget l name)
        | f <- files
        , Just name <- [Text.stripSuffix ".lock" (Text.pack f)]
        , name `notElem` map (.exp_name) known
        ]
    pure (concat swept)

-- | A page, for a list.
data Shown
    = Shown
    { shown_page :: Experiment
    , shown_port :: SessionPort
    , shown_alive :: Bool
    -- ^ its process is there; otherwise the next sweep takes it away
    }
    deriving (Eq, Show)

shown :: Laptop -> IO (Either Text [Shown])
shown l =
    fmap (maybe (Left busy) Right) . lockLaptop l (Just patience) $ do
        createDirectoryIfMissing True (deskDir l)
        pages <- sessionPages <$> published l
        forM pages $ \(e, s) -> tryLockFile (pageLock l e.exp_name) >>= \got -> Shown e s (not (isJust got)) <$ mapM_ hClose got

{- | End a page by its name or address, whoever shows it: that process sees it
gone within seconds, and ends. Only pages: what @salmon-publish@ added is its.
-}
removePage :: Laptop -> Text -> IO (Either Text ())
removePage l given =
    fmap (fromMaybe (Left busy)) . lockLaptop l (Just patience) $ do
        pages <- sessionPages <$> published l
        case find (\(e, _) -> given `elem` [e.exp_name, url l e, url l e <> "/"]) pages of
            Nothing -> pure (Left ("no page is called " <> given))
            Just (e, _) -> do
                left <- drive UpDown.downTree (experimentOp silent l e)
                pure (if null left then Right () else Left (Text.intercalate "; " left))

-------------------------------------------------------------------------------

-- | A page's file goes before its lock does, under the laptop's.
forget :: Laptop -> Text -> Handle -> IO ()
forget l name held = do
    void (try (removeFile (pageLock l name)) :: IO (Either IOException ()))
    hClose held

{- | Random, made once. It protects nothing: with it one can compute addresses,
which whoever is signed in can list.
-}
addressKey :: Laptop -> IO ByteString.ByteString
addressKey l = do
    there <- doesFileExist path
    unless there $ do
        bytes <- withBinaryFile "/dev/urandom" ReadMode (`ByteString.hGet` 32)
        writePrivately path (Base64.encode bytes <> "\n")
    ByteString.readFile path
  where
    path = addressKeyPath l

-- | One line in the desk's log, which has the operator's eyes only.
note :: Laptop -> [Text] -> IO ()
note l ws = do
    now <- getCurrentTime
    void (try (Text.appendFile path (Text.unwords (tshow now : ws) <> "\n") >> setFileMode path 0o600) :: IO (Either IOException ()))
  where
    path = deskDir l </> "log"

type Drive = Reporter (UpDown.Report Extension) -> (forall a. Identity a -> IO a) -> Op -> IO Bool

{- | A pass, and what failed in it, in the words of the node: nothing when all
is done.
-}
drive :: Drive -> Op -> IO [Text]
drive pass o = do
    failures <- newIORef []
    ok <- pass (ReporterM (\report -> case report of UpDown.Failed _ e -> modifyIORef' failures (said e :); _ -> pure ())) (pure . runIdentity) o
    whys <- reverse <$> readIORef failures
    pure (if ok then [] else if null whys then ["it did not work, and nothing says why"] else whys)
  where
    said :: SomeException -> Text
    said e = case fromException e of
        Just io | isUserError io -> Text.pack (ioeGetErrorString io)
        _ -> Text.pack (displayException e)

-- | Which container agents-exe has for a session.
askSandbox :: FilePath -> Text -> IO (Either Text Sandbox)
askSandbox path session = do
    answer <- try $ do
        manager <-
            HTTP.newManager
                HTTP.defaultManagerSettings
                    { HTTP.managerIdleConnectionCount = 0
                    , HTTP.managerResponseTimeout = HTTP.responseTimeoutMicro 10000000
                    , HTTP.managerRawConnection = pure $ \_ _ _ -> do
                        s <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
                        Socket.withFdSocket s Socket.setCloseOnExecIfNeeded
                        Socket.connect s (Socket.SockAddrUnix path)
                        HTTP.makeConnection (Socket.recv s 4096) (Socket.sendAll s) (Socket.close s)
                    }
        request <- HTTP.parseRequest ("http://localhost/v1/sessions/" <> Text.unpack session <> "/sandbox")
        HTTP.httpLbs request manager
    pure $ case answer of
        Left e -> const (Left ("agents-exe does not answer on " <> Text.pack path <> ": it has to run as `agents-exe serve --socket " <> Text.pack path <> "`")) (e :: SomeException)
        Right r -> case statusCode (HTTP.responseStatus r) of
            200 -> sandboxFromAnswer (HTTP.responseBody r)
            404 -> Left "agents-exe has no container for this session (\"sessionSandbox\" in the agent's file)"
            401 -> Left "agents-exe asks for a token on its socket (--auth-tokens), which the desk does not have"
            n -> Left ("agents-exe answered " <> tshow n <> " when asked for the session's container")

inspected :: [Text] -> IO [Box]
inspected = fmap fst . inspect

-- | The containers podman has of these, and whether it said that one is missing.
inspect :: [Text] -> IO ([Box], Bool)
inspect names = do
    answer <- try (readCreateProcessWithExitCode (proc "podman" (["container", "inspect"] <> map Text.unpack names)) "")
    pure $ case answer of
        Left e -> const ([], False) (e :: IOException)
        Right (_, out, err) -> (fromMaybe [] (boxesFromInspect out), "no such container" `Text.isInfixOf` Text.toLower (Text.decodeUtf8Lenient err))

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
