{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The status sink of @run serve@ (milestone 5 of @specs/pull-mode.md@): a
JSON document about this host, written to a file, for a fleet fold to read.

A host in pull mode fetches its declarations and converges on them with no
controller watching; the sink is how anything learns what came of it. It is
a file first — @--status-sink PATH@ — because a file is the dumbest store
there is and everything else (a bucket object keyed by host, an HTTP @POST@)
is the same document handed to a different writer. Whoever reads the
directory the files land in folds them ("Salmon.Actions.Fleet",
@salmon-fleet status@); no running service keeps fleet state.

Three things about how it is driven are deliberate.

__It is a reporter and a timer, not a producer.__ The sink learns that a
convergence pass ended, or that the fetcher injected a document, from the
loop's own report stream — 'sinkReporter' is composed beside the loop's
reporter with 'reportBoth' and watches for 'Serve.ConvergeStop' and
'Follow.Injected' — and it reads the world through the accessor
'Serve.serveObserved' hands its observer ('sinkObserver'): a plain read of
the loop's cell, never a seat in the inbox. So writing status never stands
the tending machines down, never waits behind a command, and never runs
@stopTending@; every arrival on the inbox still does exactly what it did.
Between triggers a tick every 'configInterval' rewrites the document with
whatever the world looks like now, which is what makes a host that has gone
quiet visible as one whose @written@ is old rather than one whose file
says everything is fine.

__Where it goes is chosen by the address's shape__, as the pull side's
registries are: @http://…@ or @https://…@ is @POST@ed as @application/json@
(any non-2xx answer, a refused connection or a timeout is a failed write,
reported like any other), anything else is a file path. It is the same
document either way, written by a different writer; the reporter, the timer
and the once-per-run failure report do not know which. There is no
authentication beyond what the URL itself carries.

__Every file write is atomic__: the document goes to a temporary file beside the
path and is renamed over it, so a fold that reads the directory mid-write
sees the previous document whole, never half of this one.

__A sink that cannot be written never takes the loop down.__ The failure is
reported ('Serve.SinkFailed'), once per run of failures rather than once per
attempt, and the loop keeps serving; the next write that succeeds re-arms
the report. The spec sketched the sink as an op in the host's own graph so a
failing sink would show as a @Failed@ node; it is a thread instead, because
a node is applied by a pass and the sink must write /after/ the pass, which
a node in that pass cannot do — the report is the same information, on the
same stream.

The document, @salmon-status: 1@:

> { "salmon-status": 1,
>   "host": "web-3", "written": "2026-09-24T10:41:07.12Z", "mode": "following",
>   "labels": [{"label": "web", "id": "web@42", "sha256": "…", "applied": "…"}],
>   "status": { ...the object `status --json` prints... },
>   "last": { "converge": { ...the last converge-stop object... },
>             "follow":   { ...the last follow report object... } } }

@status@ is the same object the loop's own @status@ emits under @--json@
and the HTTP @/status@ answers; @last.converge@ and @last.follow@ are the
tagged report objects exactly as @--json@ prints them (@stream@ included),
@null@ until there has been one. A loop that may replace its own binary
(@--follow-switch@) adds @"binary"@: which one runs, which one a document
wants, and why that one is not running. A label whose newest document was not
taken adds @"refused"@, a list of label, @sha256@, @why@ and when. A machine that runs programs for a
declaration ("SreBox.SmallMachine") adds @"machine"@ ('sinkMachine').
-}
module Salmon.Actions.Serve.StatusSink (
    -- * Configuration
    Config (..),
    defaultInterval,
    hostName,

    -- * Running one
    Sink,
    withSink,
    sinkReporter,
    sinkCertificates,
    sinkMachine,
    MachineStatus (..),
    sinkObserver,
    writeNow,

    -- * The document
    Document (..),
    formatVersion,
    writeAtomically,
    isUrl,
    postDocument,
) where

import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (STM, atomically, newTVarIO, orElse, readTVar, registerDelay, retry, writeTVar)
import Control.Concurrent.STM.TVar (TVar)
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (forever, join, unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), encode, object, withObject, (.!=), (.:), (.:?), (.=))
import qualified Data.ByteString.Lazy as LByteString
import Data.List (isPrefixOf)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime, getCurrentTime)
import Network.HTTP.Client (Manager, RequestBody (..), httpLbs, method, parseRequest, requestBody, requestHeaders, responseStatus, responseTimeoutMicro)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Client.TLS (newTlsManagerWith, tlsManagerSettings)
import Network.HTTP.Types (hContentType, statusCode)
import System.Directory (createDirectoryIfMissing, renameFile)
import System.FilePath (takeDirectory, (<.>))
import System.Posix.Unistd (getSystemID, nodeName)

import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Serve as Serve
import Salmon.Actions.Serve (AppliedDocument (..), Followed (..), RefusedDocument, World (..))
import Salmon.Actions.Serve.Certificate (CertificateStatus)
import Salmon.Reporter
import Salmon.Reporter.Tagged (Tagged (..), binaryValue, certificateValue)

-------------------------------------------------------------------------------

data Config = Config
    { configPath :: FilePath
    -- ^ where the document is written: a file (its directory is created if
    -- missing) or, when it has the shape of one ('isUrl'), a URL it is
    -- @POST@ed to
    , configInterval :: Int
    -- ^ microseconds between two writes with no trigger in between
    , configHost :: Text
    -- ^ what @host@ says; 'hostName' for the machine's own
    }
    deriving (Show, Eq)

-- | Ten seconds, in microseconds.
defaultInterval :: Int
defaultInterval = 10 * 1000000

-- | The machine's node name (@uname -n@).
hostName :: IO Text
hostName = Text.pack . nodeName <$> getSystemID

-------------------------------------------------------------------------------

-- | The document version this writer produces and "Salmon.Actions.Fleet" reads.
formatVersion :: Int
formatVersion = 1

data Document = Document
    { docHost :: !Text
    , docWritten :: !UTCTime
    , docMode :: !Text
    -- ^ 'Serve.renderMode' of the loop's 'Serve.Mode'
    , docLabels :: [AppliedDocument]
    , docStatus :: !Value
    -- ^ the @status@ object, as @--json@ prints it
    , docLastConverge :: !(Maybe Value)
    -- ^ the last @converge-stop@ object, as @--json@ prints it
    , docLastFollow :: !(Maybe Value)
    -- ^ the last follow-stream object, as @--json@ prints it
    , docBinary :: !(Maybe Value)
    -- ^ 'binaryValue', from a loop that may replace its own binary; the
    -- member is left out otherwise
    , docCertificates :: [Value]
    -- ^ 'certificateValue' of each, from a server that gets its own
    -- certificates; the member is left out otherwise
    , docMachine :: !(Maybe Value)
    -- ^ 'machineStatus', from a machine that has one; the member is left
    -- out otherwise
    , docRefused :: [RefusedDocument]
    -- ^ per label, its newest document when that was refused; the member is
    -- left out when there is none
    }
    deriving (Show, Eq)

instance ToJSON Document where
    toJSON d =
        object $
            [ "salmon-status" .= formatVersion
            , "host" .= d.docHost
            , "written" .= d.docWritten
            , "mode" .= d.docMode
            , "labels" .= d.docLabels
            , "status" .= d.docStatus
            , "last" .= object ["converge" .= d.docLastConverge, "follow" .= d.docLastFollow]
            ]
                <> ["binary" .= b | Just b <- [d.docBinary]]
                <> ["certificates" .= d.docCertificates | not (null d.docCertificates)]
                <> ["machine" .= m | Just m <- [d.docMachine]]
                <> ["refused" .= d.docRefused | not (null d.docRefused)]

instance FromJSON Document where
    parseJSON = withObject "salmon status document" $ \o -> do
        v <- o .: "salmon-status"
        unless (v == formatVersion) $
            fail ("unsupported status format: salmon-status=" <> show v <> " (this reader understands " <> show formatVersion <> ")")
        lastO <- o .:? "last"
        (lc, lf) <- case lastO of
            Nothing -> pure (Nothing, Nothing)
            Just lo -> (,) <$> lo .:? "converge" <*> lo .:? "follow"
        Document
            <$> o .: "host"
            <*> o .: "written"
            <*> o .: "mode"
            <*> o .: "labels"
            <*> o .: "status"
            <*> pure lc
            <*> pure lf
            <*> o .:? "binary"
            <*> o .:? "certificates" .!= []
            <*> o .:? "machine"
            <*> o .:? "refused" .!= []

-------------------------------------------------------------------------------

-- | A running sink: what to compose beside the loop.
data Sink = Sink
    { sinkConfig :: Config
    , sinkFollowed :: Maybe Followed
    , sinkOwn :: Reporter Tagged
    -- ^ where a failure to write is reported: the loop's own reporter,
    -- not the composition that includes this sink
    , sinkStatusOf :: IORef (Maybe (IO Value))
    -- ^ installed by 'sinkObserver'; nothing is written before it is
    , sinkLast :: IORef (Maybe Value, Maybe Value)
    -- ^ last converge-stop, last follow report
    , sinkCertificateStatuses :: IORef (IO [CertificateStatus])
    -- ^ 'sinkCertificates' sets it
    , sinkMachineStatus :: TVar (Maybe MachineStatus)
    -- ^ 'sinkMachine' sets it
    , sinkWake :: TVar Bool
    -- ^ a trigger happened: write as soon as possible
    , sinkComplained :: IORef Bool
    -- ^ the current run of failures has been reported
    , sinkManager :: Maybe Manager
    -- ^ for a URL target; 'Nothing' for a file
    }

-- | What a binary says of its machine beside the loop's own status.
data MachineStatus = MachineStatus
    { machineStatus :: IO Value
    , machineChanged :: STM ()
    -- ^ blocks until there is something new to say, and takes note that it
    -- is being said
    }

{- | Run a sink for the body's lifetime. The writer thread is cancelled
when the body returns, mid-write or not — the temporary file is the only
casualty, never the document. 'withAsync' waits for the writer to be gone
before returning, uninterruptibly, so the writer must let the cancel
through: 'writeNow' re-throws an asynchronous exception rather than report
it as a failed write.
-}
withSink :: Config -> Maybe Followed -> Reporter Tagged -> (Sink -> IO a) -> IO a
withSink cfg followed own body = do
    manager <-
        if isUrl cfg.configPath
            then Just <$> newTlsManagerWith tlsManagerSettings{HTTP.managerResponseTimeout = responseTimeoutMicro postTimeout}
            else pure Nothing
    sink <-
        Sink cfg followed own
            <$> newIORef Nothing
            <*> newIORef (Nothing, Nothing)
            <*> newIORef (pure [])
            <*> newTVarIO Nothing
            <*> newTVarIO False
            <*> newIORef False
            <*> pure manager
    withAsync (writer sink) $ \_ -> body sink
  where
    writer sink = forever $ do
        timer <- registerDelay cfg.configInterval
        atomically $ do
            news <- (maybe retry machineChanged =<< readTVar sink.sinkMachineStatus) `seen` False
            woken <- (|| news) <$> readTVar sink.sinkWake
            due <- readTVar timer
            unless (woken || due) retry
            writeTVar sink.sinkWake False
        writeNow sink
    seen act no = (act >> pure True) `orElse` pure no

{- | What to hand 'Serve.serveObserved': installs the world accessor the
status object is read through. Combine with another observer (the HTTP
server's) by sequencing them; each is a write of one cell.
-}
sinkObserver :: Sink -> IO (World seed directive) -> IO ()
sinkObserver sink readWorld =
    writeIORef sink.sinkStatusOf $
        Just $ do
            w <- readWorld
            mode <- maybe (pure Serve.Interactive) followedMode sink.sinkFollowed
            pure (toJSON (Serve.StatusReport mode (Map.toList w.worldNodes) (Serve.worldPaths w)))

-- | Where the document reads its @certificates@ from; without this call it has none.
sinkCertificates :: Sink -> IO [CertificateStatus] -> IO ()
sinkCertificates sink = writeIORef sink.sinkCertificateStatuses

-- | Where the document reads its @machine@ from; without this call it has none.
sinkMachine :: Sink -> MachineStatus -> IO ()
sinkMachine sink = atomically . writeTVar sink.sinkMachineStatus . Just

{- | The reporter to compose beside the loop's own. It keeps the last
converge-stop and the last follow report, and wakes the writer on a pass
ending or a document being injected or refused; everything else passes through
unobserved. The objects kept are the tagged ones — @stream@ included — so
what the sink carries is byte-for-byte what @--json@ printed.
-}
sinkReporter :: Sink -> Reporter Tagged
sinkReporter sink = ReporterM $ \tagged ->
    case tagged of
        FromServe Serve.ConvergeStop{} -> do
            modifyIORef' sink.sinkLast (\(_, f) -> (Just (toJSON tagged), f))
            wake
        FromFollow rep -> do
            modifyIORef' sink.sinkLast (\(c, _) -> (c, Just (toJSON tagged)))
            when (news rep) wake
        FromServe Serve.CertificateReport{} -> wake
        _ -> pure ()
  where
    wake = atomically (writeTVar sink.sinkWake True)
    news rep = case rep of
        Follow.Injected{} -> True
        Follow.Binary{} -> True
        Follow.Rejected{} -> True
        Follow.Malformed{} -> True
        Follow.Stale{} -> True
        _ -> False

{- | Write the document once, now. Nothing before the observer has
installed the world accessor; a failure is reported once per run of them.
-}
writeNow :: Sink -> IO ()
writeNow sink = do
    accessor <- readIORef sink.sinkStatusOf
    case accessor of
        Nothing -> pure ()
        Just readStatus -> do
            attempt <- try $ do
                now <- getCurrentTime
                -- the documents before the nodes: the other way round a
                -- document could stand beside the nodes of the one before
                labels <- maybe (pure []) followedApplied sink.sinkFollowed
                status <- readStatus
                mode <- maybe (pure Serve.Interactive) followedMode sink.sinkFollowed
                refused <- maybe (pure []) followedRefused sink.sinkFollowed
                binary <- maybe (pure Nothing) followedBinary sink.sinkFollowed
                certificates <- join (readIORef sink.sinkCertificateStatuses)
                machine <- traverse machineStatus =<< atomically (readTVar sink.sinkMachineStatus)
                (lastConverge, lastFollow) <- readIORef sink.sinkLast
                let doc =
                        Document
                            { docHost = sink.sinkConfig.configHost
                            , docWritten = now
                            , docMode = Serve.renderMode mode
                            , docLabels = labels
                            , docStatus = status
                            , docLastConverge = lastConverge
                            , docLastFollow = lastFollow
                            , docBinary = binaryValue <$> binary
                            , docCertificates = certificateValue <$> certificates
                            , docMachine = machine
                            , docRefused = refused
                            }
                case sink.sinkManager of
                    Just manager -> postDocument manager sink.sinkConfig.configPath (encode doc)
                    Nothing -> writeAtomically sink.sinkConfig.configPath (encode doc)
            case attempt of
                Right () -> writeIORef sink.sinkComplained False
                -- the cancel 'withSink' ends the writer with: caught here,
                -- the writer would carry on and 'withAsync''s
                -- uninterruptible wait for it would never return, which
                -- is the whole loop never returning from @quit@.
                Left (ex :: SomeException)
                    | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
                Left (ex :: SomeException) -> do
                    complained <- readIORef sink.sinkComplained
                    unless complained $ do
                        writeIORef sink.sinkComplained True
                        runReporter sink.sinkOwn (FromServe (Serve.SinkFailed sink.sinkConfig.configPath (Text.pack (show ex))))

{- | Write bytes to a path through a temporary file beside it and a rename,
creating the directory if missing. May throw; the caller decides what a
failure means.
-}
writeAtomically :: FilePath -> LByteString.ByteString -> IO ()
writeAtomically path bytes = do
    createDirectoryIfMissing True (takeDirectory path)
    let tmp = path <.> "tmp"
    LByteString.writeFile tmp bytes
    renameFile tmp path

-- | Does this address have the shape of a URL to post to, rather than a path?
isUrl :: String -> Bool
isUrl target = any (`isPrefixOf` target) ["http://", "https://"]

-- | Ten seconds, in microseconds: how long a post may take before it is a failed write.
postTimeout :: Int
postTimeout = 10000000

{- | @POST@ the document as @application/json@. Anything but a 2xx answer
throws, with the status in the message; so does a connection that cannot be
made or a post that outlasts 'postTimeout'.
-}
postDocument :: Manager -> String -> LByteString.ByteString -> IO ()
postDocument manager url bytes = do
    req0 <- parseRequest url
    let req = req0{method = "POST", requestHeaders = [(hContentType, "application/json")], requestBody = RequestBodyLBS bytes}
    resp <- httpLbs req manager
    let code = statusCode (responseStatus resp)
    unless (code >= 200 && code < 300) $
        ioError (userError ("the sink answered " <> show code))
