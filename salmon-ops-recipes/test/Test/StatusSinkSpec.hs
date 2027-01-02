{-# LANGUAGE DeriveGeneric #-}

{- | Layer 1 coverage for milestone 5 of @specs/pull-mode.md@: the status
sink and the fleet fold.

Two @run serve@ loops, in process, follow one directory registry under
different labels and write their status documents into one directory —
which is the whole fleet shape in miniature: hosts that never talk to each
other, a registry they read, a directory they write, and a reader that
folds it. What is asserted: each document names its own host, label,
document id and mode; the document is rewritten after a convergence pass a
typed line caused and after a follow injection; an unwritable sink path is
reported once and the loop keeps serving; and the pure fold behind
@salmon-fleet status@ shows both hosts, filters by label and flags a stale
one.
-}
module Test.StatusSinkSpec (tests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryPutMVar)
import Control.Concurrent.STM (TChan, atomically, newTChanIO, readTChan, writeTChan)
import Control.Exception (SomeException, finally, throwIO, try)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import qualified Network.HTTP.Types as HTTP
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import Data.Aeson (FromJSON, ToJSON, Value (..), eitherDecode, encode, object, (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime, addUTCTime, getCurrentTime)
import GHC.Generics (Generic)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.Timeout (timeout)
import qualified Options.Applicative as Opt
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Actions.Fleet as Fleet
import qualified Salmon.Actions.Follow as Follow
import Salmon.Actions.Follow (Document (..), Entry (..), Label)
import qualified Salmon.Actions.Follow.Scheduler as Scheduler
import qualified Salmon.Actions.Serve as Serve
import Salmon.Actions.Serve (AppliedDocument (..), Convergence (..), Direction (..), Line (..), NodeState (..), Origin (..), Producer (..), RefusedDocument (..), World (..))
import qualified Salmon.Actions.Serve.StatusSink as StatusSink
import qualified Salmon.Actions.UpDown as UpDown
import qualified Salmon.Builtin.CommandLine as CommandLine
import Salmon.Builtin.Extension (Extension, Op, Track', deps, op, ref)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter, contramap, reportBoth, runReporter, silent)
import qualified Salmon.Reporter.Tagged as Tagged

import Test.Harness (capture, replaceFile, withTempDir)

tests :: TestTree
tests =
    testGroup
        "Salmon.Actions.Serve.StatusSink and Salmon.Actions.Fleet"
        [ testCase "two loops, one registry, one sink directory: each document names its own host, label, id and mode; rewritten after a typed convergence and after an injection; the fold shows both" twoHostsOneDirectory
        , testCase "a document that is refused is in the host's own, with why, until the registry has a good one again" refusedDocument
        , testCase "a document is the host's once the loop has declared it, not when it is sent" declaredFirst
        , testCase "an unwritable sink path is reported once and the loop keeps serving" unwritableSink
        , testCase "the sink stops when its body returns even with the writer mid-write, and the cancel is no failed write" cancelledMidWrite
        , testCase "the fold: both hosts, the label filter, the stale flag, the node counts" pureFold
        , testCase "the programs of the machines that say so: one line each, and why one is not what was declared" programTable
        , testCase "a URL sink POSTs the same document to a server, after each trigger and on the interval" postedSink
        , testCase "a URL sink that is refused is reported once, the loop keeps serving, and a later answer of 2xx resumes it" refusedPostSink
        , testCase "the address's shape chooses the writer" sinkShape
        , testCase "--status-sink-host names the document's host; without it the node name is used" sinkHostFlag
        ]

-------------------------------------------------------------------------------
-- the flag: what `run serve` parses into 'CommandLine.SinkOptions'

sinkHostFlag :: IO ()
sinkHostFlag = do
    parsed ["serve", "--status-sink", "/tmp/s.json"] >>= \o -> do
        assertEqual "path" (Just "/tmp/s.json") o.sinkPath
        assertEqual "no host given: uname -n at run time" Nothing o.sinkHost
    parsed ["serve", "--status-sink", "/tmp/s.json", "--status-sink-host", "web-3"] >>= \o ->
        assertEqual "host given" (Just "web-3") o.sinkHost
    -- the flag is accepted on its own: naming a host is not what makes a document
    parsed ["serve", "--status-sink-host", "web-3"] >>= \o -> do
        assertEqual "no path" Nothing o.sinkPath
        assertEqual "host kept" (Just "web-3") o.sinkHost
  where
    parsed args =
        case Opt.execParserPure Opt.defaultPrefs (Opt.info CommandLine.runCommandParser mempty) args of
            Opt.Success (CommandLine.RunServe _ _ _ _ _ _ _ _ _ _ sink _ _ _ _ _ _ _) -> pure sink
            Opt.Success other -> assertFailure ("not a serve command: " <> show other)
            Opt.Failure f -> assertFailure ("parse failed: " <> fst (Opt.renderFailure f "salmon"))
            Opt.CompletionInvoked _ -> assertFailure "completion"

-------------------------------------------------------------------------------
-- the served thing: "make these files exist", as Test.FollowSpec

data Spec = Spec
    { specDir :: FilePath
    , specNames :: [String]
    }
    deriving (Eq, Show, Generic)

instance ToJSON Spec
instance FromJSON Spec

parseSpec :: FilePath -> [String] -> Either Text Spec
parseSpec root args
    | null args = Left "expected at least one file name"
    | otherwise = Right (Spec (root </> "files") args)

program :: Track' Spec
program = Track $ \spec ->
    op "status-sink-root" (deps (fmap (fileOp spec.specDir) spec.specNames)) $ \actions ->
        actions{ref = mkRef "status-sink-root" (spec.specDir, spec.specNames)}

fileOp :: FilePath -> String -> Op
fileOp d n = FS.filecontents (FS.FileContents (d </> n) ("contents of " <> n))

-------------------------------------------------------------------------------
-- driving a loop with a sink beside it

data Driver = Driver
    { typeLine :: String -> IO ()
    , serveReports :: IO [Serve.Report]
    , followReports :: IO [Follow.Report]
    }

interval :: Int
interval = 100000

schedule :: Scheduler.Config
schedule =
    Scheduler.Config
        { Scheduler.schedBase = interval
        , Scheduler.schedFactor = 2
        , Scheduler.schedCap = 4 * interval
        , Scheduler.schedJitter = 0
        , Scheduler.schedDebounce = 0
        , Scheduler.schedMaxWait = 0
        }

{- | One following loop over @root@'s registry, as a host called @host@,
writing its status document to @sinkPath@. The files land in
@root/files-<host>@ so two hosts in one temp dir do not share nodes. The
composition is the one "Salmon.Builtin.CommandLine" makes: the loop's own
tagged reporter with the sink's beside it, the sink's observer handed to
'Serve.serveObserved'. -}
withHost :: FilePath -> Text -> FilePath -> [Label] -> (Driver -> IO a) -> IO (World Spec Spec, [Serve.Report], [Follow.Report], a)
withHost root host sinkPath labels body = do
    (serveReporter, readServe) <- capture
    (followReporter, readFollow) <- capture
    (nodeReporter, _) <- capture :: IO (Reporter (UpDown.Report Extension), IO [UpDown.Report Extension])
    stdinChan <- newTChanIO
    gate <- newEmptyMVar
    pk <- Scheduler.newPoke
    modeVar <- Follow.newMode
    appliedVar <- Follow.newApplied
    let follow =
            Follow.Follow
                { Follow.followRegistry = Follow.directoryRegistry (registryDir root)
                , Follow.followLabels = labels
                , Follow.followSchedule = schedule
                , Follow.followCache = Nothing
                , Follow.followRefuseOlder = False
                , Follow.followVerify = Follow.noVerifier
                , Follow.followElect = Nothing
                }
        followed = Follow.followed pk modeVar appliedVar
        own = Tagged.reportTexts serveReporter nodeReporter silent followReporter silent
        cfg = StatusSink.Config{StatusSink.configPath = sinkPath, StatusSink.configInterval = 1000000, StatusSink.configHost = host}
        driver =
            Driver
                { typeLine = \l -> atomically (writeTChan stdinChan (Just l))
                , serveReports = readServe
                , followReports = readFollow
                }
    resultVar <- newTChanIO
    loopVar <- newEmptyMVar
    _ <- forkIO $ do
        outcome <- try (body driver)
        atomically (writeTChan stdinChan Nothing)
        atomically (writeTChan resultVar outcome)
    -- the loop and its sink on a thread of their own, so that one that does
    -- not stop is a failure that says so rather than a suite that never ends
    _ <- forkIO $ (putMVar loopVar =<<) . try $ StatusSink.withSink cfg (Just followed) own $ \sink -> do
        let tagged = reportBoth own (StatusSink.sinkReporter sink)
            producers =
                [ Follow.follower (Tagged.followStream tagged) pk modeVar appliedVar follow (putMVar gate ())
                , Follow.gated gate (chanProducer stdinChan)
                ]
        Serve.serveObserved
            (StatusSink.sinkObserver sink)
            []
            Nothing
            True
            (contramap Serve.attributed (Tagged.serveStream tagged))
            (contramap Serve.attributed (Tagged.updownStream tagged))
            (parseSpec (root </> ("host-" <> Text.unpack host)))
            (Configure pure)
            program
            (Just followed)
            producers
    outcome <- atomically (readTChan resultVar)
    ended <- timeout (20 * 1000000) (takeMVar loopVar)
    w <- case ended of
        Nothing -> assertFailure ("host " <> Text.unpack host <> ": the loop and its sink did not stop within 20s of the end of input")
        Just (Left (ex :: SomeException)) -> throwIO ex
        Just (Right w) -> pure w
    case outcome of
        Left (ex :: SomeException) -> throwIO ex
        Right a -> (,,,) w <$> readServe <*> readFollow <*> pure a

chanProducer :: TChan (Maybe String) -> Producer
chanProducer ch = Producer go
  where
    go inbox = do
        next <- atomically (readTChan ch)
        case next of
            Nothing -> atomically (writeTChan inbox (Eof Stdin))
            Just l -> atomically (writeTChan inbox (Line Stdin l)) >> go inbox

registryDir :: FilePath -> FilePath
registryDir root = root </> "reg"

sinkDir :: FilePath -> FilePath
sinkDir root = root </> "sinks"

label :: Text -> Label
label t = either (error . Text.unpack) id (Follow.mkLabel t)

publish :: FilePath -> Label -> Text -> [[String]] -> IO ()
publish root lbl did seeds = do
    createDirectoryIfMissing True (registryDir root)
    replaceFile (Follow.documentPath (registryDir root) lbl) (encode (Document did (fmap SeedWords seeds) Nothing))

waitFor :: String -> IO Bool -> IO ()
waitFor what cond = do
    ok <- timeout (10 * 1000000) go
    case ok of
        Just () -> pure ()
        Nothing -> assertFailure ("timed out waiting for " <> what)
  where
    go = do
        done <- cond
        if done then pure () else threadDelay 20000 >> go

hostFile :: FilePath -> Text -> String -> Bool -> IO Bool
hostFile root host n _ = doesFileExist (root </> ("host-" <> Text.unpack host) </> "files" </> n)

-- | The document at a path, if there is one and it parses.
readDoc :: FilePath -> IO (Maybe StatusSink.Document)
readDoc path = do
    present <- doesFileExist path
    if not present
        then pure Nothing
        else do
            attempt <- try (LByteString.readFile path >>= \b -> LByteString.length b `seq` pure b)
            pure $ case attempt of
                Left (_ :: SomeException) -> Nothing
                Right bytes -> either (const Nothing) Just (eitherDecode bytes)

-- | Wait until the document at the path satisfies the predicate, and return it.
waitDoc :: String -> FilePath -> (StatusSink.Document -> Bool) -> IO StatusSink.Document
waitDoc what path p = do
    waitFor what (maybe False p <$> readDoc path)
    readDoc path >>= maybe (assertFailure ("the document vanished: " <> what)) pure

labelIds :: StatusSink.Document -> [(Text, Text)]
labelIds d = [(a.appliedDocLabel, a.appliedDocId) | a <- d.docLabels]

kindOf :: Maybe Value -> Maybe Text
kindOf (Just (Object o)) | Just (String k) <- KeyMap.lookup "kind" o = Just k
kindOf _ = Nothing

allConvergedUp :: World seed directive -> Bool
allConvergedUp w = not (Map.null w.worldNodes) && all (\st -> st.nodeDirection == TurnUp && st.nodeConvergence == Converged) (Map.elems w.worldNodes)

-------------------------------------------------------------------------------

twoHostsOneDirectory :: IO ()
twoHostsOneDirectory =
    withTempDir $ \root -> do
        let web = label "web"
            db = label "db"
            alphaSink = sinkDir root </> "alpha.json"
            betaSink = sinkDir root </> "beta.json"
        publish root web "web@1" [["a"]]
        publish root db "db@1" [["b"]]
        (wAlpha, alphaReports, _, (wBeta, _, _, ())) <- withHost root "alpha" alphaSink [web] $ \alpha ->
            withHost root "beta" betaSink [db] $ \_ -> do
                -- both hosts converged on their own label and wrote about it
                dAlpha <- waitDoc "alpha's document, converged" alphaSink converged
                dBeta <- waitDoc "beta's document, converged" betaSink converged
                assertEqual "alpha names itself" "alpha" dAlpha.docHost
                assertEqual "beta names itself" "beta" dBeta.docHost
                assertEqual "alpha's label and id" [("web", "web@1")] (labelIds dAlpha)
                assertEqual "beta's label and id" [("db", "db@1")] (labelIds dBeta)
                assertEqual "alpha is following" "following" dAlpha.docMode
                assertEqual "beta is following" "following" dBeta.docMode
                assertEqual "the last converge is a converge-stop" (Just "converge-stop") (kindOf dAlpha.docLastConverge)
                assertEqual "the last follow report is the injection" (Just "injected") (kindOf dAlpha.docLastFollow)
                assertEqual "the document version" (Just (Number 1)) =<< rawField alphaSink "salmon-status"
                -- a typed line converges alpha: the document is rewritten
                -- with the new node count and a later `written`
                alpha.typeLine "up c"
                dAlpha' <- waitDoc "alpha's document after a typed up" alphaSink (\d -> d.docWritten > dAlpha.docWritten && nodes d > nodes dAlpha && converged d)
                assertEqual "the label is still web@1: nothing was fetched" [("web", "web@1")] (labelIds dAlpha')
                assertEqual "beta is untouched" (labelIds dBeta) . labelIds =<< waitDoc "beta's document" betaSink (const True)
                -- a new document for web is injected: rewritten again, now
                -- naming web@2
                publish root web "web@2" [["a"], ["d"]]
                dAlpha'' <- waitDoc "alpha's document after web@2" alphaSink (\d -> labelIds d == [("web", "web@2")] && converged d)
                assertBool "written later still" (dAlpha''.docWritten > dAlpha'.docWritten)
                assertEqual "the injection is the last follow report" (Just "injected") (kindOf dAlpha''.docLastFollow)
                -- the fold over the directory sees both, as salmon-fleet would
                (docs, rejected) <- Fleet.readStatusDir (sinkDir root)
                assertEqual "nothing rejected" [] rejected
                now <- getCurrentTime
                let rows = Fleet.fold Fleet.defaultOptions now docs
                assertEqual "both hosts, alpha first" ["alpha", "beta"] (fmap (.rowHost) rows)
                assertEqual "nothing is stale" [False, False] (fmap (.rowStale) rows)
                assertBool "every node converged on both" (all (\r -> r.rowConverged == r.rowNodes && r.rowNodes > 0) rows)
                assertEqual "the label filter" ["beta"] (fmap (.rowHost) (Fleet.fold Fleet.defaultOptions{Fleet.optLabel = Just "db"} now docs))
                -- a temp file is never left behind between writes
                assertEqual "only the two documents" 2 (length docs)
        assertBool "alpha converged" (allConvergedUp wAlpha)
        assertBool "beta converged" (allConvergedUp wBeta)
        assertEqual "no sink failure on alpha" [] [() | Serve.SinkFailed{} <- alphaReports]
  where
    nodes :: StatusSink.Document -> Int
    nodes d = let (_, _, n) = Fleet.nodeCounts d.docStatus in n
    converged :: StatusSink.Document -> Bool
    converged d = let (c, _, n) = Fleet.nodeCounts d.docStatus in n > 0 && c == n
    rawField path key = do
        bytes <- LByteString.readFile path
        pure $ case eitherDecode bytes of
            Right (Object o) -> KeyMap.lookup key o
            _ -> Nothing

{- | Else the new document's name stands beside the nodes of the one before, all
converged, and who waits for a canary's status to say so goes on too early.
Here nothing reads the loop's inbox but the test.
-}
declaredFirst :: IO ()
declaredFirst =
    withTempDir $ \root -> do
        let web = label "web"
            follow = Follow.Follow (Follow.directoryRegistry (registryDir root)) [web] schedule Nothing False Follow.noVerifier Nothing
            sent inbox = atomically (readTChan inbox) >>= \l -> case l of
                Serve.Batch cmds -> pure [prov | (Serve.Fetched prov, Serve.DocumentTaken) <- cmds]
                _ -> sent inbox
            ids heard = map (.appliedDocId) <$> Follow.appliedDocuments heard
        publish root web "web@1" [["a"]]
        pk <- Scheduler.newPoke
        mode <- Follow.newMode
        heard <- Follow.newApplied
        inbox <- newTChanIO
        producer <- forkIO (produceInto (Follow.follower silent pk mode heard follow (pure ())) inbox)
        flip finally (killThread producer) $ do
            first <- sent inbox
            assertEqual "sent, and not the host's yet" [] =<< ids heard
            mapM_ (Follow.documentTaken heard) first
            assertEqual "declared" ["web@1"] =<< ids heard
            publish root web "web@2" [["a"], ["b"]]
            second <- sent inbox
            assertEqual "the one before is the host's" ["web@1"] =<< ids heard
            publish root web "web@3" [["a"], ["c"]]
            third <- sent inbox
            mapM_ (Follow.documentTaken heard) second
            assertEqual "one that a newer followed is passed over" ["web@1"] =<< ids heard
            mapM_ (Follow.documentTaken heard) third
            assertEqual "the newest" ["web@3"] =<< ids heard
            -- the same seeds under another name: nothing is sent, nothing to wait for
            publish root web "web@4" [["a"], ["c"]]
            waitFor "the same seeds" ((== ["web@4"]) <$> ids heard)

{- | The last follow report does not say it: the round that refused a document
ends with a @backoff@, and the registry's return to the document in force is no report at all.
-}
refusedDocument :: IO ()
refusedDocument =
    withTempDir $ \root -> do
        let web = label "web"
            sink = sinkDir root </> "alpha.json"
            whys :: StatusSink.Document -> [(Text, Text)]
            whys d = [(r.refusedDocLabel, r.refusedDocWhy) | r <- d.docRefused]
        publish root web "web@1" [["a"]]
        _ <- withHost root "alpha" sink [web] $ \_ -> do
            good <- waitDoc "the first document" sink ((== [("web", "web@1")]) . labelIds)
            assertEqual "nothing is refused" [] (whys good)
            replaceFile (Follow.documentPath (registryDir root) web) "{\"salmon\": 1"
            bad <- waitDoc "the refusal, after the backoff" sink (\d -> not (null (whys d)) && kindOf d.docLastFollow == Just "backoff")
            assertBool ("its label and why: " <> show (whys bad)) (all (\(l, w) -> l == "web" && "it cannot be read" `Text.isPrefixOf` w) (whys bad))
            assertEqual "the one in force" [("web", "web@1")] (labelIds bad)
            later <- waitDoc "a later write" sink ((> bad.docWritten) . (.docWritten))
            assertEqual "the same refusal, from the same time" bad.docRefused later.docRefused
            publish root web "web@1" [["a"]]
            _ <- waitDoc "the one in force is there again" sink (null . whys)
            replaceFile (Follow.documentPath (registryDir root) web) "nothing"
            _ <- waitDoc "another refusal" sink (not . null . whys)
            publish root web "web@2" [["a"], ["b"]]
            new <- waitDoc "a new one" sink ((== [("web", "web@2")]) . labelIds)
            assertEqual "and nothing is refused" [] (whys new)
        pure ()

{- | What hung the Layer 0 suite about one run in a hundred: the writer
caught the cancel 'StatusSink.withSink' ends it with as one more failed
write ("SinkFailed ... AsyncCancelled"), went on looping, and 'withAsync''s
uninterruptible wait for it never returned, so neither did the loop's
@quit@ — and nothing could interrupt the test either. Here the status read
is made to block, so the cancel lands inside the write every time rather
than once in a hundred. 'withSink' runs on its own thread so that a
regression is a failure with a message, not a hang.
-}
cancelledMidWrite :: IO ()
cancelledMidWrite =
    withTempDir $ \root -> do
        (own, readOwn) <- capture :: IO (Reporter Tagged.Tagged, IO [Tagged.Tagged])
        entered <- newEmptyMVar
        finished <- newEmptyMVar
        let cfg = StatusSink.Config{StatusSink.configPath = root </> "zeta.json", StatusSink.configInterval = 1000000, StatusSink.configHost = "zeta"}
            slowWorld = do
                _ <- tryPutMVar entered ()
                threadDelay (30 * 1000000)
                pure (Serve.emptyWorld :: World Spec Spec)
        _ <- forkIO $ do
            outcome <- try $ StatusSink.withSink cfg Nothing own $ \sink -> do
                StatusSink.sinkObserver sink slowWorld
                -- a pass ending wakes the writer at once
                runReporter (StatusSink.sinkReporter sink) (Tagged.FromServe (Serve.ConvergeStop True 0))
                takeMVar entered
            putMVar finished (outcome :: Either SomeException ())
        ended <- timeout (10 * 1000000) (takeMVar finished)
        case ended of
            Nothing -> assertFailure "withSink did not return: the writer swallowed its cancel"
            Just (Left ex) -> assertFailure ("withSink threw: " <> show ex)
            Just (Right ()) -> pure ()
        reports <- readOwn
        assertEqual "the cancel is not reported as a failed write" [] [() | Tagged.FromServe Serve.SinkFailed{} <- reports]

{- | The sink's directory is a regular file, so neither the temp file nor
the rename can succeed. One report, then silence; the loop still answers. -}
unwritableSink :: IO ()
unwritableSink =
    withTempDir $ \root -> do
        let web = label "web"
            blocked = root </> "blocked"
        writeFile blocked "not a directory"
        publish root web "web@1" [["a"]]
        (w, reports, _, ()) <- withHost root "gamma" (blocked </> "gamma.json") [web] $ \d -> do
            waitFor "the first file" (hostFile root "gamma" "a" True)
            waitFor "the sink failure to be reported" (not . null <$> (\rs -> [() | Serve.SinkFailed{} <- rs]) <$> d.serveReports)
            -- two more triggers: a typed convergence and an injection
            d.typeLine "up b"
            waitFor "the typed file" (hostFile root "gamma" "b" True)
            publish root web "web@2" [["a"], ["c"]]
            waitFor "the injected file" (hostFile root "gamma" "c" True)
            -- and a couple of interval ticks
            threadDelay (2 * 1000000 + 200000)
            failures <- (\rs -> [path | Serve.SinkFailed path _ <- rs]) <$> d.serveReports
            assertEqual "reported once, for the path" [blocked </> "gamma.json"] failures
            -- the loop is still there
            before <- length . (\rs -> [() | Serve.StatusReport{} <- rs]) <$> d.serveReports
            d.typeLine "status"
            waitFor "a status answer" ((> before) . length . (\rs -> [() | Serve.StatusReport{} <- rs]) <$> d.serveReports)
        assertBool "the world converged regardless" (allConvergedUp w)
        assertBool "the render names the path" $
            any (Text.isInfixOf (Text.pack blocked)) (concat [Serve.renderReport rep | rep@Serve.SinkFailed{} <- reports])
        exists <- doesFileExist (blocked </> "gamma.json")
        assertBool "nothing was written" (not exists)

-- | What a local server has been posted: content type and body, newest last; and the status it answers with.
data Receiver = Receiver
    { received :: IORef [(Maybe LByteString.ByteString, LByteString.ByteString)]
    , answers :: IORef HTTP.Status
    }

withReceiver :: HTTP.Status -> (String -> Receiver -> IO a) -> IO a
withReceiver status act = do
    got <- newIORef []
    ans <- newIORef status
    let app req respond = do
            body <- Wai.strictRequestBody req
            let ctype = fmap (LByteString.fromStrict) (lookup HTTP.hContentType (Wai.requestHeaders req))
            if Wai.requestMethod req == "POST"
                then do
                    modifyIORef' got (++ [(ctype, body)])
                    st <- readIORef ans
                    respond (Wai.responseLBS st [] "")
                else respond (Wai.responseLBS HTTP.status405 [] "")
    Warp.testWithApplication (pure app) $ \port -> act ("http://127.0.0.1:" <> show port <> "/status") (Receiver got ans)

postedDocs :: Receiver -> IO [StatusSink.Document]
postedDocs r = do
    xs <- readIORef r.received
    pure [d | (_, b) <- xs, Right d <- [eitherDecode b]]

{- | The same loop as the file sink's, its documents going to a server: the
first after the first pass, more after a typed convergence and an injection,
and the interval keeps them coming. Each is the document a file would hold. -}
postedSink :: IO ()
postedSink =
    withTempDir $ \root -> withReceiver HTTP.status200 $ \url recv -> do
        let web = label "web"
        publish root web "web@1" [["a"]]
        (w, _, _, ()) <- withHost root "delta" url [web] $ \d -> do
            waitFor "the first post" ((> 0) . length <$> postedDocs recv)
            d.typeLine "up b"
            waitFor "a post naming the typed node converged" $ do
                docs <- postedDocs recv
                pure (any (\doc -> "delta" == doc.docHost && Text.isInfixOf "converged" (Text.pack (show (encode doc.docStatus)))) docs)
            publish root web "web@2" [["a"], ["c"]]
            waitFor "a post after the injection names its document" $ do
                docs <- postedDocs recv
                pure (any (\doc -> any (\l -> l.appliedDocId == "web@2") doc.docLabels) docs)
            n <- length <$> postedDocs recv
            waitFor "the interval to post again with nothing else happening" ((> n) . length <$> postedDocs recv)
        assertBool "the world converged" (allConvergedUp w)
        xs <- readIORef recv.received
        assertBool "every post is application/json" (all (\(c, _) -> fmap (LByteString.take 16) c == Just "application/json") xs)
        assertBool "every body parses as a status document" (length xs == length [() | (_, b) <- xs, Right (_ :: StatusSink.Document) <- [eitherDecode b]])

{- | A server that answers 500 is a sink that cannot be written: said once
for the URL however many triggers follow, the loop untouched, and the first
2xx afterwards is a document again. -}
refusedPostSink :: IO ()
refusedPostSink =
    withTempDir $ \root -> withReceiver HTTP.status500 $ \url recv -> do
        let web = label "web"
        publish root web "web@1" [["a"]]
        (w, reports, _, ()) <- withHost root "epsilon" url [web] $ \d -> do
            waitFor "the failure to be reported" (not . null <$> (\rs -> [() | Serve.SinkFailed{} <- rs]) <$> d.serveReports)
            d.typeLine "up b"
            waitFor "the typed file" (hostFile root "epsilon" "b" True)
            threadDelay (2 * 1000000 + 200000)
            failures <- (\rs -> [u | Serve.SinkFailed u _ <- rs]) <$> d.serveReports
            assertEqual "reported once, for the URL" [url] failures
            writeIORef recv.answers HTTP.status204
            waitFor "a document to be accepted once the server answers 2xx" ((\ds -> any (\doc -> doc.docHost == "epsilon") ds) <$> postedDocs recv)
        assertBool "the world converged regardless" (allConvergedUp w)
        let rendered = Text.unlines (concat [Serve.renderReport rep | rep@Serve.SinkFailed{} <- reports])
        assertBool "the render names the URL" (Text.isInfixOf (Text.pack url) rendered)
        assertBool "the render says what the server answered" (Text.isInfixOf "500" rendered)

sinkShape :: IO ()
sinkShape = do
    assertEqual "" [True, True, False, False, False] (fmap StatusSink.isUrl ["http://h/x", "https://h:8443/status", "/var/lib/salmon/status.json", "relative/status.json", "httpx://not"])

programTable :: IO ()
programTable = do
    let doc host machine = StatusSink.Document host (read "2026-09-24 10:00:00 UTC") "following" [] Null Nothing Nothing Nothing [] machine []
        version v = object ["version" .= (v :: Text), "id" .= ("x" :: Text)]
        job = object ["health" .= ("good" :: Text), "starts" .= (1 :: Int)]
        entry name wanted running problem refused =
            object ["name" .= (name :: Text), "wanted" .= version wanted, "running" .= fmap version running, "job" .= (job <$ running), "problem" .= (problem :: Maybe Text), "refused" .= fmap (\v -> object ["version" .= (v :: Text), "why" .= ("it ended:\tstatus 3" :: Text)]) refused]
        machine refusal ps = Just (object ["programs" .= ps, "refused_declaration" .= fmap (\w -> object ["why" .= (w :: Text)]) refusal])
    assertEqual
        "the table"
        [ "host\tprogram\tdeclared\truns\thealth\tstarts\twhy"
        , "one\t-\t-\t-\t-\t-\ta declaration was refused: too large"
        , "one\ta\t2\t1\tgood\t1\t3: it ended: status 3"
        , "one\tb\t1\t-\t-\t-\tits sha256 is x"
        , "two\ta\t1\t1\tgood\t1\t-"
        ]
        ( Fleet.renderPrograms
            [ ("/s/2.json", doc "two" (machine Nothing [entry "a" "1" (Just "1") Nothing Nothing]))
            , ("/s/3.json", doc "no-machine" Nothing)
            , ("/s/1.json", doc "one" (machine (Just "too large") [entry "a" "2" (Just "1") Nothing (Just "3"), entry "b" "1" Nothing (Just "its sha256 is x") Nothing]))
            ]
        )
    assertEqual "the member is read as it was written" (Right (Just (object ["programs" .= ([] :: [Value])]))) (StatusSink.docMachine <$> eitherDecode (encode (doc "x" (Just (object ["programs" .= ([] :: [Value])])))))
    assertBool "and left out without one" (not ("machine" `Text.isInfixOf` Text.pack (show (encode (doc "x" Nothing)))))

{- | The fold on documents built by hand: no loop, no clock but the one
given. -}
pureFold :: IO ()
pureFold = do
    let t0 = read "2026-09-24 10:00:00 UTC" :: UTCTime
        at s = addUTCTime (fromIntegral (s :: Int)) t0
        applied lbl did = AppliedDocument lbl did "32ea59311d97a7c0ffff" (at (-30))
        status convergences =
            object ["kind" .= ("status" :: Text), "mode" .= ("following" :: Text), "nodes" .= [object ["convergence" .= c] | c <- convergences :: [Text]]]
        doc host written labels convergences =
            StatusSink.Document
                { StatusSink.docHost = host
                , StatusSink.docWritten = written
                , StatusSink.docMode = "following"
                , StatusSink.docLabels = labels
                , StatusSink.docStatus = status convergences
                , StatusSink.docLastConverge = Nothing
                , StatusSink.docLastFollow = Nothing
                , StatusSink.docBinary = Nothing
                , StatusSink.docCertificates = []
                , StatusSink.docMachine = Nothing
                , StatusSink.docRefused = []
                }
        docs =
            [ ("/sinks/web-2.json", doc "web-2" (at (-5)) [applied "web" "web@42", applied "canary" "canary@7"] ["converged", "converged", "errored"])
            , ("/sinks/web-1.json", doc "web-1" (at (-90)) [applied "web" "web@42"] ["converged", "pending"])
            , ("/sinks/db-1.json", doc "db-1" (at 2) [applied "db" "db@3"] [])
            ]
        rows = Fleet.fold Fleet.defaultOptions t0 docs
    assertEqual "hosts in name order" ["db-1", "web-1", "web-2"] (fmap (.rowHost) rows)
    assertEqual "converged / errored / total" [(0, 0, 0), (1, 0, 2), (2, 1, 3)] [(r.rowConverged, r.rowErrored, r.rowNodes) | r <- rows]
    assertEqual "the stale flag past 60s; a clock ahead of the reader's is not stale" [False, True, False] (fmap (.rowStale) rows)
    assertEqual "ages" [-2, 90, 5] (fmap (.rowAge) rows)
    assertEqual "the label filter keeps every host carrying it" ["web-1", "web-2"] (fmap (.rowHost) (Fleet.fold Fleet.defaultOptions{Fleet.optLabel = Just "web"} t0 docs))
    -- what a host did not take: a document, and the binary that one names
    let kept = object ["state" .= ("kept" :: Text), "wanted" .= ("00" :: Text), "label" .= ("web" :: Text), "why" .= ("its check failed" :: Text)]
        refusing d = d{StatusSink.docRefused = [Serve.RefusedDocument "web" "00" "no signature" t0]}
        row d = Fleet.fold Fleet.defaultOptions t0 [("/sinks/x.json", d)]
        lastCell = fmap (Text.takeWhileEnd (/= '\t') . Fleet.renderRow) . row
        plain = doc "x" t0 [applied "web" "web@42"] []
    assertEqual "a refused document" ["refused"] (lastCell (refusing plain))
    assertEqual "a binary that is not taken" ["refused"] (lastCell plain{StatusSink.docBinary = Just kept})
    assertEqual "both flags" ["stale,refused"] (lastCell (refusing (doc "x" (at (-90)) [] [])))
    assertEqual "neither" [""] (lastCell plain)
    assertBool "and why" (all (any ("no signature" `Text.isInfixOf`) . (.rowRefused)) (row (refusing plain)))
    assertEqual "a label nobody carries" [] (Fleet.fold Fleet.defaultOptions{Fleet.optLabel = Just "nope"} t0 docs)
    assertEqual "a looser threshold" [False, False, False] (fmap (.rowStale) (Fleet.fold Fleet.defaultOptions{Fleet.optStale = 120} t0 docs))
    assertEqual
        "the line"
        "web-2\tfollowing\tweb=web@42@32ea59311d97,canary=canary@7@32ea59311d97\t2/3\t1\t5s\t"
        (Fleet.renderRow (rows !! 2))
    assertEqual
        "a stale line"
        "web-1\tfollowing\tweb=web@42@32ea59311d97\t1/2\t0\t90s\tstale"
        (Fleet.renderRow (rows !! 1))
    assertEqual "no nodes, a clock ahead" "db-1\tfollowing\tdb=db@3@32ea59311d97\t0/0\t0\t-2s\t" (Fleet.renderRow (rows !! 0))
    assertEqual "no labels renders as a dash" "-" (Text.splitOn "\t" (Fleet.renderRow (Fleet.rowOf Fleet.defaultOptions t0 "/x.json" (doc "x" t0 [] []))) !! 2)
    -- the JSON row carries the same fields
    case Fleet.rowValue (rows !! 1) of
        Object o -> do
            assertEqual "stale" (Just (Bool True)) (KeyMap.lookup "stale" o)
            assertEqual "host" (Just (String "web-1")) (KeyMap.lookup "host" o)
            assertEqual "converged" (Just (Number 1)) (KeyMap.lookup "converged" o)
        v -> assertFailure ("not an object: " <> show v)
