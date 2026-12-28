{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Runs the programs of "SreBox.SmallMachine.Programs" (@specs\/minimal-image.md@,
"A machine that runs what a declaration names"). Three things come together in
an 'Env':

* 'verifier' takes a declaration of the registry, or refuses it whole;
* 'programOp', for each program of it, has two nodes that do not stand on each
  other. @program@ fetches the declared version, checks and seals its files, and
  says that it is ready; a failure there leaves alone what runs. @program-keeper@
  is managed, and its text never changes, so that a new version does not restart
  the keeper: it is the one that starts, watches, and goes back;
* 'machineStatus' says what came of it.
-}
module SreBox.SmallMachine.Keeper (
    Env (..),
    Places (..),
    defaultPlaces,
    Runner (..),
    newEnv,
    verifier,
    remember,
    programOp,
    prepare,
    machineStatus,
    fetchInto,
    withinMachine,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (waitCatchSTM, withAsync)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (STM, TVar, atomically, modifyTVar', newTVarIO, orElse, readTVar, readTVarIO, registerDelay, retry, writeTVar)
import Control.Exception (SomeAsyncException, SomeException, bracket_, finally, fromException, throwIO, try)
import Control.Monad (forM, forM_, forever, unless, when)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (Value (..), eitherDecode)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Lazy as LByteString
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import Data.Time.Clock (UTCTime, getCurrentTime)
import GHC.Clock (getMonotonicTime)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types (statusCode)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removePathForcibly, renameFile)
import System.Exit (ExitCode (..))
import System.FilePath (makeRelative, (</>))
import System.IO (IOMode (WriteMode), stderr, withBinaryFile)
import System.Timeout (timeout)

import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Serve.StatusSink as StatusSink
import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Supervision (Restart (Always), Supervision (..), defaultSupervision, supervised)
import SreBox.SmallMachine.Programs
import SreBox.SmallMachine.Sealed (Mounts (..), Wanted (..), sealProblem, sealed)
import qualified SreBox.SmallMachine.Sealed as Sealed
import SreBox.SmallMachine.Store (Extent (..), Index (..), Memory (..), Store)
import qualified SreBox.SmallMachine.Store as Store

data Places = Places
    { place_programs :: FilePath
    -- ^ @NAME\/ID@ below it is a version's files
    , place_own :: FilePath
    -- ^ for salmon alone
    , place_statuses :: Text -> FilePath
    -- ^ where the runner of a program writes how it is
    }

defaultPlaces :: Places
defaultPlaces = Places "/run/salmon-programs" "/run/salmon-machine/own" (\n -> "/run/salmon-minimal/status-" <> Text.unpack n)

-- | What holds one program: PID 1 and the runner, or a stand-in for a test.
data Runner = Runner
    { runner_run :: Program -> FilePath -> FilePath -> IO ExitCode
    -- ^ the program, its declaration's file, its files; back when it ended.
    -- Interrupted, it ends the program
    , runner_stop :: Text -> IO ()
    -- ^ whatever runs under this name, a version from before this process too
    , runner_running :: Text -> IO Bool
    , runner_forget :: Text -> IO ()
    -- ^ nothing of it is to stay
    }

data State = State
    { st_envelope :: Maybe Text
    -- ^ the declaration in force
    , st_published :: Maybe UTCTime
    , st_declared :: Map Text Program
    , st_older :: [(Text, [Program])]
    , st_ready :: Map Text Program
    -- ^ whose files are there and checked
    , st_kept :: Map Text Kept
    , st_running :: Map Text Program
    , st_problems :: Map Text Text
    , st_refused :: Maybe RefusedDeclaration
    , st_store :: Maybe Text
    -- ^ why it does not keep what it should
    , st_runners :: Map Text Value
    , st_busy :: Set Text
    }

data Env = Env
    { env_registry :: Text
    , env_limits :: Limits
    , env_places :: Places
    , env_mounts :: Mounts
    , env_runner :: Runner
    , env_manager :: HTTP.Manager
    , env_store :: Maybe Store
    , env_retry_ms :: Int
    -- ^ before a version that has none to go back to is tried again; twice as
    -- long each time, up to thirty times
    , env_state :: TVar State
    , env_news :: TVar Bool
    , env_keeping :: MVar ()
    }

{- | From what was remembered, whose documents are looked at again, signature
included, by the function given: what it does not take is forgotten.
-}
newEnv :: Text -> Limits -> Places -> Mounts -> Runner -> HTTP.Manager -> Maybe Store -> Memory -> (Text -> IO (Either Text Follow.Document)) -> IO Env
newEnv registry limits places mounts runner manager store memory look = do
    now' <- traverse taken memory.memory_current
    older <- mapM (\t -> fmap (\(_, ps) -> (t, ps)) <$> taken t) memory.memory_older
    let current = either (const Nothing) Just =<< now'
        older' = [x | Right x <- older]
        believed = [programId p | p <- foldMap snd current <> foldMap snd older']
        kept k = k{kept_good = if maybe False (`elem` believed) k.kept_good then k.kept_good else Nothing}
        state =
            State
                { st_envelope = memory.memory_current <* current
                , st_published = Follow.docPublished . fst =<< current
                , st_declared = byName (foldMap snd current)
                , st_older = older'
                , st_ready = Map.empty
                , st_kept = Map.map kept memory.memory_programs
                , st_running = Map.empty
                , st_problems = Map.empty
                , st_refused = Nothing
                , st_store = Nothing
                , st_runners = Map.empty
                , st_busy = Set.empty
                }
    forM_ ([w | Just (Left w) <- [now']] <> [w | Left w <- older]) $ \why -> say ("a declaration that was kept is not believed: " <> why)
    Env registry limits places mounts runner manager store 10000 <$> newTVarIO state <*> newTVarIO True <*> newMVar ()
  where
    taken t = do
        r <- look t
        pure (r >>= \doc -> either (Left . Text.intercalate "; ") (Right . (,) doc) (declaration limits doc))

byName :: [Program] -> Map Text Program
byName ps = Map.fromList [(programName p, p) | p <- ps]

say :: Text -> IO ()
say t = Text.hPutStrLn stderr ("salmon-machine: " <> Text.map (\c -> if c == '\n' then ' ' else c) t)

change :: Env -> (State -> State) -> STM ()
change env f = modifyTVar' env.env_state f >> writeTVar env.env_news True

-- | Waits until it is so.
holds :: Bool -> STM ()
holds yes = if yes then pure () else retry

-------------------------------------------------------------------------------
-- The declaration

{- | On top of the signature's: the document is one of programs that this
machine can run, and is not older than the one in force. What it says is
remembered, or why it is refused.
-}
verifier :: Env -> Follow.Verifier -> Follow.Verifier
verifier env inner label digest bytes = do
    signed <- inner label digest bytes
    now <- readTVarIO env.env_state
    case signed >>= looked now of
        Left why -> do
            at <- getCurrentTime
            atomically (change env (\s -> s{st_refused = Just (RefusedDeclaration (Follow.unDigest digest) why at)}))
            pure (Left why)
        Right (doc, programs) -> do
            atomically . change env $ \s ->
                s
                    { st_envelope = Just envelope
                    , st_published = doc.docPublished
                    , st_declared = byName programs
                    , st_older = [(e, Map.elems s.st_declared) | Just e <- [s.st_envelope], e /= envelope] <> filter ((/= envelope) . fst) s.st_older
                    , st_refused = Nothing
                    }
            remember env
            pure signed
  where
    envelope = Text.decodeUtf8Lenient (LByteString.toStrict bytes)
    looked now inside = do
        when (LByteString.length bytes > 128 * 1024) $ Left "longer than the 128 KiB a machine can remember"
        doc <- either (Left . Text.pack) Right (eitherDecode inside)
        programs <- either (Left . Text.intercalate "; ") Right (declaration env.env_limits doc)
        case (doc.docPublished, now.st_published) of
            (Just new, Just old) | new < old -> Left ("older than the declaration in force: published " <> tshow new <> ", and that one " <> tshow old)
            _ -> pure (doc, programs)

-- | Every version whose declaration is remembered.
known :: State -> Map Text Program
known s = Map.fromList [(programId p, p) | p <- foldMap snd s.st_older <> Map.elems s.st_declared]

-- | Write down what has to outlive this process, and, on the store, the machine.
remember :: Env -> IO ()
remember env = withMVar env.env_keeping $ \_ -> do
    s <- atomically $ do
        modifyTVar' env.env_state $ \s ->
            let here = map programId (Map.elems s.st_declared)
                good = [g | k <- Map.elems s.st_kept, Just g <- [k.kept_good], g `notElem` here]
             in s{st_older = [(e, ps) | (e, ps) <- s.st_older, any ((`elem` good) . programId) ps]}
        readTVar env.env_state
    let memory = Memory s.st_envelope (map fst s.st_older) s.st_kept
        good = mapMaybe (\k -> (`Map.lookup` known s) =<< k.kept_good) (Map.elems s.st_kept)
        wanted = nub (good <> Map.elems s.st_declared)
        there = nub (good <> Map.elems s.st_ready)
    written <- tried $ do
        createDirectoryIfMissing True env.env_places.place_own
        LByteString.writeFile (file <> ".new") (Aeson.encode memory)
        renameFile (file <> ".new") file
        files <- forM there $ \p -> do
            let dir = directoryOf env p
            whole <- env.env_mounts.mountHow dir
            pure [(f.pfile_sha256, f.pfile_size, dir </> below f) | whole == Sealed.ReadOnly True, f <- p.program_files]
        maybe (pure (Right ())) (\store -> Store.save store memory [f.pfile_sha256 | p <- wanted, f <- p.program_files] (concat files)) env.env_store
    let problem = either (Just . tshow) (either Just (const Nothing)) written
    when (problem /= s.st_store) $ do
        forM_ problem (say . ("not kept: " <>))
        atomically (change env (\x -> x{st_store = problem}))
  where
    file = env.env_places.place_own </> "memory.json"

-------------------------------------------------------------------------------
-- The files

directoryOf :: Env -> Program -> FilePath
directoryOf env p = env.env_places.place_programs </> Text.unpack (programName p) </> Text.unpack (Text.take 32 (programId p))

below :: ProgramFile -> FilePath
below f = makeRelative "/job" f.pfile_path

wantedOf :: Program -> [Wanted]
wantedOf p = [Wanted (below f) f.pfile_sha256 f.pfile_size f.pfile_executable | f <- p.program_files]

-- | Have a version's files, sealed; from the store, or from the registry.
prepare :: Env -> Program -> IO FilePath
prepare env p = do
    alone . sealed env.env_mounts dir (wantedOf p) $ \w path -> do
        stored <- maybe (pure False) (fromStore w path) env.env_store
        unless stored $ fetchInto env.env_manager (env.env_registry <> "/programs/" <> w.wanted_sha256) w.wanted_size path
    pure dir
  where
    dir = directoryOf env p
    i = programId p
    -- the node and the keeper may both want them
    alone = bracket_ (atomically (readTVar env.env_state >>= \s -> holds (Set.notMember i s.st_busy) >> busy (Set.insert i))) (atomically (busy (Set.delete i)))
    busy f = modifyTVar' env.env_state (\s -> s{st_busy = f s.st_busy})
    fromStore w path store = do
        r <- tried $ do
            index <- Store.readIndex store
            case [e | e <- foldMap (.index_files) index, e.extent_sha256 == w.wanted_sha256, e.extent_size == w.wanted_size] of
                [] -> pure False
                e : _ -> do
                    ctx <- newIORef SHA256.init
                    withBinaryFile path WriteMode $ \h -> Store.readExtent store e $ \bytes -> modifyIORef' ctx (`SHA256.update` bytes) >> ByteString.hPut h bytes
                    digest <- Text.decodeUtf8 . Base16.encode . SHA256.finalize <$> readIORef ctx
                    unless (digest == w.wanted_sha256) $ say ("the store: " <> w.wanted_sha256 <> " is not what it was")
                    pure (digest == w.wanted_sha256)
        either (\e -> say ("the store: " <> tshow e) >> pure False) pure r

{- | What went wrong here. Being told to stop is not: it goes on to whoever
runs this, or a program would be started again by a keeper that is let go.
-}
tried :: IO a -> IO (Either SomeException a)
tried act = try act >>= either passOn (pure . Right)
  where
    passOn e = if isJust (fromException e :: Maybe SomeAsyncException) then throwIO e else pure (Left e)

{- | A URL's body into a file, which is given up as soon as it is longer than it
should be. What it is, is looked at once it cannot change any more.
-}
fetchInto :: HTTP.Manager -> Text -> Int -> FilePath -> IO ()
fetchInto manager url size path = do
    request <- HTTP.parseRequest (Text.unpack url)
    done <- timeout 600000000 $ HTTP.withResponse request{HTTP.redirectCount = 0, HTTP.decompress = const False} manager $ \response -> do
        let code = statusCode (HTTP.responseStatus response)
        unless (code == 200) $ failed ("answered " <> tshow code)
        withBinaryFile path WriteMode $ \h ->
            let go n = do
                    bytes <- HTTP.brRead (HTTP.responseBody response)
                    let n' = n + ByteString.length bytes
                    when (n' > size) $ failed ("is longer than the " <> tshow size <> " bytes that are declared")
                    unless (ByteString.null bytes) $ ByteString.hPut h bytes >> go n'
             in go 0
    when (isNothing done) $ failed "took more than ten minutes"
  where
    failed why = throwIO (userError (Text.unpack (url <> " " <> why)))

-- | Take away the versions of a program that nothing needs.
sweep :: Env -> Text -> IO ()
sweep env name = do
    s <- readTVarIO env.env_state
    let kept = Map.findWithDefault (Kept Nothing Nothing) name s.st_kept
        needed = inUse (programId <$> Map.lookup name s.st_ready) kept <> [programId p | p <- mapMaybe (Map.lookup name) [s.st_declared, s.st_running]]
        dir = env.env_places.place_programs </> Text.unpack name
    there <- doesDirectoryExist dir
    when there $ do
        versions <- listDirectory dir
        forM_ versions $ \v -> unless (any (Text.isPrefixOf (Text.pack v)) needed) (remove env (dir </> v))

remove :: Env -> FilePath -> IO ()
remove env dir = do
    how <- env.env_mounts.mountHow dir
    unless (how == Sealed.NotMounted) $ env.env_mounts.mountGone dir
    removePathForcibly dir

-------------------------------------------------------------------------------
-- The nodes

programOp :: Env -> Program -> Op
programOp env p =
    op "machine-program" (deps [wanted, keeper]) $ \actions ->
        actions{help = "runs " <> name <> " as the declaration says", ref = mkRef "machine-program" name}
  where
    name = programName p
    wanted =
        op "program" nodeps $ \actions ->
            actions
                { help = "has the files of the program " <> name <> ", checked and sealed"
                , notes = ["version " <> p.program_version, "declaration: " <> Text.decodeUtf8 (LByteString.toStrict (Aeson.encode p))]
                , ref = mkRef "machine-program-files" name
                , check = do
                    s <- readTVarIO env.env_state
                    how <- env.env_mounts.mountHow (directoryOf env p)
                    if Map.lookup name s.st_ready /= Just p || how /= Sealed.ReadOnly True
                        then pure (Failure "not there")
                        else maybe Success Failure <$> sealProblem (directoryOf env p) (wantedOf p)
                , up = do
                    r <- tried (prepare env p)
                    case r of
                        Left e -> do
                            atomically (change env (\s -> s{st_problems = Map.insert name (tshow e) s.st_problems}))
                            throwIO e
                        Right _ -> do
                            atomically (change env (\s -> s{st_ready = Map.insert name p s.st_ready, st_problems = Map.delete name s.st_problems}))
                            remember env
                            sweep env name
                , down = do
                    atomically . change env $ \s ->
                        s{st_ready = Map.delete name s.st_ready, st_kept = Map.delete name s.st_kept, st_running = Map.delete name s.st_running, st_problems = Map.delete name s.st_problems, st_runners = Map.delete name s.st_runners}
                    env.env_runner.runner_stop name
                    env.env_runner.runner_forget name
                    -- all of them, whatever is declared by now
                    let dir = env.env_places.place_programs </> Text.unpack name
                    there <- doesDirectoryExist dir
                    when there $ listDirectory dir >>= mapM_ (remove env . (dir </>))
                    removePathForcibly dir
                    remember env
                }
    keeper =
        op "program-keeper" nodeps $ \actions ->
            actions
                { help = "keeps the program " <> name <> " running, in the last version that was well"
                , ref = mkRef "machine-program-keeper" name
                , managed = Just (const (keep env name))
                , up = throwIO (userError "a program is kept running by the supervisor alone")
                , dynamics = supervised defaultSupervision{supRestart = Always} : actions.dynamics
                }

-- | What to run now.
choice :: Env -> Text -> STM (Maybe (Mode, Program))
choice env name = do
    s <- readTVar env.env_state
    let kept = Map.findWithDefault (Kept Nothing Nothing) name s.st_kept
        ready = Map.lookup name s.st_ready
        find i = case ready of
            Just p | programId p == i -> Just p
            _ -> Map.lookup i (known s)
    pure $ do
        (mode, i) <- choose (programId <$> ready) kept
        (,) mode <$> find i

keep :: Env -> Text -> IO a
keep env name = do
    tries <- newIORef (Nothing, 0 :: Int)
    forever $ do
        (mode, p) <- atomically (choice env name >>= maybe retry pure)
        let i = programId p
        (before, n) <- readIORef tries
        let n' = if before == Just i then n + 1 else 0
        writeIORef tries (Just i, n')
        when (mode == Again) $ wait i (min 30 (2 ^ min 5 (max 0 (n' - 1))) * env.env_retry_ms)
        still <- atomically (choice env name)
        when (fmap (programId . snd) still == Just i) $ do
            r <- tried (runOnce env name mode p)
            case r of
                Right () -> pure ()
                Left e -> do
                    say (name <> " " <> p.program_version <> ": " <> tshow e)
                    atomically (change env (\s -> s{st_problems = Map.insert name (tshow e) s.st_problems}))
                    wait i 1000
  where
    wait i ms = do
        timer <- registerDelay (ms * 1000)
        atomically $ do
            over <- readTVar timer
            other <- (/= Just i) . fmap (programId . snd) <$> choice env name
            holds (over || other)

-- | One start of one version: until it ends, or another is to run.
runOnce :: Env -> Text -> Mode -> Program -> IO ()
runOnce env name mode0 p = do
    dir <- prepare env p
    let spec = env.env_places.place_own </> ("run-" <> Text.unpack name <> ".json")
    createDirectoryIfMissing True env.env_places.place_own
    LByteString.writeFile spec (Aeson.encode p.program_run)
    running <- env.env_runner.runner_running name
    before <- status
    -- one from before this process may be another version
    when (running && fmap fst before /= Just i) $ env.env_runner.runner_stop name
    unless (running && fmap fst before == Just i) $ removePathForcibly statusFile
    say (name <> ": " <> p.program_version <> (if mode0 == Settled then "" else ", on trial"))
    atomically (change env (\s -> s{st_running = Map.insert name p s.st_running, st_runners = Map.delete name s.st_runners}))
    begun <- getMonotonicTime
    flip finally (atomically (change env (\s -> s{st_running = Map.delete name s.st_running}))) $
        withAsync (env.env_runner.runner_run p spec dir) $ \service ->
            let look mode = do
                    timer <- registerDelay 100000
                    event <-
                        atomically $
                            (Just . Just <$> waitCatchSTM service)
                                `orElse` (choice env name >>= \c -> if fmap (programId . snd) c /= Just i then pure Nothing else retry)
                                `orElse` (readTVar timer >>= holds >> pure (Just Nothing))
                    now <- getMonotonicTime
                    seen <- status
                    let own = if fmap fst seen == Just i then snd <$> seen else Nothing
                    atomically $ do
                        s <- readTVar env.env_state
                        when (Map.lookup name s.st_runners `differs` own) $ change env (\x -> x{st_runners = maybe id (Map.insert name) own x.st_runners})
                    let health = jobField "health" =<< own
                        late = now - begun > fromIntegral p.program_healthy_within_ms / 1000
                    case event of
                        Nothing -> say (name <> ": " <> p.program_version <> " makes way")
                        Just (Just ended) -> do
                            unless (mode == Settled) . turned mode . NotWell $ "it ended: " <> fromMaybe (either tshow tshow ended) (jobField "last_end" =<< own)
                            -- whoever starts it again has its own patience
                            threadDelay 100000
                        Just Nothing
                            | mode /= Settled
                            , health == Just "good" || (late && health == Just "none") -> do
                                turned mode Well
                                look Settled
                            | mode /= Settled, late -> turned mode (NotWell ("not healthy within " <> tshow p.program_healthy_within_ms <> " ms"))
                            | otherwise -> look mode
             in look mode0
  where
    i = programId p
    statusFile = env.env_places.place_statuses name
    status = do
        there <- doesFileExist statusFile
        bytes <- if there then either (const "") id <$> tried (ByteString.readFile statusFile) else pure ""
        pure $ case Aeson.decodeStrict bytes of
            Just (Object o) | Just (String v) <- KeyMap.lookup "version" o, Just s <- KeyMap.lookup "status" o -> Just (v, s)
            _ -> Nothing
    turned mode outcome = do
        say $ name <> ": " <> p.program_version <> case outcome of
            Well -> " is well"
            NotWell why -> " is given up: " <> why
        atomically . change env $ \s ->
            s
                { st_kept = Map.insert name (after mode (i, p.program_version) outcome (Map.findWithDefault (Kept Nothing Nothing) name s.st_kept)) s.st_kept
                , st_problems = Map.delete name s.st_problems
                }
        remember env
        when (outcome == Well) (sweep env name)
    -- its numbers change all the time, and are no news
    differs a b = fmap job a /= fmap job b
    job v = case v of Object o -> KeyMap.lookup "job" o; _ -> Nothing

jobField :: Key.Key -> Value -> Maybe Text
jobField k v = case v of
    Object o | Just (Object j) <- KeyMap.lookup "job" o, Just (String t) <- KeyMap.lookup k j -> Just t
    _ -> Nothing

-------------------------------------------------------------------------------
-- The status

machineStatus :: Env -> StatusSink.MachineStatus
machineStatus env =
    StatusSink.MachineStatus
        { StatusSink.machineStatus = do
            s <- readTVarIO env.env_state
            let names = Map.keys (s.st_declared <> s.st_running)
                seen n = do
                    p <- Map.lookup n (s.st_declared <> s.st_running)
                    pure (Seen p (Map.findWithDefault (Kept Nothing Nothing) n s.st_kept) (Map.lookup n s.st_running) (Map.lookup n s.st_problems) (Map.lookup n s.st_runners))
            pure (machineValue (mapMaybe seen names) s.st_refused (if isNothing env.env_store then Just "there is none" else s.st_store))
        , StatusSink.machineChanged = readTVar env.env_news >>= holds >> writeTVar env.env_news False
        }

-- | What programs may use of a machine's memory, given its @\/proc\/meminfo@:
-- all but 96 MiB, for the kernel and salmon.
withinMachine :: Text -> Int
withinMachine text = case [n | l <- Text.lines text, "MemTotal:" : n : _ <- [Text.words l]] of
    n : _ | [(kib, "")] <- reads (Text.unpack n) -> max 0 ((kib - 96 * 1024) * 1024)
    _ -> 0

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
