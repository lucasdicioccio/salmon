{-# LANGUAGE OverloadedStrings #-}

{- | @llama-server@ (llama.cpp) serving an __embedding model__, so text can be
turned into the vectors of a @vector(N)@ column ("Salmon.Builtin.Nodes.PgVector").
Text only; the image-and-text counterpart is a different builtin. The same
server for __chat__ is @SreBox.LlmServer@ (@salmon-ops-recipes@), which uses the
release, the model and the requests of this module.

Nodes, in dependency order: 'llamaInstall' (a pinned release archive),
'llamaModel' (a GGUF file with a pinned sha256), then the server in one of
two run modes, and 'llamaReady' to wait for it.

What running build b11195 with a bge-small model showed, which the code is
shaped by:

* @GET \/health@ needs no key and answers @{"status":"ok"}@; refused
  connections are what one sees before it listens. @POST \/v1\/embeddings@
  wants the key when @--api-key-file@ is given (@401@ otherwise) and answers
  @data[0].embedding@, a list of as many numbers as the model has dimensions.
* @--pooling@ is passed explicitly rather than left to the model's default,
  because the vectors an index holds are only comparable with ones produced
  the same way.
* The release archive is a @tar.gz@ whose one top directory is
  @llama-\<build\>@ and whose binary finds its libraries through
  @RUNPATH=$ORIGIN@, so it runs from where it was extracted with no
  environment.

= The check is the dimension

Being up is not the question; producing vectors the column can hold is.
'llamaCheck' asks @\/health@, then embeds a fixed string and compares the
length of the answer with 'lsDimension'. A model swapped for one with another
width, which would make every later insert fail, is a 'Failure' naming both.
pgvector's indexes take at most 2000 dimensions for a @vector@ (4000 for
@halfvec@); a declared dimension above that is put in the node's notes.

= Two run modes

'llamaServerDaemon' is a process salmon owns (@Nodes/Daemon@): it comes up
only under @run serve@, and a one-shot @run up@ refuses it rather than
pretending. That is the mode for demos and tests. 'llamaServerSystemd' is a
unit for a host that should keep it, followed by 'llamaReady' (a model takes
seconds to load and @systemctl restart@ returns at once).

= Exposure

Loopback by default. The key is read from a file and never appears in argv
(nor in the @curl@ that checks the server: its configuration goes to @curl@
on stdin). A unix socket path is an option for owner-only access.

@llama-server@ given a key file with no key in it (empty, blank lines,
comments) says nothing and __asks nobody for one__. So with 'lsApiKeyFile' the
server is started through 'keyGuard', at every start and in both run modes:
such a file, or one that cannot be read, starts nothing and says why.
-}
module Salmon.Builtin.Nodes.LlamaServer (
    LlamaRelease (..),
    llamaInstall,
    llamaBinary,
    ModelFile (..),
    llamaModel,
    ggufModel,
    Pooling (..),
    Listen (..),
    LlamaServer (..),
    defaultLlamaServer,
    serverArgs,
    serverCommand,
    serverUnit,
    llamaServerDaemon,
    llamaServerSystemd,
    llamaReady,
    llamaCheck,
    llamaEmbed,

    -- * A key file with no key in it
    keyGuard,
    firstKey,
    keyInFile,

    -- * Pieces, exposed for tests
    interpretHealth,
    interpretEmbedding,
    embeddingRequest,
    parseEmbedding,
    dimensionNote,
    curlConfig,
    curlRequest,
    splitStatus,
    curlBase,
    sha256File,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, throwIO, try)
import Control.Monad (unless, when)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as TextError
import GHC.IO.Exception (ExitCode (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, removePathForcibly, renameFile)
import System.FilePath (takeDirectory, (</>))
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (proc)
import Text.Printf (printf)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Daemon as Daemon
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.KeptAtShutdown (keptAtShutdown)
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------

-- | A pinned release: the build tag, the archive and the sha256 it must have
-- (GitHub shows it as the asset's digest), and where it is extracted.
data LlamaRelease = LlamaRelease
    { llamaBuild :: Text
    -- ^ @b11195@
    , llamaArchiveUrl :: Text
    , llamaArchiveSha256 :: Text
    , llamaInstallDir :: FilePath
    -- ^ the archive's @llama-\<build\>\/@ lands inside this
    }
    deriving (Eq, Show)

-- | Where the binary is after 'llamaInstall'.
llamaBinary :: LlamaRelease -> FilePath
llamaBinary rel = llamaInstallDir rel </> ("llama-" <> Text.unpack (llamaBuild rel)) </> "llama-server"

{- | Download, refuse unless the sha256 matches, extract. @check@ asks the
binary its build number; @down@ removes the extracted directory (which this
node made, and nothing else lives in).
-}
llamaInstall :: LlamaRelease -> Op
llamaInstall rel =
    op "llama-install" nodeps $ \actions ->
        actions
            { help = "installs llama.cpp " <> rel.llamaBuild
            , notes = ["pinned sha256: " <> rel.llamaArchiveSha256, "from " <> rel.llamaArchiveUrl]
            , ref = mkRef "llama-install" (rel.llamaBuild, rel.llamaInstallDir)
            , check = do
                there <- doesFileExist (llamaBinary rel)
                if not there
                    then pure (Failure ("no binary at " <> Text.pack (llamaBinary rel)))
                    else do
                        (code, out, _) <- readCreateProcessWithExitCode (proc (llamaBinary rel) ["--version"]) ""
                        let said = decode out
                        pure $ case code of
                            ExitSuccess | ("build " <> Text.drop 1 rel.llamaBuild <> ",") `Text.isInfixOf` said -> Success
                            _ -> Failure ("the binary is not " <> rel.llamaBuild)
            , up = do
                let archive = rel.llamaInstallDir </> ("llama-" <> Text.unpack rel.llamaBuild <> ".tar.gz.part")
                createDirectoryIfMissing True rel.llamaInstallDir
                _ <- run' "curl" ["-fsSL", "-o", archive, Text.unpack rel.llamaArchiveUrl]
                actual <- sha256File archive
                when (Text.toLower rel.llamaArchiveSha256 /= actual) $ do
                    removeFile archive
                    ioError (userError ("llama.cpp archive has sha256 " <> Text.unpack actual <> ", expected " <> Text.unpack rel.llamaArchiveSha256))
                _ <- run' "tar" ["xzf", archive, "--no-same-owner", "-C", rel.llamaInstallDir]
                removeFile archive
            , down = removePathForcibly (takeDirectory (llamaBinary rel))
            , -- borderline, kept at shutdown too (owner's answer on #442)
              dynamics = [keptAtShutdown]
            }

-------------------------------------------------------------------------------

-- | A GGUF model with the sha256 it must have. Models are large, so this is
-- normally provisioned by somebody else; 'modelUrl' lets the node fetch it once.
data ModelFile = ModelFile
    { modelPath :: FilePath
    , modelSha256 :: Text
    , modelUrl :: Maybe Text
    }
    deriving (Eq, Show)

{- | @check@ hashes the file (streamed: a model is gigabytes). @up@ fetches to
a @.part@ file, verifies, and renames, or says the model has to be
provisioned. @down@ leaves it: a model is expensive to get back and is
not something this node made unless it fetched it.
-}
llamaModel :: ModelFile -> Op
llamaModel = ggufModel "llama-model"

{- | 'llamaModel' under another kind of 'Ref', for the other builtins that
take a pinned GGUF file ("Salmon.Builtin.Nodes.ClipCpp"). The kind is the
node's name and its 'Ref' tag, so one path declared for two tools is two
nodes.
-}
ggufModel :: Text -> ModelFile -> Op
ggufModel kind m =
    op kind nodeps $ \actions ->
        actions
            { help = "GGUF model at " <> Text.pack m.modelPath
            , notes = ["pinned sha256: " <> m.modelSha256, "down leaves the file"]
            , ref = mkRef kind m.modelPath
            , check = do
                there <- doesFileExist m.modelPath
                if not there
                    then pure (Failure ("missing: " <> Text.pack m.modelPath))
                    else do
                        actual <- sha256File m.modelPath
                        pure (if actual == Text.toLower m.modelSha256 then Success else Failure ("sha256 differs: " <> Text.pack m.modelPath))
            , up = case m.modelUrl of
                Nothing -> ioError (userError ("model " <> m.modelPath <> " is missing or is not the pinned one, and no url was given to fetch it"))
                Just url -> do
                    let part = m.modelPath <> ".part"
                    createDirectoryIfMissing True (takeDirectory m.modelPath)
                    _ <- run' "curl" ["-fsSL", "-o", part, Text.unpack url]
                    actual <- sha256File part
                    unless (actual == Text.toLower m.modelSha256) $ do
                        removeFile part
                        ioError (userError ("model has sha256 " <> Text.unpack actual <> ", expected " <> Text.unpack m.modelSha256))
                    renameFile part m.modelPath
            , down = pure ()
            }

-- | Streamed, lower-case hex.
sha256File :: FilePath -> IO Text
sha256File path = hex . SHA256.hashlazy <$> LByteString.readFile path

hex :: ByteString.ByteString -> Text
hex = Text.pack . concatMap (printf "%02x") . ByteString.unpack

-------------------------------------------------------------------------------

data Pooling = PoolNone | PoolMean | PoolCls | PoolLast | PoolRank
    deriving (Eq, Show)

poolingArg :: Pooling -> Text
poolingArg p = case p of
    PoolNone -> "none"
    PoolMean -> "mean"
    PoolCls -> "cls"
    PoolLast -> "last"
    PoolRank -> "rank"

data Listen
    = -- | 127.0.0.1 on this port
      Loopback Int
    | -- | another address; exposing it is the caller's decision
      Address Text Int
    | -- | a unix socket path (owner-only access)
      UnixSocket FilePath
    deriving (Eq, Show)

data LlamaServer = LlamaServer
    { lsName :: Text
    -- ^ identity of the node (and the unit's name)
    , lsRelease :: LlamaRelease
    , lsModel :: ModelFile
    , lsDimension :: Int
    -- ^ what the model must produce, i.e. the @vector(N)@ it feeds
    , lsPooling :: Pooling
    , lsListen :: Listen
    , lsApiKeyFile :: Maybe FilePath
    -- ^ keys, one per line; also what the check authenticates with. A file
    -- with no key in it starts no server ('keyGuard').
    , lsContext :: Maybe Int
    , lsThreads :: Maybe Int
    , lsUser :: Text
    -- ^ the systemd unit's @User=@ (unused by the daemon mode)
    }
    deriving (Eq, Show)

-- | Loopback on 8080, no key, the model's own context and thread count, run as root.
defaultLlamaServer :: Text -> LlamaRelease -> ModelFile -> Int -> Pooling -> LlamaServer
defaultLlamaServer name rel model dim pooling =
    LlamaServer name rel model dim pooling (Loopback 8080) Nothing Nothing Nothing "root"

-- | The arguments after the binary. The key's /path/ only.
serverArgs :: LlamaServer -> [Text]
serverArgs s =
    mconcat
        [ ["-m", Text.pack s.lsModel.modelPath, "--embedding", "--pooling", poolingArg s.lsPooling]
        , case s.lsListen of
            Loopback p -> ["--host", "127.0.0.1", "--port", tshow p]
            Address h p -> ["--host", h, "--port", tshow p]
            UnixSocket path -> ["--host", Text.pack path]
        , maybe [] (\f -> ["--api-key-file", Text.pack f]) s.lsApiKeyFile
        , maybe [] (\n -> ["-c", tshow n]) s.lsContext
        , maybe [] (\n -> ["-t", tshow n]) s.lsThreads
        ]

{- | What is started: the program and its arguments. With a key file, a shell
that runs 'keyGuard' and then becomes the server (@exec@), so the process, its
signals and its exit code are the server's. Without one, the server itself.
-}
serverCommand :: LlamaServer -> (FilePath, [Text])
serverCommand s = case s.lsApiKeyFile of
    Nothing -> (binary, serverArgs s)
    Just f -> ("/bin/sh", ["-c", keyGuard <> "; shift 2; exec \"$@\"", "sh", Text.pack f, Text.pack f, Text.pack binary] <> serverArgs s)
  where
    binary = llamaBinary s.lsRelease

-------------------------------------------------------------------------------

{- | A line of shell that ends the script, with the reason on stderr, unless the
file @$1@ has a key in it; @$2@ is the path to name (the file as its owner knows
it). What is in the file is never said. It refuses when it cannot tell. The
same question as 'firstKey'.

A line counts when @llama-server@ takes it for a key (not empty, no @#@ first)
and when it is not blank: a key of spaces is one that nobody can send.
-}
keyGuard :: Text
keyGuard = "LC_ALL=C grep -aEq '^[^#[:space:]]|^[[:space:]]+[^[:space:]]' \"$1\" || { echo \"not started: no key can be read in $2, and the server would answer everybody\" >&2; exit 78; }"

-- | The first key of a key file's bytes, without the space around it.
firstKey :: ByteString.ByteString -> Maybe Text
firstKey = fmap (Text.strip . decode) . find isKey . C8.lines
  where
    isKey line = not ("#" `ByteString.isPrefixOf` line) && C8.any (`notElem` (" \t\v\f\r" :: String)) line

-- | 'firstKey' of a file, or what is wrong with the file, without what is in it.
keyInFile :: FilePath -> IO (Either Text Text)
keyInFile path = do
    got <- try (ByteString.readFile path) :: IO (Either IOException ByteString.ByteString)
    pure $ case got of
        Left _ -> Left ("the key file " <> Text.pack path <> " cannot be read")
        Right bytes -> maybe (Left ("the key file " <> Text.pack path <> " has no key in it: the server would answer everybody")) Right (firstKey bytes)

-- | Set when the dimension is beyond what pgvector indexes.
dimensionNote :: Int -> Maybe Text
dimensionNote n
    | n > 4000 = Just (tshow n <> " dimensions exceeds what pgvector can index at all (4000 for halfvec): truncate the vectors")
    | n > 2000 = Just (tshow n <> " dimensions exceeds the 2000 pgvector indexes for a vector: use halfvec, or truncate")
    | otherwise = Nothing

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-------------------------------------------------------------------------------

{- | A process salmon owns, kept running by @run serve@ (see
"Salmon.Builtin.Nodes.Daemon"). Its @check@ is 'llamaCheck', so the tending
loop notices a server that is up but wrong.
-}
llamaServerDaemon :: Reporter Daemon.Report -> LlamaServer -> Op
llamaServerDaemon r s =
    op "llama-server" (deps [llamaInstall s.lsRelease, llamaModel s.lsModel]) $ \actions ->
        actions
            { help = "keeps llama-server " <> s.lsName <> " running"
            , notes = maybe [] pure (dimensionNote s.lsDimension)
            , ref = mkRef "llama-server" s.lsName
            , managed = Just (Daemon.runDaemon r d)
            , check = llamaCheck s
            , up = throwIO (Daemon.NeedsSupervisor s.lsName)
            , down = pure ()
            }
  where
    d = Daemon.defaultDaemon ("llama-server-" <> s.lsName) (proc command (map Text.unpack arguments))
    (command, arguments) = serverCommand s

{- | A systemd unit that keeps it, then 'llamaReady' on top: depend on the
returned node to depend on a server that produces vectors.

With a key file, one node more: it refuses a file with no key in it before the
service is touched. A server that runs goes on as it is; if it was started on
such a file by a version without 'keyGuard', it goes on __open__ until there is
a key and this is applied again.
-}
llamaServerSystemd :: Reporter Systemd.Report -> Track' (Binary "systemctl") -> LlamaServer -> Op
llamaServerSystemd r systemctl s =
    llamaReady s 120 `inject` Systemd.systemdService r systemctl trackConfig (serverUnit s)
  where
    trackConfig :: Track' Systemd.Config
    trackConfig = Track $ \_ ->
        op "llama-server-prerequisites" (deps ([llamaInstall s.lsRelease, llamaModel s.lsModel] <> [llamaKey s f | Just f <- [s.lsApiKeyFile]])) $ \actions ->
            actions{ref = mkRef "llama-server-prerequisites" s.lsName}

llamaKey :: LlamaServer -> FilePath -> Op
llamaKey s f =
    op "llama-server-key" nodeps $ \actions ->
        actions
            { help = "the key file of llama-server " <> s.lsName <> " has a key"
            , notes = ["at " <> Text.pack f <> ", made and kept by somebody else"]
            , ref = mkRef "llama-server-key" s.lsName
            , check = either Failure (const Success) <$> keyInFile f
            , up = either (ioError . userError . Text.unpack) (const (pure ())) =<< keyInFile f
            }

-- | The unit 'llamaServerSystemd' installs.
serverUnit :: LlamaServer -> Systemd.Config
serverUnit s =
    Systemd.Config
        Systemd.System
        "/etc/systemd/system"
        ("salmon-llama-server-" <> s.lsName <> ".service")
        (Systemd.Unit ("llama-server from Salmon (" <> s.lsName <> ")") "network-online.target")
        ( Systemd.Service
            Systemd.Simple
            s.lsUser
            s.lsUser
            "077"
            (Systemd.Start command arguments)
            Systemd.OnFailure
            Systemd.Process
            (llamaInstallDir s.lsRelease)
            Systemd.noHardening
        )
        (Systemd.Install "multi-user.target")
  where
    -- systemd reads a $ as a variable of its own, also within quotes
    (command, arguments) = case serverCommand s of
        (shell, "-c" : script : rest) -> (shell, "-c" : Text.replace "$" "$$" script : rest)
        other -> other

{- | Waits (up to this many seconds) for 'llamaCheck' to pass. For after
something that starts the server and returns before it can answer.
-}
llamaReady :: LlamaServer -> Int -> Op
llamaReady s seconds =
    op "llama-server-ready" nodeps $ \actions ->
        actions
            { help = "llama-server " <> s.lsName <> " produces " <> tshow s.lsDimension <> "-dimensional vectors"
            , notes = maybe [] pure (dimensionNote s.lsDimension)
            , ref = mkRef "llama-server-ready" s.lsName
            , check = llamaCheck s
            , up = wait seconds
            }
  where
    wait n = do
        verdict <- llamaCheck s
        case verdict of
            Success -> pure ()
            Failure why | n <= 0 -> ioError (userError ("llama-server " <> Text.unpack s.lsName <> " is not producing vectors: " <> Text.unpack why))
            _ | n <= 0 -> ioError (userError ("llama-server " <> Text.unpack s.lsName <> " could not be checked in time"))
            _ -> threadDelay 1000000 >> wait (n - 1 :: Int)

-------------------------------------------------------------------------------

{- | @GET \/health@, then embed a fixed string and compare the vector's length
with the declared dimension. A key file with no key in it is a 'Failure',
whatever answers.
-}
llamaCheck :: LlamaServer -> IO CheckResult
llamaCheck s = traverse keyInFile s.lsApiKeyFile >>= either (pure . Failure) (checkWith s) . sequence

checkWith :: LlamaServer -> Maybe Text -> IO CheckResult
checkWith s key = do
    (hcode, hout, _) <- curl (curlConfig s.lsListen "/health" Nothing key)
    let health = interpretHealth hcode (statusOf (decode hout))
    case health of
        Success -> do
            (ecode, eout, _) <- curl (curlConfig s.lsListen "/v1/embeddings" (Just "{\"input\":\"salmon\"}") key)
            pure $ case ecode of
                ExitSuccess -> let (body, status) = splitStatus (decode eout) in interpretEmbedding s.lsDimension status body
                ExitFailure _ -> Unknown
        other -> pure other
  where
    curl cfg = readCreateProcessWithExitCode (proc "curl" curlBase) (Text.encodeUtf8 cfg)

{- | The vector of one text, from a running server, or why there is none: what
a loader calls (the counterpart of "Salmon.Builtin.Nodes.ClipCpp"'s @embed@).
The text is in the request body, which goes to @curl@ on stdin with the key,
so neither is on a command line. A vector of another width than
'lsDimension' is refused here rather than at the insert.
-}
llamaEmbed :: LlamaServer -> Text -> IO (Either Text [Double])
llamaEmbed s text = traverse keyInFile s.lsApiKeyFile >>= either (pure . Left) (embedWith s text) . sequence

embedWith :: LlamaServer -> Text -> Maybe Text -> IO (Either Text [Double])
embedWith s text key = do
    (code, out, err) <- readCreateProcessWithExitCode (proc "curl" curlBase) (Text.encodeUtf8 (curlConfig s.lsListen "/v1/embeddings" (Just (embeddingRequest text)) key))
    pure $ case code of
        ExitFailure n -> Left ("curl exited with " <> tshow n <> ": " <> Text.take 300 (Text.strip (decode err)))
        ExitSuccess -> case splitStatus (decode out) of
            (body, 200) -> parseEmbedding s.lsDimension body
            (_, status) -> Left ("llama-server answered " <> tshow status)

-- | The JSON body of @POST \/v1\/embeddings@ for one input.
embeddingRequest :: Text -> Text
embeddingRequest text = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (Aeson.object ["input" Aeson..= text])))

-- | @data[0].embedding@, which must have the declared width.
parseEmbedding :: Int -> Text -> Either Text [Double]
parseEmbedding dim body =
    case Aeson.decodeStrict (Text.encodeUtf8 body) of
        Just (Aeson.Object o)
            | Just (Aeson.Array ds) <- KeyMap.lookup "data" o
            , (Aeson.Object d : _) <- foldr (:) [] ds
            , Just (Aeson.Array v) <- KeyMap.lookup "embedding" d
            , Just xs <- traverse number (foldr (:) [] v) ->
                if length xs == dim
                    then Right xs
                    else Left ("the model produces " <> tshow (length xs) <> " dimensions, " <> tshow dim <> " declared")
        _ -> Left "not an embeddings answer"
  where
    number (Aeson.Number n) = Just (realToFrac n)
    number _ = Nothing

-- | @curl@'s own arguments: everything else, the key included, is on stdin.
curlBase :: [String]
curlBase = ["-K", "-"]

{- | The @curl@ configuration (read from stdin) for one request. The key is
here and not in argv, where any user could read it off @ps@.
-}
curlConfig :: Listen -> Text -> Maybe Text -> Maybe Text -> Text
curlConfig listen = curlRequest base [("unix-socket", Text.pack sock) | UnixSocket sock <- [listen]]
  where
    base = case listen of
        Loopback p -> "http://127.0.0.1:" <> tshow p
        Address h p -> "http://" <> h <> ":" <> tshow p
        UnixSocket _ -> "http://localhost"

{- | 'curlConfig' for any server: what comes before the path in its address,
and more of @curl@'s options, by their long names.
-}
curlRequest :: Text -> [(Text, Text)] -> Text -> Maybe Text -> Maybe Text -> Text
curlRequest base options path body key =
    Text.unlines . concat $
        [ ["silent", "max-time = 20", "write-out = \"\\n%{http_code}\""]
        , ["url = " <> quote (base <> path)]
        , [name <> " = " <> quote value | (name, value) <- options]
        , ["header = " <> quote ("Authorization: Bearer " <> k) | Just k <- [key]]
        , concat [["header = \"Content-Type: application/json\"", "data = " <> quote b] | Just b <- [body]]
        ]
  where
    quote t = "\"" <> Text.replace "\"" "\\\"" (Text.replace "\\" "\\\\" t) <> "\""

-- | The HTTP status from what @curl@ wrote: the body, a newline, the code.
splitStatus :: Text -> (Text, Int)
splitStatus out =
    case Text.breakOnEnd "\n" out of
        (body, code) | [(n, "")] <- reads (Text.unpack (Text.strip code)) -> (Text.dropWhileEnd (== '\n') body, n)
        _ -> (out, 0)

statusOf :: Text -> Int
statusOf = snd . splitStatus

{- | The verdict from @\/health@: refused (curl exit 7) is 'Failure', a
loading model (503) is 'Unknown', so a slow start is waited out rather than
restarted.
-}
interpretHealth :: ExitCode -> Int -> CheckResult
interpretHealth (ExitFailure 7) _ = Failure "llama-server is not listening"
interpretHealth (ExitFailure _) _ = Unknown
interpretHealth ExitSuccess 200 = Success
interpretHealth ExitSuccess 503 = Unknown
interpretHealth ExitSuccess n = Failure ("llama-server answers /health with " <> tshow n)

{- | The verdict from the embedding of a fixed string: the vector must be
as long as declared. A refused key is a 'Failure' too, since nothing else can
tell that the file this node reads is not the one the server was given.
-}
interpretEmbedding :: Int -> Int -> Text -> CheckResult
interpretEmbedding dim status body
    | status == 401 = Failure "the api key was refused"
    | status /= 200 = Unknown
    | otherwise = case Aeson.decodeStrict (Text.encodeUtf8 body) of
        Just (Aeson.Object o)
            | Just (Aeson.Array ds) <- KeyMap.lookup "data" o
            , (Aeson.Object d : _) <- foldr (:) [] ds
            , Just (Aeson.Array v) <- KeyMap.lookup "embedding" d ->
                let n = length v
                 in if n == dim then Success else Failure ("the model produces " <> tshow n <> " dimensions, " <> tshow dim <> " declared")
        _ -> Unknown

-------------------------------------------------------------------------------

decode :: ByteString.ByteString -> Text
decode = Text.decodeUtf8With TextError.lenientDecode

run' :: String -> [String] -> IO Text
run' cmd args = do
    (code, out, err) <- readCreateProcessWithExitCode (proc cmd args) ""
    case code of
        ExitSuccess -> pure (decode out)
        ExitFailure n -> throwIO (Binary.CommandFailedSimple (cmd <> ": " <> take 500 (Text.unpack (decode err))) n)
