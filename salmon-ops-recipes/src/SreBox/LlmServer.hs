{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}

{- | A language model for chat, with tool calls, on the machine this runs on:
llama.cpp's @llama-server@ and its OpenAI-style endpoint, as a systemd service.
Run as root there; 'llmOp' is the node and @salmon-llm@ the binary.
"SreBox.AgentsExe" uses it as any other endpoint: 'endpointUrl', and the same
key file. The embedding server is "Salmon.Builtin.Nodes.LlamaServer", whose
release and model nodes this uses.

What is made, for the name @main@ ('llm_name'):

* the account and the unit @salmon-llm-main@;
* the llama.cpp release under @\/usr\/local\/lib\/salmon-llm\/main@;
* the model at @\/var\/lib\/salmon-llm\/models\/DIGEST.gguf@ ('modelPathOf'):
  downloaded once, verified, used by every server that declares this digest,
  and kept by @run down@.

= Memory

'llm_memory_mb' is what the service may use, and the unit cannot use more
(@MemoryMax=@, no swap). The model is read into that memory and not mapped
from its file: a mapped model that does not fit makes the machine read the
disk for ever, where this one is stopped. Before the service is touched,
llama.cpp is asked what this model takes with this context ('fitted'), and
@run up@ refuses, with the figures, when that is more than declared or than
the machine has left.

= The key

@llama-server@ given a key file without a key in it __asks nobody for one__.
So the file is read first ('usableKeys'), 'llmCheck' asks without a key and
wants a refusal, and the unit looks again at every start ('Llama.keyGuard'): a
file emptied since does not open the server at the next boot. systemd hands the
file to the service (@LoadCredential=@), so it stays root's own. Its path is
public, nothing that is in it is said.

= Who reaches it

The machine itself, or a private network, over TLS only ('llmProblems' refuses
the rest). The unit also takes and makes connections with those addresses only
(@IPAddressDeny=any@), where the kernel lets systemd do that.
-}
module SreBox.LlmServer (
    -- * Declaration
    Llm (..),
    Release (..),
    Model (..),
    Listening (..),
    Tls (..),
    testedRelease,
    llmProblems,
    endpointUrl,
    privateAddress,

    -- * Pure parts
    modelPathOf,
    serveArguments,
    unitConfig,
    dropIn,
    usableKeys,
    parseEstimate,
    fitted,
    interpretProps,
    unitTrouble,

    -- * The nodes
    Report (..),
    llmOp,
    llmCheck,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, throwIO, try)
import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bits ((.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Char as Char
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Generics (Generic)
import System.Directory (doesFileExist, getFileSize)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, takeDirectory, (</>))
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import System.Posix.Types (FileMode)
import System.Process (proc)
import System.Process.ByteString (readCreateProcessWithExitCode)
import Text.Read (readMaybe)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (justInstall)
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (Package (..), deb, packagesKept)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.LlamaServer as Llama
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.User as User
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

-------------------------------------------------------------------------------

data Llm
    = Llm
    { llm_name :: Text
    -- ^ @main@ makes the account and the unit @salmon-llm-main@
    , llm_release :: Release
    -- ^ 'testedRelease' when not said
    , llm_model :: Model
    , llm_listen :: Listening
    -- ^ port 8080 of the machine itself when not said
    , llm_key_file :: FilePath
    -- ^ on this machine, root's: a key a line. The first one is the one salmon
    -- asks with.
    , llm_memory_mb :: Int
    -- ^ MiB the service may use
    , llm_threads :: Int
    , llm_context :: Int
    -- ^ tokens of one conversation: what is said, the tools, the answer
    , llm_parallel :: Int
    -- ^ conversations answered at the same time, each with a context of its
    -- own; 1 when not said
    , llm_prompt_cache_mb :: Int
    -- ^ MiB for conversations put aside when others take their place; 0 when
    -- not said
    , llm_thinking :: Maybe Bool
    -- ^ whether a model that can think before it answers does so; the model's
    -- own way when not said
    , llm_tools :: Bool
    -- ^ refuse a model whose chat template has no tool calls; 'True' when not
    -- said
    }
    deriving (Eq, Show, Generic)

-- | A release archive of llama.cpp, for this machine's processor.
data Release
    = Release
    { release_build :: Text
    -- ^ @b13368@
    , release_url :: Text
    , release_sha256 :: Text
    }
    deriving (Eq, Show, Generic)

data Model
    = Model
    { model_name :: Text
    -- ^ what clients call it
    , model_url :: Text
    -- ^ where the GGUF file comes from
    , model_sha256 :: Text
    , model_licence :: Maybe Text
    -- ^ said in the notes; salmon knows nothing of it
    }
    deriving (Eq, Show, Generic)

data Listening
    = Listening
    { listen_address :: Text
    -- ^ of the machine itself or of a private network, in digits
    , listen_port :: Int
    , listen_tls :: Maybe Tls
    }
    deriving (Eq, Show, Generic)

-- | A certificate somebody else keeps renewed: a changed file restarts the server.
data Tls
    = Tls
    { tls_name :: Text
    -- ^ the certificate's, by which clients reach the address
    , tls_certificate :: FilePath
    , tls_key :: FilePath
    }
    deriving (Eq, Show, Generic)

instance FromJSON Llm where
    parseJSON = Aeson.withObject "llm" $ \o -> Aeson.genericParseJSON (options 4) (Aeson.Object (o <> defaults))
      where
        defaults =
            KeyMap.fromList
                [ ("name", "main")
                , ("release", toJSON testedRelease)
                , ("listen", Aeson.object [])
                , ("parallel", toJSON (1 :: Int))
                , ("prompt_cache_mb", toJSON (0 :: Int))
                , ("tools", toJSON True)
                ]
instance ToJSON Llm where toJSON = Aeson.genericToJSON (options 4)
instance FromJSON Release where parseJSON = Aeson.genericParseJSON (options 8)
instance ToJSON Release where toJSON = Aeson.genericToJSON (options 8)
instance FromJSON Model where parseJSON = Aeson.genericParseJSON (options 6)
instance ToJSON Model where toJSON = Aeson.genericToJSON (options 6)
instance FromJSON Listening where
    parseJSON = Aeson.withObject "listen" $ \o ->
        Aeson.genericParseJSON (options 7) (Aeson.Object (o <> KeyMap.fromList [("address", "127.0.0.1"), ("port", toJSON (8080 :: Int))]))
instance ToJSON Listening where toJSON = Aeson.genericToJSON (options 7)
instance FromJSON Tls where parseJSON = Aeson.genericParseJSON (options 4)
instance ToJSON Tls where toJSON = Aeson.genericToJSON (options 4)

options :: Int -> Aeson.Options
options n = Aeson.defaultOptions{Aeson.fieldLabelModifier = drop n, Aeson.rejectUnknownFields = True, Aeson.omitNothingFields = True}

-- | llama.cpp 1.2.0 for x86-64, processor only: what the module notes' run used.
testedRelease :: Release
testedRelease =
    Release
        "b13368"
        "https://github.com/ggml-org/llama.cpp/releases/download/b13368/llama-b13368-bin-ubuntu-x64.tar.gz"
        "20bc773e5520fd593df1cd7f51d9845f4b7e565296fbda940db739727358ba83"

-------------------------------------------------------------------------------

-- | What is wrong with a declaration; empty when it can be applied.
llmProblems :: Llm -> [Text]
llmProblems l =
    mconcat
        [ ["the name " <> quoted l.llm_name <> " is not lowercase letters, digits or dashes, starting with a letter, 20 at most" | not (word 20 l.llm_name)]
        , ["the release's build " <> quoted l.llm_release.release_build <> " is not b and digits" | not (buildOk l.llm_release.release_build)]
        , source "release" l.llm_release.release_url l.llm_release.release_sha256
        , source "model" l.llm_model.model_url l.llm_model.model_sha256
        , ["the model's name " <> quoted l.llm_model.model_name <> " is not letters, digits, dots, dashes, underscores or slashes" | not (plain "._-/" l.llm_model.model_name)]
        , ["the address " <> quoted address <> " is not one of this machine alone (127.0.0.1) or of a private network, in digits" | not (loopback address || privateAddress address)]
        , ["the address " <> quoted address <> " is reached over the network, where the key would be read by others: it needs \"tls\"" | privateAddress address, isNothing l.llm_listen.listen_tls]
        , ["the port " <> tshow l.llm_listen.listen_port <> " is not in 1024..65535" | l.llm_listen.listen_port < 1024 || l.llm_listen.listen_port > 65535]
        , concat [["the certificate's name " <> quoted t.tls_name <> " is not a lowercase name" | not (plain ".-" t.tls_name) || Text.any Char.isUpper t.tls_name] | Just t <- [l.llm_listen.listen_tls]]
        , [what <> " " <> quoted (Text.pack path) <> " is not an absolute path of letters, digits and . _ - + @" | (what, path) <- files, not (isAbsolute path && plain "/._-+@" (Text.pack path))]
        , [what <> " is " <> tshow n <> ", which is not in " <> tshow low <> ".." <> tshow high | (what, n, low, high) <- numbers, n < low || n > high]
        , ["the context " <> tshow l.llm_context <> " is not a multiple of 256: llama.cpp would take another one" | l.llm_context `mod` 256 /= 0]
        ]
  where
    address = l.llm_listen.listen_address
    files = ("the key file", l.llm_key_file) : concat [[("the certificate", t.tls_certificate), ("the certificate's key", t.tls_key)] | Just t <- [l.llm_listen.listen_tls]]
    numbers =
        [ ("memory_mb", l.llm_memory_mb, 256, 4194304)
        , ("threads", l.llm_threads, 1, 1024)
        , ("context", l.llm_context, 1024, 4194304)
        , ("parallel", l.llm_parallel, 1, 64)
        , ("prompt_cache_mb", l.llm_prompt_cache_mb, 0, 4194304)
        ]
    source what url digest =
        ["the " <> what <> "'s address " <> quoted url <> " is not https:// without a space, a login or a query" | not ("https://" `Text.isPrefixOf` url) || Text.any (\c -> c `elem` ("@?#\"\\" :: String) || Char.isSpace c || Char.isControl c) url]
            <> ["the " <> what <> "'s sha256 is not 64 lowercase hexadecimal digits" | Text.length digest /= 64 || Text.any (`notElem` ("0123456789abcdef" :: String)) digest]
    quoted t = "\"" <> t <> "\""
    word n t = Text.length t <= n && maybe False (Char.isAsciiLower . fst) (Text.uncons t) && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '-') t
    buildOk t = case Text.uncons t of
        Just ('b', n) -> not (Text.null n) && Text.all Char.isDigit n
        _ -> False
    -- nothing that systemd or a command line reads as something else
    plain more t = not (Text.null t) && not ("-" `Text.isPrefixOf` t) && Text.all (\c -> Char.isAsciiLower c || Char.isAsciiUpper c || Char.isDigit c || c `elem` (more :: String)) t

loopback :: Text -> Bool
loopback t = t == "::1" || maybe False ((== Just 127) . listToMaybe) (octets t)

{- | An address in digits that no router of the internet carries: RFC 1918, the
shared range VPNs use (100.64.0.0\/10), and IPv6's unique local addresses.
-}
privateAddress :: Text -> Bool
privateAddress t = case octets t of
    Just (10 : _) -> True
    Just (172 : b : _) -> b >= 16 && b < 32
    Just (192 : 168 : _) -> True
    Just (100 : b : _) -> b >= 64 && b < 128
    Just _ -> False
    Nothing -> local (Text.splitOn ":" t)
  where
    local gs@(g : _ : _ : _) = length gs <= 8 && Text.length g == 4 && Text.take 2 g `elem` ["fc", "fd"] && all group_ gs && length (filter Text.null (drop 1 gs)) <= 1
    local _ = False
    group_ g = Text.length g <= 4 && Text.all (\c -> Char.isDigit c || c `elem` ("abcdef" :: String)) g

-- | The four numbers of an IPv4 address written the usual way.
octets :: Text -> Maybe [Int]
octets t = case Text.splitOn "." t of
    parts@[_, _, _, _] -> mapM octet parts
    _ -> Nothing
  where
    octet p
        | Text.null p || Text.length p > 3 || Text.any (not . Char.isDigit) p || (Text.length p > 1 && "0" `Text.isPrefixOf` p) = Nothing
        | otherwise = readMaybe (Text.unpack p) >>= \n -> if n < 256 then Just n else Nothing

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-------------------------------------------------------------------------------

-- | What an OpenAI client, agents-exe among them, takes as the address.
endpointUrl :: Llm -> Text
endpointUrl l = base l <> "/v1"

base :: Llm -> Text
base l = case l.llm_listen.listen_tls of
    Just t -> "https://" <> t.tls_name <> port
    Nothing -> "http://" <> bracketed <> port
  where
    port = ":" <> tshow l.llm_listen.listen_port
    bracketed = hostOf l

hostOf :: Llm -> Text
hostOf l
    | Text.any (== ':') l.llm_listen.listen_address = "[" <> l.llm_listen.listen_address <> "]"
    | otherwise = l.llm_listen.listen_address

-- | Named by its digest: another model never takes the place of this one.
modelPathOf :: Model -> FilePath
modelPathOf m = modelsDir </> Text.unpack m.model_sha256 <> ".gguf"

modelsDir :: FilePath
modelsDir = "/var/lib/salmon-llm/models"

account :: Llm -> Text
account l = "salmon-llm-" <> l.llm_name

unitName :: Llm -> Text
unitName l = account l <> ".service"

llamaRelease :: Llm -> Llama.LlamaRelease
llamaRelease l = Llama.LlamaRelease l.llm_release.release_build l.llm_release.release_url l.llm_release.release_sha256 ("/usr/local/lib/salmon-llm" </> Text.unpack l.llm_name)

-- | What decides the memory, the same for the server and for the question before it.
sizeArguments :: Llm -> [Text]
sizeArguments l =
    ["-m", Text.pack (modelPathOf l.llm_model)]
        <> ["-c", tshow (l.llm_context * l.llm_parallel), "-np", tshow l.llm_parallel]
        -- the processor and its memory only; read into memory, not mapped
        <> ["--device", "none", "--load-mode", "none"]

{- | After the binary. @%d@ is the directory of the service's credentials:
systemd's word, and the only one here ('llmProblems').
-}
serveArguments :: Llm -> [Text]
serveArguments l =
    sizeArguments l
        <> ["--alias", l.llm_model.model_name, "--host", l.llm_listen.listen_address, "--port", tshow l.llm_listen.listen_port]
        <> ["-t", tshow l.llm_threads, "-tb", tshow l.llm_threads]
        -- 8 GiB when not said
        <> ["--cache-ram", tshow l.llm_prompt_cache_mb]
        -- a declared size is not adjusted; tool calls need the model's template
        <> ["--fit", "off", "--jinja", "--no-ui", "--offline"]
        <> ["--api-key-file", "%d/api-keys"]
        <> concat [["--ssl-cert-file", "%d/tls-certificate", "--ssl-key-file", "%d/tls-key"] | Just _ <- [l.llm_listen.listen_tls]]
        <> concat [["--reasoning", if on then "on" else "off"] | Just on <- [l.llm_thinking]]

unitConfig :: Llm -> Systemd.Config
unitConfig l = Systemd.Config Systemd.System unitDir (unitName l) unit service (Systemd.Install "multi-user.target")
  where
    unit = Systemd.Unit ("the language model " <> l.llm_model.model_name <> " at " <> endpointUrl l <> " (from Salmon)") "network-online.target"
    service = Systemd.Service Systemd.Simple (account l) (account l) "0077" (Systemd.Start (Llama.llamaBinary (llamaRelease l)) (serveArguments l)) Systemd.OnFailure Systemd.Process "/" hardening
    hardening =
        Systemd.noHardening
            { Systemd.harden_protect_system = Just Systemd.ProtectStrict
            , Systemd.harden_protect_home = True
            , Systemd.harden_private_tmp = True
            , Systemd.harden_no_new_privileges = True
            , Systemd.harden_capability_bounding_set = Just []
            , Systemd.harden_restrict_address_families = ["AF_INET", "AF_INET6"]
            }

unitDir :: FilePath
unitDir = "/etc/systemd/system"

dropInPath :: Llm -> FilePath
dropInPath l = unitDir </> Text.unpack (unitName l) <> ".d" </> "salmon.conf"

{- | What the unit has beyond 'Systemd.Config'. Three failed starts in a
quarter of an hour are the end: each one reads gigabytes. No core dump, which
would have the key and the conversations.
-}
dropIn :: Llm -> Text
dropIn l =
    Text.unlines $
        [ "# written by salmon (SreBox.LlmServer); edits are overwritten"
        , "[Unit]"
        , "StartLimitIntervalSec=900"
        , "StartLimitBurst=3"
        , "[Service]"
        , "RestartSec=5"
        , "MemoryMax=" <> tshow l.llm_memory_mb <> "M"
        , "MemorySwapMax=0"
        , "OOMPolicy=stop"
        , "LimitCORE=0"
        , "LoadCredential=api-keys:" <> Text.pack l.llm_key_file
        , "ExecStartPre=/bin/sh -c " <> Systemd.literalArg Llama.keyGuard <> " sh %d/api-keys " <> Text.pack l.llm_key_file
        ]
            <> concat [["LoadCredential=tls-certificate:" <> Text.pack t.tls_certificate, "LoadCredential=tls-key:" <> Text.pack t.tls_key] | Just t <- [l.llm_listen.listen_tls]]
            <> ["IPAddressDeny=any", "IPAddressAllow=localhost"]
            <> ["IPAddressAllow=10.0.0.0/8 172.16.0.0/12 192.168.0.0/16 100.64.0.0/10 fc00::/7" | privateAddress l.llm_listen.listen_address]

-------------------------------------------------------------------------------

{- | The keys of a key file as @llama-server@ reads it: a line each, but for
empty lines and those that start with @#@. What is wrong is said without what
is in it. A file with no key is refused: the server would ask for none.
-}
usableKeys :: ByteString.ByteString -> Either Text [ByteString.ByteString]
usableKeys bytes
    | null keys = Left "has no key in it: the server would answer everybody"
    | any (C8.any (\c -> c <= ' ' || c > '~')) keys = Left "has a key with a space or a character that is not plain, which the server takes as part of the key"
    | otherwise = Right keys
  where
    keys = [line | line <- C8.lines bytes, not (ByteString.null line), not ("#" `ByteString.isPrefixOf` line)]

readKeys :: Llm -> IO (Either Text [ByteString.ByteString])
readKeys l = do
    got <- try ((,) <$> (fileMode <$> getFileStatus path) <*> ByteString.readFile path) :: IO (Either IOException (FileMode, ByteString.ByteString))
    pure . said $ case got of
        Left _ -> Left "cannot be read"
        Right (mode, _) | mode .&. 0o007 /= 0 -> Left "is open to every account of the machine: chmod 600"
        Right (_, bytes) -> usableKeys bytes
  where
    path = l.llm_key_file
    said = either (Left . (("the key file " <> Text.pack path <> " ") <>)) Right

{- | The MiB in what @llama-fit-params --fit-print on@ prints: a line for each
device, its name, then the model, the context and the work space.
-}
parseEstimate :: Text -> Maybe Int
parseEstimate out = case [sum ns | l <- Text.lines out, (_ : fields@[_, _, _]) <- [Text.words l], Just ns <- [mapM number fields]] of
    [] -> Nothing
    sizes -> Just (sum sizes)
  where
    number t | not (Text.null t), Text.length t < 10, Text.all Char.isDigit t = readMaybe (Text.unpack t)
    number _ = Nothing

{- | Does a model that takes this much (llama.cpp's own estimate) fit in what
is declared, and in what the machine has available? All in MiB.
-}
fitted :: Llm -> Int -> Int -> Either Text ()
fitted l estimate available
    | needed > l.llm_memory_mb = Left (what <> ", and memory_mb is " <> tshow l.llm_memory_mb <> ": give it " <> tshow needed <> " or more, or take a smaller model, \"context\"" <> others)
    | needed > available = Left (what <> ", and this machine has " <> tshow available <> " MiB available: stop something else, or take a smaller model, \"context\"" <> others)
    | otherwise = Right ()
  where
    needed = estimate + l.llm_prompt_cache_mb + serverItself
    what = "the model does not fit: " <> l.llm_model.model_name <> " with a context of " <> tshow l.llm_context <> (if l.llm_parallel > 1 then " for each of " <> tshow l.llm_parallel <> " conversations" else "") <> " takes about " <> tshow needed <> " MiB"
    others = (if l.llm_parallel > 1 then ", \"parallel\"" else "") <> (if l.llm_prompt_cache_mb > 0 then ", \"prompt_cache_mb\"" else "")

-- | MiB of the server beyond what llama.cpp counts, with room.
serverItself :: Int
serverItself = 256

-- | Is the server that answers the one declared? From @GET \/props@.
interpretProps :: Llm -> Text -> CheckResult
interpretProps l body = case Aeson.decodeStrict (Text.encodeUtf8 body) of
    Just (Aeson.Object o)
        | at ["model_alias"] o /= Just (toJSON l.llm_model.model_name) -> Failure ("another model answers at " <> base l)
        | at ["default_generation_settings", "n_ctx"] o /= Just (toJSON l.llm_context) -> Failure ("the server has a context of " <> maybe "unknown size" shown (at ["default_generation_settings", "n_ctx"] o) <> ", " <> tshow l.llm_context <> " declared (is it more than the model has?)")
        | at ["total_slots"] o /= Just (toJSON l.llm_parallel) -> Failure "the server answers another number of conversations at a time than declared"
        | l.llm_tools, any (\c -> at ["chat_template_caps", c] o == Just (Aeson.Bool False)) ["supports_tools", "supports_tool_calls"] -> Failure (l.llm_model.model_name <> " has no tool calls in its chat template; \"tools\": false takes it as it is")
        | otherwise -> Success
    _ -> Unknown
  where
    at path o = foldl (\v k -> v >>= \x -> case x of Aeson.Object m -> KeyMap.lookup k m; _ -> Nothing) (Just (Aeson.Object o)) path
    shown v = Text.decodeUtf8 (LByteString.toStrict (Aeson.encode v))

{- | Why the unit is not going to answer, from @systemctl show@; nothing while
it may.
-}
unitTrouble :: Llm -> [Text] -> Maybe Text
unitTrouble l ls
    | not ended = Nothing
    | result == "oom-kill" = Just (unitName l <> " was stopped: it went over memory_mb, " <> tshow l.llm_memory_mb <> " MiB. Give it more, or take a smaller model or \"context\"")
    | otherwise = Just (unitName l <> " ended (" <> result <> "): journalctl -u " <> unitName l)
  where
    property_ name = fromMaybe "" (listToMaybe [v | Just v <- map (Text.stripPrefix (name <> "=")) ls])
    ended = property_ "ActiveState" == "failed" || property_ "SubState" == "auto-restart"
    result = property_ "Result"

-------------------------------------------------------------------------------

data Report
    = RunSystemd !Systemd.Report
    | RunUser !User.Report
    deriving (Show)

{- | Everything on this machine, as root. A declaration 'llmProblems' objects to
is one node that says why.
-}
llmOp :: Reporter Report -> Llm -> Op
llmOp r l = case llmProblems l of
    -- run down leaves curl and the libraries to the machine
    [] -> packagesKept (answering l `inject` service r l)
    ps ->
        op "llm-refused" nodeps $ \x ->
            x
                { help = "refuses an invalid declaration of a language model"
                , notes = ps
                , ref = mkRef "llm-refused" l.llm_name
                , up = failing (Text.intercalate "; " ps)
                }

failing :: Text -> IO a
failing = throwIO . userError . Text.unpack

{- | The unit, restarted when it changed or a file it was started with did. The
files are compared by time, so no digest of the key is written anywhere.
-}
service :: Reporter Report -> Llm -> Op
service r l =
    Systemd.systemdServiceReading
        (dropInPath l : l.llm_key_file : concat [[t.tls_certificate, t.tls_key] | Just t <- [l.llm_listen.listen_tls]])
        (contramap RunSystemd r)
        ignoreTrack
        (Track (const prepared))
        (unitConfig l)
  where
    -- the service goes on as it is when any of these fails
    prepared = op "llm-prepared" (deps [fits, keyed, dropped]) $ \x -> x{ref = mkRef "llm-prepared" l.llm_name}
    dropped = FS.filecontents (FS.FileContents (dropInPath l) (dropIn l)) `inject` fits `inject` keyed

    user = User.serviceUser (contramap RunUser r) Debian.useradd (User.User (account l))
    release =
        Llama.llamaInstall (llamaRelease l)
            `inject` FS.dirWith (FS.Ownership (Just "root") (Just "root") (Just 0o755)) (FS.Directory (Llama.llamaInstallDir (llamaRelease l)))
            `inject` op "llm-packages" (deps [justInstall Debian.curl, deb (Package "ca-certificates"), deb (Package "libgomp1")]) (\x -> x{ref = mkRef "llm-packages" ()})

    fits =
        op "llm-fits" (deps [release, modelNode l `inject` justInstall Debian.curl `inject` deb (Package "ca-certificates"), user]) $ \x ->
            x
                { help = l.llm_model.model_name <> " fits in " <> tshow l.llm_memory_mb <> " MiB with a context of " <> tshow l.llm_context
                , ref = mkRef "llm-fits" l.llm_name
                , up = do
                    estimate <- estimated l
                    available <- availableMemory l
                    either failing pure (fitted l estimate available)
                }
    keyed =
        op "llm-key" nodeps $ \x ->
            x
                { help = "the key file of " <> unitName l <> " has a key"
                , notes = ["at " <> Text.pack l.llm_key_file <> ", made and kept by somebody else"]
                , ref = mkRef "llm-key" l.llm_name
                , check = either Failure (const Success) <$> readKeys l
                , up = either failing (const (pure ())) =<< readKeys l
                }

{- | The model's file, readable by the servers' accounts. Every server that
declares the digest has this same node.
-}
modelNode :: Llm -> Op
modelNode l = amendNode amended (Llama.llamaModel (Llama.ModelFile path m.model_sha256 (Just m.model_url)) `inject` directory)
  where
    m = l.llm_model
    path = modelPathOf m
    directory = amendNode (\x -> x{down = pure ()}) (FS.dirWith (FS.Ownership (Just "root") (Just "root") (Just 0o755)) (FS.Directory modelsDir))
    amended x =
        x
            { notes = x.notes <> ["from " <> m.model_url] <> ["licence, as declared: " <> t | Just t <- [m.model_licence]]
            , up = do
                -- downloaded once, also when only its permissions are wrong
                now <- x.check
                unless (now == Success) x.up
                setFileMode path 0o644
            , check = do
                now <- x.check
                open <- if now == Success then (== 0o644) . (.&. 0o777) . fileMode <$> getFileStatus path else pure True
                pure (if open then now else Failure "the model's permissions are not 0644")
            }

{- | What llama.cpp says this model takes with this context, in MiB. It reads
the file's description only, as the service's account. A release without that
program leaves the size of the file, which is less.
-}
estimated :: Llm -> IO Int
estimated l = do
    there <- doesFileExist tool
    if not there then bySize else do
        (code, out, err) <- quietly "runuser" (["-u", account l, "--", "env", "--chdir=/", "HOME=/", Text.pack tool] <> sizeArguments l <> ["--offline", "--fit-print", "on"])
        case (code, parseEstimate out) of
            (ExitSuccess, Just n) -> pure n
            (ExitSuccess, Nothing) -> bySize
            _ -> failing ("llama.cpp cannot use the model " <> l.llm_model.model_name <> ": " <> Text.takeEnd 600 (Text.intercalate "; " [t | t <- map Text.strip (Text.lines err), " E " `Text.isInfixOf` t]))
  where
    tool = takeDirectory (Llama.llamaBinary (llamaRelease l)) </> "llama-fit-params"
    bySize = (\n -> fromIntegral (n `div` 1048576)) <$> getFileSize (modelPathOf l.llm_model)

-- | What the machine has left, in MiB, counting what this very service would give back.
availableMemory :: Llm -> IO Int
availableMemory l = do
    info <- Text.lines . Text.decodeUtf8Lenient <$> ByteString.readFile "/proc/meminfo"
    (_, out, _) <- quietly "systemctl" ["show", unitName l, "--property=MemoryCurrent"]
    let free = listToMaybe [n | t <- info, ["MemAvailable:", kb, _] <- [Text.words t], Just n <- [readMaybe (Text.unpack kb)]]
        -- "[not set]", or the largest number there is, when it does not run
        own = fromMaybe 0 (Text.stripPrefix "MemoryCurrent=" (Text.strip out) >>= readMaybe . Text.unpack) :: Integer
    maybe (failing "/proc/meminfo does not say what memory is available") (\kb -> pure (kb `div` 1024 + (if own < 2 ^ (50 :: Int) then fromIntegral (own `div` 1048576) else 0))) free

{- | Waits until the server is there and is the one declared, and stops waiting
when its unit has ended, with the reason.
-}
answering :: Llm -> Op
answering l =
    op "llm-answers" (deps [justInstall Debian.curl]) $ \x ->
        x
            { help = l.llm_model.model_name <> " answers at " <> endpointUrl l
            , notes = ["to who has a key, and to nobody else"]
            , ref = mkRef "llm-answers" l.llm_name
            , check = llmCheck l
            , up = wait (600 :: Int)
            }
  where
    wait n = do
        verdict <- llmCheck l
        unless (verdict == Success) $ do
            (_, out, _) <- quietly "systemctl" ["show", unitName l, "--property=ActiveState,SubState,Result"]
            maybe (pure ()) failing (unitTrouble l (Text.lines out))
            when (n <= 0 || isDefinite verdict) $ failing (unitName l <> " is not what is declared: " <> why verdict)
            threadDelay 1000000
            wait (n - 1)
    -- a server that has not begun to listen is waited for
    isDefinite v = case v of
        Failure t -> t /= notListening
        _ -> False
    why v = case v of
        Failure t -> t
        _ -> "it did not answer in time"
    notListening = case Llama.interpretHealth (ExitFailure 7) 0 of
        Failure t -> t
        _ -> ""

{- | Asks the server: it is healthy, refuses who has no key, takes the file's,
and has the model, the context and the tool calls declared. No answer of the
model is asked for, which would take the place of a conversation.
-}
llmCheck :: Llm -> IO CheckResult
llmCheck l =
    readKeys l >>= \case
        Left t -> pure (Failure t)
        Right keys -> do
            (code, _, status) <- ask "/health" Nothing Nothing
            case Llama.interpretHealth code status of
                _ | code == ExitFailure 60 -> pure (Failure ("the certificate is not one for " <> endpointUrl l <> ", or is out of date"))
                Success -> do
                    (openCode, _, open) <- ask "/v1/chat/completions" (Just "{}") Nothing
                    (_, body, known) <- ask "/props" Nothing (Text.decodeUtf8Lenient <$> listToMaybe keys)
                    pure $ case () of
                        _ | openCode /= ExitSuccess -> Unknown
                        _ | open /= 401 -> Failure "the server answers without a key"
                        _ | known == 401 -> Failure "the server refuses the first key of the file"
                        _ | known /= 200 -> Unknown
                        _ -> interpretProps l body
                other -> pure other
  where
    ask path body key = do
        (code, out, _) <- readCreateProcessWithExitCode (proc "curl" Llama.curlBase) (Text.encodeUtf8 (Llama.curlRequest (base l) (("noproxy", "*") : secured) path body key))
        let (answer, status) = Llama.splitStatus (Text.decodeUtf8Lenient out)
        pure (code, answer, status)
    -- as a client that knows the certificate's name sees it
    secured = concat [[("resolve", t.tls_name <> ":" <> tshow l.llm_listen.listen_port <> ":" <> hostOf l), ("cacert", Text.pack t.tls_certificate)] | Just t <- [l.llm_listen.listen_tls]]

quietly :: FilePath -> [Text] -> IO (ExitCode, Text, Text)
quietly program args = do
    (code, out, err) <- readCreateProcessWithExitCode (proc program (map Text.unpack args)) ""
    pure (code, Text.decodeUtf8Lenient out, Text.decodeUtf8Lenient err)
