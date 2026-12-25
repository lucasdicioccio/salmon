{- | Asking an OpenBao server (<https://openbao.org>) from salmon's own process,
over TLS and with the server's own certificate as the only one trusted.

A __credential__ is a file: where the server is, its certificate, and the role
and secret ids of one AppRole. Whoever has the file gets a token that lives
'tokenSeconds' and can do what that role's policy says; every function here
gives its token back when it is done ('withLogin').

Nothing secret reaches a message. A 'Trouble' has a status and a sentence of
this module: OpenBao's own error texts are dropped (some quote what was sent),
and so are @http-client@'s exceptions, whose 'show' has the request in it, its
token included.
-}
module SreBox.OpenBao.Client (
    -- * The server
    Server (..),
    Session,
    connect,
    Trouble (..),
    explain,

    -- * Requests
    Token,
    token,
    tokenBytes,
    Method (..),
    ask,
    askBytes,

    -- * The seal
    Seal (..),
    sealOf,
    whenUnsealed,

    -- * Credentials
    Credential (..),
    credentialBytes,
    readCredential,
    tokenSeconds,
    withLogin,

    -- * Secrets
    secretsMount,
    pathProblems,
    readValue,
    writeValue,
) where

import Control.Exception (bracket, evaluate, try)
import Control.Monad (void)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), (.:), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Char as Char
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.X509 as X509
import qualified Data.X509.CertificateStore as X509
import qualified Network.Connection as Connection
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.TLS as HTTPS
import qualified Network.HTTP.Types as HTTP
import qualified Network.TLS as TLS

import Salmon.Actions.UpDown (trySync)

-------------------------------------------------------------------------------

-- | Where a server is, and the certificate it shows. Public.
data Server = Server
    { server_address :: Text
    -- ^ @https:\/\/HOST:PORT@
    , server_certificate :: Text
    -- ^ PEM
    }
    deriving (Eq, Show)

instance ToJSON Server where
    toJSON s = Aeson.object ["address" .= s.server_address, "certificate" .= s.server_certificate]
instance FromJSON Server where
    parseJSON = Aeson.withObject "server" $ \o -> Server <$> o .: "address" <*> o .: "certificate"

data Session = Session
    { session_base :: Text
    , session_manager :: HTTP.Manager
    }

-- | Why there is no answer to work with.
data Trouble
    = -- | nobody answers there, or not with that certificate
      NoAnswer
    | -- | the HTTP status of a refusal
      Refused Int
    | -- | an answer that is not what OpenBao says there
      Unreadable
    | -- | what this module found wrong before asking
      Invalid Text
    deriving (Eq, Show)

explain :: Trouble -> Text
explain t = case t of
    NoAnswer -> "OpenBao does not answer there, or not with the certificate expected"
    Refused 400 -> "OpenBao refuses the request as it is (400)"
    Refused 403 -> "OpenBao does not allow it (403)"
    Refused 404 -> "OpenBao has nothing there (404)"
    Refused 503 -> "OpenBao is sealed (503)"
    Refused n -> "OpenBao answers " <> Text.pack (show n)
    Unreadable -> "OpenBao's answer is not the one expected"
    Invalid why -> why

connect :: Server -> IO (Either Trouble Session)
connect s = case certificates s.server_certificate of
    _ | not ("https://" `Text.isPrefixOf` s.server_address) -> pure (Left (Invalid "the server's address is not https://"))
    Nothing -> pure (Left (Invalid "the server's certificate is not a certificate"))
    Just certs -> do
        let host = Text.unpack (Text.takeWhile (/= ':') (Text.drop 8 s.server_address))
            params = TLS.defaultParamsClient host ""
            trusting = params{TLS.clientShared = params.clientShared{TLS.sharedCAStore = X509.makeCertificateStore certs}}
        manager <-
            HTTP.newManager . HTTP.managerSetProxy HTTP.noProxy $
                (HTTPS.mkManagerSettings (Connection.TLSSettings trusting) Nothing){HTTP.managerResponseTimeout = HTTP.responseTimeoutMicro 30000000}
        pure (Right (Session s.server_address manager))

certificates :: Text -> Maybe [X509.SignedCertificate]
certificates pem = case mapM decoded (blocks (map Text.strip (Text.lines pem))) of
    Just certs@(_ : _) -> Just certs
    _ -> Nothing
  where
    blocks ls = case dropWhile (/= "-----BEGIN CERTIFICATE-----") ls of
        [] -> []
        _ : rest -> let (body, after) = break (== "-----END CERTIFICATE-----") rest in Text.concat body : blocks after
    decoded = either (const Nothing) (either (const Nothing) Just . X509.decodeSignedCertificate) . Base64.decode . Text.encodeUtf8

-------------------------------------------------------------------------------

newtype Token = Token ByteString

instance Show Token where show _ = "<token>"

-- | A token as somebody gave it: one word, whatever line end is after it.
token :: ByteString -> Maybe Token
token given
    | ByteString.null word || C8.any (\c -> c <= ' ' || c > '~') word = Nothing
    | otherwise = Just (Token word)
  where
    word = C8.strip given

tokenBytes :: Token -> ByteString
tokenBytes (Token t) = t

data Method = GET | LIST | POST | PATCH | DELETE
    deriving (Eq, Show)

-- | A request for a path below @\/v1\/@, and the JSON it is answered with ('Null' for none).
ask :: Session -> Maybe Token -> Method -> Text -> Maybe Value -> IO (Either Trouble Value)
ask s t method path body = do
    got <- askBytes s t method path (LByteString.toStrict . Aeson.encode <$> body)
    pure $ case got of
        Left why -> Left why
        Right bytes | LByteString.null bytes -> Right Null
        Right bytes -> maybe (Left Unreadable) Right (Aeson.decode bytes)

askBytes :: Session -> Maybe Token -> Method -> Text -> Maybe ByteString -> IO (Either Trouble LByteString.ByteString)
askBytes s t method path body = do
    done <- trySync $ do
        base <- HTTP.parseRequest (Text.unpack (s.session_base <> "/v1/" <> path))
        answer <-
            HTTP.httpLbs
                base
                    { HTTP.method = C8.pack (show method)
                    , HTTP.requestHeaders =
                        ("X-Vault-Request", "true")
                            : [("X-Vault-Token", bytes) | Just (Token bytes) <- [t]]
                                <> [("Content-Type", if method == PATCH then "application/merge-patch+json" else "application/json") | Just _ <- [body]]
                    , HTTP.requestBody = maybe mempty HTTP.RequestBodyBS body
                    , HTTP.redirectCount = 0
                    , -- a snapshot is a gzip file, wanted as it is
                      HTTP.decompress = const False
                    }
                s.session_manager
        evaluate (HTTP.statusCode (HTTP.responseStatus answer), HTTP.responseBody answer)
    pure $ case done of
        -- never shown: it has the request in it
        Left _ -> Left NoAnswer
        Right (code, bytes)
            | code >= 200 && code < 300 -> Right bytes
            | otherwise -> Left (Refused code)

-------------------------------------------------------------------------------

data Seal = Seal
    { seal_initialised :: Bool
    , seal_sealed :: Bool
    , seal_given :: Int
    -- ^ shares given so far, of 'seal_needed'
    , seal_needed :: Int
    }
    deriving (Eq, Show)

instance FromJSON Seal where
    parseJSON = Aeson.withObject "seal status" $ \o -> Seal <$> o .: "initialized" <*> o .: "sealed" <*> o .: "progress" <*> o .: "t"

sealOf :: Session -> IO (Either Trouble Seal)
sealOf s = (>>= parsed) <$> ask s Nothing GET "sys/seal-status" Nothing

parsed :: (FromJSON a) => Value -> Either Trouble a
parsed v = case Aeson.fromJSON v of
    Aeson.Success a -> Right a
    Aeson.Error _ -> Left Unreadable

-- | Does this if the server can be used, and otherwise says why it cannot.
whenUnsealed :: Session -> IO (Either Trouble a) -> IO (Either Trouble a)
whenUnsealed s act = do
    seal <- sealOf s
    case seal of
        Left why -> pure (Left why)
        Right x
            | not x.seal_initialised -> pure (Left (Invalid "OpenBao is not initialised"))
            | x.seal_sealed -> pure (Left (Invalid "OpenBao is sealed: the holders of its shares have to unseal it"))
            | otherwise -> act

-------------------------------------------------------------------------------

-- | Secret: the file is its owner's alone.
data Credential = Credential
    { credential_server :: Server
    , credential_role :: Text
    , credential_secret :: Text
    }
    deriving (Eq)

instance Show Credential where show c = "<credential for " <> Text.unpack c.credential_server.server_address <> ">"

instance FromJSON Credential where
    parseJSON = Aeson.withObject "credential" $ \o -> Credential <$> o .: "server" <*> o .: "role_id" <*> o .: "secret_id"

-- | The file's bytes. (No 'ToJSON', so that nothing encodes one in passing.)
credentialBytes :: Credential -> ByteString
credentialBytes c =
    LByteString.toStrict . Aeson.encode $
        Aeson.object ["server" .= c.credential_server, "role_id" .= c.credential_role, "secret_id" .= c.credential_secret]

readCredential :: FilePath -> IO (Either Text Credential)
readCredential path = do
    got <- try (ByteString.readFile path) :: IO (Either IOError ByteString)
    pure $ case got of
        Left _ -> Left (Text.pack path <> " cannot be read")
        Right bytes -> maybe (Left (Text.pack path <> " is not an OpenBao credential")) Right (Aeson.decodeStrict bytes)

-- | How long a token of a credential lives, if it is not given back before.
tokenSeconds :: Int
tokenSeconds = 120

withLogin :: Credential -> (Session -> Token -> IO (Either Trouble a)) -> IO (Either Trouble a)
withLogin c act = do
    connected <- connect c.credential_server
    case connected of
        Left why -> pure (Left why)
        Right s -> whenUnsealed s $
            bracket (login s) (either (const (pure ())) (giveBack s)) (either (pure . Left) (act s))
  where
    login s = do
        got <- ask s Nothing POST "auth/approle/login" (Just (Aeson.object ["role_id" .= c.credential_role, "secret_id" .= c.credential_secret]))
        pure $ case got of
            Right v | Just (String t) <- field ["auth", "client_token"] v -> maybe (Left Unreadable) Right (token (Text.encodeUtf8 t))
            Right _ -> Left Unreadable
            Left (Refused code) | code `elem` [400, 403] -> Left (Invalid "OpenBao does not know this credential")
            Left why -> Left why
    giveBack s t = void (ask s (Just t) POST "auth/token/revoke-self" Nothing)

field :: [Text] -> Value -> Maybe Value
field path v = foldl (\at k -> case at of Just (Object o) -> KeyMap.lookup (Key.fromText k) o; _ -> Nothing) (Just v) path

-------------------------------------------------------------------------------

-- | The key-value store (version 2) the secrets are in.
secretsMount :: Text
secretsMount = "kv"

{- | A secret's path is words between slashes. It ends up in a URL and in a
policy, where @+@, @*@ and quotes mean something.
-}
pathProblems :: Text -> [Text]
pathProblems path =
    ["the secret's path \"" <> path <> "\" is not words of letters, digits, '-', '_' and '.' between slashes" | not (all ok (Text.splitOn "/" path))]
  where
    ok w = not (Text.null w) && Text.any (/= '.') w && Text.all (\c -> Char.isAscii c && (Char.isAlphaNum c || c `elem` ("-_." :: String))) w

readValue :: Credential -> Text -> Text -> IO (Either Trouble Text)
readValue c path name
    | why : _ <- pathProblems path = pure (Left (Invalid why))
    | otherwise = withLogin c $ \s t -> do
        got <- ask s (Just t) GET (secretsMount <> "/data/" <> path) Nothing
        pure $ case got of
            Left why -> Left why
            Right v -> case field ["data", "data", name] v of
                Just (String value) -> Right value
                _ -> Left (Invalid ("the secret has no text in its field \"" <> name <> "\""))

{- | Sets one field and leaves the others; the version before stays in the
store. A secret that is not there is made, and only if it is still not there.
-}
writeValue :: Credential -> Text -> Text -> Text -> IO (Either Trouble ())
writeValue c path name value
    | why : _ <- pathProblems path = pure (Left (Invalid why))
    | otherwise = withLogin c $ \s t -> do
        let at = secretsMount <> "/data/" <> path
            content = "data" .= Aeson.object [Key.fromText name .= value]
        patched <- ask s (Just t) PATCH at (Just (Aeson.object [content]))
        fmap void $ case patched of
            Left (Refused 404) -> ask s (Just t) POST at (Just (Aeson.object [content, "options" .= Aeson.object ["cas" .= (0 :: Int)]]))
            _ -> pure patched
