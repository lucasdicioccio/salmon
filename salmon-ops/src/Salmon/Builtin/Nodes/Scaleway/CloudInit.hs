{- | A cloud-init document handed to Scaleway when an operating system is
installed. It is read by the machine at its first boot, and is best kept to
what makes the machine reachable ('Reachable'); salmon does the rest over ssh.

__It must not carry a secret.__ Scaleway keeps it and gives it back to anybody
who may read the server (its API has it in the server's @user_data@, and says
nothing of leaving it out), and cloud-init keeps a copy on the machine. The
nodes show where it comes from, never its text.
-}
module Salmon.Builtin.Nodes.Scaleway.CloudInit (
    CloudInit (..),
    describe,
    document,
    maxBytes,
    renderReachable,
) where

import Control.Exception (IOException, try)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isAsciiLower, isControl, isDigit)
import Data.Text (Text)
import qualified Data.Text as Text

data CloudInit
    = -- | a user who logs in with one of these public keys and may use @sudo@
      -- without a password, next to the image's own user
      Reachable Text [Text]
    | -- | a file on the machine that runs salmon, read when it is needed
      Document FilePath
    deriving (Eq, Show)

-- | For a node's notes.
describe :: CloudInit -> Text
describe c = case c of
    Reachable user keys -> "cloud-init: the user " <> user <> ", with sudo, for the public keys " <> Text.intercalate ", " keys
    Document path -> "cloud-init: the document " <> Text.pack path <> ", which must hold no secret: whoever may read the server at Scaleway can read it"

{- | 16 KiB. From Scaleway's Terraform provider, which refuses more; the API's
documentation gives no limit.
-}
maxBytes :: Int
maxBytes = 16384

-- | The bytes to send, or what is wrong with them (without quoting any).
document :: CloudInit -> IO (Either Text ByteString)
document c = case c of
    Reachable user keys -> pure (renderReachable user keys >>= sized "the cloud-init document")
    Document path -> do
        got <- try (ByteString.readFile path) :: IO (Either IOException ByteString)
        pure $ case got of
            Left _ -> Left (Text.pack path <> " (the cloud-init document) cannot be read")
            Right bytes -> sized (Text.pack path) bytes
  where
    sized what bytes
        | ByteString.null bytes = Left (what <> " is empty")
        | ByteString.length bytes > maxBytes = Left (what <> " is longer than " <> Text.pack (show maxBytes) <> " bytes")
        | otherwise = Right bytes

-- | JSON, which is YAML: there is no quoting to get wrong.
renderReachable :: Text -> [Text] -> Either Text ByteString
renderReachable user keys
    | not (userName user) = Left "the cloud-init user is not a user name"
    | null keys || not (all publicKey keys) = Left "the cloud-init user needs public keys, each on one line"
    | otherwise =
        Right . LByteString.toStrict $
            "#cloud-config\n"
                <> Aeson.encode
                    ( Aeson.object
                        [ "users"
                            .= [ Aeson.String "default"
                               , Aeson.object
                                    [ "name" .= user
                                    , "shell" .= ("/bin/bash" :: Text)
                                    , "lock_passwd" .= True
                                    , "sudo" .= ("ALL=(ALL) NOPASSWD:ALL" :: Text)
                                    , "ssh_authorized_keys" .= keys
                                    ]
                               ]
                        ]
                    )
                <> "\n"
  where
    userName u = case Text.uncons u of
        Just (c, rest) -> (isAsciiLower c || c == '_') && Text.length u <= 32 && Text.all (\x -> isAsciiLower x || isDigit x || x `elem` ("_-" :: String)) rest
        Nothing -> False
    -- a private key has line ends, and starts with dashes
    publicKey k = any (`Text.isPrefixOf` k) ["ssh-", "ecdsa-", "sk-"] && length (Text.words k) >= 2 && not (Text.any isControl k)
