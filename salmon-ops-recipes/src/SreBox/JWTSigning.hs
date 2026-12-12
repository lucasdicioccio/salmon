{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedRecordDot #-}

module SreBox.JWTSigning where

import Data.Aeson (FromJSON, ToJSON)
import Data.Aeson as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Base64.URL as B64Url
import qualified Data.ByteString.Lazy as LByteString
import Control.Exception (throwIO)
import qualified Data.ByteString.Base16 as B16
import qualified Data.ByteString.Char8 as C8
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Jose.Jwa as Jose
import qualified Jose.Jws as Jose
import qualified Jose.Jwt as Jose

import Salmon.Actions.UpDown (skipIfFileExists)
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Secrets as Secrets
import Salmon.Op.OpGraph (OpGraph (..), inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (using)
import Salmon.Reporter

-------------------------------------------------------------------------------

{- | What 'signHmac' reports. The 'Secrets.Secret' carries the key's type,
size and path only: the key bytes are read inside 'up' and never reach a
report, stdout, stderr, @help@ or @notes@ (CLAUDE.md, "Secrets").
-}
data Report
    = Sign !Secrets.Secret FilePath
    deriving (Show)

signHmac :: Reporter Report -> Tracked' Secrets.Secret -> ByteString -> FilePath -> Op
signHmac r secret jwtPayload jwtPath =
    using secret $ \sekret ->
        op "jwt-signed-token" nodeps $ \actions ->
            actions
                { help = "derive a JWT for claims and and a given signing Key"
                , ref = mkRef "sign-jwt" jwtPath
                , check = skipIfFileExists jwtPath
                , up = up sekret
                }
  where
    up sekret = do
        runReporter r (Sign sekret jwtPath)
        keytxt <- ByteString.readFile sekret.secret_path
        case signToken sekret keytxt jwtPayload of
            Left err -> throwIO (userError (renderSignError jwtPath err))
            Right blob -> LByteString.writeFile jwtPath (Aeson.encode blob)

{- | Why 'signHmac' could not sign. Neither constructor holds a key byte nor
a digest of one: 'KeyNotHex' carries the key file's path and the hex
decoder's own message (an offset or "invalid bytestring size", never the
offending character), 'SigningFailed' the error @jose-jwt@ returned.
-}
data SignError
    = KeyNotHex !FilePath !String
    | SigningFailed !Jose.JwtError
    deriving (Show)

{- | The HMAC key a key file's contents stand for, by the secret's type.

* 'Secrets.Base64' / 'Secrets.Base64SafeUrl': decoded leniently.
* 'Secrets.Hex': the file's bytes, /undecoded/: the ASCII hex text is the key.
  This is how 'signHmac' always behaved, kept so that existing declarations
  keep writing the same tokens.
* 'Secrets.HexDecoded': the bytes the hex spells. Surrounding ASCII
  whitespace (a trailing newline from an editor) is ignored; anything else
  that is not hex fails.
-}
hmacKey :: Secrets.Secret -> ByteString -> Either SignError ByteString
hmacKey sekret keytxt =
    case sekret.secret_type of
        Secrets.Base64 -> Right (B64.decodeLenient keytxt)
        Secrets.Base64SafeUrl -> Right (B64Url.decodeLenient keytxt)
        Secrets.Hex -> Right keytxt
        Secrets.HexDecoded ->
            either (Left . KeyNotHex sekret.secret_path) Right (B16.decode (C8.strip keytxt))

-- | Sign the claims with HS256 under the key 'hmacKey' derives.
signToken :: Secrets.Secret -> ByteString -> ByteString -> Either SignError Jose.Jwt
signToken sekret keytxt jwtPayload = do
    key <- hmacKey sekret keytxt
    signWith Jose.HS256 key jwtPayload

{- | 'Jose.hmacEncode', its error kept. Only 'Jose.HS256' is used by
'signHmac'; the algorithm is a parameter so that the failure path can be
exercised (an HS256 signature over a 'ByteString' key does not fail).
-}
signWith :: Jose.JwsAlg -> ByteString -> ByteString -> Either SignError Jose.Jwt
signWith alg key jwtPayload =
    either (Left . SigningFailed) Right (Jose.hmacEncode alg key jwtPayload)

{- | The text the @up@ of 'signHmac' throws. Public (CLAUDE.md, "Secrets"): the
token path, the key file's path and the error, never key bytes.
-}
renderSignError :: FilePath -> SignError -> String
renderSignError jwtPath err =
    "sign-jwt " <> jwtPath <> ": " <> case err of
        KeyNotHex keyPath why ->
            "the key file " <> keyPath <> " is declared HexDecoded but is not valid hex (" <> why <> ")"
        SigningFailed joseErr ->
            "HS256 signing failed: " <> show joseErr
