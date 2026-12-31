{- | OpenSSH public keys and certificates, read as data: enough to tell which
key a certificate is for, who signed it, for which names and until when,
without asking @ssh-keygen -L@ (whose times are in the local time zone and
whose keys are fingerprints).

Everything here is public material and pure. __Nothing here verifies a
signature__: what a certificate says is believed only as far as "is this file
the one salmon would write", which is what a node's @check@ asks. The ssh
client is what verifies, at each connection.

The wire format is OpenSSH's @PROTOCOL.certkeys@.
-}
module Salmon.Builtin.Nodes.Keys.Certificate (
    -- * Public keys
    PublicKey (..),
    parsePublicKey,
    renderPublicKey,
    hostKeyTypes,

    -- * Certificates
    Certificate (..),
    CertificateType (..),
    parseCertificate,

    -- * Is it the one we want
    Wanted (..),
    certificateProblem,

    -- * Names
    validHostName,
) where

import Control.Monad (guard, unless)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import Data.Char (isAsciiLower, isDigit)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import Data.Word (Word64)

-------------------------------------------------------------------------------

-- | A public key as OpenSSH writes it: @TYPE BASE64@, the comment dropped.
data PublicKey = PublicKey
    { publicKeyType :: Text
    , publicKeyBlob :: ByteString
    -- ^ decoded; it starts with its own type, which 'parsePublicKey' holds
    -- to 'publicKeyType'
    }
    deriving (Eq, Ord, Show)

{- | The key types a host may have, the preferred first. An allowlist: what is
read here ends up on a line of a known-hosts file.
-}
hostKeyTypes :: [Text]
hostKeyTypes = ["ssh-ed25519", "ecdsa-sha2-nistp256", "ecdsa-sha2-nistp384", "ecdsa-sha2-nistp521", "ssh-rsa"]

{- | One public key, on one line, of one of 'hostKeyTypes', whose bytes are a
whole key of that type. The reason never quotes the input.
-}
parsePublicKey :: Text -> Either Text PublicKey
parsePublicKey t = case filter (not . Text.null) (map Text.strip (Text.lines t)) of
    [line] -> case Text.words line of
        (ty : b64 : _comment) -> do
            count <- maybe (Left "not a public key of a type a host may have") Right (fieldsOf ty)
            blob <- decode b64
            let whole = do
                    (inner, rest) <- string blob
                    guard (inner == Text.encodeUtf8 ty)
                    (_, end) <- strings count rest
                    guard (ByteString.null end)
            maybe (Left ("the bytes are not a whole " <> ty <> " key")) (const (Right (PublicKey ty blob))) whole
        _ -> Left "not a public key: expected `TYPE BASE64`"
    [] -> Left "no public key: it is empty"
    _ -> Left "more than one line where one public key was expected"

-- | @TYPE BASE64@, without a comment or a newline.
renderPublicKey :: PublicKey -> Text
renderPublicKey k = k.publicKeyType <> " " <> Text.decodeUtf8With Text.lenientDecode (Base64.encode k.publicKeyBlob)

-- | How many strings follow the type in a key's blob (and the nonce in a certificate's).
fieldsOf :: Text -> Maybe Int
fieldsOf ty
    | ty == "ssh-ed25519" = Just 1
    | ty `elem` hostKeyTypes = Just 2 -- curve and point, or exponent and modulus
    | otherwise = Nothing

decode :: Text -> Either Text ByteString
decode = either (const (Left "the key is not base64")) Right . Base64.decode . Text.encodeUtf8

-------------------------------------------------------------------------------

data CertificateType = UserCertificate | HostCertificateType
    deriving (Eq, Show)

data Certificate = Certificate
    { certKey :: PublicKey
    -- ^ the key it is for
    , certType :: CertificateType
    , certKeyId :: Text
    , certPrincipals :: [Text]
    , certValidAfter :: Word64
    -- ^ seconds since the epoch
    , certValidBefore :: Word64
    , certSigner :: ByteString
    -- ^ the CA's public key blob ('publicKeyBlob' of its @.pub@)
    }
    deriving (Eq, Show)

{- | A certificate file (@TYPE-cert-v01\@openssh.com BASE64 comment@). Says
nothing of its signature.
-}
parseCertificate :: Text -> Either Text Certificate
parseCertificate t = case Text.words <$> filter (not . Text.null) (map Text.strip (Text.lines t)) of
    [ty : b64 : _comment] -> do
        plain <- maybe (Left "not a certificate") Right (Text.stripSuffix "-cert-v01@openssh.com" ty)
        count <- maybe (Left "a certificate for a key of another type than a host's") Right (fieldsOf plain)
        blob <- decode b64
        maybe (Left "the certificate cannot be read") Right (body ty plain count blob)
    _ -> Left "not one certificate"
  where
    body ty plain count blob = do
        (inner, r0) <- string blob
        guard (inner == Text.encodeUtf8 ty)
        (_nonce, r1) <- string r0
        (key, r2) <- strings count r1
        (_serial, r3) <- word 8 r2
        (kind, r4) <- word 4 r3
        kind' <- case kind of
            1 -> Just UserCertificate
            2 -> Just HostCertificateType
            _ -> Nothing
        (keyId, r5) <- string r4
        (names, r6) <- string r5
        principals <- allStrings names
        (after, r7) <- word 8 r6
        (before, r8) <- word 8 r7
        (_critical, r9) <- string r8
        (_extensions, r10) <- string r9
        (_reserved, r11) <- string r10
        (signer, r12) <- string r11
        (_signature, end) <- string r12
        guard (ByteString.null end)
        pure
            Certificate
                { certKey = PublicKey plain (mconcat (map putString (Text.encodeUtf8 plain : key)))
                , certType = kind'
                , certKeyId = lenient keyId
                , certPrincipals = map lenient principals
                , certValidAfter = after
                , certValidBefore = before
                , certSigner = signer
                }
    lenient = Text.decodeUtf8With Text.lenientDecode

-- the two shapes of the wire format: a length-prefixed string, a big-endian number

string :: ByteString -> Maybe (ByteString, ByteString)
string b = do
    (n, rest) <- word 4 b
    guard (n <= fromIntegral (ByteString.length rest))
    pure (ByteString.splitAt (fromIntegral n) rest)

strings :: Int -> ByteString -> Maybe ([ByteString], ByteString)
strings n b
    | n <= 0 = Just ([], b)
    | otherwise = do
        (x, rest) <- string b
        (xs, end) <- strings (n - 1) rest
        pure (x : xs, end)

allStrings :: ByteString -> Maybe [ByteString]
allStrings b
    | ByteString.null b = Just []
    | otherwise = do
        (x, rest) <- string b
        (x :) <$> allStrings rest

word :: Int -> ByteString -> Maybe (Word64, ByteString)
word n b
    | ByteString.length b < n = Nothing
    | otherwise =
        let (h, rest) = ByteString.splitAt n b
         in Just (ByteString.foldl' (\acc w -> (acc `shiftL` 8) .|. fromIntegral w) 0 h, rest)

putString :: ByteString -> ByteString
putString b = ByteString.pack [fromIntegral ((ByteString.length b `shiftR` s) .&. 0xff) | s <- [24, 16, 8, 0]] <> b

-------------------------------------------------------------------------------

-- | What a host's certificate has to say to be left as it is.
data Wanted = Wanted
    { wantedKey :: PublicKey
    , wantedSigner :: PublicKey
    , wantedPrincipals :: [Text]
    , wantedRemaining :: Word64
    -- ^ seconds it must still be valid for
    }
    deriving (Eq, Show)

{- | Why a certificate is not the one wanted at this time (seconds since the
epoch), or 'Nothing' when it is.
-}
certificateProblem :: Word64 -> Wanted -> Certificate -> Maybe Text
certificateProblem now wanted cert = either Just (const Nothing) $ do
    unless (cert.certType == HostCertificateType) $ Left "it is a user's certificate, not a host's"
    unless (cert.certKey == wanted.wantedKey) $ Left "it is for another host key"
    unless (cert.certSigner == wanted.wantedSigner.publicKeyBlob) $ Left "another CA signed it"
    unless (cert.certPrincipals == wanted.wantedPrincipals) $ Left "it is for other names"
    unless (cert.certValidAfter <= now) $ Left "it is not valid yet"
    unless (now < cert.certValidBefore) $ Left "it has expired"
    unless (cert.certValidBefore - now >= wanted.wantedRemaining) $ Left "it expires soon"

{- | A name fit to be a host certificate's principal, a known-hosts pattern
and a @HostKeyAlias@ at once: lowercase letters, digits, @.@, @-@ and @_@,
starting with a letter or a digit.

ssh reads @*@, @?@ and @!@ in both of the first two as patterns, so a
certificate for @*@ would be good for every host the CA is trusted for; and
it compares names in lowercase.
-}
validHostName :: Text -> Bool
validHostName t =
    not (Text.null t)
        && Text.length t <= 253
        && Text.all (\c -> plain c || c `elem` (".-_" :: String)) t
        && plain (Text.head t)
  where
    plain c = isAsciiLower c || isDigit c
