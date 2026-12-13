module Salmon.Builtin.Nodes.Certificates where

import Salmon.Actions.UpDown (CheckResult (..), skipIfFileExists)
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), withBinary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Filesystem
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

import Control.Monad (void)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text

import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (CreateProcess, proc)

-------------------------------------------------------------------------------
data Report
    = RunOpenSSLCommand !OpenSSLCommand !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------

newtype Domain = Domain {getDomain :: Text}
    deriving (Show, Ord, Eq)

data KeyType
    = RSA2048
    | RSA4096
    deriving (Show, Ord, Eq)

data Key
    = Key
    { keyType :: KeyType
    , keyDir :: FilePath
    , keyName :: Text
    }
    deriving (Show, Ord, Eq)

data SigningRequest
    = SigningRequest
    { certDomain :: Domain
    , certKey :: Key
    , certCSRDir :: FilePath
    , certCSRName :: Text
    }
    deriving (Show, Ord, Eq)

csrPath :: SigningRequest -> FilePath
csrPath req = req.certCSRDir </> Text.unpack req.certCSRName

derPath :: SigningRequest -> FilePath
derPath req = csrPath req <> ".der"

data SelfSigned
    = SelfSigned
    { selfSignedPEMPath :: FilePath
    , selfSignedRequest :: SigningRequest
    }
    deriving (Show, Ord, Eq)

{- | A certificate authority salmon owns: a key, and a self-signed certificate
naming it.

This exists for the case where the /verifier/ and the /issuer/ are both
configured by the same graph, which public CAs (see
"Salmon.Builtin.Nodes.Acme") are no help with at all. The motivating one is
Postgres client-certificate authentication: the server is told to trust this
CA and nothing else, and each client gets a certificate from it whose
@CN@ /is/ the database role it logs in as.

Two things follow from it being a long-lived root. Its key lives in a
'retainedDir' like every other key here, so a teardown archives rather than
deletes it -- losing it invalidates nothing, but it does mean no certificate
can ever be issued again to the fleet that trusts it. And its validity is
explicit ('caValidityDays'), because a CA that outlives its leaves by less
than their own lifetime quietly breaks every renewal.
-}
data CertificateAuthority
    = CertificateAuthority
    { caKey :: Key
    , caCertPath :: FilePath
    , caCommonName :: Domain
    , caValidityDays :: Int
    }
    deriving (Show, Ord, Eq)

-- | A certificate signed by a 'CertificateAuthority' rather than by itself.
data CaSigned
    = CaSigned
    { caSignedPEMPath :: FilePath
    , caSignedRequest :: SigningRequest
    , caSignedAuthority :: CertificateAuthority
    , caSignedValidityDays :: Int
    }
    deriving (Show, Ord, Eq)

tlsKey :: Reporter Report -> Track' (Binary "openssl") -> Key -> Op
tlsKey r bin key =
    withBinary bin openssl cmd $ \up -> do
        op "certificate-key" (deps [enclosingdir]) $ \actions ->
            actions
                { help = "generate a certificate-key"
                , notes =
                    [ "does not delete keys on down"
                    ]
                , ref = mkRef "openssl" path
                , check = skipIfFileExists path
                , up = up r'
                }
  where
    cmd = GenTLSKey key.keyType path
    r' = contramap (RunOpenSSLCommand cmd) r
    path :: FilePath
    path = keyPath key

    -- retained rather than plain 'dir': tearing down a cert down the line
    -- should leave old key/cert material lying around under a timestamped
    -- name rather than deleting it.
    enclosingdir :: Op
    enclosingdir = retainedDir (Directory key.keyDir)

keyPath :: Key -> FilePath
keyPath key = key.keyDir </> Text.unpack key.keyName

signingRequest :: Reporter Report -> Track' (Binary "openssl") -> SigningRequest -> Op
signingRequest r bin req = signingRequestWith (GenCSR (keyPath req.certKey) (csrPath req) req.certDomain) r bin req

{- | 'signingRequest', with the domain also as the CSR's @subjectAltName@
(@openssl req -addext@, OpenSSL 1.1.1 or later).

Some CAs read the names of a CSR from its @subjectAltName@ only: pebble
rejects a CN-only CSR at finalize ("Order includes different number of
DNSnames identifiers than CSR specifies"). 'signingRequest' keeps its argv
(CN only) so that existing declarations are unchanged.
-}
signingRequestWithSAN :: Reporter Report -> Track' (Binary "openssl") -> SigningRequest -> Op
signingRequestWithSAN r bin req = signingRequestWith (GenCSRWithSAN (keyPath req.certKey) (csrPath req) req.certDomain [req.certDomain]) r bin req

signingRequestWith :: OpenSSLCommand -> Reporter Report -> Track' (Binary "openssl") -> SigningRequest -> Op
signingRequestWith genCSR r bin req =
    withCommand genCSR $ \makeCSR ->
        withCommand (ConvertCSR2DER csrpath derpath) $ \convert ->
            op "certificate-csr" (deps [enclosingdir, tlsKey r bin req.certKey]) $ \actions ->
                actions
                    { help = "generate a certificate signing request"
                    , ref = mkRef "openssl-csr" csrpath
                    , up = void $ makeCSR >> convert
                    }
  where
    r' cmd = contramap (RunOpenSSLCommand cmd) r
    withCommand cmd f =
        let
            g :: (Reporter Binary.Report -> IO ()) -> Op
            g callbin = f (callbin (r' cmd))
         in
            withBinary bin openssl cmd g

    csrpath :: FilePath
    csrpath = csrPath req

    derpath :: FilePath
    derpath = derPath req

    enclosingdir :: Op
    enclosingdir = retainedDir (Directory csrdir)

    csrdir :: FilePath
    csrdir = req.certCSRDir

{- | Self-signs with openssl's default validity (@openssl x509 -req@ without
@-days@: 30 days). Kept as is because changing the argv of an existing
declaration is not wanted silently; use 'selfSignForDays' for a longer one.
-}
selfSign :: Reporter Report -> Track' (Binary "openssl") -> SelfSigned -> Op
selfSign = selfSignWith Nothing

{- | 'selfSign' with an explicit validity in days. The node's @ref@ and
@help@ are those of 'selfSign', so moving a declaration to it does not
change its representative; the existing certificate is kept until its
check ('checkCertNotExpiringSoon') asks for a new one.
-}
selfSignForDays :: Int -> Reporter Report -> Track' (Binary "openssl") -> SelfSigned -> Op
selfSignForDays days = selfSignWith (Just days)

selfSignWith :: Maybe Int -> Reporter Report -> Track' (Binary "openssl") -> SelfSigned -> Op
selfSignWith validity r bin selfsigned =
    withBinary bin openssl cmd $ \up ->
        op "certificate-self-sign" (deps [signingRequest r bin selfsigned.selfSignedRequest]) $ \actions ->
            actions
                { help = "self sign a certificate"
                , ref = mkRef "openssl-selfsign" pempath
                , check = checkCertNotExpiringSoon pempath
                , up = up r'
                }
  where
    cmd = maybe (SignCSR csr key pempath) (SignCSRForDays csr key pempath) validity
    r' = contramap (RunOpenSSLCommand cmd) r
    key :: FilePath
    key = keyPath selfsigned.selfSignedRequest.certKey

    csr :: FilePath
    csr = csrPath selfsigned.selfSignedRequest

    pempath :: FilePath
    pempath = selfsigned.selfSignedPEMPath

{- | Generates the CA's own self-signed certificate (its key comes from
'tlsKey', as a dependency).

Unlike 'selfSign' this goes through @openssl req -x509@ rather than
@openssl x509 -req@, which is what marks the result as a CA
(@basicConstraints=critical,CA:TRUE@ is added by @req -x509@) -- a
certificate signed the other way is not accepted as an issuer, however much
it looks like one.
-}
certificateAuthority :: Reporter Report -> Track' (Binary "openssl") -> CertificateAuthority -> Op
certificateAuthority r bin ca =
    withBinary bin openssl cmd $ \up ->
        op "certificate-authority" (deps [enclosingdir, tlsKey r bin ca.caKey]) $ \actions ->
            actions
                { help = "self-signs the CA certificate " <> getDomain ca.caCommonName
                , notes = ["losing this key means nothing can ever be issued to the fleet that trusts it"]
                , ref = mkRef "openssl-ca" ca.caCertPath
                , check = checkCertNotExpiringSoon ca.caCertPath
                , up = up r'
                }
  where
    cmd = GenSelfSignedCa (keyPath ca.caKey) ca.caCertPath ca.caCommonName ca.caValidityDays
    r' = contramap (RunOpenSSLCommand cmd) r

    enclosingdir :: Op
    enclosingdir = retainedDir (Directory (takeDirectory ca.caCertPath))

{- | Signs a 'SigningRequest' with a 'CertificateAuthority'.

The @CN@ that ends up in the certificate is the request's
'certDomain' -- which, for a Postgres client certificate, is not a domain at
all but the database role the holder will be authenticated as. 'Domain' is
just the @CN@ under an older name; nothing here parses it.

The authority arrives as a 'Track'' rather than being built here, because
the two cases a caller has are genuinely different graphs: a CA this graph
also creates (pass @Track (certificateAuthority r bin)@) and one that was
provisioned out of band and is simply present (pass 'ignoreTrack'). Baking
in the first would make the second declare a node that tries to overwrite
somebody else's root.
-}
caSign :: Reporter Report -> Track' (Binary "openssl") -> Track' CertificateAuthority -> CaSigned -> Op
caSign r bin caTrack signed =
    withBinary bin openssl cmd $ \up ->
        op "certificate-ca-sign" (deps [signingRequest r bin signed.caSignedRequest, run caTrack ca]) $ \actions ->
            actions
                { help = "signs " <> getDomain signed.caSignedRequest.certDomain <> " with CA " <> getDomain ca.caCommonName
                , ref = mkRef "openssl-ca-sign" signed.caSignedPEMPath
                , check = checkCertNotExpiringSoon signed.caSignedPEMPath
                , up = up r'
                }
  where
    ca = signed.caSignedAuthority
    cmd =
        SignCSRWithCa
            (csrPath signed.caSignedRequest)
            ca.caCertPath
            (keyPath ca.caKey)
            signed.caSignedPEMPath
            signed.caSignedValidityDays
    r' = contramap (RunOpenSSLCommand cmd) r

{- | 'Failure' if @path@ is missing, or if the certificate there is already
expired or will expire within a day (@openssl x509 -checkend 86400@) —
'Success' otherwise. Used in place of a plain 'skipIfFileExists' wherever a
node's effect is a certificate rather than an arbitrary file, so an
out-of-date self-signed or CA-signed certificate is noticed and
regenerated rather than being treated as satisfied forever after the first
run. The ACME node ("Salmon.Builtin.Nodes.Acme".@acmeChallenge_dns01@) uses
'checkCertNotExpiringWithin' with its own renewal window (14 days by
default) instead.
-}
checkCertNotExpiringSoon :: FilePath -> IO CheckResult
checkCertNotExpiringSoon = checkCertNotExpiringWithin 86400

{- | 'Failure' if @path@ is missing, or if the certificate there is already
expired or will expire within @seconds@ (@openssl x509 -checkend SECONDS@);
'Success' otherwise. 'checkCertNotExpiringSoon' is this with a day.

A window at least as long as the certificate's lifetime makes the check
fail right after every renewal, so the node is re-applied on every pass.
-}
checkCertNotExpiringWithin :: Int -> FilePath -> IO CheckResult
checkCertNotExpiringWithin seconds path = do
    exists <- doesFileExist path
    if not exists
        then pure (Failure $ "missing: " <> Text.pack path)
        else do
            (code, _out, err) <-
                readCreateProcessWithExitCode
                    (proc "openssl" (checkendArgv seconds path))
                    ""
            pure $ case code of
                ExitSuccess -> Success
                ExitFailure _ ->
                    Failure $
                        "expired or expiring within "
                            <> describeWindow seconds
                            <> ": "
                            <> Text.pack path
                            <> ": "
                            <> Text.decodeUtf8With Text.lenientDecode err

-- | The argv (after @openssl@) of 'checkCertNotExpiringWithin'.
checkendArgv :: Int -> FilePath -> [String]
checkendArgv seconds path = ["x509", "-checkend", show seconds, "-noout", "-in", path]

{- | A window in words: @a day@ (what 'checkCertNotExpiringSoon' has always
said), @N days@ for whole days, @N s@ otherwise.
-}
describeWindow :: Int -> Text
describeWindow seconds
    | seconds == 86400 = "a day"
    | seconds > 0 && seconds `mod` 86400 == 0 = Text.pack (show (seconds `div` 86400)) <> " days"
    | otherwise = Text.pack (show seconds) <> " s"

data OpenSSLCommand
    = GenCSR FilePath FilePath Domain
    | -- | key, output CSR, CN, the DNS names of the subjectAltName
      GenCSRWithSAN FilePath FilePath Domain [Domain]
    | ConvertCSR2DER FilePath FilePath
    | SignCSR FilePath FilePath FilePath
    | -- | CSR, key, output cert, days
      SignCSRForDays FilePath FilePath FilePath Int
    | GenTLSKey KeyType FilePath
    | -- | key, output cert, CN, days
      GenSelfSignedCa FilePath FilePath Domain Int
    | -- | CSR, CA cert, CA key, output cert, days
      SignCSRWithCa FilePath FilePath FilePath FilePath Int
    deriving (Show)

openssl :: Command "openssl" OpenSSLCommand
openssl = Command $ \cmd ->
    case cmd of
        (GenTLSKey kt filepath) ->
            case kt of
                RSA2048 -> proc "openssl" ["genrsa", "-out", filepath, "2048"]
                RSA4096 -> proc "openssl" ["genrsa", "-out", filepath, "4096"]
        (GenCSR keyPath csrPath dom) ->
            proc
                "openssl"
                [ "req"
                , "-new"
                , "-key"
                , keyPath
                , "-out"
                , csrPath
                , "-subj"
                , Text.unpack $ "/CN=" <> getDomain dom
                ]
        (GenCSRWithSAN keyPath csrPath dom sans) ->
            proc
                "openssl"
                [ "req"
                , "-new"
                , "-key"
                , keyPath
                , "-out"
                , csrPath
                , "-subj"
                , Text.unpack $ "/CN=" <> getDomain dom
                , "-addext"
                , Text.unpack $ "subjectAltName=" <> Text.intercalate "," ["DNS:" <> getDomain d | d <- sans]
                ]
        (ConvertCSR2DER csrPath derPath) ->
            proc
                "openssl"
                [ "req"
                , "-in"
                , csrPath
                , "-outform"
                , "DER"
                , "-out"
                , derPath
                ]
        (SignCSR csrPath keyPath pemPath) ->
            proc
                "openssl"
                [ "x509"
                , "-req"
                , "-in"
                , csrPath
                , "-signkey"
                , keyPath
                , "-out"
                , pemPath
                ]
        (SignCSRForDays csrPath keyPath pemPath days) ->
            proc
                "openssl"
                [ "x509"
                , "-req"
                , "-in"
                , csrPath
                , "-signkey"
                , keyPath
                , "-days"
                , show days
                , "-out"
                , pemPath
                ]
        (GenSelfSignedCa keyPath certPath dom days) ->
            proc
                "openssl"
                [ "req"
                , "-x509"
                , "-new"
                , "-sha256"
                , "-key"
                , keyPath
                , "-days"
                , show days
                , "-subj"
                , Text.unpack $ "/CN=" <> getDomain dom
                , "-out"
                , certPath
                ]
        (SignCSRWithCa csrPath caCertPath caKeyPath pemPath days) ->
            proc
                "openssl"
                [ "x509"
                , "-req"
                , "-sha256"
                , "-in"
                , csrPath
                , "-CA"
                , caCertPath
                , "-CAkey"
                , caKeyPath
                , -- without a serial file openssl refuses outright; with
                  -- this it creates one next to the CA cert and increments
                  -- it, which is what makes two certificates issued to the
                  -- same CN distinguishable at revocation time.
                  "-CAcreateserial"
                , "-days"
                , show days
                , "-out"
                , pemPath
                ]
