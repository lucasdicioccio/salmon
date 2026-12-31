module Salmon.Builtin.Nodes.Keys where

import Salmon.Actions.UpDown (CheckResult (..), skipIfFileExists)
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), withBinary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Filesystem
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

import qualified Salmon.Builtin.Nodes.Keys.Certificate as Certificate

import Control.Exception (IOException, try)
import Control.Monad (void)
import qualified Crypto.JOSE.JWK as JWK
import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as LBS
import Data.Functor.Contravariant (contramap)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.ByteString as ByteString
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import Data.Time.Clock.POSIX (getPOSIXTime)

import System.FilePath (dropExtension, (</>))
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (CreateProcess, proc)

data Report
    = MakeSshKey !SSHKeyPair Binary.Report
    | SignKeyReport !SSHKeyPair Binary.Report
    | SignHostKeyReport !HostCertificate Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------

data KeyType
    = RSA2048
    | RSA4096
    | ED25519
    deriving (Eq, Ord, Show)

data SSHKeyPair = SSHKeyPair {sshKeyType :: KeyType, sshKeyDir :: FilePath, sshKeyName :: Text}
    deriving (Eq, Ord, Show)

privateKeyPath :: SSHKeyPair -> FilePath
privateKeyPath key = key.sshKeyDir </> Text.unpack key.sshKeyName

publicKeyPath :: SSHKeyPair -> FilePath
publicKeyPath key = key.sshKeyDir </> Text.unpack key.sshKeyName <> ".pub"

publicCAKeyPath :: SSHKeyPair -> FilePath
publicCAKeyPath key = key.sshKeyDir </> Text.unpack key.sshKeyName <> "-cert.pub"

-------------------------------------------------------------------------------

sshKey :: Reporter Report -> Track' (Binary "ssh-keygen") -> SSHKeyPair -> Op
sshKey r bin key =
    withBinary bin sshkeygen (Keygen (key.sshKeyType, filepath)) $ \up ->
        op "ssh-key" (deps [enclosingdir]) $ \actions ->
            actions
                { help = "generate an ssh-key"
                , notes =
                    [ "keeps keys around"
                    ]
                , ref = mkRef "ssh" (sshdir, key.sshKeyName)
                , check = skipIfFileExists filepath
                , up = up r'
                }
  where
    r' :: Reporter Binary.Report
    r' = contramap (MakeSshKey key) r
    filename :: FilePath
    filename = Text.unpack key.sshKeyName

    sshdir :: FilePath
    sshdir = key.sshKeyDir

    filepath :: FilePath
    filepath = sshdir </> filename

    enclosingdir :: Op
    enclosingdir = dir (Directory sshdir)

newtype Keygen = Keygen (KeyType, FilePath)

sshkeygen :: Command "ssh-keygen" Keygen
sshkeygen = Command $ \(Keygen (kt, filepath)) ->
    case kt of
        RSA2048 -> proc "ssh-keygen" ["-t", "rsa", "-b", "2048", "-N", "", "-f", filepath]
        RSA4096 -> proc "ssh-keygen" ["-t", "rsa", "-b", "4096", "-N", "", "-f", filepath]
        ED25519 -> proc "ssh-keygen" ["-t", "ed25519", "-N", "", "-f", filepath]

newtype KeyIdentifier = KeyIdentifier {getIdentifier :: Text}
    deriving (Eq, Ord, Show)

data SSHCertificateAuthority = SSHCertificateAuthority {sshcaKey :: SSHKeyPair}
    deriving (Eq, Ord, Show)

-------------------------------------------------------------------------------

newtype Principal = Principal {getPrincipal :: Text}
    deriving (Eq, Ord, Show)

{- | @principals@ must be non-empty: modern OpenSSH (checked against 9.6p1)
rejects a certificate with an empty principal list outright at auth time
(@Certificate lacks principal list@), even with a matching
@TrustedUserCAKeys@ — it is not, as older docs/folklore suggest, "valid for
any principal" (hand-validated 2026-08-20, see
@specs/qemu-test-vms-progress.md@). Pass the login name(s) this key is
meant to authenticate as, e.g. @[Principal "root"]@.
-}
signKey ::
    Reporter Report ->
    Track' (Binary "ssh-keygen") ->
    SSHCertificateAuthority ->
    KeyIdentifier ->
    [Principal] ->
    SSHKeyPair ->
    Op
signKey r bin ca kid principals keyToSign =
    withBinary bin sshsign (SignKey (ca, kid, principals, (privateKeyPath keyToSign))) $ \up ->
        op "ssh-ca-sign" (deps preds) $ \actions ->
            actions
                { help = "sign a SSH-key"
                , ref = mkRef "ssh-ca-sign" (show ca, kid.getIdentifier)
                , check = skipIfFileExists (publicCAKeyPath keyToSign)
                , up = up r'
                }
  where
    r' = contramap (SignKeyReport keyToSign) r
    preds =
        [ sshKey r bin keyToSign
        , sshKey r bin ca.sshcaKey
        ]

newtype SignKey = SignKey (SSHCertificateAuthority, KeyIdentifier, [Principal], FilePath)

sshsign :: Command "ssh-keygen" SignKey
sshsign = Command $ \(SignKey (ca, kid, principals, certifiedPath)) ->
    proc "ssh-keygen" $
        [ "-s"
        , privateKeyPath ca.sshcaKey
        , "-I"
        , Text.unpack kid.getIdentifier
        , "-n"
        , Text.unpack (Text.intercalate "," (map getPrincipal principals))
        , certifiedPath
        ]

-------------------------------------------------------------------------------

{- | A host's certificate: the CA's word that a host key belongs to these
names, which is what lets a client trust a machine it has never met
(an @\@cert-authority@ line, "Salmon.Builtin.Nodes.SshHostCertificate").

Only the host's /public/ key is needed, so the private one stays on the
machine that made it, and the CA's stays here.
-}
data HostCertificate = HostCertificate
    { hostCertCa :: SSHCertificateAuthority
    , hostCertIdentifier :: KeyIdentifier
    -- ^ said in the host's and the client's logs; it grants nothing
    , hostCertPrincipals :: [Principal]
    -- ^ the names clients will know the host by. At least one, each a
    -- 'Certificate.validHostName'.
    , hostCertValidity :: HostCertValidity
    , hostCertPublicKey :: FilePath
    -- ^ the host's public key, @NAME.pub@; the certificate is written next
    -- to it ('hostCertificatePath')
    }
    deriving (Eq, Show)

data HostCertValidity = HostCertValidity
    { validDays :: Int
    , renewDays :: Int
    -- ^ signed again once fewer days than this are left; less than 'validDays'
    }
    deriving (Eq, Show)

-- | 30 days, renewed by an @up@ (or by @run serve@) in the last 10.
defaultHostCertValidity :: HostCertValidity
defaultHostCertValidity = HostCertValidity 30 10

-- | @NAME.pub@'s certificate is @NAME-cert.pub@: @ssh-keygen@'s own choice.
hostCertificatePath :: HostCertificate -> FilePath
hostCertificatePath hc = dropExtension hc.hostCertPublicKey <> "-cert.pub"

{- | Signs a host's public key (@ssh-keygen -s CA -h@). The public key file is
not made here: the caller injects the node that puts it there.

Unlike 'signKey', whose check is "the file is there", this one reads the
certificate: another host key (the machine was made again), another CA, other
names or a validity that is running out ('HostCertValidity') all have it
signed again. The validity starts an hour early, for a host whose clock is
behind.

@down@ removes the certificate from here; the host's copy stays good until it
expires.

A bad declaration ('hostCertProblems') is a failure of @up@, before the CA is
used.
-}
signHostKey :: Reporter Report -> Track' (Binary "ssh-keygen") -> HostCertificate -> Op
signHostKey r bin hc =
    withBinary bin sshsignHost hc $ \up ->
        op "ssh-ca-sign-host" (deps [sshKey r bin hc.hostCertCa.sshcaKey]) $ \actions ->
            actions
                { help = "sign a SSH host key"
                , notes =
                    [ "for: " <> Text.intercalate ", " (map getPrincipal hc.hostCertPrincipals)
                    , "valid " <> tshow hc.hostCertValidity.validDays <> " days, renewed in the last " <> tshow hc.hostCertValidity.renewDays
                    ]
                , ref = mkRef "ssh-ca-sign-host" (hostCertificatePath hc)
                , check = maybe Success Failure <$> hostCertificateProblem hc
                , up = case hostCertProblems hc of
                    [] -> up (contramap (SignHostKeyReport hc) r)
                    ps -> ioError (userError ("not signing a host key: " <> Text.unpack (Text.intercalate "; " ps)))
                , down = removeFileIfPresent (hostCertificatePath hc)
                }
  where
    tshow = Text.pack . show

-- | Why a declaration is refused.
hostCertProblems :: HostCertificate -> [Text]
hostCertProblems hc =
    concat
        [ ["no name to certify the host for" | null hc.hostCertPrincipals]
        , [ "a name is not a lowercase host name (a pattern would stand for other hosts too)"
          | not (all (Certificate.validHostName . getPrincipal) hc.hostCertPrincipals)
          ]
        , ["the validity must be at least a day, and longer than the renewal's" | v.validDays < 1 || v.renewDays < 0 || v.renewDays >= v.validDays]
        , ["the host's public key file must end in .pub" | not (".pub" `Text.isSuffixOf` Text.pack hc.hostCertPublicKey)]
        ]
  where
    v = hc.hostCertValidity

-- | Why the certificate on disk is not the declared one now, or 'Nothing'.
hostCertificateProblem :: HostCertificate -> IO (Maybe Text)
hostCertificateProblem hc = do
    hostKey <- readKeyFile Certificate.parsePublicKey hc.hostCertPublicKey
    ca <- readKeyFile Certificate.parsePublicKey (publicKeyPath hc.hostCertCa.sshcaKey)
    cert <- readKeyFile Certificate.parseCertificate (hostCertificatePath hc)
    now <- floor <$> getPOSIXTime
    pure $ case (,,) <$> hostKey <*> ca <*> cert of
        Left why -> Just why
        Right (k, s, c) ->
            ((Text.pack (hostCertificatePath hc) <> ": ") <>)
                <$> Certificate.certificateProblem
                    now
                    (Certificate.Wanted k s (map getPrincipal hc.hostCertPrincipals) (fromIntegral hc.hostCertValidity.renewDays * 86400))
                    c

-- | Reads a file of public key material, the reason naming the file only.
readKeyFile :: (Text -> Either Text a) -> FilePath -> IO (Either Text a)
readKeyFile parse path = do
    r <- try (ByteString.readFile path) :: IO (Either IOException ByteString.ByteString)
    pure $ case r of
        Left _ -> Left ("missing: " <> Text.pack path)
        Right bytes -> either (Left . ((Text.pack path <> ": ") <>)) Right (parse (Text.decodeUtf8With Text.lenientDecode bytes))

sshsignHost :: Command "ssh-keygen" HostCertificate
sshsignHost = Command $ \hc ->
    proc "ssh-keygen" $
        [ "-s"
        , privateKeyPath hc.hostCertCa.sshcaKey
        , "-h"
        , "-I"
        , Text.unpack hc.hostCertIdentifier.getIdentifier
        , "-n"
        , Text.unpack (Text.intercalate "," (map getPrincipal hc.hostCertPrincipals))
        , "-V"
        , "-1h:+" <> show hc.hostCertValidity.validDays <> "d"
        , hc.hostCertPublicKey
        ]

data JWKKeyPair = JWKKeyPair {jwkKeyType :: KeyType, jwkKeyDir :: FilePath, jwkKeyName :: Text}
    deriving (Eq, Ord, Show)

jwkfilepath :: JWKKeyPair -> FilePath
jwkfilepath key =
    key.jwkKeyDir </> Text.unpack key.jwkKeyName

jwkKey :: JWKKeyPair -> Op
jwkKey key =
    op "jwk-key" (deps [enclosingdir]) $ \actions ->
        actions
            { help = "generate a jwk-key"
            , notes = ["keeps keys around"]
            , ref = mkRef "jwk" (jwkdir, key.jwkKeyName)
            , check = skipIfFileExists (jwkfilepath key)
            , up = up
            }
  where
    up :: IO ()
    up = jwk >>= LBS.writeFile (jwkfilepath key) . encode

    jwk :: IO JWK.JWK
    jwk = case key.jwkKeyType of
        RSA2048 -> JWK.genJWK (JWK.RSAGenParam (2048 `div` 8))
        RSA4096 -> JWK.genJWK (JWK.RSAGenParam (4096 `div` 8))
        ED25519 -> JWK.genJWK (JWK.OKPGenParam JWK.Ed25519)

    filename :: FilePath
    filename = Text.unpack key.jwkKeyName

    jwkdir :: FilePath
    jwkdir = key.jwkKeyDir

    enclosingdir :: Op
    enclosingdir = dir (Directory jwkdir)
