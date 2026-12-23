module Salmon.Builtin.Nodes.Acme where

import Control.Monad (void)
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import System.FilePath (takeDirectory, (</>))

import Acme.NotAJoke.Api.Account (createAccount, fetchAccount, postCreateAccount)
import Acme.NotAJoke.Api.CSR (CSR (..))
import Acme.NotAJoke.Api.Directory (Directory (..), directory, fetchDirectory)
import Acme.NotAJoke.Api.Endpoint (AcmeError, BaseUrl, problemDetail, problemType, readProblem)
import Acme.NotAJoke.Api.Order (OrderInspected (..))
import Acme.NotAJoke.Api.Nonce (getNonce)
import Acme.NotAJoke.Api.Order (OrderIdentifier (..), OrderType (..), createOrder)
import Acme.NotAJoke.CertManagement (loadDER)
import Acme.NotAJoke.Dancer (AcmeDancer (..), DanceStep (..), ghciDance, runAcmeDance_dns01)
import Acme.NotAJoke.KeyManagement (loadJWKFile)
import Data.Maybe
import qualified Network.HTTP.Client as HTTP
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Certificates as Cert
import Salmon.Builtin.Nodes.Continuation (Continue, withContinuation)
import Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.Keys (JWKKeyPair, jwkKey, jwkfilepath)
import Salmon.Op.Ref
import Salmon.Op.Track

-- | The account's contact. An empty one registers the account without a contact.
newtype Email = Email {getEmail :: Text}
    deriving (Show, Ord, Eq)

data Account = Account
    { accountBaseUrl :: BaseUrl
    , accountKey :: JWKKeyPair
    , accountEmail :: Email
    }
    deriving (Show)

acmeAccount :: Account -> Op
acmeAccount acc =
    op "acme-account" (deps [jwkKey acc.accountKey]) $ \actions ->
        actions
            { help = "creates an account against an ACME provider"
            , ref = accountRef acc
            , up = up
            }
  where
    contacts = accountContacts acc.accountEmail
    up = void $ do
        jwk <- fromJust <$> loadJWKFile (jwkfilepath acc.accountKey)
        leDir <- orThrow "acme directory" =<< fetchDirectory (directory acc.accountBaseUrl)
        nonce <- orThrow "acme nonce" =<< getNonce leDir.newNonce
        orThrow "acme account creation" =<< postCreateAccount jwk leDir.newAccount nonce (createAccount contacts)

accountContacts :: Email -> [Text]
accountContacts (Email "") = []
accountContacts (Email e) = ["mailto:" <> e]

-- | Keyed on the contact; without one, on the account key's path.
accountRef :: Account -> Ref
accountRef acc
    | Text.null (getEmail acc.accountEmail) = mkRef "acme-account" ("no contact" :: Text, jwkfilepath acc.accountKey)
    | otherwise = mkRef "acme-account" (getEmail acc.accountEmail)

{- | Since acme-not-a-joke 0.2, ACME calls return their errors (a rejected
request, an unexpected response) as values; 0.1 threw them. Rethrowing keeps
an 'up' that fails visibly.
-}
orThrow :: String -> Either AcmeError a -> IO a
orThrow what = either (\e -> ioError $ userError $ what <> ": " <> show e) pure

{- | How long before its expiry a certificate is renewed: the node's check
fails (and the next pass orders a new certificate) once the certificate
expires within this many seconds (@openssl x509 -checkend@).
-}
newtype RenewalWindow = RenewalWindow {renewalWindowSeconds :: Int}
    deriving (Show, Eq, Ord)

{- | Two weeks (the owner's choice, escalation 5cb2c6d8). It was a fixed day
until then, which left a 90-day Let's Encrypt certificate one day for a
failing renewal to be noticed and fixed. A window at least as long as the
certificates the CA issues makes every pass order a new one: set a shorter
one for a CA with short-lived certificates.
-}
defaultRenewalWindow :: RenewalWindow
defaultRenewalWindow = renewalWindowDays 14

renewalWindowDays :: Int -> RenewalWindow
renewalWindowDays d = RenewalWindow (d * 86400)

{- | What the node's @notes@ say about its window: nothing for
'defaultRenewalWindow', so a declaration that does not choose one renders as
before; one line otherwise, so that changing the window is a changed
representative (seen by @run serve@, which re-checks the node; the
certificate is not re-ordered unless the new window makes it due).
-}
renewalWindowNotes :: RenewalWindow -> [Text]
renewalWindowNotes w
    | w == defaultRenewalWindow = []
    | otherwise = ["renews when the certificate expires within " <> Cert.describeWindow w.renewalWindowSeconds]

data Challenger
    = Challenger
    { challengerAccount :: Account
    , challengerRequest :: Cert.SigningRequest
    , challengerPEMPath :: FilePath
    , challengerContinuation :: Continue "dance" (FilePath -> DanceStep -> IO ())
    , challengerRenewal :: RenewalWindow
    -- ^ 'defaultRenewalWindow' unless the caller chooses
    }

acmeChallenge_dns01 :: Track' Challenger -> Challenger -> Op
acmeChallenge_dns01 t chall =
    withContinuation chall.challengerContinuation $ \stepdance ->
        op "acme-challenge" (deps [run t chall, enclosingdir]) $ \actions ->
            actions
                { help = "sign a certificate with an ACME challenge"
                , ref = mkRef "acme-challenge" chall.challengerPEMPath
                , notes = renewalWindowNotes chall.challengerRenewal
                , check = Cert.checkCertNotExpiringWithin chall.challengerRenewal.renewalWindowSeconds chall.challengerPEMPath
                , up = up stepdance
                }
  where
    acc :: Account
    acc = chall.challengerAccount

    -- retained rather than plain 'dir': an ACME cert directory going down
    -- should leave old cert material around under a timestamped name.
    enclosingdir :: Op
    enclosingdir = FS.retainedDir (FS.Directory $ takeDirectory chall.challengerPEMPath)

    contacts = accountContacts acc.accountEmail

    up stepdance = do
        jwk <- fromJust <$> loadJWKFile (jwkfilepath acc.accountKey)
        csr <- CSR <$> loadDER (Cert.derPath chall.challengerRequest)
        let domain = Cert.getDomain chall.challengerRequest.certDomain
        let order = createOrder (Nothing, Nothing) [OrderIdentifier DNSOrder domain]
        ending <- newIORef Nothing
        runAcmeDance_dns01 $
            AcmeDancer
                acc.accountBaseUrl
                jwk
                (fetchAccount contacts)
                csr
                order
                (\step -> do
                    maybe (pure ()) (writeIORef ending . Just) (danceEnding step)
                    stepdance chall.challengerPEMPath step)
        ended <- readIORef ending
        case ended of
            Just (Right ()) -> pure ()
            Just (Left why) -> ioError $ userError $ "acme order for " <> Text.unpack domain <> " failed: " <> why
            Nothing -> ioError $ userError $ "acme order for " <> Text.unpack domain <> " ended without a certificate"

{- | How a dance ended, when this step ends it: 'Right' once the certificate is
downloaded, 'Left' with the reason when the order failed.

The dance itself returns @()@ whatever happened (an invalid order, a rejected
request), and the step handlers of 'acmeChallenge_dns01' (e.g.
"SreBox.CertSigning"'s) do not throw: without this, an order that failed (a
challenge whose TXT record was wrong) left 'up' successful and no
certificate on disk (found while writing the F2 test, specs/self-hosted-tunnel.md 4.4.1).
The reason is the server's problem document or the order's body: neither
carries key material (the account key only signs requests; the proofs are
public DNS values).
-}
danceEnding :: DanceStep -> Maybe (Either String ())
danceEnding step =
    case step of
        Done _ _ -> Just (Right ())
        InvalidOrder (OrderInspected rsp) -> Just (Left $ "invalid order: " <> LBS8.unpack (HTTP.responseBody rsp))
        OtherError txt -> Just (Left $ Text.unpack txt)
        AcmeFailure err -> Just (Left $ describe err)
        _ -> Nothing
  where
    describe err =
        case readProblem err of
            Just problem -> Text.unpack $ Text.unwords $ catMaybes [problemType problem, problemDetail problem]
            Nothing -> show err
