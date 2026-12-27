{-# LANGUAGE DeriveGeneric #-}

{- | A certificate @run serve@ gets and renews by itself: what the
@--acme-*@ options mean, what whoever orders the certificates must provide
('Provider'), and what the loop says about them ('CertificateStatus').

There is no ACME client here, and none in this package: a binary that wants
the options puts a 'Provider' in
'Salmon.Builtin.CommandLine.hookCertificates' (the @salmon-ops-acme@ package
has one). Every other binary knows the options and refuses them, and its
plan holds no ACME package.

Everything here is pure but the fields of 'Certificates', which are the
provider's.
-}
module Salmon.Actions.Serve.Certificate (
    -- * The options
    AcmeOptions (..),
    noAcme,
    acmeFlagsGiven,
    acmeFlagsMissing,
    validateAcmeOptions,
    validateDomain,
    validateDirectory,
    validateContact,
    Wanted (..),
    Challenge (..),

    -- * The provider
    Provider,
    Certificates (..),

    -- * The port 80 side
    challengeToken,

    -- * What is said of a certificate
    CertificateStatus (..),
    CertificateState (..),
    renderCertificateState,
    renderCertificate,
) where

import Control.Monad (unless, when)
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.ByteString as ByteString
import Data.Char (isAscii, isAsciiLower, isAsciiUpper, isDigit, isPrint)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import GHC.Generics (Generic)
import qualified Network.TLS as TLS
import System.FilePath (isAbsolute)

import Salmon.Actions.Serve.HttpBind (parseHostPortFor)

-------------------------------------------------------------------------------

-- | The @--acme-*@ flags of @run serve@, as typed.
data AcmeOptions = AcmeOptions
    { acmeDomains :: ![Text]
    -- ^ @--acme-domain NAME@, repeatable
    , acmeContacts :: ![Text]
    -- ^ @--acme-contact ADDRESS@, repeatable
    , acmeDirectory :: !(Maybe Text)
    -- ^ @--acme-directory URL@; there is no default
    , acmeStateDir :: !(Maybe FilePath)
    -- ^ @--acme-state-dir DIR@
    , acmeChallenge :: !(Maybe Text)
    -- ^ @--acme-challenge http-01|tls-alpn-01@, @http-01@ when left out
    , acmeHttp :: !(Maybe String)
    -- ^ @--acme-http HOST:PORT@, where the HTTP-01 challenges are answered
    }
    deriving (Eq, Ord, Show, Generic)

instance FromJSON AcmeOptions
instance ToJSON AcmeOptions

-- | None of them: no certificate is ordered, which is the default.
noAcme :: AcmeOptions
noAcme = AcmeOptions [] [] Nothing Nothing Nothing Nothing

-- | A validated 'AcmeOptions': what to order, from whom, and how to prove it.
data Wanted = Wanted
    { wantedDomains :: !(NonEmpty Text)
    -- ^ lower case, without repeats; one certificate each
    , wantedContacts :: ![Text]
    -- ^ @mailto:@ addresses
    , wantedDirectory :: !Text
    -- ^ the URL of the ACME directory
    , wantedStateDir :: !FilePath
    , wantedChallenge :: !Challenge
    }
    deriving (Eq, Show)

-- | How the authority is shown that this server answers for a name.
data Challenge
    = -- | it asks over plain HTTP, on port 80 of the name; this is where the
      -- listener that answers binds
      Http01 !String !Int
    | -- | it opens a TLS connection to port 443 of the name, which the
      -- @--http-tcp@ listener answers
      TlsAlpn01
    deriving (Eq, Show)

-- | The names of the @--acme-*@ flags that were typed.
acmeFlagsGiven :: AcmeOptions -> [Text]
acmeFlagsGiven o =
    [ flag
    | (flag, True) <-
        [ ("--acme-domain", not (null o.acmeDomains))
        , ("--acme-contact", not (null o.acmeContacts))
        , ("--acme-directory", isJust o.acmeDirectory)
        , ("--acme-state-dir", isJust o.acmeStateDir)
        , ("--acme-challenge", isJust o.acmeChallenge)
        , ("--acme-http", isJust o.acmeHttp)
        ]
    ]

{- | The @--acme-*@ flags still needed beside the ones typed: the names, the
directory and the state directory always, and where to answer for HTTP-01
(which is also what an absent @--acme-challenge@ means).
-}
acmeFlagsMissing :: AcmeOptions -> [Text]
acmeFlagsMissing o =
    [ flag
    | (flag, True) <-
        [ ("--acme-domain", null o.acmeDomains)
        , ("--acme-directory", o.acmeDirectory == Nothing)
        , ("--acme-state-dir", o.acmeStateDir == Nothing)
        , ("--acme-http", o.acmeHttp == Nothing && maybe True (== "http-01") o.acmeChallenge)
        ]
    ]

{- | 'Nothing' when none of the flags is given; a 'Wanted' when they are all
there and good; otherwise what is wrong. Nothing is defaulted but the
challenge type: least of all the directory, since an order there counts
against somebody's limits, and a test authority's certificate is one no
browser takes.
-}
validateAcmeOptions :: AcmeOptions -> Either Text (Maybe Wanted)
validateAcmeOptions o
    | null (acmeFlagsGiven o) = Right Nothing
    | otherwise = do
        httpWanted <- case o.acmeChallenge of
            Nothing -> Right True
            Just "http-01" -> Right True
            Just "tls-alpn-01" -> Right False
            Just other -> Left ("--acme-challenge: http-01 or tls-alpn-01, not " <> quoted other)
        when (not httpWanted && isJust o.acmeHttp) $
            Left "--acme-http is where http-01 challenges are answered: not with --acme-challenge tls-alpn-01, which the --http-tcp listener answers"
        case (acmeFlagsMissing o, o.acmeDomains, o.acmeDirectory, o.acmeStateDir) of
            ([], first : others, Just directory, Just dir) -> do
                name <- validateDomain first
                names <- traverse validateDomain others
                contacts <- traverse validateContact o.acmeContacts
                url <- validateDirectory directory
                unless (isAbsolute dir) $ Left ("--acme-state-dir: an absolute path, not " <> quoted (Text.pack dir))
                challenge <- maybe (Right TlsAlpn01) (fmap (uncurry Http01) . parseHostPortFor "--acme-http") o.acmeHttp
                Right (Just (Wanted (name :| filter (/= name) (nub names)) (nub contacts) url dir challenge))
            (missing, _, _, _) ->
                Left (Text.intercalate ", " (acmeFlagsGiven o) <> ": ordering a certificate also needs " <> Text.intercalate ", " missing)

{- | A name a certificate can be ordered for, in lower case: a host name of
at least two labels. No wildcard, which neither challenge can prove, and no
address. The name is also the name of a directory, so nothing else gets
through.
-}
validateDomain :: Text -> Either Text Text
validateDomain typed
    | "*" `Text.isPrefixOf` name = no "a wildcard cannot be proven by http-01 or tls-alpn-01"
    | Text.length name > 253 || length labels < 2 || not (all label labels) = no "not a full host name (an internationalized one is written in its xn-- form)"
    | Text.all isDigit (last labels) = no "an address, not a name"
    | otherwise = Right name
  where
    name = Text.toLower typed
    labels = Text.splitOn "." name
    label l =
        not (Text.null l)
            && Text.length l <= 63
            && Text.all (\c -> isAsciiLower c || isDigit c || c == '-') l
            && not ("-" `Text.isPrefixOf` l)
            && not ("-" `Text.isSuffixOf` l)
    no why = Left ("--acme-domain " <> quoted typed <> ": " <> why)

{- | The URL of an ACME directory: @https@ only, as the protocol has it, and
without credentials in it, since the URL is reported. @letsencrypt@ and
@letsencrypt-staging@ stand for Let's Encrypt's two.
-}
validateDirectory :: Text -> Either Text Text
validateDirectory typed = case typed of
    "letsencrypt" -> Right "https://acme-v02.api.letsencrypt.org/directory"
    "letsencrypt-staging" -> Right "https://acme-staging-v02.api.letsencrypt.org/directory"
    _ -> case Text.stripPrefix "https://" typed of
        Just rest
            | host <- Text.takeWhile (`notElem` ("/?#" :: String)) rest
            , not (Text.null host)
            , Text.length typed <= 180
            , Text.all (\c -> isAscii c && isPrint c && c /= ' ') typed ->
                if "@" `Text.isInfixOf` host
                    then Left "--acme-directory: a URL without credentials in it"
                    else Right typed
        _ -> Left ("--acme-directory: letsencrypt, letsencrypt-staging or an https:// URL, not " <> quoted typed)

-- | A contact of the ACME account, as the URL the protocol wants.
validateContact :: Text -> Either Text Text
validateContact typed
    | [local, host] <- Text.splitOn "@" address
    , not (Text.null local)
    , not (Text.null host)
    , Text.all (\c -> isAscii c && isPrint c && c `notElem` (" ,?<>" :: String)) address =
        Right ("mailto:" <> address)
    | otherwise = Left ("--acme-contact: one e-mail address, not " <> quoted typed)
  where
    address = maybe typed id (Text.stripPrefix "mailto:" typed)

quoted :: Text -> Text
quoted = Text.pack . show

-------------------------------------------------------------------------------

{- | Sets up for what is wanted, before anything is bound: a state directory
that cannot be used is a reason to refuse to start. It orders nothing;
'certificateRun' does.
-}
type Provider = Wanted -> IO (Either Text Certificates)

-- | What the listeners and the loop need of whoever orders the certificates.
data Certificates = Certificates
    { certificateHooks :: TLS.ServerHooks -> TLS.ServerHooks
    -- ^ which certificate each handshake gets (asked every time, so a new
    -- one is taken without a restart), and the answer to TLS-ALPN-01
    , certificateAnswer :: Text -> IO (Maybe Text)
    -- ^ the answer to the HTTP-01 challenge of a token, if it is ours
    , certificateStatuses :: IO [CertificateStatus]
    -- ^ one per name, in the order they were given
    , certificateRun :: (CertificateStatus -> IO ()) -> IO ()
    -- ^ orders and renews for as long as it runs, reporting each change; to
    -- be started once the listeners are up. A failure is a status, never an
    -- exception.
    }

{- | The token of a request for an HTTP-01 challenge, from its method and
the segments of its path; 'Nothing' for every other request. A token is
base64url and no longer than any authority's.
-}
challengeToken :: ByteString.ByteString -> [Text] -> Maybe Text
challengeToken "GET" [".well-known", "acme-challenge", token]
    | not (Text.null token)
    , Text.length token <= 256
    , Text.all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c == '-' || c == '_') token =
        Just token
challengeToken _ _ = Nothing

-------------------------------------------------------------------------------

-- | Where the certificate of one name stands.
data CertificateStatus = CertificateStatus
    { certificateName :: !Text
    , certificateState :: !CertificateState
    , certificateUntil :: !(Maybe UTCTime)
    -- ^ when the certificate in use ends; 'Nothing' while there is none
    , certificateNext :: !(Maybe UTCTime)
    -- ^ when the next one is ordered
    , certificateWhy :: !(Maybe Text)
    -- ^ why the last order failed
    }
    deriving (Eq, Show)

data CertificateState
    = -- | nothing was tried yet
      CertificateWaiting
    | -- | one is being ordered; an earlier one stays in use
      CertificateOrdering
    | -- | there is one, and it is not due
      CertificateServing
    | -- | the last order failed; an earlier one stays in use
      CertificateFailed
    deriving (Eq, Ord, Show, Enum, Bounded)

renderCertificateState :: CertificateState -> Text
renderCertificateState st = case st of
    CertificateWaiting -> "waiting"
    CertificateOrdering -> "ordering"
    CertificateServing -> "serving"
    CertificateFailed -> "failed"

-- | One line, and the reason under it.
renderCertificate :: CertificateStatus -> [Text]
renderCertificate c =
    ("certificate " <> c.certificateName <> ": " <> Text.intercalate ", " (headline <> next))
        : maybe [] Text.lines c.certificateWhy
  where
    headline = case c.certificateState of
        CertificateServing -> [maybe "in use" ("in use until " <>) end]
        CertificateWaiting -> ["not looked at yet"]
        CertificateOrdering -> ["being ordered", inUse]
        CertificateFailed -> ["the last order failed", inUse]
    inUse = maybe "none in use" ("the one in use ends at " <>) end
    next = case (c.certificateState, time <$> c.certificateNext) of
        (CertificateServing, Just t) -> ["renewed from " <> t]
        (_, Just t) -> ["next attempt at " <> t]
        _ -> []
    end = time <$> c.certificateUntil
    time = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"
