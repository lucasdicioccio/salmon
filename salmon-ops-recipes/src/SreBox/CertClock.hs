{- | Certificates whose renewal is decided by the clock of the machine that
runs the check: the graph of "Test.CertClockVmSpec" (Layer 3) and of
@salmon-cert-clock-fixture@, plus the pure reading of a certificate's dates
that the test compares against.

Every certificate node of "Salmon.Builtin.Nodes.Certificates" decides with
'Certificates.checkCertNotExpiringSoon': @openssl x509 -checkend 86400@,
which compares the certificate's @notAfter@ with /the local clock/, and
its @notBefore@ against that same clock (read in-process); it issues with
@openssl x509 -req@ / @openssl req -x509@, which stamp @notBefore@ with
that same clock. No other clock (the commanding machine's) is consulted.
So on a fleet, a machine whose clock is ahead renews early and one whose
clock is behind renews late, each by its own clock and not by the
commanding machine's. The Layer 3 test moves a guest's clock and checks
exactly that.

The graph, under one root directory:

* a 'CertificateAuthority' (@ca/@, 'authorityValidityDays' days),
* a leaf signed by it (@leaf/@, 'leafValidityDays' days, 'Certificates.caSign'),
* a self-signed certificate (@self/@, 'selfValidityDays' days,
  'Certificates.selfSignForDays').

Three lifetimes so that one clock jump can make one of them due and not the
others. The keys are generated into those directories and never read by
anything here: 'factsArgv' names the certificates only.

'dueAt' is the model of the check, as the test uses it: a certificate is
due when it is missing, when its @notBefore@ is after the clock (not yet
valid), or when its @notAfter@ is within a day of the clock. So a
certificate issued while the clock was ahead, then read after the clock
went back, is re-issued (feature @f193c1c4@; until then @notBefore@ was not
looked at and such a certificate was kept, invalid, until the clock caught
up).
-}
module SreBox.CertClock (
    -- * The graph
    certClock,
    Which (..),
    allWhich,
    whichName,
    authority,
    leaf,
    selfSigned,
    certPath,
    authorityValidityDays,
    leafValidityDays,
    selfValidityDays,
    validityDays,
    renewalWindowSeconds,

    -- * Reading a certificate's dates
    CertFacts (..),
    factsArgv,
    parseCertFacts,
    renderCertFacts,
    parseOpensslTime,
    renderOpensslTime,

    -- * The check's model
    dueAt,
    expectedRenewals,
    setClockArgv,
) where

import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime, addUTCTime)
import Data.Time.Clock.POSIX (POSIXTime, utcTimeToPOSIXSeconds)
import System.FilePath ((</>))

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Certificates (
    CaSigned (..),
    CertificateAuthority (..),
    Domain (..),
    Key (..),
    KeyType (..),
    SelfSigned (..),
    SigningRequest (..),
 )
import qualified Salmon.Builtin.Nodes.Certificates as Certificates
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter)

-------------------------------------------------------------------------------

-- | The three certificates of the graph.
data Which = CA | Leaf | Self
    deriving (Show, Eq, Ord, Enum, Bounded)

allWhich :: [Which]
allWhich = [minBound .. maxBound]

whichName :: Which -> Text
whichName CA = "ca"
whichName Leaf = "leaf"
whichName Self = "self"

authorityValidityDays, leafValidityDays, selfValidityDays :: Int
authorityValidityDays = 90
leafValidityDays = 30
selfValidityDays = 10

validityDays :: Which -> Int
validityDays CA = authorityValidityDays
validityDays Leaf = leafValidityDays
validityDays Self = selfValidityDays

{- | What 'Certificates.checkCertNotExpiringSoon' passes to @-checkend@: a
day. Kept here only so that 'dueAt' and the test say the same number.
-}
renewalWindowSeconds :: Int
renewalWindowSeconds = 86400

authority :: FilePath -> CertificateAuthority
authority root =
    CertificateAuthority
        { caKey = Key RSA2048 (root </> "ca") "ca.key"
        , caCertPath = root </> "ca" </> "ca.pem"
        , caCommonName = Domain "salmon-cert-clock-ca"
        , caValidityDays = authorityValidityDays
        }

leaf :: FilePath -> CaSigned
leaf root =
    CaSigned
        { caSignedPEMPath = root </> "leaf" </> "leaf.pem"
        , caSignedRequest = request root "leaf" "leaf.cert-clock.test"
        , caSignedAuthority = authority root
        , caSignedValidityDays = leafValidityDays
        }

selfSigned :: FilePath -> SelfSigned
selfSigned root =
    SelfSigned
        { selfSignedPEMPath = root </> "self" </> "self.pem"
        , selfSignedRequest = request root "self" "self.cert-clock.test"
        }

request :: FilePath -> Text -> Text -> SigningRequest
request root name cn =
    SigningRequest
        { certDomain = Domain cn
        , certKey = Key RSA2048 (root </> Text.unpack name) (name <> ".key")
        , certCSRDir = root </> Text.unpack name
        , certCSRName = name <> ".csr"
        }

-- | Where each certificate (never its key) is.
certPath :: FilePath -> Which -> FilePath
certPath root CA = (authority root).caCertPath
certPath root Leaf = (leaf root).caSignedPEMPath
certPath root Self = (selfSigned root).selfSignedPEMPath

{- | The graph: the three certificates under @root@, each with the builtins'
own check. @openssl@ is looked up on @PATH@ ('ignoreTrack': nothing installs
it).
-}
certClock :: Reporter Certificates.Report -> FilePath -> Op
certClock r root =
    op "cert-clock" (deps [leafOp, selfOp]) $ \actions ->
        actions
            { help = "certificates renewed by the local clock"
            , notes = ["a CA (" <> days CA <> "), a leaf it signs (" <> days Leaf <> "), a self-signed certificate (" <> days Self <> ")"]
            , ref = mkRef "cert-clock" root
            }
  where
    days w = Text.pack (show (validityDays w)) <> " days"
    leafOp = Certificates.caSign r ignoreTrack (Track (Certificates.certificateAuthority r ignoreTrack)) (leaf root)
    selfOp = Certificates.selfSignForDays selfValidityDays r ignoreTrack (selfSigned root)

-------------------------------------------------------------------------------

-- | What the test reads of a certificate: public, never the key.
data CertFacts = CertFacts
    { factSerial :: Text
    , factNotBefore :: UTCTime
    , factNotAfter :: UTCTime
    }
    deriving (Show, Eq)

-- | The argv (after @openssl@) printing 'CertFacts' of the certificate at @path@.
factsArgv :: FilePath -> [String]
factsArgv path = ["x509", "-noout", "-serial", "-startdate", "-enddate", "-in", path]

{- | Reads what 'factsArgv' prints:

> serial=1A2B...
> notBefore=Dec 18 18:40:00 2026 GMT
> notAfter=Jan 17 18:40:00 2027 GMT

Other lines are ignored; a missing or unreadable field is a 'Left'.
-}
parseCertFacts :: Text -> Either String CertFacts
parseCertFacts txt =
    CertFacts
        <$> field "serial" Right
        <*> field "notBefore" (maybe (Left "unreadable notBefore") Right . parseOpensslTime)
        <*> field "notAfter" (maybe (Left "unreadable notAfter") Right . parseOpensslTime)
  where
    pairs = mapMaybe splitLine (Text.lines txt)
    splitLine l = case Text.breakOn "=" (Text.strip l) of
        (k, v) | not (Text.null v) -> Just (k, Text.strip (Text.drop 1 v))
        _ -> Nothing
    field :: Text -> (Text -> Either String a) -> Either String a
    field k f = maybe (Left ("no " <> Text.unpack k <> "= line")) f (lookup k pairs)

-- | 'parseCertFacts''s inverse, in openssl's own layout.
renderCertFacts :: CertFacts -> Text
renderCertFacts f =
    Text.unlines
        [ "serial=" <> f.factSerial
        , "notBefore=" <> renderOpensslTime f.factNotBefore
        , "notAfter=" <> renderOpensslTime f.factNotAfter
        ]

-- | openssl's date: @Jan  7 03:04:05 2027 GMT@ (the day padded with a space); 'Certificates.renderOpensslTime'.
renderOpensslTime :: UTCTime -> Text
renderOpensslTime = Certificates.renderOpensslTime

-- | Reads 'renderOpensslTime', however the day is padded; 'Certificates.parseOpensslTime'.
parseOpensslTime :: Text -> Maybe UTCTime
parseOpensslTime = Certificates.parseOpensslTime

-------------------------------------------------------------------------------

{- | The check's verdict at clock @now@: 'Nothing' (missing), a certificate
whose @notBefore@ is after @now@ (not yet valid,
'Certificates.notYetValidAt'), or one whose @notAfter@ is within
'renewalWindowSeconds' of @now@ is due.

@openssl x509 -checkend N@ fails when @notAfter@ is before @now + N@; the
boundary second itself is not modelled (the test never lands on it).
-}
dueAt :: UTCTime -> Maybe CertFacts -> Bool
dueAt _ Nothing = True
dueAt now (Just f) =
    Certificates.notYetValidAt now f.factNotBefore
        || f.factNotAfter <= addUTCTime (fromIntegral renewalWindowSeconds) now

-- | Which of the certificates one pass at clock @now@ re-issues.
expectedRenewals :: UTCTime -> [(Which, Maybe CertFacts)] -> [Which]
expectedRenewals now facts = [w | (w, f) <- facts, dueAt now f]

{- | The argv setting the clock of the machine it runs on (as root) to
@t@, whole seconds: @date -u -s \@SECONDS@.
-}
setClockArgv :: UTCTime -> [String]
setClockArgv t = ["date", "-u", "-s", "@" <> show (floor (utcTimeToPOSIXSeconds t :: POSIXTime) :: Integer)]
