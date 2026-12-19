{-# LANGUAGE DeriveGeneric #-}

module SreBox.CertSigning where

import Acme.NotAJoke.Api.Certificate (storeCert)
import Acme.NotAJoke.Api.Validation (ValidationProof)
import Acme.NotAJoke.Dancer (DanceStep (..), showProof)
import Control.Concurrent (threadDelay)
import Data.Aeson (FromJSON, ToJSON)
import Data.Functor.Contravariant ((>$<))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.X509 as Crypton
import Data.X509.CertificateStore as Crypton
import Data.X509.Validation as Crypton
import GHC.Generics (Generic)
import Network.Connection as Crypton
import Network.HTTP.Client (Manager, Request, httpNoBody)
import Network.HTTP.Client.TLS as Tls
import Network.TLS as Tls
import Network.TLS.Extra as Tls
import System.FilePath ((</>))

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Debian.Package (packagesKept)
import qualified Salmon.Builtin.Nodes.Acme as Acme
import Salmon.Builtin.Nodes.Binary (Binary)
import qualified Salmon.Builtin.Nodes.Certificates as Certs
import qualified Salmon.Builtin.Nodes.Continuation as Continuation
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Rsync as Rsync
import qualified Salmon.Builtin.Nodes.Secrets as Secrets
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..), bindTracked, using, (>*<))
import Salmon.Reporter

import SreBox.Environment
import SreBox.MicroDNS (MicroDNSConfig (..))
import qualified SreBox.MicroDNS as MicroDNS

-------------------------------------------------------------------------------
data Report
    = PrepareCSR !Certs.Report
    deriving (Show)

-------------------------------------------------------------------------------

data AcmeConfig
    = AcmeConfig
    { acme_cfg_account :: Acme.Account
    , acme_cfg_pemPath :: Certs.Domain -> FilePath
    , acme_cfg_csr :: Certs.Domain -> Certs.SigningRequest
    , acme_cfg_dns :: MicroDNSConfig
    , acme_cfg_renewal :: Acme.RenewalWindow
    -- ^ how long before expiry the certificate is renewed:
    -- 'Acme.defaultRenewalWindow' (14 days) unless the caller has a reason
    }

{- | Signs one certificate for one name with an ACME DNS-01 order, posting
the proof as a TXT record at @txtrecord@ (a leaf under microdns's apex, e.g.
@_acme-challenge@ for @*.<apex>@ or @_acme-challenge.blog@ for
@blog.<apex>@) through 'microdns_cfg_postTxt'.

One identifier per order: a wildcard alone is issued (against pebble, with
'CommonNameAndSAN', see "Test.AcmeMicrodnsSpec"); a wildcard together with its
apex needs two TXT values on one name, which microdns's API does not keep, so
a caller wanting several names makes one 'acmeSign' per name.

The CSR names the domain in its CN only ('CommonNameOnly', unchanged): see
'acmeSignWith' for a CA that wants a @subjectAltName@.
-}
acmeSign :: Reporter Report -> AcmeConfig -> Track' MicroDNSConfig -> (Certs.Domain, Text) -> Op
acmeSign r = acmeSignWith r Debian.openssl CommonNameOnly

-- | Where the CSR of 'acmeSignWith' names the domain.
data CsrNames
    = -- | the CN only, what 'acmeSign' has always rendered; pebble rejects it
      -- at finalize (not re-checked against Let's Encrypt here)
      CommonNameOnly
    | -- | the CN and a @subjectAltName@ ('Certs.signingRequestWithSAN')
      CommonNameAndSAN
    deriving (Show, Eq)

{- | 'acmeSign' with the provider of the @openssl@ binary given (e.g.
'ignoreTrack' where openssl is known to be installed, as in tests; 'acmeSign'
installs it as a Debian package) and where the CSR names the domain.
-}
acmeSignWith :: Reporter Report -> Track' (Binary "openssl") -> CsrNames -> AcmeConfig -> Track' MicroDNSConfig -> (Certs.Domain, Text) -> Op
acmeSignWith r opensslBin csrNames cfg mkDNS (domain, txtrecord) = packagesKept $
    op "acme-sign" (deps [Acme.acmeChallenge_dns01 chall challenger]) $ \actions ->
        actions
            { ref = mkRef "acme-sign" (Certs.getDomain domain)
            }
  where
    chall :: Track' Acme.Challenger
    chall = adapt >$< f1 >*< f2 >*< mkDNS

    adapt c = (Acme.challengerRequest c, (Acme.challengerAccount c, cfg.acme_cfg_dns))
    f1 :: Track' Certs.SigningRequest
    f1 = Track $ csrNode (contramap PrepareCSR r) opensslBin
    csrNode = case csrNames of
        CommonNameOnly -> Certs.signingRequest
        CommonNameAndSAN -> Certs.signingRequestWithSAN
    f2 :: Track' Acme.Account
    f2 = Track $ Acme.acmeAccount

    challenger = Acme.Challenger cfg.acme_cfg_account csr pempath runAcmeDance cfg.acme_cfg_renewal
    csr = cfg.acme_cfg_csr domain
    pempath = cfg.acme_cfg_pemPath domain

    runAcmeDance :: Continuation.Continue a (FilePath -> DanceStep -> IO ())
    runAcmeDance = Continuation.Continue ignoreTrack handle
      where
        handle :: FilePath -> DanceStep -> IO ()
        handle pemPath step =
            case step of
                Done _ cert -> do
                    storeCert pemPath cert
                Validation (tok, keyAuth, sha) -> do
                    cfg.acme_cfg_dns.microdns_cfg_postTxt txtrecord (showProof sha)
                    threadDelay 1000000
                    pure ()
                -- the dance does not sleep between polls of the order: without
                -- this, it polled the CA in a tight loop until the order settled
                WaitingForValidation _ -> threadDelay 1000000
                _ -> pure ()
