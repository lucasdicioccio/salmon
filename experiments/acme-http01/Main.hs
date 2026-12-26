{- | A page over HTTPS, with a Let's Encrypt certificate obtained and renewed
by HTTP-01, from the published acme-not-a-joke packages only.

> acme-http01 CA DOMAIN STATE-DIRECTORY HTTP-PORT HTTPS-PORT [explain]

CA is @staging@ or @production@. Something else (here nginx) sends
@/.well-known/acme-challenge/@ of port 80 to HTTP-PORT and passes the TLS
connections for DOMAIN on to HTTPS-PORT.

Without @explain@, everything is the library's 'runAutoHttps'. With it, the
certificates come from an issuer written here, which also asks the authority
why it refused: the library's own says only that it did.
-}
module Main (main) where

import Control.Concurrent (threadDelay)
import Data.ByteString.Lazy qualified as LByteString
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Network.HTTP.Types (status200, status404)
import Network.Wai (Application, responseLBS)
import Network.Wai.Handler.Warp (defaultSettings, setHost, setPort)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stderr)

import Acme.NotAJoke.Api.Account (fetchAccount1)
import Acme.NotAJoke.Api.Authorization (Authorization (..), AuthorizationInspected, readAuthorization)
import Acme.NotAJoke.Api.Certificate (PEM (..), readPEM)
import Acme.NotAJoke.Api.Challenge (Challenge (..))
import Acme.NotAJoke.Api.Endpoint (problemDetail, problemType)
import Acme.NotAJoke.Api.Order (OrderIdentifier (..), OrderType (..), createOrder)
import Acme.NotAJoke.CertManagement (createCSR)
import Acme.NotAJoke.Client (AcmeAuthorization (..))
import Acme.NotAJoke.Dancer (AcmeDancer (..), DanceStep (..))
import Acme.NotAJoke.KeyManagement (loadOrCreateJWKFile)
import Acme.NotAJoke.LetsEncrypt (letsencryptv2, staging_letsencryptv2)
import Acme.NotAJoke.Wai.Http01 (runAcmeDance_http01_wai)
import Acme.NotAJoke.Warp

main :: IO ()
main = do
    hSetBuffering stderr LineBuffering
    args <- getArgs
    case args of
        (ca : domain : dir : http : https : mode)
            | Just url <- lookup ca authorities
            , Just run <- lookup mode [([], runAutoHttps), (["explain"], explained)] ->
                run (settings url (Text.pack domain) dir (read http) (read https)) page
        _ -> die "usage: acme-http01 staging|production DOMAIN STATE-DIRECTORY HTTP-PORT HTTPS-PORT [explain]"
  where
    authorities = [("staging", staging_letsencryptv2), ("production", letsencryptv2)]
    explained cfg = runAutoHttpsWith (explainingIssuer cfg.acmeSettings) cfg

    -- on loopback, behind nginx, which sends nothing but the proofs to the
    -- HTTP port: a request without a proof to give is a 404, not a redirect
    settings url domain dir http https =
        (defaultAutoHttps url (domain :| []) [] dir)
            { httpSettings = setPort http (setHost "127.0.0.1" defaultSettings)
            , httpsSettings = setPort https (setHost "127.0.0.1" defaultSettings)
            , httpApplication = Just (\_ respond -> respond (responseLBS status404 [] "no such proof\n"))
            }

page :: Application
page _ respond = respond $ responseLBS status200 [("Content-Type", "text/plain")] "This certificate was obtained by HTTP-01.\n"

{- | The library's 'acmeIssuer' in short, which on a refusal fetches the
authorization again and gives the reason the authority wrote there.
-}
explainingIssuer :: AcmeSettings -> Challenges -> Issuer
explainingIssuer acme challenges domain key = do
    accountKey <- either fail pure =<< loadOrCreateJWKFile acme.accountKeyPath
    request <- either fail pure =<< createCSR key (domain :| [])
    asked <- newIORef []
    result <- newIORef (Left "the order stopped without a certificate")
    let handle step = case step of
            Authorizing authz -> modifyIORef' asked (authz :)
            WaitingForValidation n
                | n >= acme.maxPolls -> fail "the order still is pending"
                | otherwise -> threadDelay (acme.pollDelay n)
            InvalidOrder _ -> writeIORef result . Left . Text.unpack . Text.intercalate "; " . concat =<< mapM why =<< readIORef asked
            OtherError err -> writeIORef result (Left (Text.unpack err))
            AcmeFailure err -> writeIORef result (Left (show err))
            Done _ cert | PEM bytes <- readPEM cert -> writeIORef result (Right (LByteString.toStrict bytes))
            _ -> pure ()
    runAcmeDance_http01_wai challenges.http01 $
        AcmeDancer
            { baseUrl = acme.acmeUrl
            , accountJwk = accountKey
            , account = fetchAccount1 True False acme.contacts
            , csr = request
            , order = createOrder (Nothing, Nothing) [OrderIdentifier DNSOrder domain]
            , handleStep = handle
            }
    readIORef result
  where
    why :: AcmeAuthorization -> IO [Text]
    why authz = either (\err -> [Text.pack (show err)]) reasons <$> authz.fetchAuthorization

-- | The error of each challenge of an authorization: its type and its detail.
reasons :: AuthorizationInspected -> [Text]
reasons inspected =
    [ fromMaybe "(no type)" (problemType problem) <> ": " <> fromMaybe "(no detail)" (problemDetail problem)
    | Just authz <- [readAuthorization inspected]
    , challenge <- authz.challenges
    , Just problem <- [challenge.error]
    ]
