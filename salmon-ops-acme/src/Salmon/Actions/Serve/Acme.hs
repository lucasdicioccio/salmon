{- | Certificates for @run serve@, ordered from an ACME authority and
renewed while it runs: the 'Certificate.Provider' behind the @--acme-*@
options, on the @acme-not-a-joke@ packages.

A binary takes it on by running its command line with

> CLI.execCommandOrSeedHooked (withAcme CLI.defaultServeHooks) Serve.reportText reportPrint [] configure program

= What is kept, and who can read it

Under the state directory, one directory per authority (its URL, escaped), so
that a test authority's account and certificates are never taken for the real
one's:

* @account.jwk@: the key of the account
* @certificates\/NAME\/key.pem@ and @certificates\/NAME\/certificate.pem@

The directories are made @0700@. The two keys are created @0600@, under a
name aside and then renamed, so there is no moment at which anyone else can
open one ('writeSecret'); the library would create them with the umask of the
process, so they are always made here before it looks. A key others can read,
or a directory others can write to, is refused ('prepare') rather than put
right: who has read it already is not something a @chmod@ changes.

= When

Each name has a certificate and a thread of its own, so an authority slow or
refusing about one name holds nothing up for the others. A stored certificate
is taken at start and no order is made until two thirds of its life are over
('renewalTime'). An order that fails is tried again after 2 minutes, then
twice as long each time up to 6 hours, and the certificate in use stays in
use. None of it can end the server: every failure is a 'CertificateStatus'.
-}
module Salmon.Actions.Serve.Acme (
    withAcme,
    acmeCertificates,

    -- * With another issuer or another clock
    acmeCertificatesWith,
    Stores (..),
    acmeIssuerFor,

    -- * The files
    Places (..),
    placesFor,
    keyFile,
    certificateFile,
    authorityFolder,
    prepare,
    writeSecret,

    -- * Renewal
    renewalTime,
    advance,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (mapConcurrently_)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Exception (IOException, SomeAsyncException (..), SomeException, bracketOnError, displayException, fromException, handle, throwIO, try)
import Control.Monad (foldM, forM, unless, when)
import Data.Aeson (encode)
import Data.Bits ((.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isAlphaNum, isAscii, isControl, ord)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty (..), toList)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime, addUTCTime, diffUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified Data.X509 as X509
import qualified Network.HTTP.Client as HTTP
import qualified Network.TLS as TLS
import Numeric (showHex)
import System.Directory (doesFileExist, removeFile, renameFile)
import System.FilePath (takeDirectory, (<.>), (</>))
import System.IO (hClose)
import System.IO.Error (isDoesNotExistError)
import qualified System.Posix.Directory as Posix
import System.Posix.Files (fileAccess, fileMode, fileOwner, getFileStatus, isDirectory)
import System.Posix.IO (OpenFileFlags (..), OpenMode (WriteOnly), closeFd, defaultFileFlags, fdToHandle, openFd)
import System.Posix.User (getEffectiveUserID)
import qualified Data.Hourglass as Hourglass

import Acme.NotAJoke.Api.Challenge (Token (..))
import Acme.NotAJoke.Api.Validation (KeyAuthorization (..))
import Acme.NotAJoke.KeyManagement (encodeRSAKeyPEM, genJWKrsa4096, genRSAKey)
import Acme.NotAJoke.Wai.Http01 (ChallengeStore, lookupChallenge, newChallengeStore)
import Acme.NotAJoke.Wai.TlsAlpn01 (TlsAlpn01Store, newTlsAlpn01Store, tlsAlpn01Hooks)
import Acme.NotAJoke.Wai.WarpTLS (CertificateStore, newCertificateStore, sniCredentials)
import qualified Acme.NotAJoke.Warp.CertificateManager as Manager
import Acme.NotAJoke.Warp.CertificateManager (AcmeSettings, CertificateManager, Issuer, ManagerSettings (..), Validity (..), acmeIssuer, acmeTlsAlpn01Issuer, checkCertificates, defaultAcmeSettings, defaultManagerSettings, newCertificateManager, renewAfterTwoThirds)

import Salmon.Actions.Serve.Certificate (CertificateState (..), CertificateStatus (..), Certificates (..), Challenge (..), Provider, Wanted (..))
import qualified Salmon.Builtin.CommandLine as CLI

-- | Hooks whose @run serve@ takes the @--acme-*@ options.
withAcme :: CLI.ServeHooks -> CLI.ServeHooks
withAcme hooks = hooks{CLI.hookCertificates = Just acmeCertificates}

acmeCertificates :: Provider
acmeCertificates = acmeCertificatesWith id acmeIssuerFor

-------------------------------------------------------------------------------

-- | Where the proofs of the orders under way are put for the listeners.
data Stores = Stores
    { storeHttp01 :: ChallengeStore
    , storeTlsAlpn01 :: TlsAlpn01Store
    }

-- | Orders from the authority that is wanted, with the challenge that is wanted.
acmeIssuerFor :: Wanted -> Places -> Stores -> Issuer
acmeIssuerFor wanted places stores name key =
    handle (pure . Left . unreachable) $ case wanted.wantedChallenge of
        Http01 _ _ -> acmeIssuer settings stores.storeHttp01 name key
        TlsAlpn01 -> acmeTlsAlpn01Issuer settings stores.storeTlsAlpn01 name key
  where
    settings :: AcmeSettings
    settings = defaultAcmeSettings wanted.wantedDirectory places.placeAccount wanted.wantedContacts

    -- the exception as it comes shows the whole request, over many lines
    unreachable :: HTTP.HttpException -> String
    unreachable e = "the ACME server could not be asked: " <> case e of
        HTTP.HttpExceptionRequest _ why -> show why
        HTTP.InvalidUrlException _ why -> why

{- | 'acmeCertificates' with the manager's settings changed and another
issuer: what the tests run, with a clock and an authority of their own.
-}
acmeCertificatesWith :: (ManagerSettings -> ManagerSettings) -> (Wanted -> Places -> Stores -> Issuer) -> Provider
acmeCertificatesWith tweak issuerFor wanted = do
    prepared <- prepare places names
    case prepared of
        Left why -> pure (Left why)
        Right () -> do
            stores <- Stores <$> newChallengeStore <*> newTlsAlpn01Store
            statuses <- newIORef . Map.fromList =<< forM names (\n -> (,) n <$> stored n)
            reporter <- newIORef (const (pure ()))
            accountLock <- newMVar ()
            let change name f = do
                    st <- atomicModifyIORef' statuses $ \m ->
                        let st = f (Map.findWithDefault (blank name) name m) in (Map.insert name st m, st)
                    say <- readIORef reporter
                    say st
            made <- forM names $ \name -> do
                store <- newCertificateStore
                let settings =
                        (tweak (defaultManagerSettings (name :| []) places.placeCertificates))
                            { onEvent = \ev -> do
                                now <- clock
                                change name (advance now ev)
                            , -- never asked: 'secrets' was there first
                              generateKey = ioError (userError "the key of the certificate went away")
                            }
                manager <- newCertificateManager settings (issuerFor wanted places stores) store
                pure ((,,) name store . (,) settings <$> manager)
            case sequence made of
                Left why -> pure (Left (tidy why))
                Right each -> do
                    let byName = Map.fromList [(name, store) | (name, store, _) <- each]
                        first = case each of
                            (_, store, _) : _ -> Just store
                            [] -> Nothing
                        choose asked = case maybe first Just ((`Map.lookup` byName) . Text.toLower . Text.pack =<< asked) of
                            Just store -> sniCredentials store asked
                            Nothing -> pure mempty
                        hooks h = h{TLS.onServerNameIndication = choose}
                        secrets name = do
                            withMVar accountLock $ \() ->
                                writeSecret places.placeAccount (LByteString.toStrict . encode <$> genJWKrsa4096)
                            -- 2048 bits: what every authority takes, and four
                            -- times less work per handshake than 4096
                            writeSecret (keyFile places name) (encodeRSAKeyPEM <$> genRSAKey 2048)
                        tend :: (Text, CertificateStore, (ManagerSettings, CertificateManager)) -> IO ()
                        tend (name, _, (settings, manager)) = go 1
                          where
                            go :: Int -> IO ()
                            go n = do
                                outcome <- attempt (secrets name >> checkCertificates manager)
                                now <- clock
                                case outcome of
                                    Right next -> do
                                        pause (max 1 (min settings.checkInterval (diffUTCTime next now)))
                                        go 1
                                    Left why -> do
                                        let wait = max 1 (settings.retryDelay n)
                                        change name (advance now (Manager.CertificateFailed name why (addUTCTime wait now)))
                                        pause wait
                                        go (n + 1)
                    pure . Right $
                        Certificates
                            { certificateHooks = case wanted.wantedChallenge of
                                Http01 _ _ -> hooks
                                TlsAlpn01 -> tlsAlpn01Hooks stores.storeTlsAlpn01 . hooks
                            , certificateAnswer = \token ->
                                fmap (\(KeyAuthorization proof) -> proof) <$> lookupChallenge stores.storeHttp01 (Token token)
                            , certificateStatuses = (\m -> [st | n <- names, Just st <- [Map.lookup n m]]) <$> readIORef statuses
                            , certificateRun = \say -> do
                                writeIORef reporter say
                                mapConcurrently_ tend each
                            }
  where
    names = toList wanted.wantedDomains
    places = placesFor wanted.wantedStateDir wanted.wantedDirectory
    clock = (tweak (defaultManagerSettings wanted.wantedDomains places.placeCertificates)).getTime
    pause d = threadDelay (ceiling (d * 1000000))
    blank name = CertificateStatus name CertificateWaiting Nothing Nothing Nothing

    -- what there is before the first look: a certificate of an earlier run
    stored name = do
        now <- clock
        read' <- attempt (TLS.credentialLoadX509 (certificateFile places name) (keyFile places name))
        pure $ case read' of
            Right (Right (X509.CertificateChain (leaf : _), _))
                | end <- utcTime (snd (X509.certValidity (X509.getCertificate leaf)))
                , end > now ->
                    (blank name){certificateUntil = Just end}
            _ -> blank name

    utcTime :: Hourglass.DateTime -> UTCTime
    utcTime t = let Hourglass.Elapsed (Hourglass.Seconds s) = Hourglass.timeGetElapsed t in posixSecondsToUTCTime (fromIntegral s)

-- | An exception as its text; an asynchronous one goes on.
attempt :: IO a -> IO (Either String a)
attempt act = do
    r <- try act
    case r of
        Right a -> pure (Right a)
        Left (e :: SomeException)
            | Just (SomeAsyncException _) <- fromException e -> throwIO e
            | otherwise -> pure (Left (displayException e))

-------------------------------------------------------------------------------

{- | When a certificate is renewed: once two thirds of its life are over, so
30 days before the end of one of 90 days, whatever its length.
-}
renewalTime :: UTCTime -> UTCTime -> UTCTime
renewalTime from until' = renewAfterTwoThirds (Validity from until')

{- | The status after an event, given the time now. A certificate that has not
ended stays in the status through orders and their failures, since it stays
in use.
-}
advance :: UTCTime -> Manager.Event -> CertificateStatus -> CertificateStatus
advance now event st = case event of
    Manager.CertificateLoaded _ v -> serving v
    Manager.CertificateObtained _ v -> serving v
    Manager.CertificateRequested _ -> still{certificateState = CertificateOrdering, certificateNext = Nothing}
    -- followed by an order at once, whose outcome replaces the reason
    Manager.StoredCertificateUnusable _ why -> st{certificateUntil = Nothing, certificateWhy = Just ("the stored certificate cannot be used: " <> tidy why)}
    Manager.CertificateFailed _ why next -> still{certificateState = CertificateFailed, certificateNext = Just next, certificateWhy = Just (tidy why)}
  where
    serving :: Validity -> CertificateStatus
    serving v = st{certificateState = CertificateServing, certificateUntil = Just v.notAfter, certificateNext = Just (renewalTime v.notBefore v.notAfter), certificateWhy = Nothing}
    still = st{certificateUntil = case st.certificateUntil of
        Just end | end > now -> Just end
        _ -> Nothing}

-- | One line of a bounded length, whatever an authority or an exception says.
tidy :: String -> Text
tidy s
    | length line > 600 = Text.pack (take 600 line) <> "..."
    | otherwise = Text.pack line
  where
    line = unwords (words (map (\c -> if isControl c then ' ' else c) (take 4000 s)))

-------------------------------------------------------------------------------

-- | Where the files of one authority are.
data Places = Places
    { placeState :: FilePath
    , placeAuthority :: FilePath
    , placeAccount :: FilePath
    , placeCertificates :: FilePath
    }
    deriving (Eq, Show)

-- | From the state directory and the URL of the authority's directory.
placesFor :: FilePath -> Text -> Places
placesFor state url = Places state authority (authority </> "account.jwk") (authority </> "certificates")
  where
    authority = state </> authorityFolder url

-- | The private key of a name's certificate.
keyFile :: Places -> Text -> FilePath
keyFile places name = places.placeCertificates </> Text.unpack name </> "key.pem"

-- | A name's certificate, with its chain.
certificateFile :: Places -> Text -> FilePath
certificateFile places name = places.placeCertificates </> Text.unpack name </> "certificate.pem"

{- | The name of an authority's directory: its URL without the scheme, with
everything that is not a letter, a digit, a dash or a dot as @%XX@. Two URLs
never share one.
-}
authorityFolder :: Text -> FilePath
authorityFolder url = case concatMap escape (Text.unpack (maybe url id (Text.stripPrefix "https://" url))) of
    -- not a name but this directory or the one above
    dots | all (== '.') dots -> "%" <> dots
    name -> name
  where
    escape c
        | isAscii c && (isAlphaNum c || c `elem` ("-." :: String)) = [c]
        | otherwise = '%' : pad (showHex (ord c) "")
    pad h = replicate (2 - length h) '0' <> h

{- | Makes the directories (@0700@; the parent of the state directory must be
there) and looks at what is there already. 'Left' when a directory is not
this user's or others can write to it, when it cannot be written, or when a
key can be read by others.
-}
prepare :: Places -> [Text] -> IO (Either Text ())
prepare places names = foldM (\r step -> either (pure . Left) (const step) r) (Right ()) (map ownDirectory dirs <> map secret keys)
  where
    dirs = [places.placeState, places.placeAuthority, places.placeCertificates] <> map (takeDirectory . keyFile places) names
    keys = places.placeAccount : map (keyFile places) names

    ownDirectory path = failing path $ do
        there <- try (getFileStatus path)
        me <- getEffectiveUserID
        case there of
            Left e
                | isDoesNotExistError e -> Right () <$ Posix.createDirectory path 0o700
                | otherwise -> throwIO e
            Right st
                | not (isDirectory st) -> no path "is not a directory"
                | fileOwner st /= me -> no path "belongs to another user"
                | fileMode st .&. 0o022 /= 0 -> no path "can be written to by others (chmod go-w it)"
                | otherwise -> do
                    usable <- fileAccess path True True True
                    if usable then pure (Right ()) else no path "cannot be written to"

    secret path = failing path $ do
        there <- doesFileExist path
        if not there
            then pure (Right ())
            else do
                st <- getFileStatus path
                if fileMode st .&. 0o077 /= 0
                    then no path "is a private key others may have read (remove it for a new one, or chmod 600 it if nobody did)"
                    else pure (Right ())

    no path why = pure (Left ("--acme-state-dir: " <> Text.pack path <> " " <> why))
    failing path act = either (\(e :: IOException) -> Left ("--acme-state-dir: " <> Text.pack path <> ": " <> tidy (displayException e))) id <$> try act

{- | A file only this user can read, from the moment it exists: made @0600@
under a name aside, written, and renamed. One that is there already is left
alone, and the content is not even computed.
-}
writeSecret :: FilePath -> IO ByteString.ByteString -> IO ()
writeSecret path content = do
    there <- doesFileExist path
    unless there $ do
        bytes <- content
        let aside = path <.> "new"
        -- what a run that was cut short left; the exclusive open below
        -- refuses anything put there since
        left <- doesFileExist aside
        when left (removeFile aside)
        fd <- openFd aside WriteOnly defaultFileFlags{creat = Just 0o600, exclusive = True, cloexec = True}
        h <- bracketOnError (pure fd) closeFd fdToHandle
        ByteString.hPut h bytes
        hClose h
        renameFile aside path
