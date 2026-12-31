{-# LANGUAGE DeriveGeneric #-}

module SreBox.MicroDNS where

import qualified Crypto.Hash.SHA256 as HMAC256
import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (..), ToJSON (..), defaultOptions, genericParseJSON, genericToJSON, omitNothingFields)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base16 as Base16
import Data.CaseInsensitive (CI)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.X509 as Crypton
import Data.X509.CertificateStore as Crypton
import Data.X509.Validation as Crypton
import GHC.Generics (Generic)
import Network.Connection as Crypton
import Network.HTTP.Client (Manager, Request, httpNoBody)
import Network.HTTP.Client.TLS as Tls
import Network.TLS as Tls
import Network.TLS.Extra as Tls
import System.Directory
import System.FilePath

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Debian.Package (packagesKept, packagesKeptTrack)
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
import Salmon.Op.Track (Track (..), run, trackedGraph, using, (>*<))
import Salmon.Reporter

import SreBox.CabalBuilding (cabalBinUpload, microDNS, optBuildsBindir)
import qualified SreBox.CabalBuilding as CabalBuilding
import SreBox.Environment

-------------------------------------------------------------------------------
data Report
    = Build !CabalBuilding.Report
    | Upload !CabalBuilding.Report
    | CallSelf !Self.Report
    | UploadSelf !Self.Report
    | UploadFile !Rsync.Report
    | GenSecret !Secrets.Report
    | SetupSystemd !Systemd.Report
    | SelfSign !Certs.Report
    deriving (Show)

-------------------------------------------------------------------------------

type DNSName = Text
type PortNumber = Int

data MicroDNSConfig
    = MicroDNSConfig
    { microdns_cfg_domainName :: DNSName
    , microdns_cfg_apex :: DNSName
    , microdns_cfg_portnum :: PortNumber
    , microdns_cfg_postTxt :: DNSName -> Text -> IO ()
    , microdns_cfg_key :: Certs.Key
    , microdns_cfg_pemPath :: FilePath
    , microdns_cfg_secretPath :: FilePath
    , microdns_cfg_selfCsr :: Certs.SigningRequest
    , microdns_cfg_zonefileContents :: Text
    , microdns_cfg_dnsBindAddress :: Maybe Text
    -- ^ 'microdns_setup_dnsBindAddress' of the setup 'setupDNS' sends
    }

data MicroDNSSetup
    = MicroDNSSetup
    { microdns_setup_localBinPath :: FilePath
    , microdns_setup_apex :: DNSName
    , microdns_setup_portnum :: PortNumber
    , microdns_setup_localPemPath :: FilePath
    , microdns_setup_localKeyPath :: FilePath
    , microdns_setup_localSecretPath :: FilePath
    , microdns_setup_zoneFileContents :: Text
    , microdns_setup_dnsBindAddress :: Maybe Text
    -- ^ the one address DNS is served on, instead of every address: needed on
    -- a host where another resolver holds port 53 on loopback. Goes before
    -- 'unit_dns_bind_address'. Unset, the unit file is what it was before the
    -- field, and so is the JSON.
    }
    deriving (Generic)

instance FromJSON MicroDNSSetup where
    parseJSON = genericParseJSON defaultOptions{omitNothingFields = True}

instance ToJSON MicroDNSSetup where
    toJSON = genericToJSON defaultOptions{omitNothingFields = True}

setupDNS ::
    (FromJSON directive, ToJSON directive) =>
    Reporter Report ->
    Track' Ssh.Remote ->
    Track' directive ->
    Self.Remote ->
    Self.SelfPath ->
    (MicroDNSSetup -> directive) ->
    MicroDNSConfig ->
    Op
setupDNS r mkRemote simulate selfRemote selfpath toSpec cfg = packagesKept $
    using (cabalBinUpload (contramap Upload r) (microDNS (contramap Build r) optBuildsBindir) rsyncRemote) $ \remotepath ->
        let
            setup = MicroDNSSetup remotepath cfg.microdns_cfg_apex cfg.microdns_cfg_portnum remotePem remoteKey remoteSecret cfg.microdns_cfg_zonefileContents cfg.microdns_cfg_dnsBindAddress
         in
            trackedGraph (continueRemotely setup) `inject` configUploads
  where
    rsyncRemote :: Rsync.Remote
    rsyncRemote = (\(Self.Remote a b) -> Rsync.Remote a b) selfRemote

    configUploads = op "uploads-microdns-configs" (deps [uploadCert, uploadKey, uploadSecret]) id

    -- recursive call
    continueRemotely setup =
        Self.uploadAndCallSelfAsSudo
            (contramap UploadSelf r)
            (contramap CallSelf r)
            "tmp"
            selfRemote
            selfpath
            mkRemote
            simulate
            CLI.Up
            (toSpec setup)

    -- upload certificate and key
    remotePem = "tmp/microdns.pem"
    remoteKey = "tmp/microdns.key"
    remoteSecret = "tmp/microdns.shared-secret"

    upload gen localpath distpath =
        Rsync.sendFile (contramap UploadFile r) Debian.rsync (FS.Generated gen localpath) rsyncRemote distpath

    uploadCert =
        upload (selfSignedCert r cfg) cfg.microdns_cfg_pemPath remotePem

    uploadKey =
        upload (selfSigningKey r cfg) (Certs.keyPath cfg.microdns_cfg_key) remoteKey

    uploadSecret =
        upload sharedSecret cfg.microdns_cfg_secretPath remoteSecret
      where
        sharedSecret =
            Track $ dnsSecretFile r

dnsZoneFile :: FilePath -> Text -> Op
dnsZoneFile path contents =
    FS.filecontents (FS.FileContents path contents)

dnsSecretFile :: Reporter Report -> FilePath -> Op
dnsSecretFile r path = packagesKept $
    Secrets.sharedSecretFile
        (contramap GenSecret r)
        Debian.openssl
        (Secrets.Secret Secrets.Base64 16 path)

systemdMicroDNS :: Reporter Report -> MicroDNSSetup -> Op
systemdMicroDNS r = systemdMicroDNSWith r defaultUnitOptions

{- | What a caller may add to 'systemdMicroDNS''s unit. 'defaultUnitOptions'
adds nothing: the unit file, the watched files and the graph are exactly
'systemdMicroDNS''s.
-}
data UnitOptions
    = UnitOptions
    { unit_watch_zone :: Bool
    -- ^ also restart microdns when the zone file changes (it reads the zone
    -- once, at start). Off by default: turning it on rewrites the unit's
    -- watch line, so a running microdns restarts once.
    , unit_prerequisites :: Maybe (Track' MicroDNSSetup)
    -- ^ what must exist before the local files are copied into microdns's
    -- run directory: for a setup whose binary, cert, key and secret are made
    -- on the same machine (the tunnel edge), the nodes making them, and any
    -- firewall rule that must be in place before microdns listens.
    , unit_dns_bind_address :: Maybe Text
    -- ^ @--dnsBindAddress@: the one address DNS is served on, instead of
    -- every address. Needed next to a resolver holding port 53 on loopback.
    , unit_dns_tcp :: Bool
    -- ^ @--dnsTcp@: DNS over TCP too, on the same address and port. Off by
    -- default, as in microdns, where a truncated UDP answer then has no TCP
    -- to be asked again on. A microdns older than the flag refuses it and
    -- does not start.
    , unit_web_bind_address :: Maybe Text
    -- ^ @--webBindAddress@: the one address of the registration API, instead
    -- of every IPv4 address.
    , unit_hardening :: Systemd.Hardening
    , unit_fresh :: Bool
    -- ^ 'Systemd.systemdServiceWatchingFresh' instead of
    -- 'Systemd.systemdServiceWatchingAfter', with microdns's binary watched
    -- too: a new binary restarts it, and so does a unit file newer than its
    -- start. Either way the files are copied before their digest is taken, so
    -- a second identical @run up@ rewrites and restarts nothing.
    }

defaultUnitOptions :: UnitOptions
defaultUnitOptions =
    UnitOptions
        { unit_watch_zone = False
        , unit_prerequisites = Nothing
        , unit_dns_bind_address = Nothing
        , unit_dns_tcp = False
        , unit_web_bind_address = Nothing
        , unit_hardening = Systemd.noHardening
        , unit_fresh = False
        }

-- | The unit 'systemdMicroDNS' writes, in @\/etc\/systemd\/system@ ('unitFilePath').
unitTarget :: Systemd.UnitTarget
unitTarget = "salmon-microdns.service"

unitFilePath :: FilePath
unitFilePath = "/etc/systemd/system" </> Text.unpack unitTarget

-- | Where 'systemdMicroDNS' writes the zone file microdns reads.
zoneFilePath :: FilePath
zoneFilePath = "/opt/rundir/microdns/microdns.zone"

binaryPath, hmacSecretFile, keyPath, pemPath :: FilePath
binaryPath = "/opt/rundir/microdns/bin/microdns"
hmacSecretFile = "/opt/rundir/microdns/microdns.secret"
pemPath = "/opt/rundir/microdns/cert.pem"
keyPath = "/opt/rundir/microdns/cert.key"

-- | 'systemdMicroDNS' with 'UnitOptions'.
systemdMicroDNSWith :: Reporter Report -> UnitOptions -> MicroDNSSetup -> Op
systemdMicroDNSWith r opts arg = packagesKept $
    -- microdns reads its cert, key and HMAC secret once, at start: watch them so
    -- a renewed self-signed cert (30 days) restarts the service instead of the
    -- box serving the expired one until someone restarts it by hand. Keyed,
    -- because the key and the secret must not have a plain digest in a
    -- world-readable unit file.
    watching watched (contramap SetupSystemd r) Debian.systemctl trackConfig (unitConfig opts arg)
  where
    watching
        | opts.unit_fresh = Systemd.systemdServiceWatchingFresh Systemd.KeyedDigest
        | otherwise = Systemd.systemdServiceWatchingAfter Systemd.KeyedDigest

    watched :: [FilePath]
    watched =
        [pemPath, keyPath, hmacSecretFile]
            <> [zoneFilePath | opts.unit_watch_zone]
            <> [binaryPath | opts.unit_fresh]

    afterPrerequisites :: Op -> Op
    afterPrerequisites o = case opts.unit_prerequisites of
        Nothing -> o
        Just t -> o `inject` run t arg

    trackConfig :: Track' Systemd.Config
    trackConfig = Track $ \cfg ->
        let
            execPath = Systemd.start_path $ Systemd.service_execStart $ Systemd.config_service $ cfg
            copybin = afterPrerequisites $ FS.fileCopy (microdns_setup_localBinPath arg) execPath
            copypem = afterPrerequisites $ FS.fileCopy (microdns_setup_localPemPath arg) pemPath
            copykey = afterPrerequisites $ FS.fileCopy (microdns_setup_localKeyPath arg) keyPath
            copySecret = afterPrerequisites $ FS.fileCopy (microdns_setup_localSecretPath arg) hmacSecretFile
         in
            op "setup-systemd-for-microdns" (deps [copybin, copypem, copykey, copySecret, localDnsSetup]) id

    localDnsSetup :: Op
    localDnsSetup =
        op "dns-setup" (deps [localDNSZoneFile]) id
      where
        localDNSZoneFile = dnsZoneFile zoneFilePath arg.microdns_setup_zoneFileContents

-- | What 'systemdMicroDNSWith' runs, from fixed paths under its run directory.
unitConfig :: UnitOptions -> MicroDNSSetup -> Systemd.Config
unitConfig opts arg = Systemd.Config Systemd.System "/etc/systemd/system" unitTarget unit service install
  where
    unit :: Systemd.Unit
    unit = Systemd.Unit "MicroDNS from Salmon" "network-online.target"

    service :: Systemd.Service
    service = Systemd.Service Systemd.Simple "root" "root" "007" start Systemd.OnFailure Systemd.Process "/opt/rundir/microdns" opts.unit_hardening

    start :: Systemd.Start
    start =
        Systemd.Start
            binaryPath
            ( [ "tls"
              , "--webPort"
              , Text.pack (show arg.microdns_setup_portnum)
              , "--dnsPort"
              , "53"
              , "--dnsApex"
              , arg.microdns_setup_apex
              , "--webHmacSecretFile"
              , Text.pack hmacSecretFile
              , "--zoneFile"
              , Text.pack zoneFilePath
              , "--certFile"
              , Text.pack pemPath
              , "--keyFile"
              , Text.pack keyPath
              ]
                <> concat [["--dnsBindAddress", a] | Just a <- [arg.microdns_setup_dnsBindAddress <|> opts.unit_dns_bind_address]]
                <> ["--dnsTcp" | opts.unit_dns_tcp]
                <> concat [["--webBindAddress", a] | Just a <- [opts.unit_web_bind_address]]
            )

    install :: Systemd.Install
    install = Systemd.Install "multi-user.target"

makeTlsManagerForSelfSigned :: DNSName -> FilePath -> IO (Maybe Manager)
makeTlsManagerForSelfSigned hostname dir = do
    certStore <- Crypton.readCertificateStore dir
    case certStore of
        Nothing -> pure Nothing
        Just store -> do
            let base = Tls.defaultParamsClient tlshostname ""
            let tlsSetts = setStore store base
            Just <$> Tls.newTlsManagerWith (Tls.mkManagerSettings (Crypton.TLSSettings tlsSetts) Nothing)
  where
    tlshostname :: Tls.HostName
    tlshostname = Text.unpack hostname

    setStore ::
        Crypton.CertificateStore ->
        Tls.ClientParams ->
        Tls.ClientParams
    setStore store base =
        base
            { clientShared =
                (base.clientShared)
                    { sharedCAStore = store
                    }
            , clientSupported =
                (base.clientSupported)
                    { supportedCiphers = Tls.ciphersuite_default
                    }
            , clientHooks =
                (base.clientHooks)
                    { onServerCertificate = Crypton.validate Crypton.HashSHA256 Crypton.defaultHooks relaxedChecks
                    }
            }
    relaxedChecks :: Crypton.ValidationChecks
    relaxedChecks = Crypton.defaultChecks{checkLeafV3 = False}

sharedToken :: Reporter Report -> FilePath -> Text -> FilePath -> Op
sharedToken r secret_path hashedpart token_path = packagesKept $
    op "microdns-token" (deps [prepareSecret, enclosingdir]) $ \actions ->
        actions
            { help = "store token built from " <> Text.pack secret_path <> " at " <> Text.pack token_path
            , ref = mkRef "microdns-token" token_path
            , up = do
                sharedsecret <- ByteString.readFile secret_path
                ByteString.writeFile token_path $ hmacHashedPart sharedsecret hashedpart
            }
  where
    enclosingdir :: Op
    enclosingdir = FS.dir (FS.Directory $ takeDirectory token_path)
    prepareSecret :: Op
    prepareSecret = dnsSecretFile r secret_path

hmacHashedPart :: ByteString -> Text -> ByteString
hmacHashedPart sharedsecret txtrecord =
    Base16.encode $ HMAC256.hmac sharedsecret (Text.encodeUtf8 txtrecord)

hmacHeader :: ByteString -> Text -> (CI ByteString, ByteString)
hmacHeader s t = ("x-microdns-hmac", hmacHashedPart s t)

selfSignedCert :: Reporter Report -> MicroDNSConfig -> Track' FilePath
selfSignedCert r cfg = packagesKeptTrack $
    -- a year rather than openssl's 30-day default: this cert is only pinned
    -- by our own clients (makeTlsManagerForSelfSigned), never a browser.
    Track $ \p -> Certs.selfSignForDays 365 (contramap SelfSign r) Debian.openssl (Certs.SelfSigned p cfg.microdns_cfg_selfCsr)

selfSigningKey :: Reporter Report -> MicroDNSConfig -> Track' FilePath
selfSigningKey r cfg = packagesKeptTrack $
    Track $ const $ Certs.tlsKey (contramap SelfSign r) Debian.openssl cfg.microdns_cfg_key
