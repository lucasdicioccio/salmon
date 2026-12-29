{-# LANGUAGE DeriveGeneric #-}

{- | microdns as the authoritative server of one delegated zone, on a machine
with a public address: run __on that machine__, as root.

* It answers on UDP and TCP port 53 of 'zone_address' only, so a resolver
  holding port 53 on loopback (systemd-resolved) keeps working. The node
  'portFree' refuses to start it while anything else holds that address.
* The zone is an SOA, an NS, and an @A@ for the apex and for every name below
  it ('renderZone'). microdns has no recursion: for a name outside the zone it
  answers with no records.
* 'zone_records' adds TXT and CNAME records, such as those of mail sending
  ("SreBox.MailSending.Dns"). The zone file is exactly its declaration: a
  record left out of the next one is gone. A change restarts microdns, which
  answers nobody for a moment.
* Other records (a DNS-01 challenge's TXT) are added through microdns's API,
  which listens on 127.0.0.1 only and wants an HMAC under the secret in
  'secretPath'. They are in memory: a restart loses them.
* The secret, and the API's self-signed certificate and key, are made on the
  machine under 'zone_state_dir', a @0700@ directory.

@run down@ stops and removes the service, its unit, its files and the
firewall rules it added. It keeps the state directory: the secret stays, so
a later @run up@ takes the same one, and the certificate's directory is
retired under another name as "Salmon.Builtin.Nodes.Certificates" does.
-}
module SreBox.MicroDNSZone (
    ZoneSpec (..),
    problems,
    renderZone,
    stillAnswered,
    secretPath,
    certificatePath,
    Report (..),
    zoneOp,

    -- * parts
    unitOptions,
    dropInPath,
    dropIn,
    otherHolders,
) where

import Control.Exception (throwIO)
import Control.Monad (unless)
import Data.Aeson (FromJSON (..), ToJSON (..), defaultOptions, genericParseJSON, genericToJSON, omitNothingFields)
import qualified Data.Char as Char
import Data.List (inits, nub, tails)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import GHC.Generics (Generic)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, (</>))
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (proc)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Certificates as Certs
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (packagesKept)
import Salmon.Builtin.Nodes.DnsAnswers (DnsRecord (..), RecordKind (..), normalizeName, recordProblems, version)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Readiness as Readiness
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.Ufw as Ufw
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

import SreBox.DnsFanout (parseIPv4, renderIPv4)
import SreBox.MicroDNS (MicroDNSSetup (..), UnitOptions (..))
import qualified SreBox.MicroDNS as MicroDNS

-------------------------------------------------------------------------------
data Report
    = RunMicroDNS !MicroDNS.Report
    | RunUfw !Ufw.Report
    deriving (Show)

-------------------------------------------------------------------------------

data ZoneSpec
    = ZoneSpec
    { zone_domain :: Text
    -- ^ the delegated zone, e.g. @lab.example.org@
    , zone_nameserver :: Text
    -- ^ the name the parent zone delegates to, e.g. @ns-lab.example.org@
    , zone_address :: Text
    -- ^ the machine's public IPv4 address: served on, and what every name
    -- of the zone resolves to
    , zone_microdns_bin :: FilePath
    -- ^ a microdns binary on the machine; a copy of it runs
    , zone_api_port :: Int
    -- ^ the registration API's port, on 127.0.0.1
    , zone_state_dir :: FilePath
    , zone_ufw :: Bool
    -- ^ allow port 53 on the address in ufw, which must be installed
    , zone_names :: Maybe [Text]
    -- ^ more names with the machine's address, each under 'zone_domain',
    -- first label @*@ allowed. A name of its own ends the zone's wildcard
    -- there: once @www.a.lab.example.org@ exists so does
    -- @a.lab.example.org@, and other names under it want @*.a.lab.example.org@.
    , zone_records :: Maybe [DnsRecord]
    -- ^ TXT and CNAME records, each at 'zone_domain' or under it. The host
    -- names they would take out of the wildcard keep the machine's address
    -- ('stillAnswered').
    }
    deriving (Eq, Show, Generic)

instance FromJSON ZoneSpec where
    parseJSON = genericParseJSON defaultOptions{omitNothingFields = True}

-- | No @zone_names@ nor @zone_records@ key when there are none, as before the fields.
instance ToJSON ZoneSpec where
    toJSON = genericToJSON defaultOptions{omitNothingFields = True}

-- | What is wrong with a declaration; empty when it can be applied.
problems :: ZoneSpec -> [Text]
problems s =
    [quoted s.zone_domain <> " is not a domain name" | not (domainName s.zone_domain)]
        <> [quoted s.zone_nameserver <> " is not a name for the nameserver" | not (domainName s.zone_nameserver)]
        <> [quoted s.zone_address <> " is not an IPv4 address" | (renderIPv4 <$> parseIPv4 s.zone_address) /= Just s.zone_address]
        <> ["the API port " <> tshow s.zone_api_port <> " is not between 1 and 65535, or is 53" | s.zone_api_port < 1 || s.zone_api_port > 65535 || s.zone_api_port == 53]
        <> [quoted n <> " is not a name under " <> s.zone_domain | n <- names, not (inside n)]
        <> [quoted n <> " is there twice" | (n, before) <- zip names (inits names), n `elem` before]
        <> concatMap recordProblems records
        <> [quoted r.record_name <> " is not a name in " <> s.zone_domain | r <- records, not (at r `elem` [apex] || ("." <> apex) `Text.isSuffixOf` at r)]
        <> ["the zone's own name cannot be a CNAME" | r <- records, r.record_kind == CNAME, at r == apex]
        <> [quoted (at r) <> " is a CNAME and has another record too" | (n, r) <- zip [0 :: Int ..] records, r.record_kind == CNAME, at r `elem` (map Text.toLower names <> [at o | (k, o) <- zip [0 ..] records, k /= n])]
        <> ["the record " <> quoted (at r) <> " is there twice" | (r, before) <- zip records (inits records), r.record_kind == TXT, (at r, r.record_value) `elem` [(at o, o.record_value) | o <- before]]
        <> [quoted (at r) <> " has two texts with " <> v <> ", and may have one" | (r, before) <- zip records (inits records), r.record_kind == TXT, Just v <- [version r.record_value], or [at o == at r && version o.record_value == Just v && o.record_value /= r.record_value | o <- before]]
        <> ["the microdns binary's path must be absolute" | not (isAbsolute s.zone_microdns_bin)]
        <> ["the state directory's path must be absolute" | not (isAbsolute s.zone_state_dir)]
  where
    quoted t = "\"" <> t <> "\""
    names = map undotted (maybe [] id s.zone_names)
    records = maybe [] id s.zone_records
    apex = normalizeName s.zone_domain
    at :: DnsRecord -> Text
    at r = normalizeName r.record_name
    inside n =
        ("." <> undotted s.zone_domain) `Text.isSuffixOf` n
            && domainName (maybe n id (Text.stripPrefix "*." n))
            && n /= "*." <> undotted s.zone_domain

-- | At least two labels of letters, digits and inner hyphens; a trailing dot is fine.
domainName :: Text -> Bool
domainName t = Text.length name <= 253 && length labels >= 2 && all label labels
  where
    name = undotted t
    labels = Text.splitOn "." name
    label :: Text -> Bool
    label l =
        not (Text.null l)
            && Text.length l <= 63
            && Text.all (\c -> Char.isAscii c && (Char.isAlphaNum c || c == '-')) l
            && Text.head l /= '-'
            && Text.last l /= '-'

undotted :: Text -> Text
undotted t = maybe t id (Text.stripSuffix "." t)

fqdn :: Text -> Text
fqdn t = undotted t <> "."

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

{- | The zone file. microdns gives every record a TTL of 300 seconds and the
SOA serial 1. A name that has a record of its own (a challenge's TXT) is no
longer answered by the wildcard, as RFC 4592 says; for those of 'zone_records'
'stillAnswered' makes up for it.
-}
renderZone :: ZoneSpec -> Text
renderZone s =
    Text.unlines $
        [ "SOA " <> apex <> " " <> ns <> " hostmaster." <> apex
        , "NS " <> apex <> " " <> ns
        , "A " <> apex <> " " <> s.zone_address
        , "A *." <> apex <> " " <> s.zone_address
        ]
            <> ["A " <> fqdn n <> " " <> s.zone_address | n <- maybe [] id s.zone_names]
            <> ["A " <> n <> ". " <> s.zone_address | n <- stillAnswered s]
            <> map record (maybe [] id s.zone_records)
  where
    record :: DnsRecord -> Text
    record r = case r.record_kind of
        TXT -> "TXT " <> normalizeName r.record_name <> ". \"" <> Text.concatMap escaped r.record_value <> "\""
        CNAME -> "CNAME " <> normalizeName r.record_name <> ". " <> normalizeName r.record_value <> "."
    escaped c = if c `elem` ("\"\\" :: String) then Text.pack ['\\', c] else Text.singleton c
    apex = fqdn s.zone_domain
    ns = fqdn s.zone_nameserver

{- | The names that need an address of their own because of 'zone_records'. A TXT
at @_dmarc.app.lab.example.org@ makes @app.lab.example.org@ exist, and the
zone's wildcard then answers neither for it nor for names under it: a web site
there would be gone. Names with an underscore are nobody's address.
-}
stillAnswered :: ZoneSpec -> [Text]
stillAnswered s = filter (`notElem` named) (nub (concatMap names (maybe [] id s.zone_records)))
  where
    apex = normalizeName s.zone_domain
    named = map normalizeName (maybe [] id s.zone_names)
    aliases = [normalizeName r.record_name | r <- maybe [] id s.zone_records, r.record_kind == CNAME]
    names :: DnsRecord -> [Text]
    names r = concat [[n | n `notElem` aliases] <> ["*." <> n] | n <- owner : above owner, inner n, not (Text.any (== '_') n)]
      where
        owner = normalizeName r.record_name
    inner n = ("." <> apex) `Text.isSuffixOf` n
    above n = [Text.intercalate "." ls | ls <- drop 1 (tails (Text.splitOn "." n)), not (null ls)]

-------------------------------------------------------------------------------

secretDir, certDir :: ZoneSpec -> FilePath
secretDir s = s.zone_state_dir </> "secret"
certDir s = s.zone_state_dir </> "api-cert"

-- | The registration API's shared secret: @0600@, root's.
secretPath :: ZoneSpec -> FilePath
secretPath s = secretDir s </> "hmac.secret"

{- | The registration API's self-signed certificate. In its key's directory,
which @down@ retires whole: a certificate left behind would pass its check
beside the next key and not match it.
-}
certificatePath :: ZoneSpec -> FilePath
certificatePath s = certDir s </> "cert.pem"

setupOf :: ZoneSpec -> MicroDNSSetup
setupOf s =
    MicroDNSSetup
        { microdns_setup_localBinPath = s.zone_microdns_bin
        , microdns_setup_apex = fqdn s.zone_domain
        , microdns_setup_portnum = s.zone_api_port
        , microdns_setup_localPemPath = certificatePath s
        , microdns_setup_localKeyPath = Certs.keyPath (apiKey s)
        , microdns_setup_localSecretPath = secretPath s
        , microdns_setup_zoneFileContents = renderZone s
        }

apiKey :: ZoneSpec -> Certs.Key
apiKey s = Certs.Key Certs.RSA2048 (certDir s) "cert.key"

-- | Everything but the prerequisites, which 'zoneOp' adds.
unitOptions :: ZoneSpec -> UnitOptions
unitOptions s =
    MicroDNS.defaultUnitOptions
        { unit_watch_zone = True
        , unit_dns_bind_address = Just s.zone_address
        , unit_web_bind_address = Just "127.0.0.1"
        , unit_fresh = True
        , unit_hardening =
            Systemd.noHardening
                { Systemd.harden_protect_system = Just Systemd.ProtectStrict
                , Systemd.harden_protect_home = True
                , Systemd.harden_private_tmp = True
                , Systemd.harden_no_new_privileges = True
                , Systemd.harden_capability_bounding_set = Just ["CAP_NET_BIND_SERVICE"]
                , Systemd.harden_restrict_address_families = ["AF_INET", "AF_INET6", "AF_UNIX"]
                }
        }

dropInPath :: FilePath
dropInPath = MicroDNS.unitFilePath <> ".d" </> "10-salmon-zone.conf"

{- | What the unit needs to stay up on a public address. The address may come
from DHCP after boot, and binding it before that fails, so systemd must keep
trying: no start limit, and a pause between tries. microdns counts questions
per asked name, so its memory grows with what strangers ask: capped, and a
restart frees it (losing the records added through the API).
-}
dropIn :: Text
dropIn =
    Text.unlines
        [ "[Unit]"
        , "Wants=network-online.target"
        , "StartLimitIntervalSec=0"
        , ""
        , "[Service]"
        , "RestartSec=2"
        , "MemoryMax=1G"
        ]

-------------------------------------------------------------------------------

{- | The zone, served. A declaration 'problems' objects to becomes one node
that throws them.
-}
zoneOp :: Reporter Report -> ZoneSpec -> Op
zoneOp r s = case problems s of
    [] ->
        packagesKept . keepingState s $
            op "microdns-zone" (deps (answers : firewall)) $ \actions ->
                actions
                    { help = "microdns serves " <> s.zone_domain <> " on " <> s.zone_address
                    , notes =
                        [ "the API's secret is in " <> Text.pack (secretPath s)
                        , "run down keeps " <> Text.pack s.zone_state_dir
                        ]
                    , ref = mkRef "microdns-zone" s.zone_domain
                    }
    ps ->
        op "microdns-zone-refused" nodeps $ \actions ->
            actions
                { help = "refuses an invalid microdns zone"
                , notes = ps
                , ref = mkRef "microdns-zone" s.zone_domain
                , up = throwIO (userError (Text.unpack (Text.intercalate "; " ps)))
                }
  where
    dns_r = contramap RunMicroDNS r

    -- systemd says a simple service started as soon as it forked
    answers :: Op
    answers =
        Readiness.waitUntil (Readiness.untilProbe "microdns-zone" (Readiness.ProbeTcp s.zone_address 53) 30)
            `inject` service

    service :: Op
    service = MicroDNS.systemdMicroDNSWith dns_r (unitOptions s){unit_prerequisites = Just (Track (const prerequisites))} (setupOf s)

    prerequisites :: Op
    prerequisites =
        op "microdns-zone-prerequisites" (deps [privateSecret, certificate, portFree s.zone_address, restartPolicy]) $ \actions ->
            actions{ref = mkRef "microdns-zone-prerequisites" s.zone_domain}

    stateDir :: Op
    stateDir = FS.dirWith FS.noOwnership{FS.ownershipMode = Just 0o700} (FS.Directory s.zone_state_dir)

    -- openssl writes it under the umask, inside the private directory; the
    -- service's copy takes this mode
    privateSecret :: Op
    privateSecret =
        FS.ownedFile (FS.FileOwnership (secretPath s) Nothing Nothing 0o600)
            `inject` (MicroDNS.dnsSecretFile dns_r (secretPath s) `inject` stateDir)

    certificate :: Op
    certificate =
        Certs.selfSignForDays
            365
            (contramap MicroDNS.SelfSign dns_r)
            Debian.openssl
            (Certs.SelfSigned (certificatePath s) (Certs.SigningRequest (Certs.Domain "127.0.0.1") (apiKey s) (certDir s) "cert.csr"))
            `inject` stateDir

    restartPolicy :: Op
    restartPolicy = FS.filecontents (FS.FileContents dropInPath dropIn)

    firewall :: [Op]
    firewall =
        [ Ufw.allow (contramap RunUfw r) ignoreTrack (Ufw.Allow s.zone_address 53 p ("salmon microdns " <> undotted s.zone_domain))
        | s.zone_ufw
        , p <- [Ufw.Udp, Ufw.Tcp]
        ]

{- | The state directory and the secret's own, without their @down@: they are
not empty then, and removing a directory that is not fails.
-}
keepingState :: ZoneSpec -> Op -> Op
keepingState s = fmap (fmap keep)
  where
    kept = [mkRef "directory" d | d <- [s.zone_state_dir, secretDir s]]
    keep :: Extension -> Extension
    keep ext
        | ext.ref `elem` kept = ext{down = pure (), notes = ext.notes <> ["kept by run down"]}
        | otherwise = ext

-------------------------------------------------------------------------------

{- | Refuses to go on while a process other than microdns holds port 53 on
this address, by itself or through a wildcard. It changes nothing.
-}
portFree :: Text -> Op
portFree address =
    op "microdns-port53-free" nodeps $ \actions ->
        actions
            { help = "port 53 of " <> address <> " is free for microdns"
            , notes = ["changes nothing: refuses while another process holds it"]
            , ref = mkRef "microdns-port53-free" address
            , check = maybe Unknown verdict <$> holders
            , up = do
                hs <- holders
                case hs of
                    Nothing -> throwIO (userError "cannot list port 53's listeners (ss -H -lntup)")
                    Just others -> unless (null others) (throwIO (userError (Text.unpack (heldBy others))))
            }
  where
    verdict :: [Text] -> CheckResult
    verdict [] = Success
    verdict hs = Failure (heldBy hs)
    heldBy :: [Text] -> Text
    heldBy hs = "port 53 of " <> address <> " is held: " <> Text.intercalate "; " hs
    holders :: IO (Maybe [Text])
    holders = do
        (code, out, _) <- readCreateProcessWithExitCode (proc "ss" ["-H", "-l", "-n", "-t", "-u", "-p", "sport = :53"]) ""
        pure $ case code of
            ExitSuccess -> Just (otherHolders address (Text.decodeUtf8With Text.lenientDecode out))
            ExitFailure _ -> Nothing

{- | From @ss -H -lntup sport = :53@, the sockets that would clash with
microdns on this address, as @LOCAL PROCESS@. Loopback listeners do not.
-}
otherHolders :: Text -> Text -> [Text]
otherHolders address out =
    [ Text.unwords (local : process)
    | l <- Text.lines out
    , (_netid : _state : _recvq : _sendq : local : _peer : process) <- [Text.words l]
    , fst (Text.breakOn "%" (host local)) `elem` [address, "0.0.0.0", "*", "[::]"]
    , not (any ("((\"microdns\"," `Text.isInfixOf`) process)
    ]
  where
    host :: Text -> Text
    host = Text.dropEnd 1 . Text.dropWhileEnd (/= ':')
