{-# LANGUAGE DeriveGeneric #-}

{- | Programs of one machine send mail through a mail provider. The binary is
@salmon-mail-sending@, the guide @resources\/mail-sending.md@.

@
a program -> Postfix on 127.0.0.1:25, its queue -> the provider -> the world
@

'sendingOp' is the machine's side, run on it as root. In its order:

1. the machine's Postfix must be free ("Salmon.Builtin.Nodes.Postfix"): a
   Postfix has one set of settings, and those of somebody else are refused,
   never mixed. A recipe that receives mail would want a Postfix of its own;
2. Postfix is installed, without settings, so it does not run yet;
3. DNS must answer with the declared SPF, DKIM and DMARC records
   ("SreBox.MailSending.Dns" makes them): without them mail is sent and lost;
4. the login and the settings are written, and Postfix is started.

What the settings make sure of:

* It listens on 127.0.0.1 and takes mail from there only. It receives for
  nobody: mail for the domain's own @root@, @postmaster@ and @bounces@ goes to
  'mail_replies', everything else to the provider.
* The provider is asked for TLS, and its certificate must have its name, signed
  by an authority of the machine. If not, nothing is said, the login included,
  and the mail waits.
* A message must be from the domain, or it is refused while the program is
  still there to be told. Replies and non-delivery notices go to 'mail_replies'.
* The machine sends 'mail_per_hour' at most. Only 'mail_sendmail_users' may use
  the @sendmail@ command, which that limit does not see.

The login is a file on the machine, read when applied. No report, note or
error has it, nor a digest of it.

@run down@ stops Postfix and removes the login and the settings. It keeps the
package and the queue: the next @run up@ sends what waits there.
-}
module SreBox.MailSending (
    -- * Declaration
    MailSending (..),
    Provider (..),
    mailProblems,

    -- * On the machine
    Report (..),
    sendingOp,

    -- * Parts
    settingsOf,
    headerChecks,
    bounceAddress,
    relayOf,
    relayParameters,
    providerProblems,
    safePath,
    accountName,
    host,
    loginPath,
    headersPath,
) where

import Control.Exception (throwIO)
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Char as Char
import Data.Maybe (maybeToList)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import System.FilePath (isAbsolute)

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Debian.Package (packagesKept)
import Salmon.Builtin.Nodes.DnsAnswers (Published (..), normalizeName, published, validName)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Postfix as Postfix
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter

import SreBox.MailSending.Dns

-------------------------------------------------------------------------------

data MailSending = MailSending
    { mail_domain :: Text
    -- ^ the messages are from here, and its DNS says who may send them
    , mail_provider :: Provider
    , mail_login_file :: FilePath
    -- ^ on the machine: @USER:PASSWORD@ on one line
    , mail_replies :: Text
    -- ^ an address read elsewhere, for replies and non-delivery notices
    , mail_per_hour :: Int
    -- ^ messages, and recipients, the machine's programs may send together;
    -- 100 when not said
    , mail_sendmail_users :: [Text]
    -- ^ who may use the @sendmail@ command; @root@ when not said
    , mail_dns :: MailDns
    }
    deriving (Eq, Show, Generic)

data Provider = Provider
    { provider_host :: Text
    , provider_port :: Int
    -- ^ 587 when not said; 465 is spoken with TLS from the first byte
    , provider_ca_file :: Maybe FilePath
    -- ^ the authorities its certificate may be signed by, instead of the
    -- machine's
    }
    deriving (Eq, Show, Generic)

instance FromJSON MailSending where
    parseJSON = Aeson.withObject "mail" $ \o -> Aeson.genericParseJSON (options 5) (Aeson.Object (o <> KeyMap.fromList [("per_hour", toJSON (100 :: Int)), ("sendmail_users", toJSON ["root" :: Text])]))
instance ToJSON MailSending where toJSON = Aeson.genericToJSON (options 5)
instance FromJSON Provider where
    parseJSON = Aeson.withObject "provider" $ \o -> Aeson.genericParseJSON (options 9) (Aeson.Object (o <> KeyMap.fromList [("port", toJSON (587 :: Int))]))
instance ToJSON Provider where toJSON = Aeson.genericToJSON (options 9)

options :: Int -> Aeson.Options
options n = Aeson.defaultOptions{Aeson.fieldLabelModifier = drop n, Aeson.rejectUnknownFields = True, Aeson.omitNothingFields = True}

-- | What is wrong with a declaration; empty when it can be applied.
mailProblems :: MailSending -> [Text]
mailProblems m =
    concat
        [ ["the domain " <> quoted m.mail_domain <> " is not a domain in lower case" | not (host m.mail_domain)]
        , providerProblems p
        , [what <> " " <> quoted (Text.pack f) <> " is not an absolute path of letters, digits and . _ - + @" | (what, f) <- ("the login file", m.mail_login_file) : [("the authorities' file", c) | Just c <- [p.provider_ca_file]], not (safePath f)]
        , ["the login file is " <> Text.pack loginPath <> ", which is where Postfix's copy goes" | m.mail_login_file == loginPath]
        , ["the address for replies " <> quoted m.mail_replies <> " is not a plain NAME@DOMAIN" | not (mailbox m.mail_replies)]
        , ["the address for replies " <> m.mail_replies <> " is one whose mail goes to the address for replies" | Text.toLower m.mail_replies `elem` local m]
        , ["per_hour is " <> tshow m.mail_per_hour <> ", which is not in 1..100000" | m.mail_per_hour < 1 || m.mail_per_hour > 100000]
        , ["the account " <> quoted u <> " is not lowercase letters, digits, dashes or underscores" | u <- m.mail_sendmail_users, not (accountName u)]
        , dnsProblems m.mail_domain m.mail_dns
        ]
  where
    p = m.mail_provider
    quoted t = "\"" <> t <> "\""

-- | Name and port of a provider.
providerProblems :: Provider -> [Text]
providerProblems p =
    ["the provider's host " <> quoted p.provider_host <> " is not a name in lower case; its certificate is checked against it" | not (host p.provider_host) || Text.all (\c -> Char.isDigit c || c == '.') p.provider_host]
        <> ["the provider's port " <> tshow p.provider_port <> " is not one with a login (587, 465 or its own)" | p.provider_port < 1 || p.provider_port > 65535 || p.provider_port == 25]
  where
    quoted t = "\"" <> t <> "\""

-- | A name in lower case, as certificates have it.
host :: Text -> Bool
host t = validName t && Text.toLower t == t && not ("." `Text.isSuffixOf` t) && not (Text.any (== '_') t)

-- | An absolute path that no file here reads as more than one word.
safePath :: FilePath -> Bool
safePath f = isAbsolute f && all (\c -> Char.isAscii c && (Char.isAlphaNum c || c `elem` ("/._-+@" :: String))) f

-- | The name of a Unix account.
accountName :: Text -> Bool
accountName u = maybe False (\(c, _) -> Char.isAsciiLower c || c == '_') (Text.uncons u) && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c `elem` ("-_" :: String)) u && Text.length u <= 32

-------------------------------------------------------------------------------

loginPath, headersPath :: FilePath
loginPath = "/etc/postfix/salmon-login"
headersPath = "/etc/postfix/salmon-headers"

-- | The provider as Postfix's @relayhost@: that name, not its MX.
relayOf :: Provider -> Text
relayOf p = "[" <> p.provider_host <> "]:" <> tshow p.provider_port

-- | What every message is sent as in SMTP, where SPF looks. The name in @From:@ stays the program's.
bounceAddress :: MailSending -> Text
bounceAddress m = "bounces@" <> m.mail_domain

-- | The addresses of the domain whose mail this machine redirects to 'mail_replies'.
local :: MailSending -> [Text]
local m = [who <> "@" <> m.mail_domain | who <- ["bounces", "root", "postmaster"]]

settingsOf :: MailSending -> Postfix.Settings
settingsOf m =
    Postfix.Settings
        { Postfix.settings_owner = "sending mail as " <> m.mail_domain
        , Postfix.settings_parameters =
            [ ("compatibility_level", "3.6")
            , ("myhostname", m.mail_domain)
            , ("myorigin", m.mail_domain)
            , -- who may give it mail: programs of this machine
              ("inet_interfaces", "127.0.0.1")
            , ("mynetworks", "127.0.0.1/32")
            , ("smtpd_relay_restrictions", "permit_mynetworks, reject")
            , ("authorized_submit_users", Text.intercalate ", " m.mail_sendmail_users)
            , -- and how much; the exception is this very machine unless emptied
              ("smtpd_client_event_limit_exceptions", "")
            , ("smtpd_client_message_rate_limit", tshow m.mail_per_hour)
            , ("smtpd_client_recipient_rate_limit", tshow m.mail_per_hour)
            , ("anvil_rate_time_unit", "3600s")
            , -- it receives for nobody
              ("mydestination", "")
            , ("alias_maps", "")
            , ("alias_database", "")
            , ("local_transport", "error:5.1.1 this machine receives no mail")
            , ("virtual_alias_maps", "inline:{ " <> Text.intercalate ", " ["{ " <> a <> " = " <> m.mail_replies <> " }" | a <- local m] <> " }")
            , -- the empty sender of a non-delivery notice stays empty: notices about notices would never end
              ("sender_canonical_classes", "envelope_sender")
            , ("sender_canonical_maps", "regexp:{ { /@/ " <> bounceAddress m <> " } }")
            , ("header_checks", "regexp:" <> Text.pack headersPath)
            , ("mime_header_checks", "")
            , ("nested_header_checks", "")
            , -- all of it goes to the provider, over TLS with its name checked, or waits
              ("relayhost", relayOf m.mail_provider)
            ]
                <> relayParameters m.mail_provider
        }

-- | TLS with the name checked, and the login in 'loginPath': without both, nothing is said to the provider.
relayParameters :: Provider -> [(Text, Text)]
relayParameters p =
    [ ("smtp_tls_security_level", "secure")
    , ("smtp_tls_secure_cert_match", "nexthop")
    , ("smtp_tls_mandatory_protocols", ">=TLSv1.2")
    , ("smtp_tls_CAfile", Text.pack (maybe "/etc/ssl/certs/ca-certificates.crt" id p.provider_ca_file))
    , ("smtp_tls_wrappermode", if p.provider_port == 465 then "yes" else "no")
    , ("smtp_sasl_auth_enable", "yes")
    , ("smtp_sasl_password_maps", "texthash:" <> Text.pack loginPath)
    , ("smtp_sasl_security_options", "noanonymous")
    ]

{- | A message is from the domain, by its @From:@ line, and its replies go to
'mail_replies' whatever it says. A name without a domain (cron's @root@) gets
the domain later.
-}
headerChecks :: MailSending -> Text
headerChecks m =
    Text.unlines
        [ "/^Reply-To:/ IGNORE"
        , "/^From:[^@]*$/ PREPEND Reply-To: " <> m.mail_replies
        , "/^From:.*@" <> Text.replace "." "\\." m.mail_domain <> ">?[[:space:]]*(\\([^()]*\\))?[[:space:]]*$/ PREPEND Reply-To: " <> m.mail_replies
        , "/^From:/ REJECT the From address must be at " <> m.mail_domain
        ]

-------------------------------------------------------------------------------

newtype Report = RunSystemd Systemd.Report
    deriving (Show)

-- | The machine's side. A declaration 'mailProblems' objects to is one node that says why.
sendingOp :: Reporter Report -> MailSending -> Op
sendingOp r m = case mailProblems m of
    [] -> packagesKept $ whole `inject` (Postfix.running (contramap RunSystemd r) owner watched `inject` (files `inject` (answers `inject` package)))
    ps ->
        op "mail-sending-refused" nodeps $ \actions ->
            actions
                { help = "refuses an invalid declaration of mail sending"
                , notes = ps
                , ref = theRef
                , up = throwIO (userError (Text.unpack (Text.intercalate "; " ps)))
                }
  where
    theRef = mkRef "mail-sending" m.mail_domain
    owner = (settingsOf m).settings_owner
    watched = [loginPath, headersPath] <> maybeToList m.mail_provider.provider_ca_file

    whole =
        op "mail-sending" nodeps $ \actions ->
            actions
                { help = "programs here send mail as " <> m.mail_domain <> " through " <> m.mail_provider.provider_host
                , notes = ["on 127.0.0.1, port 25; at most " <> tshow m.mail_per_hour <> " an hour", "replies and non-delivery notices go to " <> m.mail_replies] <> dnsWarnings m.mail_domain m.mail_dns
                , ref = theRef
                }

    package = Postfix.installed owner ["libsasl2-modules", "ca-certificates", "bind9-dnsutils"]

    -- dig comes with the package node
    answers = published ignoreTrack (Published (normalizeName m.mail_domain) m.mail_dns.dns_server (mailRecords m.mail_domain m.mail_dns) 60) `inject` package

    files =
        op "mail-sending-files" (deps (map (`inject` answers) [Postfix.settings (settingsOf m), login, headers])) $ \actions ->
            actions{ref = mkRef "mail-sending-files" m.mail_domain}
    login = amendNode (Postfix.onlyFor owner) $ Postfix.loginTable (relayOf m.mail_provider) m.mail_login_file loginPath
    headers = amendNode (Postfix.onlyFor owner) $ FS.filecontentsInSharedDir (FS.FileContents headersPath (headerChecks m))

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
