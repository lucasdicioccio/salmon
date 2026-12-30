{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A mail server of one's own, for sending only: programs log in to it over
TLS, each with an account of its own, and it gives their messages to the
receivers, or to a mail company. It receives nothing and gives nothing on for
whoever has not logged in.

It is made of the distribution's packages (Debian 13): Postfix, with Dovecot
for the passwords, rspamd for whose address a message is from and the DKIM
signature, and policyd-rate-limit for how much an account sends. Their
settings are in "SreBox.MailServer.Files", the passwords in
"SreBox.MailServer.Accounts". The guide is @resources\/mail-server.md@.

* An account is added, removed or changed without a restart of Postfix, Dovecot
  or rspamd. The daemon that counts restarts, and Postfix waits for it.
* What is changed in steps is a list: the first is in use, the others are
  already or still good. So are passwords and DKIM selectors.
* A selector signs only once DNS answers with its key.
* Before Postfix starts: the certificate has the name, and a server that
  delivers itself has its reverse name and its way out on port 25.
* Nothing here is tried with a real receiver.
-}
module SreBox.MailServer (
    module SreBox.MailServer.Types,
    Report (..),
    mailServerOp,
    mailServerWith,
    signingKeysOp,
    readKeyTexts,

    -- * Parts
    unitOf,
    unitNames,
    holdersOf,
    dkimTextOf,
    certificateWanting,
) where

import Control.Exception (IOException, throwIO, try)
import Control.Monad (forM, forM_, unless)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import Data.Maybe (maybeToList)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import System.Directory (doesFileExist, doesPathExist)
import System.Exit (ExitCode (..))
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (proc)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (packagesKept)
import Salmon.Builtin.Nodes.DirectMail (DirectMail (..), directMail)
import Salmon.Builtin.Nodes.DnsAnswers (PublishedLater (..), normalizeName, publishedLater)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Postfix as Postfix
import qualified Salmon.Builtin.Nodes.Readiness as Readiness
import Salmon.Builtin.Nodes.SecretDelivery (Placement (..), checkInstalledSecret, installSecretBytes)
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.Systemd.Job as Job
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

import SreBox.MailSending (Provider (..), loginPath, relayOf)
import SreBox.MailSending.Dns (MailDns (..), dkimKey, dnsWarnings, mailRecords)
import SreBox.MailServer.Accounts
import SreBox.MailServer.Files
import SreBox.MailServer.Types

-------------------------------------------------------------------------------

newtype Report = RunSystemd Systemd.Report
    deriving (Show)

-- | The whole server. A declaration 'serverProblems' objects to is one node that says why.
mailServerOp :: Reporter Report -> MailServer -> Op
mailServerOp = mailServerWith []

{- | With nodes that put the records in DNS. They come after the keys, and
before DNS is asked for the records.
-}
mailServerWith :: [Op] -> Reporter Report -> MailServer -> Op
mailServerWith records r m = refusing "mail-server" m $ packagesKept $ whole `inject` (postfix `inject` (postfixFiles `inject` ready))
  where
    owner = ownerOf m
    sd = contramap RunSystemd r
    only = amendNode (Postfix.onlyFor owner)
    group_ name = op "mail-server-part" (deps []) (\actions -> actions{help = name, ref = mkRef "mail-server-part" (m.server_domain, name)})
    together name ops = foldl inject (group_ name) ops

    whole =
        op "mail-server" nodeps $ \actions ->
            actions
                { help = tshow (length m.server_accounts) <> " programs send mail as " <> m.server_domain <> " by " <> m.server_host
                , notes =
                    ["on ports 587 and 465, with a login over TLS, and to nobody without one", route, "notices of what was not delivered go to " <> m.server_notices]
                        <> dnsWarnings m.server_domain (recordsWith [] m)
                , ref = theRef m
                }
    route = case m.server_delivery of
        Directly _ -> "gives mail to the receivers itself"
        Through c -> "gives mail to " <> c.company_provider.provider_host

    package = packageOf sd m
    keys = signingKeys m `inject` package

    -- what may change while the server runs, and must not wait for DNS: an account taken away is gone now
    spool = together "directories" (map (`inject` package) [ownDir limitsDir "policyd-rate-limit" "root" 0o750, socketDir "login" "root", socketDir "sign" "_rspamd", socketDir "limits" "policyd-rate-limit"])
    socketDir name user = ownDir (inSpool ("salmon/" <> name)) user "postfix" 0o710
    settingsFile name content = only (FS.filecontentsWith (FS.Ownership (Just "root") (Just "root") (Just 0o644)) (FS.FileContents (etcDir <> "/" <> name) content))
    senders = settingsFile "senders" (sendersFile m) `inject` package
    limits = service "limits" [settingsFile "limits.yaml" (limitsConf m) `inject` spool] ["limits.yaml"]
    accounts = only (accountsOp stateDir (holdersOf m)) `inject` together "limits and senders" [senders, limits]

    -- a selector signs when its key is in DNS, and not before
    answers =
        flip (foldl inject) [o `inject` keys | o <- records] $
            publishedLater ignoreTrack (PublishedLater (normalizeName m.server_domain) m.server_dns.dns_server ["the SPF, DKIM and DMARC records of " <> m.server_domain, "DKIM selectors: " <> Text.unwords m.server_selectors] wantedRecords 60)
                `inject` keys
    wantedRecords = fmap (\texts -> mailRecords m.server_domain (serverDns (\s -> maybe "" id (lookup s texts)) m)) <$> readKeyTexts m
    signing = settingsFile "signing" (signingFile m) `inject` answers

    login = service "login" [settingsFile "dovecot.conf" loginConf `inject` spool, accounts] ["dovecot.conf"]
    sign = service "sign" ([settingsFile n c `inject` spool | (n, c) <- [("rspamd.conf", signConf), ("gate.lua", gateLua), ("endings", "test\n")]] <> [senders, signing]) ["rspamd.conf", "gate.lua", "endings"]
    cleaning = guarded ["salmon-mail-limits-clean.service", "salmon-mail-limits-clean.timer"] (Job.scheduledJob sd Debian.systemctl (Track (const limits)) clean [Job.OnCalendar "daily"])
    clean = (Job.job "salmon-mail-limits-clean" ["/usr/bin/policyd-rate-limit", "-f", Text.pack (etcDir <> "/limits.yaml"), "--clean"]){Job.jobUser = Just "policyd-rate-limit"}

    service name needs files = guarded [unitOf name] (Systemd.systemdServiceReading [etcDir <> "/" <> f | f <- files] sd Debian.systemctl (Track (const (together ("before " <> name) needs))) (serviceConfig name))
    -- the unit and its file, and not the nodes everybody shares
    guarded units = fmap (fmap (\ext -> if ext.ref `elem` concat [[mkRef "systemd-unit" u, mkRef "file-contents" (Job.systemUnitDir <> "/" <> Text.unpack u)] | u <- units] then Postfix.onlyFor owner ext else ext))

    sockets = Readiness.waitUntil (Readiness.untilIO "salmon-mail" "the login, the signature and the limits answer on their sockets" (and <$> mapM (Readiness.runProbe . Readiness.ProbeUnix . inSpool) [loginSocket, signSocket, limitsSocket]) 60) `inject` together "daemons" [login, sign, limits, cleaning]

    outside = case m.server_delivery of
        Directly d -> [directMail ignoreTrack (DirectMail m.server_host d.direct_addresses d.direct_port_25_probe 60) `inject` package]
        Through _ -> []
    ready = together "ready" ([sockets, certificate m `inject` package] <> outside)

    postfixFiles =
        together "Postfix's files" $
            map (`inject` ready) $
                [Postfix.settings (mainCfOf m), Postfix.listeners owner listenersOf]
                    <> [only (Postfix.loginTable (relayOf c.company_provider) c.company_login_file loginPath) | Through c <- [m.server_delivery]]
    postfix = Postfix.running sd owner ("/etc/postfix/master.cf" : concat [loginPath : maybeToList c.company_provider.provider_ca_file | Through c <- [m.server_delivery]])

theRef :: MailServer -> Ref
theRef m = mkRef "mail-server" m.server_domain

refusing :: Text -> MailServer -> Op -> Op
refusing what m good = case serverProblems m of
    [] -> good
    ps ->
        op (what <> "-refused") nodeps $ \actions ->
            actions
                { help = "refuses an invalid declaration of a mail server"
                , notes = ps
                , ref = theRef m
                , up = refuse (Text.intercalate "; " ps)
                }

{- | Only the DKIM keys, and the packages they need a user of: to know the
records before there is a server.
-}
signingKeysOp :: Reporter Report -> MailServer -> Op
signingKeysOp r m = refusing "mail-server-keys" m (packagesKept (signingKeys m `inject` packageOf (contramap RunSystemd r) m))

holdersOf :: MailServer -> [Holder]
holdersOf m = [Holder a.account_name a.account_passwords a.account_password_file a.account_password_owner | a <- m.server_accounts]

-------------------------------------------------------------------------------

{- | The packages. The services that come with them are masked first where they
are not installed yet: they would listen with settings nobody chose. They stay
masked at @down@, like the packages stay.
-}
packageOf :: Reporter Systemd.Report -> MailServer -> Op
packageOf r m = foldl inject (Postfix.installed owner ["dovecot-core", "rspamd", "policyd-rate-limit", "openssl", "libsasl2-modules", "ca-certificates", "bind9-dnsutils"]) (map masked ["dovecot", "rspamd", "policyd-rate-limit"])
  where
    owner = ownerOf m
    masked name = amendNode (Postfix.onlyFor owner . unlessThere name) (Systemd.maskedUnit r Debian.systemctl Systemd.System (name <> ".service"))
    unlessThere name ext =
        ext
            { help = "the package's own " <> name <> " is not started, unless it was here before"
            , notes = ["down leaves it so"]
            , check = doesPathExist ("/usr/lib/systemd/system/" <> Text.unpack name <> ".service") >>= \there -> if there then pure Success else ext.check
            , down = pure ()
            }

-- | @down@ leaves it: keys and counts are in these, and what a daemon put there.
ownDir :: FilePath -> Text -> Text -> Int -> Op
ownDir path user grp mode = amendNode (\ext -> ext{notes = ext.notes <> ["down leaves it"], down = pure ()}) $ FS.dirWith (FS.Ownership (Just user) (Just grp) (Just (fromIntegral mode))) (FS.Directory path)

unitOf :: Text -> Systemd.UnitTarget
unitOf name = "salmon-mail-" <> name <> ".service"

unitNames :: [Systemd.UnitTarget]
unitNames = map unitOf ["login", "sign", "limits"]

serviceConfig :: Text -> Systemd.Config
serviceConfig name = Systemd.Config Systemd.System Job.systemUnitDir (unitOf name) (Systemd.Unit (what <> " (from Salmon)") "network.target") service (Systemd.Install "multi-user.target")
  where
    service = Systemd.Service Systemd.Simple user user "0077" start Systemd.OnFailure Systemd.Process "/" hardening
    (what, user, start) = case name of
        "login" -> ("the mail server's logins", "root", Systemd.Start "/usr/sbin/dovecot" ["-F", "-c", Text.pack (etcDir <> "/dovecot.conf")])
        "sign" -> ("whose mail it is, and the DKIM signature", "_rspamd", Systemd.Start "/usr/bin/rspamd" ["-f", "-c", Text.pack (etcDir <> "/rspamd.conf")])
        _ -> ("how much each mail account sends", "policyd-rate-limit", Systemd.Start "/usr/bin/policyd-rate-limit" ["-f", Text.pack (etcDir <> "/limits.yaml")])
    hardening
        | name == "login" = Systemd.noHardening{Systemd.harden_protect_home = True, Systemd.harden_private_tmp = True}
        | otherwise =
            Systemd.noHardening
                { Systemd.harden_protect_system = Just Systemd.ProtectStrict
                , Systemd.harden_read_write_paths = [inSpool "salmon", stateDir]
                , Systemd.harden_protect_home = True
                , Systemd.harden_private_tmp = True
                , Systemd.harden_no_new_privileges = True
                , Systemd.harden_capability_bounding_set = Just []
                }

-------------------------------------------------------------------------------

{- | A key for each selector, made here once and never written over: a selector
is what DNS and the receivers know a key by. A new key is a new selector. The
public half is beside it, for 'readKeyTexts'. @down@ leaves both.
-}
signingKeys :: MailServer -> Op
signingKeys m = node `inject` ownDir dkimDir "root" "root" 0o755
  where
    node =
        op "mail-signing-keys" nodeps $ \actions ->
            actions
                { help = "the DKIM keys of " <> m.server_domain
                , notes = [Text.pack (keyPath s) <> ", for rspamd alone; what DNS has of it is in " <> Text.pack (keyTextPath s) | s <- m.server_selectors] <> ["made here if there is none, never replaced; down leaves them"]
                , ref = mkRef "mail-signing-keys" dkimDir
                , check = (\rs -> case [f | f@(Failure _) <- rs] of f : _ -> f; [] -> Success) <$> mapM look m.server_selectors
                , up = forM_ m.server_selectors make
                }
    place s = Placement (keyPath s) "root" "_rspamd" "0640"
    look s = do
        there <- doesFileExist (keyPath s)
        if not there
            then pure (Failure ("there is no key " <> Text.pack (keyPath s)))
            else do
                private <- ByteString.readFile (keyPath s)
                placed <- checkInstalledSecret (place s) private
                case placed of
                    Success -> do
                        wanted <- publicText s
                        found <- readText (keyTextPath s)
                        pure (if found == Right (wanted <> "\n") then Success else Failure (Text.pack (keyTextPath s) <> " is not the public half of the key"))
                    other -> pure other
    make s = do
        there <- doesFileExist (keyPath s)
        private <- if there then ByteString.readFile (keyPath s) else openssl "openssl genrsa" ["genrsa", "2048"]
        installSecretBytes (place s) private
        text <- publicText s
        FS.writeFileWith (FS.Ownership (Just "root") (Just "root") (Just 0o644)) (keyTextPath s) (Text.encodeUtf8 (text <> "\n"))
    publicText s = dkimTextOf <$> openssl "openssl rsa -pubout" ["rsa", "-in", keyPath s, "-pubout", "-outform", "DER"]

-- | What DNS has of a public key in DER.
dkimTextOf :: ByteString -> Text
dkimTextOf der = "v=DKIM1; k=rsa; p=" <> Text.decodeLatin1 (Base64.encode der)

-- | The selectors' texts, on the machine that has the keys.
readKeyTexts :: MailServer -> IO (Either Text [(Text, Text)])
readKeyTexts m = do
    found <- forM m.server_selectors $ \s -> do
        t <- readText (keyTextPath s)
        pure $ case t of
            Left () -> Left (Text.pack (keyTextPath s) <> " is not there: the key of the selector " <> s <> " is made on the server (config keys)")
            Right c -> either (\why -> Left (Text.pack (keyTextPath s) <> " " <> why)) (const (Right (s, Text.strip c))) (dkimKey (Text.strip c))
    pure (sequence found)

readText :: FilePath -> IO (Either () Text)
readText path = either (\(_ :: IOException) -> Left ()) (Right . Text.decodeUtf8With Text.lenientDecode) <$> try (ByteString.readFile path)

-------------------------------------------------------------------------------

{- | The certificate is there, has the server's name, has not run out, and is
the key's. Whoever renews it needs to tell nobody: Postfix's processes live for
seconds, and each reads it again.
-}
certificate :: MailServer -> Op
certificate m =
    op "mail-certificate" nodeps $ \actions ->
        actions
            { help = "the certificate has the name " <> m.server_host
            , notes = [Text.pack c.certificate_chain, "renewed by somebody else; down does nothing"]
            , ref = mkRef "mail-certificate" c.certificate_chain
            , check = (\ws -> if null ws then Success else Failure (Text.intercalate "; " ws)) <$> wanting
            , up = wanting >>= \ws -> unless (null ws) (refuse (Text.intercalate "; " ws))
            }
  where
    c = m.server_certificate
    wanting = do
        about <- run_ ["x509", "-in", c.certificate_chain, "-noout", "-checkhost", Text.unpack m.server_host]
        current <- run_ ["x509", "-in", c.certificate_chain, "-noout", "-checkend", "0"]
        ours <- run_ ["x509", "-in", c.certificate_chain, "-noout", "-pubkey"]
        theirs <- run_ ["pkey", "-in", c.certificate_key, "-pubout"]
        pure (certificateWanting m about (fst current) ours theirs)
    run_ args = do
        (code, out, _) <- readCreateProcessWithExitCode (proc "openssl" args) ""
        pure (code == ExitSuccess, Text.decodeUtf8With Text.lenientDecode out)

{- | From openssl's answers: whether it could read it, and whether the name is
on it; whether it is valid now; the public key in the certificate and that of
the key.
-}
certificateWanting :: MailServer -> (Bool, Text) -> Bool -> (Bool, Text) -> (Bool, Text) -> [Text]
certificateWanting m (_, names) current (readable, ours) (keyed, theirs)
    | not readable = [Text.pack c.certificate_chain <> " is not there, or is no certificate"]
    | otherwise =
        ["the certificate " <> Text.pack c.certificate_chain <> " is not for " <> m.server_host <> ": programs would refuse it" | not ("does match certificate" `Text.isInfixOf` names)]
            <> ["the certificate " <> Text.pack c.certificate_chain <> " has run out" | not current]
            <> [Text.pack c.certificate_key <> " is not there, or is no key without a passphrase" | not keyed]
            <> [Text.pack c.certificate_key <> " is not the key of the certificate " <> Text.pack c.certificate_chain | keyed, ours /= theirs]
  where
    c = m.server_certificate

-- | openssl's output, which may be a key: a failure says neither it nor what openssl said.
openssl :: Text -> [String] -> IO ByteString
openssl what args = do
    (code, out, _) <- readCreateProcessWithExitCode (proc "openssl" args) ""
    if code == ExitSuccess then pure out else refuse (what <> " failed")

refuse :: Text -> IO a
refuse = throwIO . userError . Text.unpack

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
