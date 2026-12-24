{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A small single sign-on front (Google, GitHub, or any OpenID Connect
provider) for a service that listens on a unix socket (@run serve --http
PATH@, or anything else that does, feature @c4ca2f37@) or on a TCP address
(the far end of a tunnel, card @46704d46@).

The front is oauth2-proxy (<https://oauth2-proxy.github.io/oauth2-proxy/>),
run as a 'Quadlet.Container' from an image the caller names. It is a reverse
proxy of its own: a request without a session is sent to the provider's
sign-in, a signed-in user on the allow-list is proxied to the upstream
socket, anyone else gets a 403. Why oauth2-proxy and not kitchen-sink's
forward-auth or our own service is in @resources/module-notes.md@
("@SreBox.SsoFront@"): kitchen-sink's forward-auth asks an auth service and
does not sign anyone in itself, so it needs oauth2-proxy (or the like)
behind it anyway, and the one thing it would add (kitchen-sink's ACME) is
not needed in front of one service.

= What is declared

* the allow-list, written by this recipe on the host ('ssoConfigDir'):
  emails, one per line, for @--authenticated-emails-file@; or GitHub logins,
  in the argv (@--github-user@), which are not secret. An empty allow-list
  is refused: an empty email file lets nobody in, and no GitHub login (with
  the @--email-domain=*@ the logins need) would let in anyone with a GitHub
  account. 'AllowNobody' is the empty list said on purpose: the front is up
  and refuses everyone. 'AllowEmailsFile' names a file of emails that
  something else put on the host, for addresses that are private: they are
  then in no graph, note, unit or argv, and an empty file lets nobody in.
* the client secret and the cookie secret, as files on the host that
  something else put there (pre-provisioned paths; the caller's 'Track''
  may deliver them with "Salmon.Builtin.Nodes.SecretDelivery"). They are
  bound read-only and read by oauth2-proxy with @--client-secret-file@ and
  @--cookie-secret-file@ (oauth2-proxy 7.11 or later), so neither is in the
  argv, the quadlet, the unit, a note or a report. Both are /watched/: a
  rotation is a changed quadlet, so a restart; the watch is the quadlet's
  keyed HMAC, so no plain digest of either is anywhere. The client secret
  file holds the secret with no trailing newline; the cookie secret is
  exactly 16, 24 or 32 raw bytes.
* where it listens ('Listen'): HTTPS with a certificate and key already on
  the host (bound and watched like the secrets: a renewal is a restart), or
  plain HTTP on the host's loopback for a TLS-terminating edge in front
  (kitchen-sink, nginx) that forwards to it. 'ListenLoopback' publishes a
  port of the container's own network; 'ListenHostLoopback' runs the front in
  the host's network, for a host whose firewall forwards nothing for
  containers (ufw's default), where the front could otherwise reach neither
  the provider nor an upstream over a tunnel.
* the upstream ('Upstream'): a TCP address, over plain HTTP, or a unix socket
  on the host. A socket's /directory/ is bound
  read-only (not the socket file, which a restart of the service replaces),
  and oauth2-proxy proxies to @unix:\/\/\/run\/upstream\/NAME@ (unix
  upstreams: oauth2-proxy 7.6 or later).

The container is 'Quadlet.hardened' (nothing it does needs a capability, and
it writes nothing: sessions are in the cookie). The image's user is uid
65532; in 'Systemd.User' scope the operator is mapped to that uid
('Quadlet.keepIdAs'), so the operator's secret files and the operator's
socket are the container's. In 'Systemd.System' scope nothing is mapped, and
uid 65532 on the host must be able to read the files and connect to the
socket: that is the caller's to arrange.

= What @serve --http@'s own authentication becomes

Nothing, because it is not used: the front talks to @run serve --http PATH@,
the unix socket listener, which has no token and no sign-in (filesystem
permissions are its access control), not to @--http-tcp@. Whoever the front
admits can do what the web page does, commands included; the allow-list is
the access control. The session cookie is @SameSite=Lax@ (oauth2-proxy's
@--cookie-samesite=lax@), so a cross-site form cannot post a command with it;
@Strict@ would drop the cookie on the provider's redirect back. The
TCP listener, its token and @/auth@ stay as they are for the TUI and other
programs; nothing here changes them.

= What visitors read, and what is kept about them

Both are options that render nothing by default. 'ssoMessage' is a sentence
for the sign-in page (which is then shown, instead of going straight to the
provider) and for the page a refused account lands on. 'ssoPrivateAccounts'
keeps who signed in out of the front's log and away from the upstream.

= A hook for abuse monitoring

oauth2-proxy logs every authentication attempt (@--auth-logging@, on) and
every request (@--request-logging@, on) on its standard output, so in the
unit's journal (@journalctl -u NAME.service@, or @--user-unit@). That
journal is the hook: whatever monitors the front reads it from there. Nothing
here decides admissions beyond the allow-list; a decision callback before a
session is admitted is not something oauth2-proxy offers, and would be the
place for kitchen-sink's forward-auth in front of this one.

What is not done: nothing waits for the front to answer after a restart, no
provider application (client id, callback URL) is registered ('googleConsent'
asks a person to), and no secret is generated.
-}
module SreBox.SsoFront (
    Provider (..),
    AllowList (..),
    Listen (..),
    Upstream (..),
    SharedSession (..),
    SsoFront (..),
    ssoFront,
    frontContainer,
    frontArgs,
    allowListPath,
    allowListFile,
    messagePagePath,
    messagePageFile,
    messagePage,
    messageHtml,
    upstreamGuestDir,
    redirectUrl,
    clientIdVariable,
    googleConsent,
    frontProblems,
    InvalidSsoFront (..),
    sso,
    ssoTo,
) where

import Control.Exception (Exception, throwIO)
import Data.Char (isAlphaNum, isAscii, isControl, isSpace)
import Data.Text (Text)
import qualified Data.Text as Text
import System.FilePath (isAbsolute, takeDirectory, takeFileName, (</>))

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.Gcp.ConsentScreen (Audience, ConsentScreen (..))
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Builtin.Question (SecretPlace)
import Salmon.Op.Actions (Actions (..))
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter)

-- | Who signs users in.
data Provider
    = Google
    | GitHub
    | -- | any OpenID Connect provider, by its issuer URL (discovery is used)
      Oidc Text
    deriving (Eq, Show)

-- | Who may in, once signed in.
data AllowList
    = -- | these emails exactly, as the provider reports them
      AllowEmails [Text]
    | -- | the emails of this file on the host, one per line, which this recipe
      -- neither writes nor reads: for addresses that must not be in the
      -- declaration. Bound read-only and watched like the secrets. __Empty, it
      -- lets nobody in.__
      AllowEmailsFile FilePath
    | -- | these GitHub logins ('GitHub' only)
      AllowGitHubLogins [Text]
    | -- | nobody, whatever the provider: an empty email file and no domain
      AllowNobody
    deriving (Eq, Show)

-- | Where the front answers.
data Listen
    = -- | HTTPS on this host port (a 'Podman.PortSpec', e.g. @443@ or
      -- @192.0.2.1:443@), with this certificate chain and key from the host
      ListenTls Podman.PortSpec FilePath FilePath
    | -- | plain HTTP on the host's @127.0.0.1@ at this port, for an edge in
      -- front that terminates TLS
      ListenLoopback Int
    | -- | the same address and use, with the front in the host's network
      -- (@Network=host@) instead of a published port
      ListenHostLoopback Int
    deriving (Eq, Show)

-- | The protected service.
data Upstream
    = -- | its unix socket on the host
      UpstreamSocket FilePath
    | -- | a host name or address, and a port, spoken to over plain HTTP
      UpstreamTcp Text Int
    | -- | none: a signed-in request is answered with an empty 202. For a front
      -- that only says who may pass, asked by an edge ('ssoShared').
      NoUpstream
    deriving (Eq, Show)

{- | A session that covers every name under a domain: the browser then sends its
cookie to all of them. __Whoever proxies to those names must take the cookie
out of the request__, or the service behind one of them can use it on the
others ("Salmon.Builtin.Nodes.Nginx.Edge"'s 'edge_gate' does).
-}
data SharedSession
    = SharedSession
    { sharedDomain :: Text
    -- ^ without a leading dot; the front's own name is under it
    , sharedCookie :: Text
    -- ^ the cookie's name, which starts with @__Secure-@. Those of a sign-in
    -- under way start with it too.
    }
    deriving (Eq, Show)

-- | One front. 'sso' is the starting point.
data SsoFront
    = SsoFront
    { ssoName :: Podman.ContainerName
    -- ^ the container, file and unit
    , ssoImage :: Text
    -- ^ an oauth2-proxy image, full reference, 7.11 or later
    , ssoScope :: Systemd.Scope
    , ssoUnitDir :: FilePath
    -- ^ as 'Quadlet.containerUnitDir'
    , ssoProvider :: Provider
    , ssoAllow :: AllowList
    , ssoClientId :: Text
    -- ^ the provider application's client id (not a secret)
    , ssoClientSecretFile :: FilePath
    , ssoCookieSecretFile :: FilePath
    , ssoPublicUrl :: Text
    -- ^ the front as users reach it, @https://HOST[:PORT]@, no path: the
    -- callback registered with the provider is 'redirectUrl'
    , ssoUpstream :: Upstream
    , ssoListen :: Listen
    , ssoConfigDir :: FilePath
    -- ^ a host directory this recipe writes the email allow-list in
    , ssoAuthFile :: Maybe Podman.AuthFile
    , ssoMinimalSession :: Bool
    -- ^ leave the provider's tokens out of the session cookie
    -- (@--session-cookie-minimal@): nothing here passes them on, and with
    -- them the cookie can outgrow what an edge takes in a response's header
    -- (nginx: 4 or 8 kB, then a 502). 'False' renders nothing.
    , ssoClientIdEnvFile :: Maybe FilePath
    -- ^ take the client id from this environment file on the host
    -- ('clientIdVariable'@=...@) and not from 'ssoClientId', which is then
    -- empty: for an id not known when the graph is built, such as the answer
    -- to 'googleConsent' ('Salmon.Builtin.Question.answerEnvFile' writes
    -- one). Watched like the secrets. 'Nothing' renders nothing.
    , ssoMessage :: Maybe Text
    -- ^ a sentence, as plain text, for whoever meets the front: on the
    -- sign-in page, which this option also brings back (without it a visitor
    -- goes straight to the provider), and on the page that says a sign-in
    -- failed or was refused. It is public. 'Nothing' renders nothing.
    , ssoShared :: Maybe SharedSession
    -- ^ one sign-in for every name under a domain. 'Nothing' renders nothing,
    -- and the session is the front's own name's.
    , ssoPrivateAccounts :: Bool
    -- ^ keep the visitors' accounts to the front: no e-mail address, login,
    -- organisation or team in its log (the client's address and the outcome
    -- stay; a failure says which step failed and not always why), and no
    -- @X-Forwarded-User@, @-Email@, @-Groups@ or @-Preferred-Username@ to the
    -- upstream. __The upstream must then not believe those headers__: nothing
    -- sets them, so an admitted visitor can send their own. 'False' renders
    -- nothing.
    }
    deriving (Eq, Show)

{- | A system-scope front with this name, image, provider, allow-list, client
id and secret files, public URL, upstream socket and listener, its
allow-list in @\/etc\/salmon-sso\/NAME@.
-}
sso ::
    Podman.ContainerName ->
    Text ->
    Provider ->
    AllowList ->
    Text ->
    FilePath ->
    FilePath ->
    Text ->
    FilePath ->
    Listen ->
    SsoFront
sso name image provider allow clientId clientSecret cookieSecret publicUrl socket =
    ssoTo name image provider allow clientId clientSecret cookieSecret publicUrl (UpstreamSocket socket)

-- | 'sso' for any 'Upstream'.
ssoTo ::
    Podman.ContainerName ->
    Text ->
    Provider ->
    AllowList ->
    Text ->
    FilePath ->
    FilePath ->
    Text ->
    Upstream ->
    Listen ->
    SsoFront
ssoTo name image provider allow clientId clientSecret cookieSecret publicUrl upstream listen =
    SsoFront
        { ssoName = name
        , ssoImage = image
        , ssoScope = Systemd.System
        , ssoUnitDir = Quadlet.systemQuadletDir
        , ssoProvider = provider
        , ssoAllow = allow
        , ssoClientId = clientId
        , ssoClientSecretFile = clientSecret
        , ssoCookieSecretFile = cookieSecret
        , ssoPublicUrl = publicUrl
        , ssoUpstream = upstream
        , ssoListen = listen
        , ssoConfigDir = "/etc/salmon-sso" </> Text.unpack (Podman.getContainerName name)
        , ssoAuthFile = Nothing
        , ssoMinimalSession = False
        , ssoClientIdEnvFile = Nothing
        , ssoMessage = Nothing
        , ssoShared = Nothing
        , ssoPrivateAccounts = False
        }

-- | Where the upstream socket's directory is bound in the container.
upstreamGuestDir :: FilePath
upstreamGuestDir = "/run/upstream"

secretsGuestDir, tlsGuestDir, configGuestDir :: FilePath
secretsGuestDir = "/run/secrets/sso"
tlsGuestDir = "/run/tls"
configGuestDir = "/etc/sso"

-- | Where the page of 'ssoMessage' is in the container.
templatesGuestDir :: FilePath
templatesGuestDir = configGuestDir </> "templates"

-- | The port oauth2-proxy listens on inside the container.
guestPort :: Int
guestPort = 4180

-- | The email allow-list's file on the host; 'Nothing' for GitHub logins.
allowListPath :: SsoFront -> Maybe FilePath
allowListPath s = case s.ssoAllow of
    AllowEmails _ -> Just (s.ssoConfigDir </> "allowed-emails")
    AllowEmailsFile path -> Just path
    AllowNobody -> Just (s.ssoConfigDir </> "allowed-emails")
    AllowGitHubLogins _ -> Nothing

-- | The callback URL to register with the provider.
redirectUrl :: SsoFront -> Text
redirectUrl s = Text.dropWhileEnd (== '/') s.ssoPublicUrl <> "/oauth2/callback"

-- | The variable oauth2-proxy reads its client id from, in the file
-- 'ssoClientIdEnvFile' names.
clientIdVariable :: Text
clientIdVariable = "OAUTH2_PROXY_CLIENT_ID"

{- | The Google consent screen and web client this front needs, to be asked of a
person ("Salmon.Builtin.Nodes.Gcp.ConsentScreen": no program may make them).
The redirect URI is the front's own 'redirectUrl' and the scopes are what it
asks for, so neither is typed twice; change any other field on the result. In
order: the project id, the support email, who may sign in, the registered
domains the front's name is under, the answer directory, and where the client
secret goes, both on the machine that runs the graph.

With @c@ the result, 'consentScreen'@ c@ is the node, and

> front{ssoClientId = "", ssoClientIdEnvFile = Just path}

with @'Salmon.Builtin.Question.answerEnvFile' ('consentQuestion' c) 'clientIdField' 'clientIdVariable' path@
among the front's prerequisites hands it the client id.
-}
googleConsent :: SsoFront -> Text -> Text -> Audience -> [Text] -> FilePath -> SecretPlace -> ConsentScreen
googleConsent s project email audience domains answers secret =
    ConsentScreen
        { consentName = "google-oauth-client-" <> name
        , consentProject = project
        , consentAppName = name
        , consentSupportEmail = email
        , consentAudience = audience
        , consentDomains = domains
        , consentRedirectUris = [redirectUrl s]
        , consentClientName = name
        , consentScopes = ["openid", ".../auth/userinfo.email", ".../auth/userinfo.profile"]
        , consentAnswers = answers
        , consentSecret = secret
        }
  where
    name = Podman.getContainerName s.ssoName

-- | oauth2-proxy's argv: paths, URLs, the client id, GitHub logins, the
-- message and log formats only.
frontArgs :: SsoFront -> [Text]
frontArgs s =
    mconcat
        [ provider s.ssoProvider
        , ["--client-id=" <> s.ssoClientId | null s.ssoClientIdEnvFile]
        , [ "--client-secret-file=" <> Text.pack (secretsGuestDir </> "client-secret")
          , "--cookie-secret-file=" <> Text.pack (secretsGuestDir </> "cookie-secret")
          , "--cookie-secure=true"
          , "--cookie-samesite=lax"
          , "--redirect-url=" <> redirectUrl s
          , "--upstream=" <> upstream s.ssoUpstream
          ]
        , maybe ["--skip-provider-button=true"] message s.ssoMessage
        , ["--session-cookie-minimal=true" | s.ssoMinimalSession]
        , maybe [] shared s.ssoShared
        , if s.ssoPrivateAccounts then privateAccounts else []
        , allow s.ssoAllow
        , listen s.ssoListen
        ]
  where
    upstream (UpstreamSocket path) = "unix://" <> Text.pack (upstreamGuestDir </> takeFileName path)
    upstream (UpstreamTcp h p) = "http://" <> (if Text.any (== ':') h then "[" <> h <> "]" else h) <> ":" <> tshow p <> "/"

    upstream NoUpstream = "static://202"

    -- a browser that opens many names at once starts as many sign-ins, each
    -- with its own short-lived cookie. A day, because an account taken off
    -- the list of GitHub logins keeps the session it has.
    shared :: SharedSession -> [Text]
    shared c =
        [ "--cookie-domain=." <> c.sharedDomain
        , "--whitelist-domain=." <> c.sharedDomain
        , "--cookie-name=" <> c.sharedCookie
        , "--cookie-csrf-per-request=true"
        , "--cookie-csrf-per-request-limit=5"
        , "--cookie-expire=24h"
        ]

    provider Google = ["--provider=google"]
    provider GitHub = ["--provider=github"]
    provider (Oidc issuer) = ["--provider=oidc", "--oidc-issuer-url=" <> issuer]

    message m = ["--banner=" <> messageHtml m, "--custom-templates-dir=" <> Text.pack templatesGuestDir]

    allow (AllowEmails _) = [emailsFile]
    allow (AllowEmailsFile _) = [emailsFile]
    allow AllowNobody = [emailsFile]
    -- the logins are the restriction (the GitHub provider checks them);
    -- without a domain wildcard every email would then be refused
    allow (AllowGitHubLogins logins) = ["--github-user=" <> Text.intercalate "," logins, "--email-domain=*"]

    emailsFile = "--authenticated-emails-file=" <> Text.pack (configGuestDir </> "allowed-emails")

    listen ListenTls{} =
        [ "--https-address=0.0.0.0:" <> tshow guestPort
        , "--tls-cert-file=" <> Text.pack (tlsGuestDir </> "cert.pem")
        , "--tls-key-file=" <> Text.pack (tlsGuestDir </> "key.pem")
        ]
    -- only the edge on the host's loopback reaches it, so its
    -- X-Forwarded-* headers are believed
    listen (ListenLoopback _) = ["--http-address=0.0.0.0:" <> tshow guestPort, "--reverse-proxy=true"]
    listen (ListenHostLoopback p) = ["--http-address=127.0.0.1:" <> tshow p, "--reverse-proxy=true"]

{- | oauth2-proxy (7.15's messages) without who the visitor is. Its log lines
are templates, with nothing to choose fields inside a message, so a message is
cut before the part that can name somebody, or left out: the providers' files
log organisations, teams and the provider's answer about the account. The
callback's own request line is left out for the one-time code in it. With
either of the last two flags on, the upstream is told the account.
-}
privateAccounts :: [Text]
privateAccounts =
    [ "--auth-logging-format={{.Client}} - {{.RequestID}} [{{.Timestamp}}] [{{.Status}}] {{if eq (printf \"%.33s\" .Message) \"Invalid authentication via OAuth2\"}}{{.Message}}{{else}}{{printf \"%.25s\" .Message}}{{end}}"
    , "--request-logging-format={{.Client}} - {{.RequestID}} [{{.Timestamp}}] {{.Host}} {{.RequestMethod}} {{.Upstream}} {{.RequestURI}} {{.Protocol}} {{.UserAgent}} {{.StatusCode}} {{.ResponseSize}} {{.RequestDuration}}"
    , "--standard-logging-format=[{{.Timestamp}}] [{{.File}}] {{if eq (printf \"%.6s\" .File) \"github\" \"google\" \"oidc.g\" \"intern\" \"stored\"}}(left out: it can name an account){{else if eq (printf \"%.6s\" .File) \"oauthp\"}}{{printf \"%.44s\" .Message}}{{else}}{{.Message}}{{end}}"
    , "--exclude-logging-path=/oauth2/callback"
    , "--pass-user-headers=false"
    , "--pass-basic-auth=false"
    ]

{- | The front's quadlet: hardened, the secrets (and certificate) bound
read-only and watched, the allow-list file bound and watched, the upstream
socket's directory bound read-only, the port published.
-}
frontContainer :: SsoFront -> Quadlet.Container
frontContainer s =
    Quadlet.hardened $
        (Quadlet.container s.ssoName s.ssoImage)
            { Quadlet.containerScope = s.ssoScope
            , Quadlet.containerUnitDir = s.ssoUnitDir
            , Quadlet.containerExec = frontArgs s
            , Quadlet.containerDescription = "sso front " <> Podman.getContainerName s.ssoName <> " (salmon)"
            , Quadlet.containerPorts = port s.ssoListen
            , Quadlet.containerNetwork = case s.ssoListen of
                ListenHostLoopback _ -> Just "host"
                _ -> Nothing
            , Quadlet.containerVolumes = map ro mounts <> [ro (takeDirectory path, upstreamGuestDir) | UpstreamSocket path <- [s.ssoUpstream]]
            , Quadlet.containerKeepId = case s.ssoScope of
                Systemd.User -> Just (Quadlet.keepIdAs 65532 65532)
                Systemd.System -> Nothing
            , Quadlet.containerAuthFile = s.ssoAuthFile
            , Quadlet.containerEnvFile = s.ssoClientIdEnvFile
            , Quadlet.containerWantedBy = case s.ssoScope of
                Systemd.User -> Just "default.target"
                Systemd.System -> Just "multi-user.target"
            , Quadlet.containerWatched = map fst mounts
            }
  where
    ro (host, guest) = Podman.VolumeMount host guest Podman.ReadOnly
    mounts =
        mconcat
            [ [ (s.ssoClientSecretFile, secretsGuestDir </> "client-secret")
              , (s.ssoCookieSecretFile, secretsGuestDir </> "cookie-secret")
              ]
            , case s.ssoListen of
                ListenTls _ cert key -> [(cert, tlsGuestDir </> "cert.pem"), (key, tlsGuestDir </> "key.pem")]
                _ -> []
            , [(p, configGuestDir </> "allowed-emails") | p <- maybe [] pure (allowListPath s)]
            , [(p, templatesGuestDir </> "error.html") | p <- maybe [] pure (messagePagePath s)]
            ]
    port (ListenTls host _ _) = [Podman.PortMapping host (tshow guestPort) Podman.TCPPort]
    port (ListenLoopback p) = [Podman.PortMapping ("127.0.0.1:" <> tshow p) (tshow guestPort) Podman.TCPPort]
    port (ListenHostLoopback _) = []

-- | The email allow-list file, one email per line; 'Nothing' for GitHub logins
-- and for a file that is somebody else's.
allowListFile :: SsoFront -> Maybe Op
allowListFile s = case (s.ssoAllow, allowListPath s) of
    (AllowEmails emails, Just path) -> Just (file path (Text.unlines emails))
    (AllowNobody, Just path) -> Just (file path "")
    _ -> Nothing
  where
    file :: FilePath -> Text -> Op
    file path contents = FS.filecontents (FS.FileContents path contents)

-- | The host's file of 'messagePage', when there is a message.
messagePagePath :: SsoFront -> Maybe FilePath
messagePagePath s = (s.ssoConfigDir </> "error.html") <$ s.ssoMessage

-- | Its mode is said, and not left to the umask: oauth2-proxy does not start
-- on a page its own user cannot read.
messagePageFile :: SsoFront -> Maybe Op
messagePageFile s = (\path m -> FS.filecontentsWith (FS.Ownership Nothing Nothing (Just 0o644)) (FS.FileContents path (messagePage m))) <$> messagePagePath s <*> s.ssoMessage

{- | A plain text as HTML that is also inert in a Go template: no markup, and
no @{{@.
-}
messageHtml :: Text -> Text
messageHtml = Text.concatMap $ \c -> case c of
    '&' -> "&amp;"
    '<' -> "&lt;"
    '>' -> "&gt;"
    '"' -> "&#34;"
    '\'' -> "&#39;"
    '{' -> "&#123;"
    '}' -> "&#125;"
    _ -> Text.singleton c

{- | oauth2-proxy's @error.html@ with the message as what one reads first. An
account that is refused is a 403, or for GitHub a 500; a sign-in that went
wrong is one of them too, and the page offers another try. A 502 is the
upstream not answering somebody who is signed in.
-}
messagePage :: Text -> Text
messagePage m =
    Text.unlines
        [ "{{define \"error.html\"}}<!DOCTYPE html>"
        , "<html lang=\"en\">"
        , "<head>"
        , "<meta charset=\"utf-8\">"
        , "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
        , "<title>{{if eq .StatusCode 502}}No answer{{else}}Not signed in{{end}}</title>"
        , "<link rel=\"stylesheet\" href=\"{{.ProxyPrefix}}/static/css/bulma.min.css\">"
        , "</head>"
        , "<body class=\"has-background-light\">"
        , "<section class=\"section\">"
        , "<div class=\"box has-text-centered\" style=\"max-width: 600px; margin: 1.25rem auto\">"
        , "{{if eq .StatusCode 502}}<h1 class=\"title\">No answer</h1>"
        , "<p class=\"block\">You are signed in, but the service behind this page does not answer.</p>"
        , "{{else}}<h1 class=\"title\">Not signed in</h1>"
        , "<p class=\"block\">" <> messageHtml m <> "</p>"
        , "{{if ne .StatusCode 500}}<p class=\"block\">{{.Message}}</p>{{end}}"
        , "<form method=\"GET\" action=\"{{.ProxyPrefix}}/sign_in\">"
        , "<input type=\"hidden\" name=\"rd\" value=\"{{.Redirect}}\">"
        , "<button type=\"submit\" class=\"button is-primary\">Try again</button>"
        , "</form>{{end}}"
        , "<p class=\"block is-size-7 has-text-grey\" style=\"margin-top: 1.5rem\">{{.StatusCode}} {{.Title}}, request {{.RequestID}}</p>"
        , "</div>"
        , "</section>"
        , "</body>"
        , "</html>"
        , "{{end}}"
        ]

{- | Why this front cannot be declared, if it cannot; its quadlet adds
'Quadlet.containerProblems' at its @up@.
-}
frontProblems :: SsoFront -> [Text]
frontProblems s =
    mconcat
        [ ["the front's " <> what <> " is not an absolute path: " <> Text.pack p | (what, p) <- paths, not (isAbsolute p)]
        , ["the front's " <> what <> " has a colon, which ends a volume's host path: " <> Text.pack p | (what, p) <- paths, ':' `elem` p]
        , ["the front's secret files and certificate are not distinct files" | distinct (map snd (filter ((/= "config directory") . fst) paths))]
        , case s.ssoUpstream of
            UpstreamSocket path -> ["the upstream socket is at the root, whose directory cannot be bound" | takeDirectory path == "/"]
            UpstreamTcp h p ->
                ["the upstream's host is not a host name or address: " <> h | not (hostOk h)]
                    <> ["the upstream's port is not in 1..65535" | not (portOk p)]
                    <> [ "the upstream is on the host's loopback, which only a front in the host's network reaches"
                       | loopback h
                       , not (inHostNetwork s.ssoListen)
                       ]
            NoUpstream -> ["a front with no upstream is of use only with a shared session" | null s.ssoShared]
        , case s.ssoShared of
            Nothing -> []
            Just c ->
                ["the shared session's domain is not a DNS name: " <> c.sharedDomain | not (hostOk c.sharedDomain) || Text.any (== ':') c.sharedDomain || "." `Text.isPrefixOf` c.sharedDomain]
                    <> ["the front's name is not under the shared session's domain " <> c.sharedDomain | not (("." <> c.sharedDomain) `Text.isSuffixOf` s.ssoPublicUrl)]
                    <> ["the shared session's cookie is not __Secure- and letters, digits, dashes or underscores: " <> c.sharedCookie | not (cookieOk c.sharedCookie)]
        , case s.ssoClientIdEnvFile of
            Nothing -> ["the client id is empty or has a space in it" | Text.null s.ssoClientId || Text.any isSpace s.ssoClientId]
            Just _ -> ["the client id is given both as text and as a file" | not (Text.null s.ssoClientId)]
        , ["the public URL is not https://HOST, without a path: " <> s.ssoPublicUrl | not (publicUrlOk s.ssoPublicUrl)]
        , case s.ssoProvider of
            Oidc issuer -> ["the OIDC issuer is not an https:// URL: " <> issuer | not ("https://" `Text.isPrefixOf` issuer) || Text.any isSpace issuer]
            _ -> []
        , case s.ssoAllow of
            AllowEmails [] -> ["the allow-list is empty: nobody could sign in"]
            AllowEmails es -> ["not an email: " <> e | e <- es, not (emailOk e)]
            AllowEmailsFile _ -> []
            AllowGitHubLogins [] -> ["the allow-list is empty: oauth2-proxy would let in anyone with a GitHub account"]
            AllowGitHubLogins ls ->
                ["GitHub logins are an allow-list for the GitHub provider only" | s.ssoProvider /= GitHub]
                    <> ["not a GitHub login: " <> l | l <- ls, not (loginOk l)]
            AllowNobody -> []
        , ["the message is empty or has a line break or another control character in it" | Just m <- [s.ssoMessage], Text.all isSpace m || Text.any isControl m]
        , case s.ssoListen of
            ListenTls host _ _ -> ["the listen port is empty or has a space in it" | Text.null host || Text.any isSpace host]
            ListenLoopback p -> ["the loopback port is not in 1..65535" | not (portOk p)]
            ListenHostLoopback p -> ["the loopback port is not in 1..65535" | not (portOk p)]
        ]
  where
    paths =
        mconcat
            [ [ ("client secret file" :: Text, s.ssoClientSecretFile)
              , ("cookie secret file", s.ssoCookieSecretFile)
              ]
            , [("client id file", path) | Just path <- [s.ssoClientIdEnvFile]]
            , [("allow-list file", path) | AllowEmailsFile path <- [s.ssoAllow]]
            , [("upstream socket", path) | UpstreamSocket path <- [s.ssoUpstream]]
            , [("config directory", s.ssoConfigDir)]
            , case s.ssoListen of
                ListenTls _ cert key -> [("certificate", cert), ("key", key)]
                _ -> []
            ]
    portOk p = p >= 1 && p <= 65535
    hostOk h = not (Text.null h) && Text.all (\c -> isAscii c && (isAlphaNum c || c `elem` (".-:" :: String))) h
    cookieOk c = case Text.stripPrefix "__Secure-" c of
        Just rest -> not (Text.null rest) && Text.all (\ch -> isAscii ch && (isAlphaNum ch || ch `elem` ("-_" :: String))) rest
        Nothing -> False
    loopback h = h == "localhost" || h == "::1" || "127." `Text.isPrefixOf` h
    inHostNetwork ListenHostLoopback{} = True
    inHostNetwork _ = False
    distinct xs = length xs /= length (dedup xs)
    dedup = foldr (\x acc -> if x `elem` acc then acc else x : acc) []
    publicUrlOk u = case Text.stripPrefix "https://" u of
        Just rest -> not (Text.null rest) && not (Text.any (\c -> c == '/' || isSpace c) rest)
        Nothing -> False
    emailOk e = case Text.splitOn "@" e of
        [l, d] -> not (Text.null l) && not (Text.null d) && not (Text.any (\c -> isSpace c || c == ',') e)
        _ -> False
    loginOk l = not (Text.null l) && Text.all (\c -> isAlphaNum c || c == '-') l

{- | The front: the allow-list file (if any) and the caller's prerequisites
(whatever puts the secrets, certificate and socket on the host) in the
quadlet's 'Track'', so the file exists before the quadlet that watches it is
rendered. A declaration 'frontProblems' refuses is a node whose @up@ throws,
with the problems in the failure text, and the quadlet stays @Blocked@.
-}
ssoFront ::
    Reporter Systemd.Report ->
    Track' (Binary "systemctl") ->
    Track' Quadlet.Container ->
    SsoFront ->
    Op
ssoFront r systemctl prereqs s =
    Quadlet.quadletContainer r systemctl t (frontContainer s)
  where
    t = Track $ \c ->
        OpGraph
            ( deps $
                mconcat
                    [ [refused | not (null problems)]
                    , maybe [] pure (allowListFile s)
                    , maybe [] pure (messagePageFile s)
                    , [run prereqs c]
                    ]
            )
            Actionless
    problems = frontProblems s
    name = Podman.getContainerName s.ssoName
    refused =
        op "sso-front-refused" nodeps $ \actions ->
            actions
                { help = "refuses the sso front " <> name
                , notes = problems
                , ref = mkRef "sso-front-refused" name
                , up = throwIO (InvalidSsoFront name problems)
                }

data InvalidSsoFront = InvalidSsoFront !Text ![Text]
    deriving (Show)

instance Exception InvalidSsoFront

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
