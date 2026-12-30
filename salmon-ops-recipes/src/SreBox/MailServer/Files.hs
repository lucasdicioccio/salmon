{-# LANGUAGE OverloadedStrings #-}

{- | The settings of the mail server's daemons, as texts. "SreBox.MailServer"
has the declaration and writes them.

@
a program -> Postfix, 587 and 465 -> its queue -> the receivers, or a company
               |      |       \\-- rspamd: whose From: it is, and the signature
               |      \\---------- policyd-rate-limit: how much this hour
               \\----------------- Dovecot: the password
@

Each of the three has a configuration, a socket and a unit of its own here, so
that the machine may have another Dovecot or rspamd for something else. When
one of them does not answer, Postfix puts the program off; it never goes on
without it.
-}
module SreBox.MailServer.Files (
    -- * Postfix
    mainCfOf,
    listenersOf,
    noticesAlias,

    -- * The other three
    loginConf,
    gateLua,
    signConf,
    sendersFile,
    signingFile,
    limitsConf,

    -- * Where they are
    etcDir,
    stateDir,
    dkimDir,
    limitsDir,
    keyPath,
    keyTextPath,
    loginSocket,
    signSocket,
    limitsSocket,
    inSpool,
) where

import Data.Text (Text)
import qualified Data.Text as Text
import System.FilePath ((</>))

import Salmon.Builtin.Nodes.DnsAnswers (normalizeName)
import qualified Salmon.Builtin.Nodes.Postfix as Postfix

import SreBox.MailSending (relayOf, relayParameters)
import SreBox.MailServer.Accounts (beforeTable, nowTable)
import SreBox.MailServer.Types

-------------------------------------------------------------------------------

etcDir, stateDir, dkimDir, limitsDir :: FilePath
etcDir = "/etc/salmon-mail"
stateDir = "/var/lib/salmon-mail"
dkimDir = stateDir </> "dkim"
limitsDir = stateDir </> "limits"

-- | A selector's private key, and its public half as the text for DNS.
keyPath, keyTextPath :: Text -> FilePath
keyPath s = dkimDir </> Text.unpack s <> ".key"
keyTextPath s = dkimDir </> Text.unpack s <> ".txt"

{- | The sockets, as Postfix names them: under its queue directory, which is
all that its processes see. Each is in a directory that only Postfix enters.
-}
loginSocket, signSocket, limitsSocket :: FilePath
loginSocket = "salmon/login/socket"
signSocket = "salmon/sign/milter"
limitsSocket = "salmon/limits/policy"

inSpool :: FilePath -> FilePath
inSpool = ("/var/spool/postfix" </>)

-------------------------------------------------------------------------------

{- | A program logs in or gets nothing, wherever it is: no network is trusted,
and there is no exception to read past. The mail for the names the machine
itself writes from goes to 'server_notices'; it receives for nobody.
-}
mainCfOf :: MailServer -> Postfix.Settings
mainCfOf m =
    Postfix.Settings
        { Postfix.settings_owner = ownerOf m
        , Postfix.settings_parameters =
            [ ("compatibility_level", "3.6")
            , ("myhostname", m.server_host)
            , ("myorigin", m.server_domain)
            , ("inet_interfaces", "all")
            , ("inet_protocols", if any (Text.any (== ':')) (addressesOf m) then "all" else "ipv4")
            , -- who may give it mail: whoever logged in, over TLS
              ("mynetworks", "")
            , ("smtpd_client_restrictions", "permit_sasl_authenticated, reject")
            , ("smtpd_relay_restrictions", "permit_sasl_authenticated, reject")
            , ("smtpd_sasl_auth_enable", "yes")
            , ("smtpd_sasl_type", "dovecot")
            , ("smtpd_sasl_path", Text.pack loginSocket)
            , ("smtpd_sasl_security_options", "noanonymous")
            , ("smtpd_tls_auth_only", "yes")
            , ("smtpd_tls_security_level", "encrypt")
            , ("smtpd_tls_mandatory_protocols", ">=TLSv1.2")
            , ("smtpd_tls_chain_files", Text.pack c.certificate_key <> ", " <> Text.pack c.certificate_chain)
            , -- a process reads the certificate when it starts, so none lives long
              ("max_idle", "10s")
            , ("max_use", "20")
            , -- smtpd gives up when it finds no login service, and is not started again for
              -- this long; a minute, if not said
              ("service_throttle_time", "5s")
            , ("disable_vrfy_command", "yes")
            , ("smtpd_etrn_restrictions", "reject")
            , ("authorized_submit_users", "root")
            , -- how much, and as whom; no answer is a no for now
              ("smtpd_data_restrictions", "check_policy_service { unix:" <> Text.pack limitsSocket <> ", try_limit=20, retry_delay=1s }")
            , -- "postmaster" without a domain is a recipient that Postfix takes from everybody
              ("smtpd_end_of_data_restrictions", "permit_sasl_authenticated, reject")
            , ("smtpd_policy_service_default_action", "451 4.3.5 not now, try again later")
            , ("smtpd_milters", "unix:" <> Text.pack signSocket)
            , ("non_smtpd_milters", "unix:" <> Text.pack signSocket)
            , ("internal_mail_filter_classes", "bounce")
            , ("milter_default_action", "tempfail")
            , -- a message is signed as it leaves, so nothing is added after
              ("local_header_rewrite_clients", "")
            , ("always_add_missing_headers", "yes")
            , -- it receives for nobody
              ("mydestination", "")
            , ("relay_domains", "")
            , ("alias_maps", "")
            , ("alias_database", "")
            , ("local_transport", "error:5.1.1 this machine receives no mail")
            , ("virtual_alias_maps", "inline:{ " <> Text.intercalate ", " ["{ " <> a <> " = " <> m.server_notices <> " }" | a <- noticesAlias m] <> " }")
            , -- the empty sender of a non-delivery notice stays empty: notices about notices would never end
              ("sender_canonical_classes", "envelope_sender")
            , ("sender_canonical_maps", "regexp:{ { /@/ bounces@" <> m.server_domain <> " } }")
            ]
                <> outwards
        }
  where
    c = m.server_certificate
    outwards = case m.server_delivery of
        -- strangers' servers: TLS where they have it, as everywhere
        Directly _ -> [("relayhost", ""), ("smtp_tls_security_level", "may")]
        Through company -> ("relayhost", relayOf company.company_provider) : relayParameters company.company_provider

-- | The addresses of the domain that the machine itself writes from.
noticesAlias :: MailServer -> [Text]
noticesAlias m = [who <> "@" <> m.server_domain | who <- ["bounces", "root", "postmaster"]]

-- | In place of the distribution's port 25.
listenersOf :: [Text]
listenersOf =
    [ "587 inet n - y - - smtpd -o syslog_name=postfix/submission"
    , "465 inet n - y - - smtpd -o syslog_name=postfix/submissions -o smtpd_tls_wrappermode=yes"
    ]

-------------------------------------------------------------------------------

{- | Dovecot 2.4 with nothing but its login service. LOGIN is offered next to
PLAIN, for programs that know nothing else; both send the password, so Dovecot
takes them only when Postfix says that TLS is on.

Dovecot's penalty is off: it slows every login from an address where one
failed, and programs of one machine have one address. A single failure still
waits two seconds, and the passwords are not to be guessed.
-}
loginConf :: Text
loginConf =
    Text.unlines
        [ "# written by salmon; edits are overwritten"
        , "dovecot_config_version = 2.4.0"
        , "dovecot_storage_version = 2.4.0"
        , "instance_name = salmon-mail-login"
        , "base_dir = /run/salmon-mail-login"
        , "protocols ="
        , "log_path = /dev/stderr"
        , "ssl = no"
        , "auth_mechanisms = plain login"
        , "auth_allow_cleartext = no"
        , table "now" (nowTable stateDir)
        , table "before" (beforeTable stateDir)
        , "service anvil {"
        , "  unix_listener anvil-auth-penalty {"
        , "    mode = 0"
        , "  }"
        , "}"
        , "service auth {"
        , "  unix_listener " <> Text.pack (inSpool loginSocket) <> " {"
        , "    mode = 0600"
        , "    user = postfix"
        , "    group = postfix"
        , "  }"
        , "}"
        ]
  where
    table name path = Text.intercalate "\n" ["passdb " <> name <> " {", "  driver = passwd-file", "  passwd_file_path = " <> Text.pack path, "}"]

{- | rspamd without its filters: one process that speaks to Postfix and runs
'gateLua'. The list of domain endings is for finding links in spam; a list of
one saves it ten seconds at each start.
-}
signConf :: Text
signConf =
    Text.unlines
        [ "# written by salmon; edits are overwritten"
        , "options {"
        , "  filters = \"dkim\";"
        , "  url_tld = \"" <> Text.pack (etcDir </> "endings") <> "\";"
        , "  disable_hyperscan = true;"
        , "  tempdir = \"/tmp\";"
        , "  dns { nameserver = \"127.0.0.1\"; }"
        , "}"
        , "logging { type = \"console\"; level = \"warning\"; }"
        , "worker \"rspamd_proxy\" {"
        , "  bind_socket = \"" <> Text.pack (inSpool signSocket) <> " mode=0666\";"
        , "  milter = yes;"
        , "  timeout = 60s;"
        , "  count = 1;"
        , "  upstream \"local\" { default = yes; self_scan = yes; }"
        , "}"
        , "dkim { }"
        , "actions { reject = 1000; }"
        , "lua = \"" <> Text.pack (etcDir </> "gate.lua") <> "\";"
        ]

{- | Holds a message to the addresses of the account that logged in, and signs
it. Both files are read for every message: a change needs no restart.

What is not understood is refused, and what cannot be signed is put off: a
message never leaves without a signature.
-}
gateLua :: Text
gateLua =
    Text.unlines
        [ "-- written by salmon; edits are overwritten"
        , "local util = require 'rspamd_util'"
        , "local senders_file = '" <> Text.pack (etcDir </> "senders") <> "'"
        , "local signing_file = '" <> Text.pack (etcDir </> "signing") <> "'"
        , "local keys = '" <> Text.pack dkimDir <> "/'"
        , ""
        , "local function lines(path)"
        , "  local file = io.open(path, 'r')"
        , "  if not file then return nil end"
        , "  local found = {}"
        , "  for line in file:lines() do found[#found + 1] = line end"
        , "  file:close()"
        , "  return found"
        , "end"
        , ""
        , "local function stop(task, action, why)"
        , "  task:set_pre_result({ action = action, message = why, module = 'salmon' })"
        , "end"
        , ""
        , "local function gate(task)"
        , "  local senders, signing = lines(senders_file), lines(signing_file)"
        , "  local domain, selector = ((signing or {})[1] or ''):match('^(%S+) (%S+)$')"
        , "  if not senders or not domain then return stop(task, 'soft reject', 'not ready, try again later') end"
        , ""
        , "  local user, ip = task:get_user(), task:get_from_ip()"
        , "  if not user and ip and ip:is_valid() and not ip:is_local() then return stop(task, 'reject', 'log in first') end"
        , "  local own = {}"
        , "  for _, line in ipairs(senders) do"
        , "    local account, address = line:match('^(%S+) (%S+)$')"
        , "    if account == user then own[address] = true end"
        , "  end"
        , "  -- without an account: root's own messages, and notices of what was not delivered"
        , "  local function mine(address)"
        , "    address = (address or ''):lower()"
        , "    if user then return own[address] end"
        , "    return address:sub(-#domain - 1) == '@' .. domain"
        , "  end"
        , ""
        , "  local envelope = task:get_from({ 'smtp', 'orig' })"
        , "  if user and not (envelope and envelope[1] and mine(envelope[1].addr)) then"
        , "    return stop(task, 'reject', 'the sender address is not one of this account')"
        , "  end"
        , "  local headers, from = task:get_header_full('From', true) or {}, task:get_from({ 'mime', 'orig' }) or {}"
        , "  if #(task:get_header_full('From') or {}) ~= 1 or #headers ~= 1 or #from ~= 1 then return stop(task, 'reject', 'one From address is needed') end"
        , "  if not mine(from[1].addr) then return stop(task, 'reject', 'the From address is not one of this account') end"
        , "  for _, name in ipairs({ 'Sender', 'Resent-From', 'Resent-Sender' }) do"
        , "    for _, header in ipairs(task:get_header_full(name) or {}) do"
        , "      local there = util.parse_mail_address(header.decoded or header.value or '', task:get_mempool()) or {}"
        , "      if #there == 0 then return stop(task, 'reject', 'the ' .. name .. ' address is not one of this account') end"
        , "      for _, a in ipairs(there) do"
        , "        if not mine(a.addr) then return stop(task, 'reject', 'the ' .. name .. ' address is not one of this account') end"
        , "      end"
        , "    end"
        , "  end"
        , ""
        , "  if not rspamd_plugins.dkim.sign(task, { domain = domain, selector = selector, key = keys .. selector .. '.key' }) then"
        , "    return stop(task, 'soft reject', 'cannot be signed now, try again later')"
        , "  end"
        , "end"
        , ""
        , "rspamd_config:register_symbol({"
        , "  name = 'SALMON_GATE',"
        , "  type = 'prefilter',"
        , "  priority = 10,"
        , "  callback = function(task)"
        , "    if not pcall(gate, task) then stop(task, 'soft reject', 'not now, try again later') end"
        , "  end,"
        , "})"
        ]

-- | @ACCOUNT ADDRESS@, a line for each that an account may write from.
sendersFile :: MailServer -> Text
sendersFile m = Text.unlines [a.account_name <> " " <> s | a <- m.server_accounts, s <- a.account_senders]

-- | The domain, and the selector that signs: the first.
signingFile :: MailServer -> Text
signingFile m = Text.unlines [normalizeName m.server_domain <> " " <> s | s <- take 1 m.server_selectors]

{- | Recipients in any 3600 seconds, by the name that logged in. Whom it does
not know may send nothing, and when it cannot count, nobody may.
-}
limitsConf :: MailServer -> Text
limitsConf m =
    Text.unlines $
        [ "# written by salmon; edits are overwritten"
        , "debug: False"
        , "user: \"policyd-rate-limit\""
        , "group: \"policyd-rate-limit\""
        , "pidfile: \"" <> Text.pack (limitsDir </> "pid") <> "\""
        , "backend: 0"
        , "sqlite_config:"
        , "    database: \"" <> Text.pack (limitsDir </> "sent.sqlite3") <> "\""
        , "SOCKET: \"" <> Text.pack (inSpool limitsSocket) <> "\""
        , "socket_permission: 0666"
        , "limits:"
        , "    - [0, 3600]"
        , if null m.server_accounts then "limits_by_id: {}" else "limits_by_id:"
        ]
            <> concat [["    \"" <> a.account_name <> "\":", "        - [" <> tshow a.account_per_hour <> ", 3600]"] | a <- m.server_accounts]
            <> [ "sql_limits_by_id: \"\""
               , "limit_by_sasl: True"
               , "limit_by_sender: False"
               , "limit_by_ip: False"
               , "limited_networks: []"
               , "success_action: \"dunno\""
               , "fail_action: \"defer 4.7.1 this account is over its limit for an hour, try again later\""
               , "db_error_action: \"defer 4.3.0 cannot count now, try again later\""
               , "report: False"
               , "delay_to_close: 300"
               , "count_mode: 1"
               ]

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
