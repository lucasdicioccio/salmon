{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for "SreBox.MailServer" and its parts, "Salmon.Builtin.Nodes.DirectMail"
and Postfix's listeners: texts, refusals, the decisions about passwords, graph
shape and properties. Nothing is run here. The server itself, with real
daemons, real mail and strangers: @Test.MailServerLabSpec@ in salmon-apps.
-}
module Test.MailServerSpec (tests) where

import Control.Monad (forM_)
import Data.Aeson (decode, encode, object, (.=))
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy.Char8 as LC8
import Data.Either (isLeft, isRight)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Numeric (showHex)
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.DirectMail
import Salmon.Builtin.Nodes.DnsAnswers (DnsRecord (..), parseDig)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Postfix as Postfix
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)
import SreBox.MailSending (Provider (..))
import SreBox.MailSending.Dns
import SreBox.MailServer
import SreBox.MailServer.Accounts
import SreBox.MailServer.Files
import qualified SreBox.Recipes as Recipes

import Test.MailSendingSpec (belowOf, digged, fold, rsaDer)

tests :: TestTree
tests =
    testGroup
        "SreBox.MailServer"
        [ testGroup "the declaration" declaration
        , testGroup "Postfix's settings" postfix
        , testGroup "the daemons' settings" daemons
        , testGroup "the passwords" passwords
        , testGroup "before any mail is sent" before
        , testGroup "the graph" graph
        ]

server :: MailServer
server =
    MailServer
        { server_domain = "app.example.test"
        , server_host = "mail.example.test"
        , server_certificate = Certificate "/etc/tls/mail.pem" "/etc/tls/mail.key"
        , server_notices = "ops@else.test"
        , server_accounts = [Account "app" ["app@app.example.test", "login@app.example.test"] 100 [1] "/etc/app/mail" "app", Account "backup" ["backup@app.example.test"] 5 [3, 2] "/etc/backup/mail" "root"]
        , server_delivery = Directly (Direct ["192.0.2.25"] "mx.else.test")
        , server_selectors = ["s1"]
        , server_dns = MailDns [] [] (Dmarc "none" "dmarc@app.example.test") [] [] Nothing Nothing
        }

through :: MailServer
through = server{server_delivery = Through (Company (Provider "smtp.provider.test" 465 Nothing) "/etc/salmon/company"), server_dns = server.server_dns{dns_spf = ["include:spf.provider.test"]}}

textOf :: Text -> Text
textOf _ = dkimTextOf (rsaDer 2048)

-------------------------------------------------------------------------------

declaration :: [TestTree]
declaration =
    [ testCase "both ways are fine; what is left out has a default; an unknown word is refused" $ do
        assertEqual "" ([], []) (serverProblems server, serverProblems through)
        let short extra =
                object $
                    [ "domain" .= ("a.test" :: Text)
                    , "host" .= ("mail.a.test" :: Text)
                    , "certificate" .= object ["chain" .= ("/c" :: Text), "key" .= ("/k" :: Text)]
                    , "notices" .= ("o@b.test" :: Text)
                    , "accounts" .= [object ["name" .= ("x" :: Text), "senders" .= ["x@a.test" :: Text], "password_file" .= ("/p" :: Text)]]
                    , "delivery" .= object ["directly" .= object ["addresses" .= ["192.0.2.1" :: Text], "port_25_probe" .= ("mx.b.test" :: Text)]]
                    , "dns" .= object ["dmarc" .= object ["reports" .= ("d@a.test" :: Text)]]
                    ]
                        <> extra
        case decode (encode (short [])) of
            Nothing -> assertFailure "not read"
            Just m -> assertEqual "" ([Account "x" ["x@a.test"] 100 [1] "/p" "root"], ["s1"], [], []) (m.server_accounts, m.server_selectors, m.server_dns.dns_spf, serverProblems m)
        assertEqual "" Nothing (decode (encode (short ["relay" .= True])) :: Maybe MailServer)
    , testCase "refusals, one each" $
        forM_
            [ server{server_domain = "App.example.test"}
            , server{server_host = "192.0.2.25"}
            , server{server_host = "mail"  <> " x"}
            , server{server_certificate = Certificate "mail.pem" "/k"}
            , server{server_certificate = Certificate "/etc/tls/mail.pem" "/etc/tls/mail.pem"}
            , server{server_certificate = Certificate "/etc/tls/a, b" "/k"}
            , server{server_notices = "ops"}
            , server{server_notices = "bounces@app.example.test"}
            , server{server_selectors = []}
            , server{server_selectors = ["s1", "s1"]}
            , server{server_selectors = ["../s1"]}
            , server{server_selectors = ["S1"]}
            , server{server_delivery = Directly (Direct [] "mx.else.test")}
            , server{server_delivery = Directly (Direct ["192.0.2.0/24"] "mx.else.test")}
            , server{server_delivery = Directly (Direct ["mail.example.test"] "mx.else.test")}
            , server{server_delivery = Directly (Direct ["192.0.2.25", "192.0.2.25"] "mx.else.test")}
            , server{server_delivery = Directly (Direct ["192.0.2.25"] "-x")}
            , through{server_delivery = Through (Company (Provider "smtp.provider.test" 25 Nothing) "/l")}
            , through{server_dns = through.server_dns{dns_spf = []}}
            , server{server_accounts = server.server_accounts <> take 1 server.server_accounts}
            , one $ \a -> a{account_name = "a b"}
            , one $ \a -> a{account_name = "a:b"}
            , one $ \a -> a{account_name = ""}
            , one $ \a -> a{account_senders = []}
            , one $ \a -> a{account_senders = ["app@else.test"]}
            , one $ \a -> a{account_senders = ["app@x.app.example.test"]}
            , one $ \a -> a{account_senders = ["App@app.example.test"]}
            , one $ \a -> a{account_senders = ["a b@app.example.test"]}
            , one $ \a -> a{account_senders = ["a@app.example.test", "a@app.example.test"]}
            , one $ \a -> a{account_per_hour = 0}
            , one $ \a -> a{account_passwords = []}
            , one $ \a -> a{account_passwords = [1, 1]}
            , one $ \a -> a{account_passwords = [0]}
            , one $ \a -> a{account_passwords = [3, 2, 1]}
            , one $ \a -> a{account_password_file = "/etc/backup/mail/../x y"}
            , one $ \a -> a{account_password_file = "/etc/tls/mail.key"}
            , one $ \a -> a{account_password_file = "/var/lib/salmon-mail/passwords"}
            , one $ \a -> a{account_password_owner = "app:root"}
            ]
            $ \m -> assertBool (show m) (not (null (serverProblems m)))
    , testProperty "JSON round trip, and nothing to object to" $ forAll genServer $ \m -> serverProblems m === [] .&&. decode (encode m) === Just m
    , testProperty "SPF names every address the server sends from, once, and nobody it was not told of" $ forAll genServer $ \m ->
        let ds = mailRecords m.server_domain (serverDns textOf m)
            words_ = concat [drop 1 (Text.words r.record_value) | r <- ds, "v=spf1" `Text.isPrefixOf` r.record_value]
            named = [if Text.any (== ':') a then "ip6:" <> a else "ip4:" <> a | a <- addressesOf m]
         in sort words_ === sort (nub (named <> m.server_dns.dns_spf) <> ["~all"])
    , testProperty "each selector has its key in DNS, and the first signs" $ forAll genServer $ \m ->
        let ds = mailRecords m.server_domain (serverDns textOf m)
         in [r.record_name | r <- ds, "v=DKIM1" `Text.isPrefixOf` r.record_value] === [s <> "._domainkey." <> m.server_domain | s <- m.server_selectors]
                .&&. Text.lines (signingFile m) === [m.server_domain <> " " <> s | s <- take 1 m.server_selectors]
    , testProperty "the text made of a key is one that is read back" $ forAll (elements [1024, 1536, 2048, 4096]) $ \n -> dkimKey (dkimTextOf (rsaDer n)) === Right (Rsa n)
    ]
  where
    one :: (Account -> Account) -> MailServer
    one f = server{server_accounts = map f (take 1 server.server_accounts)}

genServer :: Gen MailServer
genServer = do
    names <- nub <$> resize 6 (listOf (elements ["app", "backup", "a-b", "x_1", "_y", "web"]))
    accounts <- mapM account names
    ways <- elements [server.server_delivery, Directly (Direct ["192.0.2.25", "2001:db8::25"] "mx.else.test"), through.server_delivery]
    spf <- sublistOf ["include:spf.provider.test", "ip4:192.0.2.25", "ip4:198.51.100.7"]
    selectors <- nub <$> resize 3 (listOf1 (elements ["s1", "s2", "2027-01"]))
    pure server{server_accounts = accounts, server_delivery = ways, server_selectors = selectors, server_dns = server.server_dns{dns_spf = if null spf then ["a"] else spf}}
  where
    account n = do
        senders <- map (<> "@app.example.test") . nub <$> resize 4 (listOf1 (elements [n, "login", "no-reply", "a.b+c"]))
        limit <- chooseInt (1, 100000)
        ps <- elements [[1], [2, 1], [7], [1, 2]]
        owner <- elements ["root", "app"]
        pure (Account n senders limit ps ("/etc/" <> Text.unpack n <> "/mail") owner)

-------------------------------------------------------------------------------

dist :: Text
dist =
    Text.unlines
        [ "# Postfix master process configuration file."
        , "#smtp      inet  n       -       y       -       1       postscreen"
        , "smtp      inet  n       -       y       -       -       smtpd"
        , "#submission inet n       -       y       -       -       smtpd"
        , "#  -o syslog_name=postfix/submission"
        , "pickup    unix  n       -       y       60      1       pickup"
        , "smtp      unix  -       -       y       -       -       smtp"
        , "        -o syslog_name=${multi_instance_name?{$multi_instance_name}:{postfix}}"
        ]

postfix :: [TestTree]
postfix =
    [ testCase "main.cf, whole" $
        assertEqual "" wholeMain (Postfix.renderSettings (mainCfOf server))
    , testCase "through a company: everything to it, over checked TLS, with the login" $ do
        let ps = (mainCfOf through).settings_parameters
        assertEqual "" [Just "[smtp.provider.test]:465", Just "secure", Just "nexthop", Just "yes", Just "yes", Just "texthash:/etc/postfix/salmon-login"] [lookup k ps | k <- ["relayhost", "smtp_tls_security_level", "smtp_tls_secure_cert_match", "smtp_tls_wrappermode", "smtp_sasl_auth_enable", "smtp_sasl_password_maps"]]
    , testProperty "any declaration: each setting once, on its line, and whoever has not logged in is refused" $ forAll genServer $ \m ->
        let ps = (mainCfOf m).settings_parameters
         in conjoin $
                [ length (nub (map fst ps)) === length ps
                , counterexample "a line break" (not (any (Text.any (== '\n') . snd) ps))
                , -- "$mynetworks", "permit_mynetworks" and the like are how relays are opened
                  counterexample "a network is trusted" (not (any (("mynetworks" `Text.isInfixOf`) . snd) ps))
                ]
                    <> [ lookup k ps === Just v
                       | (k, v) <-
                            [ ("mynetworks", "")
                            , ("smtpd_client_restrictions", "permit_sasl_authenticated, reject")
                            , ("smtpd_relay_restrictions", "permit_sasl_authenticated, reject")
                            , ("smtpd_tls_security_level", "encrypt")
                            , ("smtpd_tls_auth_only", "yes")
                            , ("smtpd_sasl_security_options", "noanonymous")
                            , ("mydestination", "")
                            , ("relay_domains", "")
                            , ("milter_default_action", "tempfail")
                            ]
                       ]
    , testCase "master.cf: our two ports in place of port 25, the rest as it was" $
        assertEqual "" (Right (Text.unlines ("# Written by salmon for: me" : take 2 (Text.lines dist) <> listenersOf <> drop 3 (Text.lines dist)))) (Postfix.withListeners "me" listenersOf dist)
    , testCase "master.cf: the options of the line that goes, go too; another port, or none, is refused" $ do
        assertEqual "" (Postfix.withListeners "me" listenersOf dist) (Postfix.withListeners "me" listenersOf (Text.replace "       smtpd\n#sub" "       smtpd\n  -o smtpd_relay_restrictions=permit\n#sub" dist))
        assertBool "none" (isLeft (Postfix.withListeners "me" listenersOf (Text.unlines (drop 3 (Text.lines dist)))))
    , testProperty "master.cf: whatever listens besides port 25 is refused, and only our ports listen" $
        forAll (elements ["2525", "smtps", "10.0.0.1:smtp", "submission"]) $ \port ->
            forAll (chooseInt (0, length (Text.lines dist))) $ \at -> forAll arbitrary $ \present ->
                let (a, b) = splitAt at (Text.lines dist)
                    got = Postfix.withListeners "me" listenersOf (Text.unlines (a <> [port <> " inet n - y - - smtpd" | present] <> b))
                 in if present then property (isLeft got) else (ports <$> got) === Right ["587", "465"]
    ]
  where
    ports t = [p | l <- Text.lines t, not ("#" `Text.isPrefixOf` l), p : "inet" : _ <- [Text.words l]]

wholeMain :: Text
wholeMain =
    Text.unlines
        [ "# Written by salmon for: the mail server of app.example.test"
        , "# Edits are overwritten, and salmon's run down removes this file."
        , "compatibility_level = 3.6"
        , "myhostname = mail.example.test"
        , "myorigin = app.example.test"
        , "inet_interfaces = all"
        , "inet_protocols = ipv4"
        , "mynetworks ="
        , "smtpd_client_restrictions = permit_sasl_authenticated, reject"
        , "smtpd_relay_restrictions = permit_sasl_authenticated, reject"
        , "smtpd_sasl_auth_enable = yes"
        , "smtpd_sasl_type = dovecot"
        , "smtpd_sasl_path = salmon/login/socket"
        , "smtpd_sasl_security_options = noanonymous"
        , "smtpd_tls_auth_only = yes"
        , "smtpd_tls_security_level = encrypt"
        , "smtpd_tls_mandatory_protocols = >=TLSv1.2"
        , "smtpd_tls_chain_files = /etc/tls/mail.key, /etc/tls/mail.pem"
        , "max_idle = 10s"
        , "max_use = 20"
        , "service_throttle_time = 5s"
        , "disable_vrfy_command = yes"
        , "smtpd_etrn_restrictions = reject"
        , "authorized_submit_users = root"
        , "smtpd_data_restrictions = check_policy_service { unix:salmon/limits/policy, try_limit=20, retry_delay=1s }"
        , "smtpd_end_of_data_restrictions = permit_sasl_authenticated, reject"
        , "smtpd_policy_service_default_action = 451 4.3.5 not now, try again later"
        , "smtpd_milters = unix:salmon/sign/milter"
        , "non_smtpd_milters = unix:salmon/sign/milter"
        , "internal_mail_filter_classes = bounce"
        , "milter_default_action = tempfail"
        , "local_header_rewrite_clients ="
        , "always_add_missing_headers = yes"
        , "mydestination ="
        , "relay_domains ="
        , "alias_maps ="
        , "alias_database ="
        , "local_transport = error:5.1.1 this machine receives no mail"
        , "virtual_alias_maps = inline:{ { bounces@app.example.test = ops@else.test }, { root@app.example.test = ops@else.test }, { postmaster@app.example.test = ops@else.test } }"
        , "sender_canonical_classes = envelope_sender"
        , "sender_canonical_maps = regexp:{ { /@/ bounces@app.example.test } }"
        , "relayhost ="
        , "smtp_tls_security_level = may"
        ]

-------------------------------------------------------------------------------

daemons :: [TestTree]
daemons =
    [ testProperty "who may write as whom: exactly what is declared, and nobody's name reads as another line" $ forAll genServer $ \m ->
        [(a, s) | [a, s] <- map Text.words (Text.lines (sendersFile m))] === [(a.account_name, s) | a <- m.server_accounts, s <- a.account_senders]
    , testProperty "limits: each account its own, nobody else any" $ forAll genServer $ \m ->
        let ls = Text.lines (limitsConf m)
            pairs = [(Text.dropEnd 2 (Text.drop 5 a), Text.drop 11 b) | (a, b) <- zip ls (drop 1 ls), "    \"" `Text.isPrefixOf` a]
         in pairs === [(a.account_name, tshow a.account_per_hour <> ", 3600]") | a <- m.server_accounts]
                .&&. [l | l <- drop 1 (dropWhile (/= "limits:") ls), "    - " `Text.isPrefixOf` l] === ["    - [0, 3600]"]
    , testCase "when it cannot count, nobody sends" $ assertBool "" ("db_error_action: \"defer " `Text.isInfixOf` limitsConf server)
    , testCase "Dovecot: PLAIN and LOGIN, only when Postfix says TLS, from both tables, for Postfix alone" $
        forM_ ["auth_mechanisms = plain login\n", "auth_allow_cleartext = no\n", "passwd_file_path = /var/lib/salmon-mail/passwords\n", "passwd_file_path = /var/lib/salmon-mail/passwords-before\n", "protocols =\n", "    mode = 0600\n    user = postfix\n"] $ \t ->
            assertBool (Text.unpack t) (t `Text.isInfixOf` loginConf)
    , testCase "the gate: whoever is not logged in, and what goes wrong in it, stops the message" $
        forM_ ["if not pcall(gate, task) then stop(task, 'soft reject'", "if not senders or not domain then return stop(task, 'soft reject'", "return stop(task, 'soft reject', 'cannot be signed now", "\n  if not user and ip and ip:is_valid() and not ip:is_local() then return stop(task, 'reject', 'log in first') end\n"] $ \t ->
            assertBool (Text.unpack t) (t `Text.isInfixOf` gateLua)
    ]

-------------------------------------------------------------------------------

-- | What a declared password is worth to a program: its number in use and the one still good.
data Known = Known {known_file :: Handed, known_now :: [Int], known_before :: [Int]}
    deriving (Eq, Show)

-- | One @run up@ of an account, by the functions the node decides with.
applied :: [Int] -> Known -> Known
applied ns k = case ns of
    [] -> k
    n : _ ->
        let handed = case k.known_file of
                KnownAs [x] | x `notElem` (k.known_now <> k.known_before) -> Unknown_
                h -> h
            holder = Holder "app" ns "/f" "root"
            before_ = map entry_password (kept holder (map (\x -> Entry "app" x "h") (k.known_now <> k.known_before)))
         in case decide n handed of
                Keep -> Known k.known_file [n] before_
                _ -> Known (KnownAs [n]) [n] before_

passwords :: [TestTree]
passwords =
    [ testCase "what is done with a program's file" $
        assertEqual "" [Make, Keep, Make, Adopt, Keep, Make] [decide 2 h | h <- [NoFile, KnownAs [2], KnownAs [1], Unknown_, KnownAs [1, 2], KnownAs [3, 1]]]
    , testProperty "a change in two steps: whatever password a program has read, it is good until the last step" $
        forAll (chooseInt (1, 9)) $ \a -> forAll (chooseInt (1, 9) `suchThat` (/= a)) $ \b ->
            let s1 = applied [a] (Known NoFile [] [])
                s2 = applied [b, a] s1
                s3 = applied [b] s2
                good :: Known -> [Int]
                good s = s.known_now <> s.known_before
             in conjoin [s1 === Known (KnownAs [a]) [a] [], good s2 === [b, a], s2.known_file === KnownAs [b], good s3 === [b], s3.known_file === KnownAs [b]]
    , testProperty "a second run up changes nothing" $
        forAll (listOf1 (elements [[1], [2, 1], [2], [3, 2], [1, 2], [5]])) $ \steps ->
            let s = foldl (flip applied) (Known NoFile [] []) steps in applied (last steps) s === s
    , testProperty "a table is read back, and nothing in it is shown" $ forAll genEntries $ \es ->
        let shown = show es in parseTable (renderTable es) === Right es .&&. counterexample shown (not (any (\e -> Text.unpack e.entry_hash `isIn` shown) es))
    , testProperty "a line that salmon did not write is refused, and not repeated" $ forAll genEntries $ \es -> forAll (elements ["x", "app:{PLAIN}Secret-Word::::::", "app:{SHA512-CRYPT}$5$salt$Secret-Word:::1::", "", "app:{SHA512-CRYPT}$6$salt$Secret-Word:::one::"]) $ \l ->
        case parseTable (renderTable es <> l <> "\n") of
            Left why -> counterexample (Text.unpack why) (not ("Secret-Word" `Text.isInfixOf` why))
            Right _ -> counterexample "taken" False
    , testCase "a table is never empty: to Dovecot that is a fault, for every account" $ assertBool "" (not (Text.null (renderTable [])))
    , testCase "a password's file: what is taken, and what is refused" $ do
        forM_ ["Sixteen-letters.", "Sixteen-letters.\n", C8.replicate 200 'x'] $ \c -> assertBool (show c) (isRight (passwordIn c))
        forM_ ["", "\n", "short", "Sixteen-letters.\n\n", "Sixteen letters.", "Sixteen-letters.\r\n", "Sixteen-l\233tters.", "Sixteen-letters.\0", C8.replicate 201 'x'] $ \c -> assertBool (show c) (isLeft (passwordIn c))
    , testProperty "a refused password is not in the refusal" $ forAll (vectorOf 12 (elements ['A' .. 'Z'])) $ \s ->
        case passwordIn (C8.pack s) of
            Left why -> not (Text.pack s `Text.isInfixOf` why)
            Right _ -> False
    ]
  where
    isIn a b = Text.pack a `Text.isInfixOf` Text.pack b

genEntries :: Gen [Entry]
genEntries = listOf $ do
    name <- elements ["app", "backup", "x_1"]
    n <- chooseInt (1, 99)
    salt <- vectorOf 16 (elements letters)
    hash <- vectorOf 86 (elements letters)
    pure (Entry name n (Text.pack ("$6$" <> salt <> "$" <> hash)))
  where
    letters = ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "./"

-------------------------------------------------------------------------------

before :: [TestTree]
before =
    [ testCase "names: there and back, missing, another's, nobody to ask" $ do
        let back n = digged "NOERROR" ["25.2.0.192.in-addr.arpa.\t300\tIN\tPTR\t" <> n]
            forth as = digged "NOERROR" ["mail.example.test.\t300\tIN\tA\t" <> a | a <- as]
            wants = namesWanting "mail.example.test" "192.0.2.25"
        assertEqual "" [] (wants (back "Mail.example.test.") (forth ["192.0.2.9", "192.0.2.25"]))
        assertEqual "" ["192.0.2.25 has no reverse name: whoever owns the address sets it, to mail.example.test"] (wants (digged "NXDOMAIN" []) (forth ["192.0.2.25"]))
        assertEqual "" ["the reverse name of 192.0.2.25 is 25.host.test, not mail.example.test: whoever owns the address sets it", "mail.example.test is 192.0.2.9 in DNS, not 192.0.2.25"] (wants (back "25.host.test.") (forth ["192.0.2.9"]))
        assertEqual "" 2 (length (wants (parseDig "") (digged "SERVFAIL" [])))
        assertEqual "" ["mail.example.test has no address in DNS: it should be 192.0.2.25"] (wants (back "mail.example.test.") (forth []))
    , testCase "port 25: only a mail server's greeting will do" $
        assertEqual "" [0, 1, 1, 1] (map (length . greetingWanting "mx.else.test") [Right "220 mx.else.test ESMTP", Right "554 go away", Right "", Left "no connection"])
    , testProperty "an IPv6 address is the same however it is written, and no other is" $ forAll (vectorOf 8 (frequency [(2, pure 0), (1, chooseInt (0, 65535))])) $ \gs -> forAll (vectorOf 8 (elements [0 :: Int, 1])) $ \other ->
        let long = Text.intercalate ":" [Text.justifyRight 4 '0' (Text.toUpper (Text.pack (showHex g ""))) | g <- gs]
            plain xs = Text.intercalate ":" [Text.pack (showHex g "") | g <- xs]
            -- the first zero, written as nothing
            short = case break (== 0) gs of
                (a, _ : b) -> plain a <> "::" <> plain b
                _ -> plain gs
            changed = zipWith (\g o -> if o == 1 then (g + 1) `mod` 65536 else g) gs other
         in sameAddress long short .&&. sameAddress (plain changed) short === (changed == gs)
    , testCase "the certificate: the name, the time, the key" $ do
        let wants = certificateWanting server
            named = (True, "Hostname mail.example.test does match certificate\n")
        assertEqual "" [] (wants named True (True, "K") (True, "K"))
        assertEqual "" 1 (length (wants (True, "Hostname mail.example.test does NOT match certificate\n") True (True, "K") (True, "K")))
        assertEqual "" 1 (length (wants named False (True, "K") (True, "K")))
        assertEqual "" 1 (length (wants named True (True, "K") (True, "L")))
        assertEqual "" 1 (length (wants named True (True, "K") (False, "")))
        assertEqual "" ["/etc/tls/mail.pem is not there, or is no certificate"] (wants (False, "") False (False, "") (False, ""))
    ]

-------------------------------------------------------------------------------

graph :: [TestTree]
graph =
    [ testCase "no conflict; Postfix waits for all that could go wrong, an account for no DNS, the signature for its key in DNS" $
        forM_ [server, through] $ \m -> do
            let dag = fold (mailServerOp silent m)
                below = belowOf dag
                nodes = Dag.dagNodes dag
                file f = mkRef "file-contents" (f :: FilePath)
                accounts = mkRef "mail-accounts" stateDir
                answers = mkRef "dns-published" ("app.example.test" :: Text)
                restart = mkRef "systemd-restart-watching" ("system" :: Text, Postfix.unit)
                units = [mkRef "systemd-unit" u | u <- unitNames]
                certificate = mkRef "mail-certificate" m.server_certificate.certificate_chain
                outside = mkRef "direct-mail" m.server_host
                masks = [mkRef "systemd-masked" (n <> ".service" :: Text) | n <- ["dovecot", "rspamd", "policyd-rate-limit"]]
                unconfigured = mkRef "postfix-unconfigured" ("/etc/postfix" :: Text)
                main_ = file Postfix.mainCf
            assertEqual "conflicts" 0 (length (Dag.dagConflicts dag))
            forM_ ([accounts, answers, certificate, main_, mkRef "postfix-listeners" Postfix.masterCf] <> units) $ \r -> assertBool "Postfix waits" (r `Set.member` below restart)
            forM_ [answers, certificate] $ \r -> assertBool "its settings too" (r `Set.member` below main_)
            assertEqual "the way out is asked about when it is ours" (isJust (Map.lookup outside nodes)) (outside `Set.member` below main_)
            assertEqual "" (not (null (addressesOf m))) (isJust (Map.lookup outside nodes))
            assertBool "an account taken away does not wait for DNS" (not (answers `Set.member` below accounts))
            assertBool "a selector signs once DNS has it" (answers `Set.member` below (file (etcDir <> "/signing")))
            forM_ (unconfigured : masks) $ \r -> assertBool "before the packages" (r `Set.member` below accounts)
            -- one path and one service for every owner: each leaves another's alone
            let mine = [restart, accounts, main_, mkRef "postfix-listeners" Postfix.masterCf] <> units <> masks <> [file (etcDir <> "/" <> f) | f <- ["dovecot.conf", "rspamd.conf", "gate.lua", "endings", "senders", "signing", "limits.yaml"]] <> [file ("/etc/systemd/system/" <> Text.unpack u) | u <- unitNames]
            forM_ mine $ \r ->
                assertEqual (show r) (Just True) (any ("leaves the Postfix of anybody else alone" `Text.isInfixOf`) . (.extension.notes) <$> Map.lookup r nodes)
    , testCase "what SreBox.MailStack is made of renders what it did before there was that" $ do
        let script = Recipes.Service "shop" ["/opt/shop", "%h $HOME"] Nothing Nothing (Map.fromList [("A", "b")]) (Just "/etc/shop.env") ["/etc/shop.conf"]
            wiki = Recipes.Container "wiki" "docker.io/library/nginx:1.29" [] [Recipes.Port 8080 80 False] Map.empty (Just "/etc/wiki.env") [] Nothing []
            shown o = FS.hashBytes . Text.encodeUtf8 . Text.unlines $ [tshow (r, n.extension.help, n.extension.notes) | (r, n) <- Map.toList (Dag.dagNodes (fold o))] <> map tshow (Set.toList (Dag.dagEdges (fold o)))
        assertEqual "" ["L9flLed-aapL", "4kdWovNMKjD9", "LKM_5SHtTzMN"] (map shown [mailServerOp silent server, mailServerOp silent through, Recipes.recipes silent (Recipes.Recipes [] [script] [wiki] Nothing)])
    , testCase "an invalid declaration is one node that says why" $ do
        let nodes = Map.elems (Dag.dagNodes (fold (mailServerOp silent server{server_selectors = []})))
        assertEqual "" [["selectors is empty: nothing could sign"]] (map (.extension.notes) nodes)
    , testProperty "neither accounts nor selectors change what Postfix, Dovecot or rspamd are started with" $ forAll genServer $ \m -> forAll genServer $ \o ->
        let o' = o{server_delivery = m.server_delivery, server_dns = m.server_dns}
            settled :: MailServer -> [[Text]]
            settled x = [n.extension.notes | (r, n) <- Map.toList (Dag.dagNodes (fold (mailServerOp silent x))), r `elem` watched]
            watched = map (mkRef "file-contents") ([Postfix.mainCf] <> [etcDir <> "/" <> f | f <- ["dovecot.conf", "rspamd.conf", "gate.lua", "endings"]] <> ["/etc/systemd/system/" <> Text.unpack u | u <- unitNames])
         in settled m === settled o'
    ]

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
