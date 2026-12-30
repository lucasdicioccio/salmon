{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for "SreBox.MailSending", "SreBox.MailSending.Dns",
"Salmon.Builtin.Nodes.Postfix", "Salmon.Builtin.Nodes.DnsAnswers", the shared
record sets of "Salmon.Builtin.Nodes.Gcp.CloudDns" and the records of
"SreBox.MicroDNSZone": texts, refusals, graph shape and properties. Nothing is
run here. The binary, with a stand-in for @gcloud@ and with real mail between
real programs: @Test.MailSendingLabSpec@ in salmon-apps.
-}
module Test.MailSendingSpec (tests, belowOf, digged, fold, rsaDer) where

import Control.Monad (forM_)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (decode, encode)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as C8
import Data.Either (isLeft)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.FilePath ((</>))
import Test.QuickCheck hiding (Failure, Success)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.DnsAnswers
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Gcp.CloudDns as CloudDns
import Salmon.Builtin.Nodes.Gcp.Core (Project (..))
import qualified Salmon.Builtin.Nodes.Postfix as Postfix
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)
import SreBox.MailSending
import SreBox.MailSending.Dns
import SreBox.MicroDNSZone (ZoneSpec (..), problems, renderZone, stillAnswered)

import Test.Harness (withTempDir)

-------------------------------------------------------------------------------

tests :: TestTree
tests =
    testGroup
        "SreBox.MailSending"
        [ testGroup "the texts" texts
        , testGroup "the declaration" declaration
        , testGroup "Postfix's settings" postfix
        , testGroup "asking DNS" asking
        , testGroup "Google's DNS" google
        , testGroup "the microdns zone" zone
        ]

-- | A key of 2048 bits, made for this test and used nowhere.
key2048 :: Text
key2048 = keyOf 2048

keyOf :: Int -> Text
keyOf = Text.decodeUtf8 . Base64.encode . rsaDer

-- | An RSA public key as openssl writes one, with a modulus of that many bits (and no use as a key).
rsaDer :: Int -> ByteString.ByteString
rsaDer bits = der 0x30 (der 0x30 (ByteString.pack [0x06, 9, 0x2a, 0x86, 0x48, 0x86, 0xf7, 0x0d, 1, 1, 1, 5, 0]) <> der 0x03 (ByteString.cons 0 (bareDer bits)))

bareDer :: Int -> ByteString.ByteString
bareDer bits = der 0x30 (der 0x02 modulus <> der 0x02 (ByteString.pack [1, 0, 1]))
  where
    (whole, over) = bits `divMod` 8
    top = if over == 0 then ByteString.pack [0, 0x80] else ByteString.singleton (2 ^ (over - 1))
    modulus = top <> ByteString.replicate (if over == 0 then whole - 1 else whole) 0xa7

der :: Int -> ByteString.ByteString -> ByteString.ByteString
der tag content = ByteString.pack (fromIntegral tag : size (ByteString.length content)) <> content
  where
    size n
        | n < 0x80 = [fromIntegral n]
        | n < 0x100 = [0x81, fromIntegral n]
        | otherwise = [0x82, fromIntegral (n `div` 256), fromIntegral (n `mod` 256)]

dkimText :: Text -> Text
dkimText k = "v=DKIM1; k=rsa; p=" <> k

dns :: MailDns
dns =
    MailDns
        { dns_spf = ["include:spf.provider.test"]
        , dns_dkim = [Dkim "s1" (Just (dkimText key2048)) Nothing, Dkim "s2" Nothing (Just "s2.dkim.provider.test")]
        , dns_dmarc = Dmarc "none" "dmarc@example.test"
        , dns_other_texts = []
        , dns_replaces = []
        , dns_server = Nothing
        , dns_google = Nothing
        }

mail :: MailSending
mail =
    MailSending
        { mail_domain = "app.example.test"
        , mail_provider = Provider "smtp.provider.test" 587 Nothing
        , mail_login_file = "/etc/salmon/mail-login"
        , mail_replies = "ops@example.test"
        , mail_per_hour = 100
        , mail_sendmail_users = ["root"]
        , mail_dns = dns
        }

fold :: Op -> Dag.Dag Extension
fold = Dag.foldDag Dag.sameRepresentative . evalDeps

-------------------------------------------------------------------------------

texts :: [TestTree]
texts =
    [ testCase "SPF, DKIM as given, DMARC that only reports; no pct" $
        assertEqual
            ""
            [ DnsRecord "app.example.test" TXT "v=spf1 include:spf.provider.test ~all"
            , DnsRecord "s1._domainkey.app.example.test" TXT (dkimText key2048)
            , DnsRecord "s2._domainkey.app.example.test" CNAME "s2.dkim.provider.test"
            , DnsRecord "_dmarc.app.example.test" TXT "v=DMARC1; p=none; rua=mailto:dmarc@example.test"
            ]
            (mailRecords "app.example.test" dns)
    , testCase "to paste: a zone file's lines, the long key in pieces, what no program can settle first" $ do
        let out = Text.lines (forPasting "app.example.test" dns)
        assertEqual "" 1 (length (filter (";" `Text.isPrefixOf`) out))
        assertBool "" ("app.example.test. 300 IN TXT \"v=spf1 include:spf.provider.test ~all\"" `elem` out)
        assertBool "" ("s2._domainkey.app.example.test. 300 IN CNAME s2.dkim.provider.test." `elem` out)
        assertEqual "pieces" [2] [Text.count "\"" l `div` 2 | l <- out, "s1._domainkey" `Text.isPrefixOf` l]
    , testCase "SPF words" $ do
        forM_ ["include:_spf.provider.test", "a", "mx", "a:out.example.test", "ip4:192.0.2.1", "ip4:192.0.2.0/24", "ip6:2001:db8::1", "ip6:2001:db8::/32"] $ \t -> assertBool (Text.unpack t) (spfTermOk t)
        forM_ ["all", "+all", "?all", "include:", "include:x", "ptr", "redirect=a.test", "ip4:", "ip4:192.0.2.256", "ip4:0.0.0.0/0", "ip6:::/0", "ip4: 192.0.2.1", "a:b.test c", "exists:%{i}.x.test", "-include:a.test"] $ \t -> assertBool (Text.unpack t) (not (spfTermOk t))
    , testCase "SPF's lookups: ten pass, eleven are refused" $ do
        let of_ n = dns{dns_spf = ["include:s" <> Text.pack (show i) <> ".test" | i <- [1 .. n :: Int]]}
        assertEqual "" 10 (spfLookups (spfText (of_ 10).dns_spf))
        assertEqual "addresses are free" 0 (spfLookups (spfText ["ip4:192.0.2.1", "ip6:2001:db8::1"]))
        assertEqual "" [] (dnsProblems "app.example.test" (of_ 10))
        assertEqual "" 1 (length (dnsProblems "app.example.test" (of_ 11)))
    , testCase "DKIM texts: what is refused, and the short key that is only warned about" $ do
        assertEqual "" (Right (Rsa 2048)) (dkimKey (dkimText key2048))
        assertEqual "bare key" (Right (Rsa 2048)) (dkimKey (dkimText (Text.decodeUtf8 (Base64.encode (bareDer 2048)))))
        assertEqual "no k, spaces in the key" (Right (Rsa 1024)) (dkimKey ("v=DKIM1; p=" <> Text.unwords (Text.chunksOf 60 (keyOf 1024)) <> ";"))
        assertEqual "" (Right Ed25519) (dkimKey ("v=DKIM1; k=ed25519; p=" <> Text.decodeUtf8 (Base64.encode (ByteString.replicate 32 7))))
        forM_
            [ "p=" <> key2048
            , "k=rsa; v=DKIM1; p=" <> key2048
            , "v=DKIM1; k=rsa"
            , "v=DKIM1; p="
            , "v=DKIM1; p=not*base64"
            , "\"v=DKIM1; p=" <> key2048 <> "\""
            , "v=DKIM1; k=dsa; p=" <> key2048
            , "v=DKIM1; p=" <> keyOf 512
            , "v=DKIM1; p=" <> key2048 <> "; p=" <> key2048
            , "v=DKIM1; k=ed25519; p=" <> key2048
            ]
            $ \t -> assertBool (Text.unpack (Text.take 60 t)) (isLeft (dkimKey t))
        let short = dns{dns_dkim = [Dkim "s1" (Just (dkimText (keyOf 1024))) Nothing]}
        assertEqual "" [] (dnsProblems "app.example.test" short)
        assertEqual "" 1 (length [w | w <- dnsWarnings "app.example.test" short, "1024 bits" `Text.isInfixOf` w])
    , testCase "DMARC reports to another domain: that domain has to agree, which is said" $
        assertEqual "" [True, False] [any ("_report._dmarc.else.test" `Text.isInfixOf`) (dnsWarnings "app.example.test" dns{dns_dmarc = Dmarc "none" a}) | a <- ["x@else.test", "x@example.test"]]
    , testProperty "an RSA key of any size is measured; one cut short is none" $
        forAll (chooseInt (1024, 4096)) $ \bits -> forAll (chooseInt (1, 40)) $ \cut ->
            dkimKey (dkimText (keyOf bits)) === Right (Rsa bits) .&&. rsaBits (ByteString.dropEnd cut (rsaDer bits)) === Nothing
    , testProperty "every valid declaration: one SPF text, no pct, each record writable, each lookup counted" $
        forAll genDns $ \d ->
            let rs = mailRecords "app.example.test" d
             in counterexample (show (dnsProblems "app.example.test" d)) $
                    null (dnsProblems "app.example.test" d)
                        && length [() | r <- rs, version r.record_value == Just "v=spf1"] == 1
                        && not (any (("pct" `Text.isInfixOf`) . (.record_value)) [r | r <- rs, "_dmarc." `Text.isPrefixOf` r.record_name])
                        && all (null . recordProblems) rs
    ]

declaration :: [TestTree]
declaration =
    [ testCase "the example is fine; what is left out has a default; an unknown word is refused" $ do
        assertEqual "" [] (mailProblems mail)
        let small = "{\"domain\":\"app.example.test\",\"provider\":{\"host\":\"smtp.provider.test\"},\"login_file\":\"/etc/salmon/mail-login\",\"replies\":\"ops@example.test\",\"dns\":{\"spf\":[\"include:spf.provider.test\"],\"dkim\":[{\"selector\":\"s2\",\"cname\":\"s2.dkim.provider.test\"}],\"dmarc\":{\"reports\":\"dmarc@example.test\"}}"
        assertEqual "" (Just mail{mail_dns = dns{dns_dkim = drop 1 dns.dns_dkim}}) (decode (small <> "}"))
        assertEqual "" (Nothing :: Maybe MailSending) (decode (small <> ",\"receive\":true}"))
    , testCase "refusals, one each" $
        forM_
            [ mail{mail_domain = "App.example.test"}
            , mail{mail_domain = "app.example.test\nrelayhost = x.test"}
            , mail{mail_provider = mail.mail_provider{provider_host = "192.0.2.1"}}
            , mail{mail_provider = mail.mail_provider{provider_host = "a.test]:25 [b.test"}}
            , mail{mail_provider = mail.mail_provider{provider_port = 25}}
            , mail{mail_provider = mail.mail_provider{provider_ca_file = Just "ca.pem"}}
            , mail{mail_login_file = "login"}
            , mail{mail_login_file = loginPath}
            , mail{mail_replies = "Ops <ops@example.test>"}
            , mail{mail_replies = "root@app.example.test"}
            , mail{mail_per_hour = 0}
            , mail{mail_sendmail_users = ["static:all"]}
            , mail{mail_dns = dns{dns_spf = []}}
            , mail{mail_dns = dns{dns_dkim = []}}
            , mail{mail_dns = dns{dns_dkim = [Dkim "s1" Nothing Nothing]}}
            , mail{mail_dns = dns{dns_dkim = [Dkim "s1" (Just (dkimText (Text.drop 9 key2048))) Nothing]}}
            , mail{mail_dns = dns{dns_dkim = [Dkim "s1" Nothing (Just "a.test"), Dkim "S1" Nothing (Just "b.test")]}}
            , mail{mail_dns = dns{dns_dmarc = Dmarc "strict" "dmarc@example.test"}}
            , mail{mail_dns = dns{dns_dmarc = Dmarc "none" "a@b.test,mailto:c@d.test"}}
            , mail{mail_dns = dns{dns_other_texts = ["v=spf1 -all"]}}
            , mail{mail_dns = dns{dns_server = Just "+short"}}
            , mail{mail_dns = dns{dns_google = Just (GoogleZone "p" "z" "other.test")}}
            ]
            $ \m -> do
                assertBool (show m) (not (null (mailProblems m)))
                assertEqual "one node, which says why" [mkRef "mail-sending" m.mail_domain] (Map.keys (Dag.dagNodes (fold (sendingOp silent m))))
    , testProperty "JSON round trip" $ forAll genMail $ \m -> null (mailProblems m) .&&. decode (encode m) === Just m
    , testCase "the graph: no conflict, and every file waits for DNS, DNS for the package, Postfix for every file" $ do
        let dag = fold (sendingOp silent mail)
            below = belowOf dag
            files = [mkRef "file-contents" Postfix.mainCf, mkRef "file-contents" headersPath, mkRef "postfix-login" loginPath]
            answers = mkRef "dns-published" ("app.example.test" :: Text)
            restart = mkRef "systemd-restart-watching" ("system" :: Text, Postfix.unit)
            unconfigured = mkRef "postfix-unconfigured" ("/etc/postfix" :: Text)
        assertEqual "conflicts" 0 (length (Dag.dagConflicts dag))
        forM_ files $ \f -> do
            assertBool "Postfix waits for the file" (f `Set.member` below restart)
            assertBool "the file waits for DNS" (answers `Set.member` below f)
        forM_ (restart : files) $ \r ->
            assertEqual "another's Postfix is left alone, by run down too" (Just True) (any ("leaves the Postfix of anybody else alone" `Text.isInfixOf`) . (.extension.notes) <$> Map.lookup r (Dag.dagNodes dag))
        assertBool "the package waits for the refusal" (unconfigured `Set.member` below answers)
    ]

belowOf :: Dag.Dag Extension -> Ref -> Set.Set Ref
belowOf dag = go Set.empty . direct
  where
    direct r = [a | (a, b) <- Set.toList (Dag.dagEdges dag), b == r]
    go seen [] = seen
    go seen (r : rs)
        | r `Set.member` seen = go seen rs
        | otherwise = go (Set.insert r seen) (direct r <> rs)

-------------------------------------------------------------------------------

postfix :: [TestTree]
postfix =
    [ testCase "main.cf, whole" $
        assertEqual
            ""
            [ "# Written by salmon for: sending mail as app.example.test"
            , "# Edits are overwritten, and salmon's run down removes this file."
            , "compatibility_level = 3.6"
            , "myhostname = app.example.test"
            , "myorigin = app.example.test"
            , "inet_interfaces = 127.0.0.1"
            , "mynetworks = 127.0.0.1/32"
            , "smtpd_relay_restrictions = permit_mynetworks, reject"
            , "authorized_submit_users = root"
            , "smtpd_client_event_limit_exceptions ="
            , "smtpd_client_message_rate_limit = 100"
            , "smtpd_client_recipient_rate_limit = 100"
            , "anvil_rate_time_unit = 3600s"
            , "mydestination ="
            , "alias_maps ="
            , "alias_database ="
            , "local_transport = error:5.1.1 this machine receives no mail"
            , "virtual_alias_maps = inline:{ { bounces@app.example.test = ops@example.test }, { root@app.example.test = ops@example.test }, { postmaster@app.example.test = ops@example.test } }"
            , "sender_canonical_classes = envelope_sender"
            , "sender_canonical_maps = regexp:{ { /@/ bounces@app.example.test } }"
            , "header_checks = regexp:/etc/postfix/salmon-headers"
            , "mime_header_checks ="
            , "nested_header_checks ="
            , "relayhost = [smtp.provider.test]:587"
            , "smtp_tls_security_level = secure"
            , "smtp_tls_secure_cert_match = nexthop"
            , "smtp_tls_mandatory_protocols = >=TLSv1.2"
            , "smtp_tls_CAfile = /etc/ssl/certs/ca-certificates.crt"
            , "smtp_tls_wrappermode = no"
            , "smtp_sasl_auth_enable = yes"
            , "smtp_sasl_password_maps = texthash:/etc/postfix/salmon-login"
            , "smtp_sasl_security_options = noanonymous"
            ]
            (Text.lines (Postfix.renderSettings (settingsOf mail)))
    , testProperty "any declaration: each setting once, on its line, and never less than these" $
        forAll genMail $ \m ->
            let ps = (settingsOf m).settings_parameters
             in length (nub (map fst ps)) === length ps
                    .&&. length (Text.lines (Postfix.renderSettings (settingsOf m))) === length ps + 2
                    .&&. [lookup k ps | k <- ["inet_interfaces", "mynetworks", "smtp_tls_security_level", "smtp_tls_secure_cert_match", "smtpd_client_event_limit_exceptions", "mydestination"]]
                        === map Just ["127.0.0.1", "127.0.0.1/32", "secure", "nexthop", "", ""]
    , testCase "port 465 is TLS from the first byte" $
        assertEqual "" (Just "yes") (lookup "smtp_tls_wrappermode" (settingsOf mail{mail_provider = mail.mail_provider{provider_port = 465}}).settings_parameters)
    , testCase "whose Postfix: free, ours, another declaration's, somebody's, another server's" $ do
        let ours = Postfix.renderSettings (settingsOf mail)
            theirs = Postfix.renderSettings (settingsOf mail{mail_domain = "other.example.test"})
            is = Postfix.reservation "sending mail as app.example.test"
        assertEqual "" (Right Postfix.Vacant) (is False False Nothing)
        assertEqual "after a run down" (Right Postfix.Ours) (is True True Nothing)
        assertEqual "" (Right Postfix.Ours) (is True True (Just ours))
        assertBool "" (either ("sending mail as other.example.test" `Text.isInfixOf`) (const False) (is True True (Just theirs)))
        assertBool "" (isLeft (is True True (Just "myhostname = x\n")))
        assertBool "" (isLeft (is True True (Just "")))
        assertBool "exim, or a relay-only program" (isLeft (is False True Nothing))
    , testCase "the login's file: what is taken, and what is refused" $ do
        assertEqual "" (Right "key:pa ss:w#rd") (Postfix.loginLine "key:pa ss:w#rd\n")
        assertEqual "" (Right "key:x") (Postfix.loginLine "key:x\r\n")
        forM_ ["", "\n", "key", "key:", ":x", "key:x ", " key:x", "key:x\nkey:y\n", "key:x\n\n", "key:\tx", "key:x\0"] $ \l -> assertBool (show l) (isLeft (Postfix.loginLine l))
    , testProperty "a refused login is not in the refusal" $
        forAll (C8.pack <$> listOf1 (elements (['A' .. 'F'] <> "0123456789\n\t"))) $ \l ->
            case Postfix.loginLine l of
                Left why -> property (not (any (\w -> Text.length w > 2 && w `Text.isInfixOf` why) (Text.words (Text.decodeUtf8 l))))
                Right _ -> property (C8.elem ':' l)
    , testProperty "an accepted login is one line of the table, unchanged" $
        forAll (C8.pack <$> listOf (elements (['!' .. '~'] <> " \n"))) $ \l ->
            either (const (property ())) (\x -> x === maybe l id (ByteString.stripSuffix "\n" l) .&&. not (C8.elem '\n' x)) (Postfix.loginLine l)
    , testCase "the table's node says where the login is, and not a word of it or a digest" $
        withTempDir $ \dir -> do
            let source = dir </> "login"
                node secret = do
                    writeFile source ("user:" <> secret <> "\n")
                    let shown = [(a.extension.help, a.extension.notes, show a.extension.ref) | a <- Map.elems (Dag.dagNodes (fold (Postfix.loginTable "[a.test]:587" source (dir </> "table"))))]
                    length (show shown) `seq` pure shown
            one <- node "Correct-Horse-1"
            two <- node "Battery-Staple-2"
            assertEqual "the same for two passwords" one two
    , testProperty "why the table is not right yet: neither the login nor a digest of it is said" $
        forAll (vectorOf 12 (elements (['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9']))) $ \secret ->
            forAll (elements [Nothing, Just "[a.test]:587 user:an-old-one\n", Just ""]) $ \before -> ioProperty $
                withTempDir $ \dir -> do
                    let source = dir </> "login"
                        table = dir </> "table"
                        login = "user:" <> C8.pack secret
                        line = "[a.test]:587 " <> login <> "\n"
                    ByteString.writeFile source (login <> "\n")
                    mapM_ (ByteString.writeFile table) (before :: Maybe ByteString.ByteString)
                    found <- mapM (.extension.check) (Map.elems (Dag.dagNodes (fold (Postfix.loginTable "[a.test]:587" source table))))
                    let said = Text.pack (show found)
                        digests x = Base16.encode (SHA256.hash x) : Base64.encode x : maybe [] (pure . Text.encodeUtf8) (FS.contentFingerprint x)
                        hidden = C8.pack secret : concatMap digests [C8.pack secret, login, login <> "\n", line]
                    pure $
                        counterexample (Text.unpack said) $
                            any isFailure found .&&. filter (`Text.isInfixOf` said) (map (Text.take 12 . Text.decodeUtf8) hidden) === []
    ]
  where
    isFailure c = case c of Failure _ -> True; _ -> False

-------------------------------------------------------------------------------

-- | What dig prints for these records.
digged :: Text -> [Text] -> DigAnswer
digged status records = parseDig (Text.unlines ([";; Got answer:", ";; ->>HEADER<<- opcode: QUERY, status: " <> status <> ", id: 1", ";; flags: qr aa rd; QUERY: 1", "", ";; ANSWER SECTION:"] <> records))

txtLine :: DnsRecord -> Text
txtLine r = r.record_name <> ".\t\t300\tIN\tTXT\t" <> CloudDns.txtRdata r.record_value

asking :: [TestTree]
asking =
    [ testCase "there, missing, another in its place, two of them, nobody to ask" $ do
        let spf = DnsRecord "app.example.test" TXT "v=spf1 include:spf.provider.test ~all"
            other = spf{record_value = "v=spf1 include:spf.else.test -all"}
            proof = spf{record_value = "some-verification=abc"}
            is = judge spf . digged "NOERROR" . map txtLine
        assertEqual "" Present (is [proof, spf])
        assertEqual "" Missing (is [proof])
        assertEqual "" Missing (judge spf (digged "NXDOMAIN" []))
        assertEqual "" (Differs [other.record_value]) (is [other])
        assertEqual "" (Differs [spf.record_value, other.record_value]) (is [spf, other])
        assertEqual "" (NoAnswer "the server says SERVFAIL") (judge spf (digged "SERVFAIL" []))
        assertEqual "" (NoAnswer "no server answered") (judge spf (parseDig ";; no servers could be reached\n"))
        assertBool "the record is named" ("TXT app.example.test is missing" `Text.isPrefixOf` describeFinding spf Missing)
    , testCase "a CNAME leads where it should; microdns prints it twice" $ do
        let k = DnsRecord "s2._domainkey.app.example.test" CNAME "s2.dkim.provider.test"
            line t = "s2._domainkey.app.example.test. 300 IN CNAME " <> t
        assertEqual "" Present (judge k (digged "NOERROR" [line "S2.dkim.provider.test.", line "s2.dkim.provider.test."]))
        assertEqual "" (Differs ["x.test"]) (judge k (digged "NOERROR" [line "x.test."]))
        assertEqual "" Missing (judge k (digged "NOERROR" []))
    , testCase "dig's words: the server, the kind, the name, and nothing a name could turn into an option" $
        assertEqual "" ["+noall", "+comments", "+answer", "+time=3", "+tries=2", "@192.0.2.53", "-t", "TXT", "-q", "_dmarc.app.example.test."] (digArguments (Just "192.0.2.53") (DnsRecord "_dmarc.App.example.test" TXT "x"))
    , testProperty "a text is found again in what dig prints, whatever its length, spaces and quotes" $
        forAll genText $ \t -> let r = DnsRecord "a.example.test" TXT t in judge r (digged "NOERROR" [txtLine r]) === Present
    , testProperty "a text of the same kind beside it is never passed over" $
        forAll genText $ \t ->
            let r = DnsRecord "a.example.test" TXT "v=spf1 a ~all"
             in judge r (digged "NOERROR" [txtLine r, txtLine r{record_value = "v=spf1 " <> t}]) =/= Present
    ]

-------------------------------------------------------------------------------

zoneAt :: CloudDns.ManagedZone
zoneAt = CloudDns.ManagedZone "zone" (Project "project") "example.test" ""

google :: [TestTree]
google =
    [ testCase "an existing plain recordSet declares what it did" $ do
        let rs = CloudDns.RecordSet zoneAt "app.example.test" CloudDns.TXT 300 ["b", "a"]
        assertEqual "" [["ttl 300", "a b"]] [a.extension.notes | a <- Map.elems (Dag.dagNodes (fold (CloudDns.recordSet silent ignoreTrack rs)))]
    , testProperty "whatever is there: refused, or all of it kept but what may go, with ours, and one SPF text at most" $
        forAll genLive $ \(ours, shared, live) ->
            let rs = CloudDns.RecordSet zoneAt "app.example.test" CloudDns.TXT 300 ours
                declared = ours <> shared.sharedOthers <> shared.sharedReplaces
             in case CloudDns.sharedData rs shared (map CloudDns.txtRdata live) of
                    Left why -> counterexample (Text.unpack why) (any (`notElem` declared) live)
                    Right written ->
                        counterexample (show written) $
                            all (`elem` written) [t | t <- live, t `notElem` shared.sharedReplaces || t `elem` (ours <> shared.sharedOthers)]
                                && all (`elem` written) ours
                                && length (nub written) == length written
                                && length [() | t <- written, version t == Just "v=spf1"] <= 1
    , testProperty "down leaves all that is not ours, byte for byte" $
        forAll genLive $ \(ours, _, live) ->
            let rs = CloudDns.RecordSet zoneAt "app.example.test" CloudDns.TXT 300 ours
             in map CloudDns.txtContent (CloudDns.leftOnDown rs (map CloudDns.txtRdata live)) === filter (`notElem` ours) live
    , testProperty "a text that is not plain ASCII is refused, even if what is read of it is declared" $
        forAll (chooseInt (128, 255)) $ \b ->
            let shown = Text.pack (show b)
                rs = CloudDns.RecordSet zoneAt "app.example.test" CloudDns.TXT 300 ["v=spf1 a ~all"]
             in isLeft (CloudDns.sharedData rs (CloudDns.Shared ["caf" <> shown] []) ["\"caf\\" <> shown <> "\""])
    ]

-------------------------------------------------------------------------------

zoneSpec :: ZoneSpec
zoneSpec = ZoneSpec "lab.example.test" "ns-lab.example.test" "192.0.2.10" "/bin/microdns" 65432 "/var/lib/salmon-microdns" False Nothing Nothing

zone :: [TestTree]
zone =
    [ testCase "without records, the zone and its JSON are what they were; with them, the addresses the wildcard gave stay" $ do
        let before = "SOA lab.example.test. ns-lab.example.test. hostmaster.lab.example.test.\nNS lab.example.test. ns-lab.example.test.\nA lab.example.test. 192.0.2.10\nA *.lab.example.test. 192.0.2.10\n"
        assertEqual "" before (renderZone zoneSpec)
        assertEqual "" before (renderZone zoneSpec{zone_records = Just []})
        assertBool "" (not ("zone_records" `C8.isInfixOf` ByteString.toStrict (encode zoneSpec)))
        let more = zoneSpec{zone_records = Just [DnsRecord "app.lab.example.test" TXT "a \"b\" \\ c;  d", DnsRecord "_dmarc.app.lab.example.test." TXT "v=DMARC1; p=none", DnsRecord "s2._domainkey.app.lab.example.test" CNAME "S2.dkim.provider.test."]}
        assertEqual "" [] (problems more)
        assertEqual
            ""
            ( before
                <> "A app.lab.example.test. 192.0.2.10\nA *.app.lab.example.test. 192.0.2.10\n"
                <> "TXT app.lab.example.test. \"a \\\"b\\\" \\\\ c;  d\"\nTXT _dmarc.app.lab.example.test. \"v=DMARC1; p=none\"\nCNAME s2._domainkey.app.lab.example.test. s2.dkim.provider.test.\n"
            )
            (renderZone more)
        assertEqual "" (Just more) (decode (encode more))
    , testCase "refusals" $
        forM_
            [ [DnsRecord "app.example.test" TXT "x"]
            , [DnsRecord "notlab.example.test" TXT "x"]
            , [DnsRecord "lab.example.test" CNAME "a.test"]
            , [DnsRecord "a.lab.example.test" TXT "x\nA b.lab.example.test. 192.0.2.1"]
            , [DnsRecord "a.lab.example.test\nA b" TXT "x"]
            , [DnsRecord "a.lab.example.test" TXT "caf\233"]
            , [DnsRecord "a.lab.example.test" CNAME "a.test", DnsRecord "A.lab.example.test" TXT "x"]
            , [DnsRecord "a.lab.example.test" TXT "x", DnsRecord "a.lab.example.test" TXT "x"]
            , [DnsRecord "a.lab.example.test" TXT "v=spf1 a ~all", DnsRecord "a.lab.example.test" TXT "v=spf1 mx ~all"]
            ]
            $ \rs -> assertBool (show rs) (not (null (problems zoneSpec{zone_records = Just rs})))
    , testCase "a name that is a CNAME gets no address, though a record under it would want one" $
        assertEqual "" ["*.x.lab.example.test"] (stillAnswered zoneSpec{zone_records = Just [DnsRecord "x.lab.example.test" CNAME "a.test", DnsRecord "_dmarc.x.lab.example.test" TXT "y"]})
    , testProperty "every record is in the zone file and reads back the same; nothing else is there but addresses" $
        forAll genRecords $ \rs ->
            let z = zoneSpec{zone_records = Just rs}
             in null (problems z) .&&. [r | Just r <- map readBack (Text.lines (renderZone z))] === rs
    , testProperty "every host name keeps the answer the wildcard gave it" $
        forAll genRecords $ \rs -> forAll (elements hosts) $ \h ->
            let z = zoneSpec{zone_records = Just rs}
                aliases = [r.record_name | r <- rs, r.record_kind == CNAME]
             in h `notElem` aliases ==> addressed (renderZone z) h === addressed (renderZone zoneSpec) h
    ]
  where
    hosts = ["lab.example.test", "a.lab.example.test", "b.lab.example.test", "b.a.lab.example.test", "c.b.a.lab.example.test", "x.y.lab.example.test"]

-- | A TXT or CNAME line of microdns's zone file, as its parser reads one.
readBack :: Text -> Maybe DnsRecord
readBack l = case Text.breakOn " " l of
    ("TXT", rest) | (n, v) <- Text.breakOn " " (Text.drop 1 rest), Just t <- unquoted (Text.unpack (Text.drop 1 v)) -> Just (DnsRecord (Text.dropEnd 1 n) TXT (Text.pack t))
    ("CNAME", rest) | [n, v] <- Text.words rest -> Just (DnsRecord (Text.dropEnd 1 n) CNAME (Text.dropEnd 1 v))
    _ -> Nothing
  where
    unquoted ('"' : s) = inside s
    unquoted _ = Nothing
    inside "\"" = Just ""
    inside ('\\' : c : s) | c `elem` ("\\\"" :: String) = (c :) <$> inside s
    inside (c : s) | c `notElem` ("\\\"" :: String) = (c :) <$> inside s
    inside _ = Nothing

-- | Whether a zone file gives a name an address, by RFC 4592 (as microdns does it).
addressed :: Text -> Text -> Bool
addressed file name
    | exists name = ("A", name) `elem` owned
    | otherwise = case filter exists (above name) of
        closest : _ -> ("A", "*." <> closest) `elem` owned
        [] -> False
  where
    owned = [(kind, Text.dropEnd 1 n) | l <- Text.lines file, kind : n : _ <- [Text.words l]]
    exists n = any (\(_, o) -> o == n || ("." <> n) `Text.isSuffixOf` o) owned
    above n = [Text.intercalate "." ls | i <- [1 .. length (Text.splitOn "." n) - 1], let ls = drop i (Text.splitOn "." n)]

-------------------------------------------------------------------------------

-- | Printable ASCII, up to twice a DNS string's length and more.
genText :: Gen Text
genText = do
    n <- frequency [(3, chooseInt (1, 40)), (1, chooseInt (250, 900))]
    Text.pack <$> vectorOf n (frequency [(6, choose (' ', '~')), (1, elements "\"\\; ,|")])

genDns :: Gen MailDns
genDns = do
    spf <- nub <$> (resize 6 . listOf1) (elements ["include:spf.provider.test", "include:_x.else.test", "a", "mx", "a:out.example.test", "ip4:192.0.2.0/24", "ip6:2001:db8::1"])
    selectors <- (nub <$> resize 4 (listOf1 (elements ["s1", "s2", "2026-12", "k1"])))
    keys <- mapM (\s -> elements [Dkim s (Just (dkimText (keyOf 1536))) Nothing, Dkim s Nothing (Just (s <> ".dkim.provider.test"))]) selectors
    policy <- elements ["none", "quarantine", "reject"]
    others <- nub <$> resize 3 (listOf (elements ["verification=1", "ms=2, \"x\"", "keybase; y"]))
    server <- elements [Nothing, Just "192.0.2.53", Just "ns1.example.test", Just "2001:db8::53"]
    zoned <- elements [Nothing, Just (GoogleZone "p" "z" "example.test.")]
    pure (MailDns spf keys (Dmarc policy "dmarc@example.test") others ["v=spf1 -all"] server zoned)

genMail :: Gen MailSending
genMail = do
    d <- genDns
    port <- elements [587, 465, 2525]
    ca <- elements [Nothing, Just "/etc/ssl/private-ca.pem"]
    limit <- chooseInt (1, 100000)
    users <- sublistOf ["root", "backup", "www-data"]
    pure mail{mail_provider = Provider "smtp.provider.test" port ca, mail_per_hour = limit, mail_sendmail_users = users, mail_dns = d}

-- | Ours, what else is declared, and what is there; at most one SPF text is declared to be there after.
genLive :: Gen ([Text], CloudDns.Shared, [Text])
genLive = do
    let spfs = ["v=spf1 a ~all", "v=spf1 mx ~all", "v=spf1 -all"]
    mine <- elements spfs
    strangers <- resize 4 (listOf (oneof [elements ["proof=1", "proof=2", "x; y"], genText `suchThat` ((/= Just "v=spf1") . version)]))
    others <- nub <$> sublistOf strangers
    replaces <- sublistOf (filter (/= mine) spfs <> filter (`notElem` others) strangers)
    live <- sublistOf (nub (spfs <> strangers))
    pure ([mine], CloudDns.Shared others replaces, live)

genRecords :: Gen [DnsRecord]
genRecords = do
    names <- sublistOf ["lab.example.test", "a.lab.example.test", "b.a.lab.example.test", "_dmarc.a.lab.example.test", "s1._domainkey.a.lab.example.test", "_dmarc.x.y.lab.example.test"]
    concat <$> mapM at names
  where
    at n = frequency ([(4, (\t -> [DnsRecord n TXT t]) <$> genText), (2, (\t -> [DnsRecord n TXT ("a" <> t), DnsRecord n TXT ("b" <> t)]) <$> genText)] <> [(2, pure [DnsRecord n CNAME "x.provider.test"]) | n /= "lab.example.test"])

