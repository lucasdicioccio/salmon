{- | "MailServer" run as a program (Layer 2, rootless podman): the real Postfix,
Dovecot, rspamd and policyd-rate-limit from Debian, set up by
@salmon-mail-server@, and a real microdns with the records.

The other side is @test\/mail\/lab.py@: a receiver that judges SPF, DKIM and
DMARC, a stand-in for a mail company, and a resolver with what microdns has no
record for (reverse names, MX). They are containers on networks with no way
out, and every name is under @.test@: no mail can leave, and nothing here was
tried with a real receiver. Skipped loudly as "Test.MailSendingLabSpec" is.

The cases share the containers, one after the other; each first applies the
declaration it needs.
-}
module Test.MailServerLabSpec (
    tests,

    -- * The containers, for "Test.MailStackLabSpec"
    Net (..),
    startNet,
    stopNet,
    names,
    usualNames,
    reversed,
    usual,
    publishOnly,
    arrives,
    passes,
    messageOf,
    with,
    tries,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, onException, try)
import Control.Monad (forM, forM_, unless, void, zipWithM_)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy.Char8 as LChar8
import Data.IORef
import Data.List (isInfixOf, isPrefixOf, nub, sort)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (hPutStrLn, stderr)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, inOrderTestGroup, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Builtin.Nodes.DnsAnswers (DnsRecord (..), RecordKind (..))
import SreBox.MailSending (Provider (..))
import SreBox.MailSending.Dns
import SreBox.MailServer

import Test.MailSendingLabSpec (Lab (..), about, awaiting, buildImage, digestsOf, events, field, finallyDo, image, podman, podmanWith, put, sh, shTry, trim)

tests :: TestTree
tests =
    testGroup
        "salmon-mail-server"
        [ withResource (startNet "salmon-mailsrv-") stopNet $ \get ->
            inOrderTestGroup "a mail server, in containers with no way out (Layer 2)" [testCase name (get >>= either skipped (told act)) | (name, act) <- cases]
        ]
  where
    skipped why = hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
    told :: (Net -> IO ()) -> Net -> IO ()
    told act net =
        act net `onException` do
            forM_ [("server", "journalctl --no-pager -o cat | grep -v 'systemd\\|dbus' | tail -n 60 | cut -c1-300; mailq || true"), ("receiver", "tail -n 20 /lab/err; tail -n 3 /lab/log.jsonl | cut -c1-1500"), ("provider", "tail -n 20 /lab/err; tail -n 5 /lab/log.jsonl | cut -c1-500")] $ \(on, script) -> do
                (_, out) <- shTry net.lab on script
                hPutStrLn stderr ("salmon-mail-server lab, " <> on <> ":\n" <> out)

-------------------------------------------------------------------------------

{- | dns: microdns, zone lab.test. resolver: whom everybody asks. server: the
mail server, for app.lab.test, on both networks. fresh: a machine nothing was
done to yet. client: where the programs are. receiver and provider: the other
side. stranger: on the other network, from which only the server is reached.
-}
data Net = Net
    { lab :: Lab
    , netServer :: Text
    , netServerThere :: Text
    -- ^ as the stranger reaches it
    , netFresh :: Text
    , netReceiver :: Text
    }

containers :: [String]
containers = ["dns", "resolver", "server", "fresh", "client", "provider", "receiver", "stranger"]

-- | With the beginning of the containers' names.
startNet :: String -> IO (Either String Net)
startNet prefix = do
    given <- lookupEnv "SALMON_TEST_MICRODNS_BIN"
    microdns <- maybe (findExecutable "microdns") (pure . Just) given
    found <- (<> [("microdns", microdns)]) <$> mapM (\b -> (,) b <$> findExecutable b) ["podman", "salmon-mail-server", "salmon-microdns-zone"]
    case [b | (b, Nothing) <- found] of
        b : _ -> pure (Left ("`" <> b <> "` not found on PATH" <> (if b == "microdns" then ", nor named by SALMON_TEST_MICRODNS_BIN" else "")))
        [] ->
            buildImage >>= \built -> case built of
                Left why -> pure (Left why)
                Right () -> do
                    pid <- getProcessID
                    let name = prefix <> show pid
                        binaries = concat [["-v", path <> ":/opt/" <> b <> ":ro"] | (b, Just path) <- drop 1 found]
                    (runs, _, why) <- readProcessWithExitCode "podman" (["run", "--rm", "--network", "none"] <> binaries <> [image, "sh", "-ec", "/opt/salmon-mail-server config --help; /opt/salmon-microdns-zone config --help; ! ldd /opt/microdns | grep 'not found' >&2"]) ""
                    if runs /= ExitSuccess
                        then pure (Left ("the binaries do not run in a Debian 13 container (" <> takeWhile (/= '\n') why <> ")"))
                        else do
                            made <- try (makeNet name binaries)
                            case made of
                                Right net -> pure (Right net)
                                Left (e :: SomeException) -> removeAll name >> assertFailure (show e)

makeNet :: String -> [String] -> IO Net
makeNet name binaries = do
    forM_ [name, name <> "-there"] $ \n -> podman ["network", "create", "--internal", "--dns", "127.0.0.9", n]
    let start on networks more command = void (podman (["run", "-d", "--name", name <> "-" <> on] <> concat [["--network", n] | n <- networks] <> more <> [image] <> command))
        machine on networks = start on networks (["--cap-add", "SYS_ADMIN", "--security-opt", "unmask=ALL"] <> binaries) []
        addressOn network on = Text.pack . trim <$> podman ["inspect", "-f", "{{(index .NetworkSettings.Networks \"" <> network <> "\").IPAddress}}", name <> "-" <> on]
        address = addressOn name
    machine "dns" [name]
    machine "server" [name, name <> "-there"]
    machine "fresh" [name]
    forM_ ["resolver", "client", "provider", "receiver"] $ \on -> start on [name] [] ["sleep", "infinity"]
    start "stranger" [name <> "-there"] [] ["sleep", "infinity"]
    [dns, resolver, provider, server, fresh, receiver] <- mapM address ["dns", "resolver", "provider", "server", "fresh", "receiver"]
    there <- addressOn (name <> "-there") "server"
    said <- newIORef []
    counter <- newIORef 0
    let l = Lab name dns provider [] said counter
        net = Net l server there fresh receiver
    names net (usualNames net)
    forM_ (filter (/= "stranger") containers) $ \on -> sh l on ("mkdir -p /lab /etc/lab; echo 'nameserver " <> Text.unpack (if on == "resolver" then dns else resolver) <> "' >/etc/resolv.conf")
    void . sh l "provider" $
        unlines
            [ "mkdir -p /lab/certs; cd /lab/certs"
            , "openssl req -x509 -newkey rsa:2048 -nodes -days 30 -subj /CN=lab-ca -addext keyUsage=critical,keyCertSign,cRLSign -keyout lab-ca.key -out lab-ca.pem"
            , "leaf() { openssl req -newkey rsa:2048 -nodes -subj /CN=$2 -keyout $1.key -out $1.csr"
            , "  printf \"subjectAltName=DNS:$2\" >$1.ext; openssl x509 -req -in $1.csr -CA lab-ca.pem -CAkey lab-ca.key -CAcreateserial -days 30 -extfile $1.ext -out $1.pem; }"
            , "leaf company smtp.provider.test; leaf one mail.lab.test; leaf two mail.lab.test; leaf other elsewhere.test"
            , "cp company.pem /lab/cert.pem; cp company.key /lab/key.pem"
            , "echo '{\"sign\": false}' >/lab/signing.json; echo 'company-user:" <> companyPassword <> "' >/lab/login"
            ]
    ca <- sh l "provider" "cat /lab/certs/lab-ca.pem"
    forM_ ["server", "fresh", "client", "stranger"] $ \on -> do
        put l on "/etc/lab-ca.pem" (LChar8.pack ca)
        void (sh l on "chmod 644 /etc/lab-ca.pem; mkdir -p /etc/lab")
    forM_ ["server", "fresh"] $ \on -> do
        void (sh l on "systemctl is-system-running --wait || true; useradd --system app; useradd --system second")
        certificateOn net on "one"
        put l on "/etc/lab/company" (LChar8.pack ("company-user:" <> companyPassword <> "\n"))
    void (sh l "dns" "systemctl is-system-running --wait || true")
    background l "resolver" ("resolver /lab lab.test " <> Text.unpack dns)
    receiverOn net
    background l "provider" ("provider /lab " <> Text.unpack receiver)
    forM_ ["resolver", "provider"] $ \on -> awaiting on (not . null <$> events l on "ready")
    -- the server's keys come first, the records from them, then the server
    (ok, why) <- apply net "server" "keys" "up" (usual net)
    unless ok (assertFailure ("config keys: " <> why))
    publish net (usual net)
    pure net

usualNames :: Net -> [(Text, [Text])]
usualNames net =
    [ ("mail.lab.test A", [net.netServer])
    , (reversed net.netServer, ["mail.lab.test."])
    , ("big.test MX", ["10 mx.big.test."])
    , ("mx.big.test A", [net.netReceiver])
    , ("smtp.provider.test A", [net.lab.labProvider])
    , ("closed.test A", [net.lab.labDns])
    ]

reversed :: Text -> Text
reversed a = Text.intercalate "." (reverse (Text.splitOn "." a)) <> ".in-addr.arpa PTR"

names :: Net -> [(Text, [Text])] -> IO ()
names net ns = put net.lab "resolver" "/names.new" (Aeson.encode (object [k' | (k, v) <- ns, let k' = keyed k v])) >> void (sh net.lab "resolver" "mkdir -p /lab; mv /names.new /lab/names.json")
  where
    keyed k v = (either (const "") id (Aeson.eitherDecode (Aeson.encode k)), Aeson.toJSON v)

background :: Lab -> String -> String -> IO ()
background l on args = void (podman ["exec", "-d", l.labName <> "-" <> on, "sh", "-c", "echo $$ >/lab/pid; exec python3 /usr/local/lib/lab.py " <> args <> " 2>>/lab/err"])

receiverOn, receiverOff :: Net -> IO ()
receiverOn net = do
    before <- length <$> events net.lab "receiver" "ready"
    background net.lab "receiver" "receiver /lab"
    awaiting "the receiver" ((> before) . length <$> events net.lab "receiver" "ready")
receiverOff net = void (sh net.lab "receiver" "p=$(cat /lab/pid); kill $p; while [ -e /proc/$p/exe ] && kill -0 $p 2>/dev/null; do sleep 0.1; done")

stopNet :: Either String Net -> IO ()
stopNet = either (const (pure ())) (removeAll . labName . lab)

removeAll :: String -> IO ()
removeAll name = do
    void (readProcessWithExitCode "podman" (["rm", "-f", "-t", "0", "-v"] <> [name <> "-" <> on | on <- containers]) "")
    void (readProcessWithExitCode "podman" ["network", "rm", "-f", name, name <> "-there"] "")

-- | A certificate and its key, as what renews them would put them there.
certificateOn :: Net -> String -> String -> IO ()
certificateOn net on which = do
    forM_ [("pem", "644"), ("key", "600")] $ \(kind, mode) -> do
        content <- sh net.lab "provider" ("cat /lab/certs/" <> which <> "." <> kind)
        put net.lab on ("/etc/lab/new." <> kind) (LChar8.pack content)
        void (sh net.lab on ("chmod " <> mode <> " /etc/lab/new." <> kind))
    void (sh net.lab on "mv /etc/lab/new.key /etc/lab/cert.key; mv /etc/lab/new.pem /etc/lab/cert.pem")

-------------------------------------------------------------------------------
-- declarations

companyPassword :: String
companyPassword = "Zq7-company-Passw0rd-x9"

usual :: Net -> MailServer
usual net =
    MailServer
        { server_domain = "app.lab.test"
        , server_host = "mail.lab.test"
        , server_certificate = Certificate "/etc/lab/cert.pem" "/etc/lab/cert.key"
        , server_notices = "ops@big.test"
        , server_accounts = [app, second]
        , server_delivery = Directly (Direct [net.netServer] "mx.big.test")
        , server_selectors = ["s1"]
        , server_dns = MailDns [] [] (Dmarc "reject" "dmarc@app.lab.test") [] [] (Just net.lab.labDns) Nothing
        }

app, second :: Account
app = Account "app" ["app@app.lab.test", "login@app.lab.test"] 100000 [1] "/etc/app/mail" "app"
second = Account "second" ["second@app.lab.test"] 100000 [1] "/etc/second/mail" "second"

byCompany :: Net -> MailServer
byCompany net =
    m{server_delivery = Through (Company (Provider "smtp.provider.test" 587 (Just "/etc/lab-ca.pem")) "/etc/lab/company"), server_dns = m.server_dns{dns_spf = ["include:spf.provider.lab.test"]}}
  where
    m = usual net

-- | The directive for a part ("server", "keys"), and run.
apply :: Net -> String -> String -> String -> MailServer -> IO (Bool, String)
apply net on part way m = do
    put net.lab on "/etc/lab/server.json" (Aeson.encode m)
    r@(_, out) <- shTry net.lab on ("cd /etc/lab; /opt/salmon-mail-server config " <> part <> " --file server.json >directive.json; /opt/salmon-mail-server run " <> way <> " <directive.json")
    modifyIORef' net.lab.labSaid (out :)
    pure r

up :: Net -> MailServer -> IO ()
up net m = apply net "server" "server" "up" m >>= \(ok, out) -> assertBool ("run up: " <> out) ok

-- | The usual state, from whatever a case before left.
usually :: Net -> IO ()
usually net = publish net (usual net) >> up net (usual net)

-- | What @records --json@ says on the server, served by microdns with the company's own record.
publish :: Net -> MailServer -> IO ()
publish net m = do
    put net.lab "server" "/etc/lab/records.json" (Aeson.encode m)
    out <- sh net.lab "server" "/opt/salmon-mail-server records --file /etc/lab/records.json --json"
    rs <- maybe (assertFailure out) pure (Aeson.decode (LChar8.pack out))
    publishOnly net rs

publishOnly :: Net -> [DnsRecord] -> IO ()
publishOnly net rs = do
    put net.lab "dns" "/root/records.json" (Aeson.encode (rs <> [DnsRecord "spf.provider.lab.test" TXT ("v=spf1 ip4:" <> net.lab.labProvider <> " -all")]))
    void . sh net.lab "dns" $
        "/opt/salmon-microdns-zone config zone --domain lab.test --nameserver ns.lab.test --address "
            <> Text.unpack net.lab.labDns
            <> " --microdns-bin /opt/microdns --records /root/records.json >/root/zone.json; /opt/salmon-microdns-zone run up </root/zone.json"
    awaiting "microdns" (fst <$> shTry net.lab "dns" ("dig +time=1 +tries=1 @" <> Text.unpack net.lab.labDns <> " lab.test SOA | grep -q 'status: NOERROR'"))

-------------------------------------------------------------------------------
-- programs

type Message = KeyMap.KeyMap Value

passwordOf :: Net -> Account -> IO String
passwordOf net a = trim <$> sh net.lab "server" ("cat " <> a.account_password_file)

-- | A message of this account, as it should be; 'with' makes it otherwise.
messageOf :: Account -> String -> Message
messageOf a password = KeyMap.fromList ["user" .= a.account_name, "password" .= password, "envelope" .= sender, "headers" .= ("From: " <> sender), "to" .= ("user@big.test" :: Text)]
  where
    sender = Text.concat (take 1 a.account_senders)

with :: Message -> [(Aeson.Key, Value)] -> Message
with m kvs = KeyMap.fromList kvs <> m

noLogin :: Message -> Message
noLogin = KeyMap.delete "user"

{- | What came of each message, given from this container: its subject, new each
time, and @sent@ or the refusal.
-}
tries :: Net -> String -> [Message] -> IO [(String, String)]
tries net on ms = do
    numbered <- forM ms $ \m -> do
        n <- atomicModifyIORef' net.lab.labCounter (\k -> (k + 1, k))
        let subject = "message-" <> show n <> "-"
            headers = case KeyMap.lookup "headers" m of Just (String h) -> h; _ -> ""
        pure (subject, m `with` ["headers" .= (headers <> "\r\nSubject: " <> Text.pack subject)])
    out <- podmanWith ["exec", "-i", net.lab.labName <> "-" <> on, "python3", "/usr/local/lib/client.py"] (LChar8.unpack (Aeson.encode (map snd numbered)))
    rs <- maybe (assertFailure out) pure (Aeson.decode (LChar8.pack out))
    assertEqual "an answer for each" (length ms) (length rs)
    pure (zip (map fst numbered) rs)

send :: Net -> Message -> IO String
send net m =
    tries net "client" [m] >>= \rs -> case rs of
        [(subject, "sent")] -> pure subject
        _ -> assertFailure (show rs)

-- | Each is refused with what is expected of it, and none is on its way anywhere.
refusedEach :: Net -> String -> [(String, Message, String)] -> IO ()
refusedEach net on wanted = do
    rs <- tries net on [m | (_, m, _) <- wanted]
    let wrong = [what <> ": " <> r <> ", not " <> why | ((what, _, why), (_, r)) <- zip wanted rs, not (any (`isPrefixOf` r) (words' why))]
    assertEqual "" [] wrong
    queued net >>= assertEqual "the queue" []
    threadDelay 1000000
    got <- events net.lab "receiver" "received"
    assertEqual "arrived" [] [s | (s, _) <- rs, not (null (about s got))]
  where
    words' = map (Text.unpack . Text.strip) . Text.splitOn "|" . Text.pack

queued :: Net -> IO [String]
queued net = filter (not . null) . lines <$> sh net.lab "server" "postqueue -j"

flush :: Net -> IO ()
flush net = void (sh net.lab "server" "postqueue -f")

-- | Waits until the receiver has the message, then a little longer: it is there once.
arrives :: Net -> String -> IO Value
arrives net subject = do
    awaiting ("the arrival of " <> subject) (not . null . about subject <$> events net.lab "receiver" "received")
    threadDelay 1000000
    got <- about subject <$> events net.lab "receiver" "received"
    case got of
        [one] -> pure one
        _ -> assertFailure ("arrived " <> show (length got) <> " times")

verdictOf :: Value -> Text
verdictOf got = case field "verdict" got of String t -> t; _ -> ""

passes :: Value -> IO ()
passes got = forM_ ["spf=pass", "dkim=pass", "dmarc=pass"] $ \w -> assertBool (Text.unpack (verdictOf got)) (w `Text.isInfixOf` verdictOf got)

{- | A program that sends all the time while something is done: how long each
message took, and what became of it. The stand-in for a receiver takes about
three in a second, so a program that sends as fast as it can only logs in.
-}
meanwhile :: Net -> String -> String -> Message -> IO () -> IO [(Double, String)]
meanwhile net on name m act = do
    let dir = "/lab/" <> name
    void (sh net.lab on ("rm -rf " <> dir <> "; mkdir -p " <> dir))
    put net.lab on (dir <> "/message.json") (Aeson.encode (m `with` ["name" .= name]))
    void (podman ["exec", "-d", net.lab.labName <> "-" <> on, "sh", "-c", "python3 /usr/local/lib/client.py loop " <> dir <> " 2>" <> dir <> "/err"])
    let done = void (sh net.lab on ("touch " <> dir <> "/stop"))
    finallyDo (awaiting name (fst <$> shTry net.lab on ("test -s " <> dir <> "/tries")) >> act) done
    awaiting (name <> "'s last message") (fst <$> shTry net.lab on ("test -e " <> dir <> "/done"))
    out <- lines <$> sh net.lab on ("cat " <> dir <> "/tries")
    pure [(read t, drop 1 r) | l <- out, let (t, r) = break (== ' ') l]

-- | Said in the log, because the pull request quotes it.
allSent :: String -> [(Double, String)] -> IO ()
allSent what rs = do
    hPutStrLn stderr ("salmon-mail-server lab: " <> what <> ": " <> show (length rs) <> " tries meanwhile, " <> show (length failed) <> " failed, the slowest took " <> show (maximum (0 : map fst rs)) <> " s")
    assertBool "often enough" (length rs > 10)
    assertEqual what [] (take 5 failed)
  where
    failed = [r | (_, r) <- rs, r /= "sent"]

-- | The processes behind the server and when they started: others after a restart.
incarnations :: Net -> [String] -> IO [String]
incarnations net units = forM units $ \u -> (\o -> u <> " " <> unwords (words o)) <$> sh net.lab "server" ("systemctl show -p MainPID,ActiveEnterTimestampMonotonic,NRestarts --value " <> u)

everyUnit, steady :: [String]
everyUnit = "postfix" : map Text.unpack unitNames
steady = ["postfix", "salmon-mail-login", "salmon-mail-sign"]

-------------------------------------------------------------------------------

cases :: [(String, Net -> IO ())]
cases =
    [ ("a missing reverse name, a closed port 25 and a wrong certificate are named, and there is no mail server yet", notReady)
    , ("a machine whose mail server is somebody else's is refused and left as it was", foreignServers)
    , ("a message arrives from another container, by direct delivery: SPF, DKIM and DMARC pass", direct)
    , ("a program that knows only AUTH LOGIN can send, on 587 and on 465; no login is offered before TLS", authLogin)
    , ("the same through the stand-in for a mail company", company)
    , ("nothing without a login, with a wrong password or without TLS", closed)
    , ("a stranger cannot send to third parties, from another network or from the machine itself", strangers)
    , ("an account cannot write as an address that is not its own", foreignSenders)
    , ("over its limit an account is put off, also after a restart, and the others are not", limits)
    , ("an account comes and goes while another sends; gone, it cannot log in", accounts)
    , ("changing a password: no program is refused at any moment, and then the old one is", passwords)
    , ("changing the DKIM selector: every message passes, at every moment", selectors)
    , ("the receiver is away: the message waits, and arrives once", receiverAway)
    , ("a second run up restarts nothing", restartsNothing)
    , ("a renewed certificate is served, with nothing restarted and nobody told", renewed)
    , ("a message nobody takes is told to the declared address, signed", bounces)
    , ("root's sendmail is signed too, nobody else has it", sendmail)
    , ("without one of its daemons it accepts nothing", daemonsAway)
    , ("a password file that cannot be used stops its account alone", badFile)
    , ("another domain's run down touches nothing; our own keeps keys and passwords", runDown)
    , ("no password, key or digest of them is said, or readable by others", secrets)
    ]

notReady :: Net -> IO ()
notReady net = do
    certificateOn net "fresh" "other"
    wants (there "closed.test") ["has no reverse name", "mail.lab.test is " <> Text.unpack net.netServer <> " in DNS, not " <> Text.unpack net.netFresh, "port 25 is closed outwards", "is not for mail.lab.test"]
    -- a key that DNS does not have
    wants (there "mx.big.test"){server_selectors = ["s9"]} ["s9._domainkey.app.lab.test"]
    -- the control: with all of it in order, the same declaration is applied
    certificateOn net "fresh" "one"
    keys <- sh net.lab "server" "cat /var/lib/salmon-mail/dkim/s1.key"
    put net.lab "fresh" "/var/lib/salmon-mail/dkim/s1.key" (LChar8.pack keys)
    asFresh net $ do
        (ok, out) <- apply net "fresh" "server" "up" (onFresh net "mx.big.test")
        assertBool out ok
  where
    there = onFresh net
    wants m whys = do
        (ok, out) <- apply net "fresh" "server" "up" m
        assertBool "refused" (not ok)
        assertEqual out [] [why | why <- whys, not (why `isInfixOf` out)]
        (configured, _) <- shTry net.lab "fresh" "test -e /etc/postfix/main.cf"
        assertBool "no settings" (not configured)
        listening <- sh net.lab "fresh" "ss -ltnH"
        assertEqual "listens" [] [p | p <- [":25 ", ":465 ", ":587 "], p `isInfixOf` listening]

-- | The declaration for the other machine, and DNS as it should be for it.
onFresh :: Net -> Text -> MailServer
onFresh net probe = (usual net){server_delivery = Directly (Direct [net.netFresh] probe)}

asFresh :: Net -> IO () -> IO ()
asFresh net act = do
    names net (("mail.lab.test A", [net.netFresh]) : (reversed net.netFresh, ["mail.lab.test."]) : drop 1 (usualNames net))
    finallyDo (publish net (onFresh net "mx.big.test") >> act) (names net (usualNames net) >> publish net (usual net))

foreignServers :: Net -> IO ()
foreignServers net = asFresh net $ do
    let l = net.lab
        fresh m = apply net "fresh" "server" "up" m
        refusedWith why = do
            (ok, out) <- fresh (onFresh net "mx.big.test")
            assertBool out (not ok && why `isInfixOf` out)
    void (sh l "fresh" "sed -i '1s/.*/# Written by salmon for: programs of other.test/' /etc/postfix/main.cf")
    before <- sh l "fresh" "cat /etc/postfix/main.cf; ls -la /etc/salmon-mail /etc/app; postfix status 2>&1"
    refusedWith "programs of other.test"
    void (apply net "fresh" "server" "down" (usual net))
    sh l "fresh" "cat /etc/postfix/main.cf; ls -la /etc/salmon-mail /etc/app; postfix status 2>&1" >>= assertEqual "as it was" before
    void (sh l "fresh" "systemctl stop postfix; rm /etc/postfix/main.cf; echo '2525 inet n - y - - smtpd' >>/usr/share/postfix/master.cf.dist; cp /usr/share/postfix/master.cf.dist /etc/postfix/master.cf; echo '# theirs' >>/etc/postfix/master.cf")
    refusedWith "master.cf was changed by somebody else"
    void (sh l "fresh" "cp /usr/share/postfix/master.cf.dist /etc/postfix/master.cf")
    refusedWith "does not listen on port 25 alone"

direct :: Net -> IO ()
direct net = do
    usually net
    m <- messageOf app <$> passwordOf net app
    subject <- send net m
    got <- arrives net subject
    passes got
    assertEqual "the envelope is the domain's" (String "bounces@app.lab.test") (field "sender" got)
    listening <- sort . nub . map (reverse . takeWhile (/= ':') . reverse . concat . take 1 . drop 3 . words) . lines <$> sh net.lab "server" "ss -ltnH"
    assertEqual "listens" ["465", "587"] listening
    theirs <- lines . snd <$> shTry net.lab "server" "systemctl is-enabled dovecot rspamd policyd-rate-limit 2>&1"
    assertEqual "the packages' own daemons" ["masked", "masked", "masked"] theirs

authLogin :: Net -> IO ()
authLogin net = do
    usually net
    m <- messageOf app <$> passwordOf net app
    subjects <- mapM (send net . (m `with`)) [["mechanism" .= ("LOGIN" :: Text)], ["mechanism" .= ("LOGIN" :: Text), "port" .= (465 :: Int)], ["port" .= (465 :: Int)]]
    mapM_ (\s -> arrives net s >>= passes) subjects
    offers <- map snd <$> tries net "client" [m `with` ["offers" .= True, "tls" .= t, "port" .= p] | (t, p) <- [("no" :: Text, 587 :: Int), ("yes", 587), ("yes", 465)]]
    assertEqual "" ["", "PLAIN LOGIN", "PLAIN LOGIN"] offers

company :: Net -> IO ()
company net = do
    publish net (byCompany net)
    finallyDo
        ( do
            up net (byCompany net)
            m <- messageOf app <$> passwordOf net app
            subject <- send net m
            arrives net subject >>= passes
            accepted <- about subject <$> events net.lab "provider" "accepted"
            assertEqual "over TLS, logged in" [(Bool True, Bool True)] [(field "tls" v, field "login" v) | v <- accepted]
            -- somebody else in the company's place gets neither the login nor the mail
            companyIs "other"
            waiting <- flip finallyDo (companyIs "company") $ do
                s <- send net m
                awaiting "a message to wait" (any ("not verified" `isInfixOf`) <$> queued net)
                about s <$> events net.lab "provider" "accepted" >>= assertEqual "given to another" 0 . length
                pure s
            flush net
            arrives net waiting >>= passes
        )
        (usually net)
  where
    companyIs which = void (sh net.lab "provider" ("cp /lab/certs/" <> which <> ".key /lab/key.pem; cp /lab/certs/" <> which <> ".pem /lab/cert.pem"))

closed :: Net -> IO ()
closed net = do
    usually net
    p <- passwordOf net app
    let m = messageOf app p
    refusedEach net "client" $
        concat
            [ [ ("no login, port " <> show port, noLogin m `with` ["port" .= port], "RCPT 554")
              , ("a wrong password, port " <> show port, m `with` ["port" .= port, "password" .= ("wrong-password-of-app" :: Text)], "AUTH 535")
              , ("a wrong password by LOGIN, port " <> show port, m `with` ["port" .= port, "mechanism" .= ("LOGIN" :: Text), "password" .= (p <> "x")], "AUTH 535")
              , ("an empty password, port " <> show port, m `with` ["port" .= port, "password" .= ("" :: Text)], "AUTH 5|AUTH 454")
              , ("a user that is not there, port " <> show port, m `with` ["port" .= port, "user" .= ("nobody" :: Text)], "AUTH 535")
              , ("the password of another, port " <> show port, m `with` ["port" .= port, "user" .= ("second" :: Text)], "AUTH 535")
              , ("anonymous, port " <> show port, noLogin m `with` ["port" .= port, "raw_auth" .= ("ANONYMOUS" :: Text)], "(5")
              ]
            | port <- [587, 465 :: Int]
            ]
            <> [ ("without TLS, no login", noLogin m `with` ["tls" .= ("no" :: Text)], "MAIL 530")
               , ("without TLS, a login anyway", noLogin m `with` ["tls" .= ("no" :: Text), "raw_auth" .= ("PLAIN AGFwcABhcHA=" :: Text)], "(5")
               , ("port 25", m `with` ["port" .= (25 :: Int)], "ConnectionRefusedError")
               ]

{- | Everything a relay was ever opened by: a sender or a recipient that looks
local, an address with a route in it, before and after TLS.
-}
strangers :: Net -> IO ()
strangers net = do
    usually net
    -- so that what follows means something: this network reaches the server, and nobody else
    (reaches, why) <- shTry net.lab "stranger" ("nc -z -w 3 " <> Text.unpack net.netServerThere <> " 587")
    assertBool why reaches
    (elsewhere, _) <- shTry net.lab "stranger" ("nc -z -w 3 " <> Text.unpack net.netReceiver <> " 25")
    assertBool "the stranger reaches the receiver itself" (not elsewhere)
    forM_ [("stranger", net.netServerThere), ("client", net.netServer), ("server", "127.0.0.1"), ("server", net.netServer)] $ \(on, address) ->
        refusedEach net on $
            [ ("from " <> on <> " at " <> Text.unpack address <> ", port " <> show port <> ", TLS " <> tls <> ", " <> from <> " to " <> to, KeyMap.fromList ["address" .= address, "port" .= port, "tls" .= tls, "envelope" .= from, "headers" .= ("From: " <> from), "to" .= to], if tls == "no" then "MAIL 530" else if to == "postmaster" then "DATA 554" else "RCPT 5")
            | (port, tls) <- [(587 :: Int, "yes"), (465, "yes"), (587, "after"), (587, "no")]
            , from <- ["victim@big.test", "app@app.lab.test", "root@mail.lab.test", ""]
            , to <- ["user@big.test", "<@mail.lab.test:user@big.test>", "user%big.test@app.lab.test", "user%big.test@mail.lab.test", "big.test!user@mail.lab.test", "<\"user@big.test\"@app.lab.test>", "<user@big.test@app.lab.test>", "postmaster", "bounces@app.lab.test", "root@localhost"]
            ]
                <> [("port 25, " <> on, KeyMap.fromList ["address" .= address, "port" .= (25 :: Int), "envelope" .= ("a@big.test" :: Text), "headers" .= ("From: a@big.test" :: Text), "to" .= ("user@big.test" :: Text)], "ConnectionRefusedError")]

foreignSenders :: Net -> IO ()
foreignSenders net = do
    usually net
    m <- messageOf app <$> passwordOf net app
    let from h = ("headers" .= (h :: Text))
        env e = ("envelope" .= (e :: Text))
        no = "DATA 554 b'5.7.1"
    refusedEach net "client" $
        [("envelope " <> show e, m `with` [env e], no) | e <- ["second@app.lab.test", "a@evil.test", "", "app@evil.test", "app@app.lab.test.evil.test", "root@app.lab.test", "bounces@app.lab.test"]]
            <> [ (show h, m `with` [from h], no)
               | h <-
                    [ "From: second@app.lab.test"
                    , "From: a@evil.test"
                    , "From: \"app@app.lab.test\" <second@app.lab.test>"
                    , "From: app@app.lab.test, second@app.lab.test"
                    , "From: app@app.lab.test\r\nFrom: second@app.lab.test"
                    , "From: second@app.lab.test\r\nFrom: app@app.lab.test"
                    , "from: second@app.lab.test"
                    , "X-Other: y"
                    , "From:"
                    , "From: second@app.lab.test (app@app.lab.test)"
                    , "From: <app@app.lab.test> second@app.lab.test"
                    , "From: group: second@app.lab.test;"
                    , "From:\r\n second@app.lab.test"
                    , "From: =?utf-8?q?app=40app.lab.test?= <second@app.lab.test>"
                    , "From: app@app.lab.test\r\nSender: second@app.lab.test"
                    , "From: app@app.lab.test\r\nResent-From: second@app.lab.test"
                    ]
               ]
    -- what is its own stays possible
    subjects <- mapM (send net . (m `with`)) [[env "login@app.lab.test"], [from "From: The App <login@app.lab.test>"], [env "APP@App.Lab.Test", from "From: \"App, the\" <APP@app.lab.test>"]]
    mapM_ (\s -> arrives net s >>= passes) subjects

limits :: Net -> IO ()
limits net = do
    usually net
    let few = Account "few" ["few@app.lab.test"] 3 [1] "/etc/few/mail" "root"
        many = Account "many" ["many@app.lab.test"] 3 [1] "/etc/many/mail" "root"
        m = (usual net){server_accounts = [app, second, few, many]}
    up net m
    ps <- mapM (passwordOf net) [app, few, many]
    let [ofApp, ofFew, ofMany] = zipWith messageOf [app, few, many] ps
    rs <- map snd <$> tries net "client" (replicate 4 ofFew <> [ofApp])
    assertEqual "three, and the other account's" ["sent", "sent", "sent", "sent"] (take 3 rs <> drop 4 rs)
    assertBool (show rs) (all ("DATA 450" `isPrefixOf`) (take 1 (drop 3 rs)))
    -- four recipients at once are four, and the limit is not forgotten when the daemon starts again
    up net m{server_accounts = [app, few, many]}
    again <- map snd <$> tries net "client" [ofFew, ofMany `with` ["to" .= [Text.pack ("u" <> show n <> "@big.test") | n <- [1 .. 4 :: Int]]], ofApp]
    assertBool (show again) (map ("450" `isInfixOf`) again == [True, True, False] && drop 2 again == ["sent"])
    usually net

accounts :: Net -> IO ()
accounts net = do
    usually net
    p <- passwordOf net app
    before <- incarnations net steady
    let new = Account "new" ["new@app.lab.test"] 100 [1] "/etc/new/mail" "app"
    rs <- meanwhile net "client" "steady" (messageOf app p `with` ["pause" .= (0.8 :: Double)]) $ do
        up net (usual net){server_accounts = [app, second, new]}
        mode <- trim <$> sh net.lab "server" "stat -c '%U %G %a' /etc/new/mail"
        assertEqual "its user's alone" "app root 400" mode
        q <- passwordOf net new
        send net (messageOf new q) >>= arrives net >>= passes
        up net (usual net)
        [(_, r)] <- tries net "client" [messageOf new q]
        assertEqual "gone" "AUTH 535" r
        -- and back, with the password its program still has
        up net (usual net){server_accounts = [app, second, new]}
        void (send net (messageOf new q))
        up net (usual net)
    allSent "accounts came and went" rs
    incarnations net steady >>= assertEqual "nothing was restarted" before

{- | One program reads its file for every message, another read it before the
change and is told of the new one only in the middle.
-}
passwords :: Net -> IO ()
passwords net = do
    usually net
    old <- passwordOf net app
    before <- incarnations net steady
    let has ns = up net (usual net){server_accounts = [app{account_passwords = ns}, second]}
        reads_ = KeyMap.delete "password" (messageOf app "") `with` ["password_file" .= app.account_password_file, "only_login" .= True]
    rs <- meanwhile net "server" "reader" reads_ $ do
        slow <- meanwhile net "client" "slow" (messageOf app old `with` ["only_login" .= True]) $ do
            has [2, 1]
            threadDelay 2000000
        allSent "a program with the password it read before the change" slow
        new <- passwordOf net app
        assertBool "a new password" (new /= old)
        void (send net (messageOf app new))
        has [2]
        [(_, gone), (_, good)] <- tries net "client" [messageOf app old, messageOf app new]
        assertEqual "the old one, the new one" ("AUTH 535", "sent") (gone, good)
        has [3, 2]
        has [3]
    allSent "a program that reads its password for each message" rs
    incarnations net steady >>= assertEqual "nothing was restarted" before
    has [1]
    third <- passwordOf net app
    assertBool "the first is not used again" (third /= old)

selectors :: Net -> IO ()
selectors net = do
    usually net
    p <- passwordOf net app
    before <- incarnations net everyUnit
    let has ss = (usual net){server_selectors = ss}
        signedBy s = do
            got <- send net (messageOf app p) >>= arrives net
            passes got
            let message = case field "message" got of String t -> Text.filter (`notElem` ("\r\n\t " :: String)) t; _ -> ""
            assertBool ("signed by " <> Text.unpack s) (("s=" <> s <> ";") `Text.isInfixOf` message)
    seen <- length <$> events net.lab "receiver" "received"
    rs <- meanwhile net "client" "rotation" (messageOf app p `with` ["pause" .= (0.8 :: Double)]) $ do
        signedBy "s1"
        -- not in DNS: said, and the first goes on
        (ok, out) <- apply net "server" "server" "up" (has ["s2", "s1"])
        assertBool out (not ok && "s2._domainkey.app.lab.test" `isInfixOf` out)
        signedBy "s1"
        publish net (has ["s1", "s2"])
        up net (has ["s1", "s2"])
        signedBy "s1"
        up net (has ["s2", "s1"])
        signedBy "s2"
        -- until the last message of the old key is through
        threadDelay 8000000
        publish net (has ["s2"])
        up net (has ["s2"])
        signedBy "s2"
    allSent "the selector changed" rs
    awaiting "an empty queue" (null <$> queued net)
    got <- drop seen <$> events net.lab "receiver" "received"
    let verdicts = map verdictOf got
    hPutStrLn stderr ("salmon-mail-server lab: while the selector changed " <> show (length got) <> " messages were judged, " <> show (length (filter ("dkim=pass" `Text.isInfixOf`) verdicts)) <> " with dkim=pass")
    assertEqual "not passed" [] (take 3 [v | v <- verdicts, not (all (`Text.isInfixOf` v) ["spf=pass", "dkim=pass", "dmarc=pass"])])
    incarnations net everyUnit >>= assertEqual "nothing was restarted" before
    usually net

receiverAway :: Net -> IO ()
receiverAway net = do
    usually net
    m <- messageOf app <$> passwordOf net app
    receiverOff net
    subject <- flip finallyDo (receiverOn net) $ do
        s <- send net m
        awaiting "a message to wait" (any ("Connection refused" `isInfixOf`) <$> queued net)
        flush net
        threadDelay 2000000
        length <$> queued net >>= assertEqual "it waits" 1
        pure s
    flush net
    void (arrives net subject)
    flush net
    void (arrives net subject)
    queued net >>= assertEqual "the queue" []

restartsNothing :: Net -> IO ()
restartsNothing net = do
    usually net
    before <- incarnations net everyUnit
    files <- made
    up net (usual net)
    up net (usual net)
    incarnations net everyUnit >>= assertEqual "" before
    made >>= assertEqual "and writes nothing" files
  where
    made = sh net.lab "server" "stat -c '%n %z' /etc/salmon-mail/* /var/lib/salmon-mail/passwords* /var/lib/salmon-mail/dkim/* /etc/postfix/*.cf /etc/app/mail"

renewed :: Net -> IO ()
renewed net = do
    usually net
    m <- messageOf app <$> passwordOf net app
    before <- incarnations net everyUnit
    old <- served
    finallyDo
        ( do
            rs <- meanwhile net "client" "renewal" (m `with` ["only_login" .= True]) $ do
                certificateOn net "server" "two"
                new <- sh net.lab "server" "openssl x509 -in /etc/lab/cert.pem -noout -fingerprint -sha256"
                assertBool "another certificate" (new /= old)
                awaiting "the new certificate" ((== new) <$> served)
                threadDelay 12000000
                forM_ [1 .. 5 :: Int] $ \_ -> served >>= assertEqual "the new one, each time" new
            allSent "the certificate was renewed" rs
            incarnations net everyUnit >>= assertEqual "nothing was restarted" before
            up net (usual net)
            incarnations net everyUnit >>= assertEqual "nor by a run up" before
        )
        (certificateOn net "server" "one")
  where
    served = sh net.lab "client" "openssl s_client -connect mail.lab.test:465 </dev/null 2>/dev/null | openssl x509 -noout -fingerprint -sha256"

bounces :: Net -> IO ()
bounces net = do
    usually net
    m <- messageOf app <$> passwordOf net app
    subject <- send net (m `with` ["to" .= ("nobody@big.test" :: Text)])
    awaiting "the notice" (not . null . about subject <$> events net.lab "receiver" "received")
    awaiting "an empty queue" (null <$> queued net)
    told <- about subject <$> events net.lab "receiver" "received"
    assertEqual "to the declared address, once" [(Aeson.toJSON ["ops@big.test" :: Text], String "")] [(field "to" v, field "sender" v) | v <- told]
    forM_ told $ \v -> assertBool (Text.unpack (verdictOf v)) (all (`Text.isInfixOf` verdictOf v) ["dkim=pass", "dmarc=pass"])
    -- and when nobody takes the notice, that is the end
    up net (usual net){server_notices = "nobody@big.test"}
    void (send net (m `with` ["to" .= ("nobody@big.test" :: Text)]))
    awaiting "an empty queue" (null <$> queued net)
    usually net

sendmail :: Net -> IO ()
sendmail net = do
    usually net
    (byRoot, why) <- by "0"
    assertBool why byRoot
    awaiting "root's message" (not . null . about "by-sendmail" <$> events net.lab "receiver" "received")
    events net.lab "receiver" "received" >>= mapM_ passes . about "by-sendmail"
    (byOther, refusal) <- by "65534"
    assertBool refusal (not byOther && "not allowed to submit mail" `isInfixOf` refusal)
    (forged, _) <- shTry net.lab "server" "printf 'From: a@evil.test\\nSubject: forged-by-root\\n\\nhello\\n' | sendmail user@big.test"
    awaiting "an empty queue" (null <$> queued net)
    got <- about "forged-by-root" <$> events net.lab "receiver" "received"
    -- the refused message comes back to root's address as a notice, which quotes it
    assertEqual (show forged) [] [v | v <- got, field "to" v == Aeson.toJSON ["user@big.test" :: Text]]
  where
    by who = shTry net.lab "server" ("printf 'Subject: by-sendmail\\n\\nhello\\n' | setpriv --reuid " <> who <> " --clear-groups /usr/sbin/sendmail user@big.test")

daemonsAway :: Net -> IO ()
daemonsAway net = do
    usually net
    m <- messageOf app <$> passwordOf net app
    forM_ (zip unitNames ["AUTH 4|SMTPServerDisconnected|SMTPNotSupportedError|SMTPResponseException(4", "DATA 4|SMTPResponseException(4", "DATA 4"]) $ \(unit, why) -> do
        void (sh net.lab "server" ("systemctl stop " <> Text.unpack unit))
        finallyDo
            (threadDelay 1000000 >> refusedEach net "client" [("without " <> Text.unpack unit, m `with` ["timeout" .= (90 :: Int)], why)])
            -- it is the server's to put right
            (up net (usual net))
        void (send net m >>= arrives net)

badFile :: Net -> IO ()
badFile net = do
    usually net
    p <- passwordOf net second
    put net.lab "server" "/etc/app/mail" "short-Pw-1\n"
    (ok, out) <- apply net "server" "server" "up" (usual net){server_accounts = [app, second{account_passwords = [2, 1]}]}
    assertBool out (not ok && "/etc/app/mail has a password of fewer than 16 characters" `isInfixOf` out && not ("short-Pw-1" `isInfixOf` out))
    q <- passwordOf net second
    assertBool "the other account was changed all the same" (p /= q)
    mapM_ (send net . messageOf second) [p, q]
    -- one that somebody put there is taken as it is
    put net.lab "server" "/etc/app/mail" "Brought-from-an-older-server-7\n"
    up net (usual net)
    passwordOf net app >>= assertEqual "kept" "Brought-from-an-older-server-7"
    void (send net (messageOf app "Brought-from-an-older-server-7"))
    void (sh net.lab "server" "rm /etc/app/mail")
    usually net
    passwordOf net app >>= assertBool "a new one" . (/= "Brought-from-an-older-server-7")

runDown :: Net -> IO ()
runDown net = do
    usually net
    p <- passwordOf net app
    before <- incarnations net everyUnit
    void (apply net "server" "server" "down" (usual net){server_domain = "other.lab.test", server_accounts = []})
    incarnations net everyUnit >>= assertEqual "another domain's run down" before
    send net (messageOf app p) >>= void . arrives net
    key <- sh net.lab "server" "sha256sum /var/lib/salmon-mail/dkim/s1.key"
    (ok, out) <- apply net "server" "server" "down" (usual net)
    assertBool out ok
    left <- sh net.lab "server" "{ ls /etc/salmon-mail /var/lib/salmon-mail 2>/dev/null; ls /etc/systemd/system | grep salmon-mail; ls /etc/postfix/main.cf 2>/dev/null; ss -ltnH; } || true"
    assertEqual left [] [w | w <- ["senders", "passwords", "salmon-mail-", "main.cf", ":587", ":465"], w `isInfixOf` left]
    void (sh net.lab "server" "cmp /etc/postfix/master.cf /usr/share/postfix/master.cf.dist")
    (again, out2) <- apply net "server" "server" "down" (usual net)
    assertBool out2 again
    up net (usual net)
    sh net.lab "server" "sha256sum /var/lib/salmon-mail/dkim/s1.key" >>= assertEqual "the same key" key
    passwordOf net app >>= assertEqual "the same password" p
    send net (messageOf app p) >>= arrives net >>= passes

secrets :: Net -> IO ()
secrets net = do
    usually net
    let l = net.lab
    ps <- mapM (passwordOf net) [app, second]
    forM_ [("/var/lib/salmon-mail/passwords", "root dovecot 640"), ("/var/lib/salmon-mail/dkim/s1.key", "root _rspamd 640"), ("/etc/app/mail", "app root 400")] $ \(path, mode) ->
        trim <$> sh l "server" ("stat -c '%U %G %a' " <> path) >>= assertEqual path mode
    forM_ ["tree", "dag"] $ \way -> apply net "server" "server" way (usual net) >>= \(ok, out) -> assertBool out ok
    -- a change says no more; and the hashes of both tables
    up net (usual net){server_accounts = [app{account_passwords = [2, 1]}, second]}
    q <- passwordOf net app
    hashes <- map (Text.unpack . (!! 3) . Text.splitOn "$" . Text.takeWhile (/= ':') . Text.drop 1 . Text.dropWhile (/= ':') . Text.pack) . filter (not . isPrefixOf "#") . lines <$> sh l "server" "cat /var/lib/salmon-mail/passwords /var/lib/salmon-mail/passwords-before"
    assertEqual "hashes" [3] [length hashes]
    private <- filter (\k -> not ("-----" `isPrefixOf` k)) . lines <$> sh l "server" "cat /var/lib/salmon-mail/dkim/*.key"
    said <- concat <$> readIORef l.labSaid
    logs <- sh l "server" "journalctl --no-pager; cat /etc/lab/directive.json; systemctl show 'postfix*' 'salmon-mail*'; cat /etc/systemd/system/salmon-mail*; ps axeww"
    -- everything on the machine that a user nobody knows can read
    readable <- sh l "server" "cd /; setpriv --reuid 65534 --regid 65534 --clear-groups sh -c 'find etc run tmp var/lib/salmon-mail var/spool/postfix var/log -xdev -type f -readable -exec cat {} + 2>/dev/null || true' | tr -d '\\0' | iconv -c -t ascii || true"
    digests <- concat <$> mapM (digestsOf l) [p' <> end | p <- ps <> [q], p' <- [p, "app:" <> p, "second:" <> p], end <- ["", "\n"]]
    keyDigests <- lines <$> sh l "server" "for h in md5 sha1 sha256 sha512; do openssl dgst -$h -r /var/lib/salmon-mail/dkim/s1.key | cut -c1-32; done"
    assertEqual "to look for" (18 * 11, 4) (length (filter ((>= 16) . length) digests), length keyDigests)
    assertBool "a key's lines" (length private > 20)
    zipWithM_ (\what t -> assertBool what (length t > 1000)) ["said", "logs", "readable"] [said, logs, readable]
    assertBool "what everybody may read was read" ("smtpd_relay_restrictions" `isInfixOf` readable && "p=MII" `isInfixOf` readable)
    let hidden = ps <> [q, companyPassword] <> map (take 40) (hashes <> private <> keyDigests) <> map (take 10) (filter ((>= 16) . length) (digests <> map (map urlSafe) digests))
    assertEqual "" [] [(take 6 w, which) | (which, t) <- [("said" :: String, said), ("logs", logs), ("readable", readable)], let there = Text.pack t, w <- nub hidden, length w >= 10, Text.pack w `Text.isInfixOf` there]
    usually net
  where
    urlSafe c = case c of '+' -> '-'; '/' -> '_'; _ -> c
