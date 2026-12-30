{- | "MailSending" run as a program.

Always: @google-dns@ against a stand-in for @gcloud@ that keeps the record
sets in files; no network.

Layer 2, with rootless podman: the real Postfix from Debian on a machine set
up by @salmon-mail-sending@, a real microdns set up by @salmon-microdns-zone@
that serves the records, a mail provider and a receiver that judges SPF, DKIM
and DMARC (@test\/mail\/lab.py@, on aiosmtpd and authheaders). They are
containers on a network with no way out, every name is under @.test@, the
certificate authority is made for the run. So no mail can leave, and nothing
here was tried with a real provider. Skipped loudly without podman, without a
microdns that can bind an address (on @PATH@, or @SALMON_TEST_MICRODNS_BIN@: no
package here builds it), and where the binaries do not run in a Debian 13
container.

Each case first applies the declaration it needs; they share the containers,
one after the other.
-}
module Test.MailSendingLabSpec (
    tests,

    -- * For Test.MailServerLabSpec and Test.MailStackLabSpec
    Lab (..),
    about,
    awaiting,
    buildImage,
    digestsOf,
    events,
    fakeGcloud,
    field,
    finallyDo,
    image,
    podman,
    podmanWith,
    put,
    sh,
    shTry,
    trim,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket_, onException, try)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.ByteString.Lazy.Char8 as LChar8
import Data.Char (isSpace)
import Data.IORef
import Data.List (dropWhileEnd, isInfixOf, sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (createDirectory, findExecutable, listDirectory, makeAbsolute)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileMode)
import System.Posix.Process (getProcessID)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, readProcessWithExitCode)
import Test.Tasty (TestTree, inOrderTestGroup, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Builtin.Nodes.DnsAnswers (DnsRecord (..), RecordKind (..))
import qualified Salmon.Builtin.Nodes.Gcp.CloudDns as CloudDns
import SreBox.MailSending
import SreBox.MailSending.Dns

tests :: TestTree
tests =
    testGroup
        "salmon-mail-sending"
        [ testGroup "google-dns, with a stand-in for gcloud" google
        , withResource startLab stopLab $ \get ->
            inOrderTestGroup "mail, in containers with no way out (Layer 2)" [testCase name (get >>= either skipped (told act)) | (name, act) <- cases]
        ]
  where
    skipped why = hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
    -- a failure comes with what the programs said last
    told act lab =
        act lab `onException` do
            forM_ [("sender", "journalctl --no-pager -u postfix -u postfix@- -t postfix/smtp -t postfix/cleanup -t postfix/bounce | tail -n 40; mailq || true"), ("provider", "tail -n 20 /lab/err; tail -n 8 /lab/log.jsonl | cut -c1-600"), ("receiver", "tail -n 20 /lab/err; tail -n 3 /lab/log.jsonl | cut -c1-1500")] $ \(on, script) -> do
                (_, out) <- shTry lab on script
                hPutStrLn stderr ("salmon-mail-sending lab, " <> on <> ":\n" <> out)

-------------------------------------------------------------------------------

{- | gcloud's @dns record-sets@ as far as salmon uses it, a file per record set.
As the real one: @create@ refuses one that exists, @update@ one that does not.
-}
fakeGcloud :: FilePath -> String
fakeGcloud state =
    unlines
        [ "#!/bin/sh"
        , "[ \"$1 $2\" = 'dns record-sets' ] || { echo \"unexpected: $*\" >&2; exit 2; }"
        , "verb=$3; name=$4; ttl=; type=; data="
        , "while [ $# -gt 0 ]; do"
        , "  case $1 in --type) type=$2; shift ;; --ttl) ttl=$2; shift ;; --rrdatas=*) data=${1#--rrdatas=} ;; esac"
        , "  shift"
        , "done"
        , "f='" <> state <> "'/$name$type"
        , "echo \"$verb $type $name\" >>'" <> state <> "/../calls'"
        , "case $verb in"
        , "  describe) cat \"$f\" 2>/dev/null || { echo 'not found' >&2; exit 1; } ;;"
        , "  delete) rm \"$f\" ;;"
        , "  create) [ ! -e \"$f\" ] || { echo 'already exists' >&2; exit 1; } ;;"
        , "  update) [ -e \"$f\" ] || { echo 'not found' >&2; exit 1; } ;;"
        , "esac"
        , "case $verb in create|update)"
        , "  DATA=$data TTL=$ttl awk 'BEGIN {"
        , "    d = ENVIRON[\"DATA\"]; sep = \",\""
        , "    if (substr(d, 1, 1) == \"^\") { n = index(substr(d, 2), \"^\"); sep = substr(d, 2, n - 1); d = substr(d, n + 2) }"
        , "    printf \"{\\\"ttl\\\": %s, \\\"rrdatas\\\": [\", ENVIRON[\"TTL\"]"
        , "    while (1) {"
        , "      n = index(d, sep); one = n ? substr(d, 1, n - 1) : d"
        , "      out = \"\"; for (i = 1; i <= length(one); i++) { c = substr(one, i, 1); out = out (c == \"\\\\\" || c == \"\\\"\" ? \"\\\\\" : \"\") c }"
        , "      printf \"\\\"%s\\\"\", out"
        , "      if (!n) break"
        , "      printf \", \"; d = substr(d, n + length(sep))"
        , "    }"
        , "    print \"]}\" }' >\"$f\" ;;"
        , "esac"
        ]

-- | Runs salmon-mail-sending with that gcloud first on its PATH, on a directory of record sets.
withGcloud :: ((String -> MailDns -> IO (Bool, String)) -> FilePath -> IO a) -> IO a
withGcloud act = withSystemTempDirectory "salmon-mail-dns" $ \dir -> do
    let sets = dir </> "sets"
        gcloud = dir </> "bin" </> "gcloud"
    createDirectory (dir </> "bin")
    createDirectory sets
    writeFile gcloud (fakeGcloud sets)
    setFileMode gcloud 0o755
    environment <- getEnvironment
    let vars = ("PATH", dir </> "bin" <> maybe "" (":" <>) (lookup "PATH" environment)) : filter ((/= "PATH") . fst) environment
        salmonHere args = readCreateProcessWithExitCode (proc "salmon-mail-sending" args){env = Just vars}
        run way d = do
            Aeson.encodeFile (dir </> "mail.json") (declared "192.0.2.53"){mail_dns = d}
            (configured, directive, why) <- salmonHere ["config", "google-dns", "--file", dir </> "mail.json"] ""
            assertEqual why ExitSuccess configured
            (code, out, err) <- salmonHere ["run", way] directive
            pure (code == ExitSuccess, out <> err)
    act run sets

-- | The texts at the domain's own name.
heldAt :: FilePath -> IO [Text]
heldAt sets = do
    there <- listDirectory sets
    if "app.lab.test.TXT" `notElem` there
        then pure []
        else do
            parsed <- CloudDns.parseRecordDescribe . LByteString.toStrict <$> LByteString.readFile (sets </> "app.lab.test.TXT")
            either assertFailure (pure . sort . map CloudDns.txtContent . (.describedRrdatas)) parsed

google :: [TestTree]
google =
    [ testCase "written, changed only when told, and taken out again without what is somebody else's" $
        withGcloud $ \run sets -> do
            let g = inGoogle
                proof = "verification=ab, c; \"d\""
                spf = "v=spf1 include:spf.provider.lab.test ~all"
                changed = g{dns_spf = ["include:spf.provider.lab.test", "ip4:192.0.2.1"], dns_other_texts = [proof]}
                spf2 = "v=spf1 include:spf.provider.lab.test ip4:192.0.2.1 ~all"
                yes what (ok, out) = assertBool (what <> ": " <> out) ok
                no what (ok, out) = assertBool (what <> ": " <> out) (not ok)
            run "up" g >>= yes "first"
            (sort <$> listDirectory sets) >>= assertEqual "" ["_dmarc.app.lab.test.TXT", "app.lab.test.TXT", "s2._domainkey.app.lab.test.CNAME"]
            heldAt sets >>= assertEqual "" [spf]
            -- somebody adds a text of theirs
            LByteString.writeFile (sets </> "app.lab.test.TXT") (Aeson.encode (object ["ttl" .= (300 :: Int), "rrdatas" .= map CloudDns.txtRdata [spf, proof]]))
            refused <- run "up" g
            no "it is not declared" refused
            assertBool (snd refused) ("verification=ab" `isInfixOf` snd refused)
            heldAt sets >>= assertEqual "nothing changed" (sort [spf, proof])
            run "up" g{dns_other_texts = [proof]} >>= yes "declared to stay"
            -- a change of our own text has to be told too
            run "up" changed >>= no "the old SPF text is not declared any more"
            heldAt sets >>= assertEqual "nothing changed" (sort [spf, proof])
            run "up" changed{dns_replaces = [spf]} >>= yes "told"
            heldAt sets >>= assertEqual "" (sort [spf2, proof])
            run "down" changed >>= yes "down"
            heldAt sets >>= assertEqual "somebody else's is still there" [proof]
            listDirectory sets >>= assertEqual "ours are gone" ["app.lab.test.TXT"]
            run "down" changed >>= yes "down again"
    , testCase "an SPF text that is there and not declared: refused, and both are shown" $
        withGcloud $ \run sets -> do
            LByteString.writeFile (sets </> "app.lab.test.TXT") (Aeson.encode (object ["ttl" .= (60 :: Int), "rrdatas" .= [CloudDns.txtRdata "v=spf1 -all"]]))
            (ok, out) <- run "up" inGoogle
            assertBool out (not ok && "v=spf1 -all" `isInfixOf` out && "v=spf1 include:spf.provider.lab.test ~all" `isInfixOf` out)
            heldAt sets >>= assertEqual "" ["v=spf1 -all"]
    ]
  where
    inGoogle = (dnsAt "192.0.2.53"){dns_google = Just (GoogleZone "project" "zone" "lab.test"), dns_dkim = [Dkim "s2" Nothing (Just "s2.provider.test")]}

-------------------------------------------------------------------------------

{- | dns: microdns, zone lab.test. sender: the machine that sends, for
app.lab.test. provider and receiver: @lab.py@. fresh: a machine nothing was
done to yet, for the refusals.
-}
data Lab = Lab
    { labName :: String
    , labDns :: Text
    , labProvider :: Text
    , labKeys :: [(Text, (Text, Text))]
    -- ^ selector: the private key, the public one
    , labSaid :: IORef [String]
    -- ^ all that salmon printed on the senders
    , labCounter :: IORef Int
    }

password, password2 :: String
password = "Zq7-first-Passw0rd-x9"
password2 = "Kw3-second-Passw0rd-y8"

dnsAt :: Text -> MailDns
dnsAt server =
    MailDns
        { dns_spf = ["include:spf.provider.lab.test"]
        , dns_dkim = []
        , dns_dmarc = Dmarc "none" "dmarc@app.lab.test"
        , dns_other_texts = []
        , dns_replaces = []
        , dns_server = Just server
        , dns_google = Nothing
        }

declared :: Text -> MailSending
declared server =
    MailSending
        { mail_domain = "app.lab.test"
        , mail_provider = Provider "smtp.provider.test" 587 (Just "/etc/lab-ca.pem")
        , mail_login_file = "/etc/lab/login"
        , mail_replies = "ops@big.test"
        , mail_per_hour = 100000
        , mail_sendmail_users = ["root"]
        , mail_dns = dnsAt server
        }

withSelectors :: Lab -> [Text] -> MailSending
withSelectors lab ss = m{mail_dns = m.mail_dns{dns_dkim = [Dkim s (Just ("v=DKIM1; k=rsa; p=" <> pub)) Nothing | s <- ss, Just (_, pub) <- [lookup s lab.labKeys]]}}
  where
    m = declared lab.labDns

usual :: Lab -> MailSending
usual lab = withSelectors lab ["s1"]

podman :: [String] -> IO String
podman args = podmanWith args ""

podmanWith :: [String] -> String -> IO String
podmanWith args input = do
    (code, out, err) <- readProcessWithExitCode "podman" args input
    if code == ExitSuccess then pure out else assertFailure (unwords ("podman" : take 6 args) <> ": " <> show code <> "\n" <> out <> err)

-- | A shell script in one of the containers.
sh :: Lab -> String -> String -> IO String
sh lab on script = podman ["exec", lab.labName <> "-" <> on, "sh", "-ec", script]

shTry :: Lab -> String -> String -> IO (Bool, String)
shTry lab on script = do
    (code, out, err) <- readProcessWithExitCode "podman" ["exec", lab.labName <> "-" <> on, "sh", "-ec", script] ""
    pure (code == ExitSuccess, out <> err)

put :: Lab -> String -> FilePath -> LByteString.ByteString -> IO ()
put lab on path content = void (podmanWith ["exec", "-i", lab.labName <> "-" <> on, "sh", "-ec", "umask 077; cat >" <> path] (LChar8.unpack content))

startLab :: IO (Either String Lab)
startLab = do
    given <- lookupEnv "SALMON_TEST_MICRODNS_BIN"
    microdns <- maybe (findExecutable "microdns") (pure . Just) given
    found <- (<> [("microdns", microdns)]) <$> mapM (\b -> (,) b <$> findExecutable b) ["podman", "salmon-mail-sending", "salmon-microdns-zone"]
    case [b | (b, Nothing) <- found] of
        b : _ -> pure (Left ("`" <> b <> "` not found on PATH" <> (if b == "microdns" then ", nor named by SALMON_TEST_MICRODNS_BIN" else "")))
        [] -> do
            built <- buildImage
            case built of
                Left why -> pure (Left why)
                Right () -> do
                    pid <- getProcessID
                    let name = "salmon-mail-" <> show pid
                        binaries = concat [["-v", path <> ":/opt/" <> b <> ":ro"] | (b, Just path) <- drop 1 found]
                    (runs, _, why) <- readProcessWithExitCode "podman" (["run", "--rm", "--network", "none"] <> binaries <> [image, "sh", "-ec", "/opt/salmon-mail-sending config --help; /opt/salmon-microdns-zone config --help; ! ldd /opt/microdns | grep 'not found' >&2"]) ""
                    if runs /= ExitSuccess
                        then pure (Left ("the binaries do not run in a Debian 13 container (" <> takeWhile (/= '\n') why <> ")"))
                        else do
                            made <- try (makeLab name binaries)
                            case made of
                                Right lab -> pure (Right lab)
                                Left (e :: SomeException) -> removeAll name >> assertFailure (show e)

buildImage :: IO (Either String ())
buildImage = do
    context <- makeAbsolute "test/mail"
    (built, out, err) <- readProcessWithExitCode "podman" ["build", "-q", "-t", image, context] ""
    pure (if built == ExitSuccess then Right () else Left ("the image of test/mail cannot be built: " <> unwords (lines (out <> err))))

image :: String
image = "localhost/salmon-test-mail-lab"

makeLab :: String -> [String] -> IO Lab
makeLab name binaries = do
    -- no way out, and its own DNS (which knows the containers) has nobody else to ask
    void (podman ["network", "create", "--internal", "--dns", "127.0.0.9", name])
    let start on more command = void (podman (["run", "-d", "--name", name <> "-" <> on, "--network", name] <> more <> [image] <> command))
        machine on = start on (["--cap-add", "SYS_ADMIN", "--security-opt", "unmask=ALL"] <> binaries) []
        address on = Text.pack . trim <$> podman ["inspect", "-f", "{{range .NetworkSettings.Networks}}{{.IPAddress}}{{end}}", name <> "-" <> on]
    mapM_ machine ["dns", "sender", "fresh"]
    start "provider" ["--network-alias", "smtp.provider.test"] ["sleep", "infinity"]
    start "receiver" [] ["sleep", "infinity"]
    dns <- address "dns"
    provider <- address "provider"
    receiver <- address "receiver"
    said <- newIORef []
    counter <- newIORef 0
    let bare = Lab name dns provider [] said counter
    -- the authority, the provider's certificate, and two that are wrong
    void . sh bare "provider" $
        unlines
            [ "mkdir -p /lab/certs; cd /lab/certs"
            , "authority() { openssl req -x509 -newkey rsa:2048 -nodes -days 30 -subj \"/CN=$1\" -keyout $1.key -out $1.pem; }"
            , "leaf() { openssl req -newkey rsa:2048 -nodes -subj /CN=$2 -keyout $1-leaf.key -out $1.csr"
            , "  printf \"subjectAltName=DNS:$2\" >$1.ext; openssl x509 -req -in $1.csr -CA $3.pem -CAkey $3.key -CAcreateserial -days 30 -extfile $1.ext -out $1-leaf.pem; }"
            , "authority lab-ca; authority other-ca"
            , "leaf good smtp.provider.test lab-ca; leaf stranger smtp.provider.test other-ca; leaf name elsewhere.test lab-ca"
            , "cp good-leaf.pem /lab/cert.pem; cp good-leaf.key /lab/key.pem"
            ]
    ca <- sh bare "provider" "cat /lab/certs/lab-ca.pem"
    keys <- mapM (\s -> (,) s <$> newKey bare) ["s1", "s2"]
    let lab = bare{labKeys = keys}
    forM_ ["sender", "fresh"] $ \on -> do
        void (sh lab on "mkdir -p /etc/lab; systemctl is-system-running --wait || true")
        put lab on "/etc/lab-ca.pem" (LChar8.pack ca)
        void (sh lab on "chmod 644 /etc/lab-ca.pem")
        setLogin lab on password
    void (sh lab "dns" "systemctl is-system-running --wait || true")
    publish lab (usual lab)
    void (sh lab "receiver" ("mkdir -p /lab; echo 'nameserver " <> Text.unpack dns <> "' >/etc/resolv.conf"))
    providerLogin lab password
    signWith lab "s1"
    void (podman ["exec", "-d", name <> "-receiver", "sh", "-c", "exec python3 /usr/local/lib/lab.py receiver /lab 2>>/lab/err"])
    void (sh lab "provider" ("echo " <> Text.unpack receiver <> " >/lab/receiver"))
    providerOn lab
    awaiting "the receiver" (not . null <$> events lab "receiver" "ready")
    pure lab

newKey :: Lab -> IO (Text, Text)
newKey lab = do
    private <- sh lab "provider" "openssl genrsa -traditional 2048"
    public <- podmanWith ["exec", "-i", lab.labName <> "-provider", "sh", "-ec", "openssl rsa -pubout -outform DER | base64 -w0"] private
    pure (Text.pack private, Text.pack (trim public))

stopLab :: Either String Lab -> IO ()
stopLab = either (const (pure ())) (removeAll . labName)

removeAll :: String -> IO ()
removeAll name = do
    void (readProcessWithExitCode "podman" (["rm", "-f", "-t", "0", "-v"] <> [name <> "-" <> on | on <- ["dns", "sender", "fresh", "provider", "receiver"]]) "")
    void (readProcessWithExitCode "podman" ["network", "rm", "-f", name] "")

-------------------------------------------------------------------------------
-- the other side

setLogin :: Lab -> String -> String -> IO ()
setLogin lab on p = put lab on "/etc/lab/login" (LChar8.pack ("apikey:" <> p <> "\n"))

providerLogin :: Lab -> String -> IO ()
providerLogin lab p = put lab "provider" "/lab/login" (LChar8.pack ("apikey:" <> p <> "\n"))

signWith :: Lab -> Text -> IO ()
signWith lab s = put lab "provider" "/lab/signing.json" (Aeson.encode (object ["domain" .= ("app.lab.test" :: Text), "selector" .= s, "key" .= fmap fst (lookup s lab.labKeys)]))

useCertificate :: Lab -> String -> IO ()
useCertificate lab which = void (sh lab "provider" ("cp /lab/certs/" <> which <> "-leaf.pem /lab/cert.pem; cp /lab/certs/" <> which <> "-leaf.key /lab/key.pem"))

providerOn, providerOff :: Lab -> IO ()
providerOn lab = do
    before <- length <$> events lab "provider" "ready"
    void (podman ["exec", "-d", lab.labName <> "-provider", "sh", "-c", "echo $$ >/lab/pid; exec python3 /usr/local/lib/lab.py provider /lab $(cat /lab/receiver) 2>>/lab/err"])
    awaiting "the provider" ((> before) . length <$> events lab "provider" "ready")
providerOff lab = void (sh lab "provider" "p=$(cat /lab/pid); kill $p; while [ -e /proc/$p/exe ] && kill -0 $p 2>/dev/null; do sleep 0.1; done")

without :: Lab -> IO a -> IO a
without lab = bracket_ (providerOff lab) (providerOn lab)

finallyDo :: IO a -> IO () -> IO a
finallyDo act after_ = bracket_ (pure ()) after_ act

-- | The zone in microdns: this declaration's records, and the provider's own.
publish :: Lab -> MailSending -> IO ()
publish lab m = publishOnly lab (mailRecords m.mail_domain m.mail_dns)

publishOnly :: Lab -> [DnsRecord] -> IO ()
publishOnly lab rs = do
    put lab "dns" "/root/records.json" (Aeson.encode (rs <> [DnsRecord "spf.provider.lab.test" TXT ("v=spf1 ip4:" <> lab.labProvider <> " -all")]))
    void . sh lab "dns" $
        "/opt/salmon-microdns-zone config zone --domain lab.test --nameserver ns.lab.test --address "
            <> Text.unpack lab.labDns
            <> " --microdns-bin /opt/microdns --records /root/records.json >/root/zone.json; /opt/salmon-microdns-zone run up </root/zone.json"
    awaiting "microdns" (fst <$> shTry lab "dns" ("dig +time=1 +tries=1 @" <> Text.unpack lab.labDns <> " lab.test SOA | grep -q 'status: NOERROR'"))

-------------------------------------------------------------------------------
-- the sender

salmon :: Lab -> String -> String -> MailSending -> IO (Bool, String)
salmon lab on way m = do
    put lab on "/etc/lab/mail.json" (Aeson.encode m)
    r@(_, out) <- shTry lab on ("cd /etc/lab; /opt/salmon-mail-sending config server --file mail.json >server.json; /opt/salmon-mail-sending run " <> way <> " <server.json")
    modifyIORef' lab.labSaid (out :)
    pure r

up, down :: Lab -> MailSending -> IO ()
up lab m = salmon lab "sender" "up" m >>= \(ok, out) -> assertBool ("run up: " <> out) ok
down lab m = salmon lab "sender" "down" m >>= \(ok, out) -> assertBool ("run down: " <> out) ok

-- | The usual state, from whatever a case before left.
usually :: Lab -> IO ()
usually lab = do
    setLogin lab "sender" password
    up lab (usual lab)

{- | A program of the sender gives Postfix a message at 127.0.0.1:25: its
subject, new each time, and what came of it, @sent@ or the refusal.
-}
submit :: Lab -> String -> String -> IO (String, String)
submit lab = submitFrom lab "127.0.0.1"

submitFrom :: Lab -> String -> String -> String -> IO (String, String)
submitFrom lab source from to = do
    n <- atomicModifyIORef' lab.labCounter (\k -> (k + 1, k))
    let subject = "message-" <> show n <> "-"
    out <-
        podmanWith ["exec", "-i", lab.labName <> "-sender", "python3", "-", source, from, to, subject] $
            unlines
                [ "import smtplib, sys"
                , "_, source, sender, to, subject = sys.argv"
                , "lines = ['From: ' + sender, 'To: ' + to, 'Reply-To: x@elsewhere.test', 'Subject: ' + subject, '', 'hello', '']"
                , "try:"
                , "    with smtplib.SMTP('127.0.0.1', 25, source_address=(source, 0), timeout=20) as s:"
                , "        s.sendmail('program@app.lab.test', [to], '\\r\\n'.join(lines))"
                , "    print('sent')"
                , "except smtplib.SMTPRecipientsRefused as e: print(e.recipients)"
                , "except Exception as e: print(repr(e))"
                ]
    pure (subject, trim out)

send :: Lab -> IO String
send lab = do
    (subject, r) <- submit lab "App <program@app.lab.test>" "user@big.test"
    assertEqual "Postfix takes it" "sent" r
    pure subject

flush :: Lab -> IO ()
flush lab = void (sh lab "sender" "postqueue -f")

queued :: Lab -> IO [String]
queued lab = filter (not . null) . lines <$> sh lab "sender" "postqueue -j"

events :: Lab -> String -> Text -> IO [Value]
events lab on what = do
    out <- sh lab on "cat /lab/log.jsonl 2>/dev/null || true"
    pure [v | Just v <- map (Aeson.decode . LChar8.pack) (lines out), field "what" v == String what]

field :: Text -> Value -> Value
field k v = case v of
    Object o -> fromMaybe Null (KeyMap.lookup (Key.fromText k) o)
    _ -> Null

about :: String -> [Value] -> [Value]
about subject = filter (\v -> case field "message" v of String t -> Text.pack subject `Text.isInfixOf` t; _ -> False)

-- | Waits until the receiver has the message, then a little longer: it is there once.
arrives :: Lab -> String -> IO Value
arrives lab subject = do
    awaiting ("the arrival of " <> subject) (not . null . about subject <$> events lab "receiver" "received")
    awaiting "an empty queue" (null <$> queued lab)
    flush lab
    threadDelay 1000000
    got <- about subject <$> events lab "receiver" "received"
    case got of
        [one] -> pure one
        _ -> assertFailure ("arrived " <> show (length got) <> " times")

awaiting :: String -> IO Bool -> IO ()
awaiting what ask = go (200 :: Int)
  where
    go n = do
        ok <- ask
        unless ok $ do
            when (n == 0) (assertFailure ("waited a minute for " <> what))
            threadDelay 300000
            go (n - 1)

-- | A message waits in the queue, for this reason.
deferred :: Lab -> String -> IO ()
deferred lab reason = awaiting ("a message to wait: " <> reason) (any (reason `isInfixOf`) <$> queued lab)

-- | Postfix's master process and when it started: another one after a restart.
incarnation :: Lab -> IO String
incarnation lab = sh lab "sender" "p=$(tr -d ' ' </var/spool/postfix/pid/master.pid); echo $p $(cut -d' ' -f22 /proc/$p/stat)"

verdictPasses :: Value -> IO ()
verdictPasses got = do
    let verdict = case field "verdict" got of String t -> t; _ -> ""
    forM_ ["spf=pass", "dkim=pass", "dmarc=pass"] $ \w -> assertBool (Text.unpack verdict) (w `Text.isInfixOf` verdict)

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

-------------------------------------------------------------------------------

cases :: [(String, Lab -> IO ())]
cases =
    [ ("a record is missing, or another's: run up names it, and Postfix is not even set up", missingRecords)
    , ("a machine whose mail server is somebody else's is refused and left as it was", foreignServers)
    , ("a message arrives, logged in, over checked TLS; the receiver says pass for SPF, DKIM and DMARC", arrival)
    , ("a wrong certificate: nothing is said, the login neither, and the message waits for a right one", wrongCertificate)
    , ("the provider is off for a while: the message waits, then arrives once", providerAway)
    , ("nobody else can give it mail: not another container, not another address", closed)
    , ("a second run up restarts nothing; a changed password restarts Postfix, and works", restarts)
    , ("a unit that is active while Postfix does not run is a failure", silentUnit)
    , ("a refused message is told to the declared address, and a notice nobody takes ends there", bounces)
    , ("not in another domain's name; sendmail only for whom it is declared", names)
    , ("no more than the limit", limits)
    , ("a DKIM key of 2048 bits comes back from microdns whole", longKey)
    , ("changing the DKIM selector: whoever is answered finds the key in use, at every moment", rotation)
    , ("run down keeps a queue that is not empty, and the next run up sends it", downKeepsQueue)
    , ("the login, or a digest of it, is in nothing that salmon or the services said", secrets)
    ]

missingRecords :: Lab -> IO ()
missingRecords lab = flip finallyDo (publish lab m) $ do
    publishOnly lab [r | r <- rs, r.record_name /= "s1._domainkey.app.lab.test"]
    fails "TXT s1._domainkey.app.lab.test is missing"
    publishOnly lab [if r.record_name == "app.lab.test" then r{record_value = "v=spf1 include:spf.else.test -all"} else r | r <- rs]
    fails "TXT app.lab.test"
  where
    m = usual lab
    rs = mailRecords m.mail_domain m.mail_dns
    fails why = do
        (ok, out) <- salmon lab "fresh" "up" m
        assertBool out (not ok && why `isInfixOf` out)
        (configured, _) <- shTry lab "fresh" "test -e /etc/postfix/main.cf"
        assertBool "no settings" (not configured)
        listening <- sh lab "fresh" "ss -ltnH"
        assertBool listening (not (":25 " `isInfixOf` listening))

foreignServers :: Lab -> IO ()
foreignServers lab = do
    void (sh lab "fresh" "mkdir -p /etc/postfix; echo 'myhostname = theirs.test' >/etc/postfix/main.cf")
    refusedWith "was not written by salmon"
    (_, out) <- salmon lab "fresh" "down" (usual lab)
    kept <- sh lab "fresh" "cat /etc/postfix/main.cf"
    assertEqual out "myhostname = theirs.test\n" kept
    void (sh lab "fresh" "sed -i '1i # Written by salmon for: receiving mail for lab.test' /etc/postfix/main.cf")
    refusedWith "receiving mail for lab.test"
    -- a run down for a domain that is not here stops nothing
    void (sh lab "fresh" "echo 'postfix postfix/main_mailer_type select No configuration' | debconf-set-selections; DEBIAN_FRONTEND=noninteractive apt-get install -y -q postfix; systemctl restart postfix; postfix status")
    (_, out2) <- salmon lab "fresh" "down" (usual lab)
    (stillUp, why) <- shTry lab "fresh" "postfix status"
    assertBool (out2 <> why) stillUp
    -- another mail server, on a machine without Postfix
    void (sh lab "fresh" "systemctl stop postfix; rm /etc/postfix/main.cf; if test -e /usr/sbin/postconf; then DEBIAN_FRONTEND=noninteractive apt-get purge -y -q postfix; fi; ln -sf /bin/true /usr/sbin/sendmail")
    refusedWith "another mail server"
    (installed, _) <- shTry lab "fresh" "test -e /usr/sbin/postconf"
    assertBool "Postfix was not installed" (not installed)
  where
    refusedWith why = do
        (ok, out) <- salmon lab "fresh" "up" (usual lab)
        assertBool out (not ok && why `isInfixOf` out)

arrival :: Lab -> IO ()
arrival lab = do
    usually lab
    before <- length <$> events lab "provider" "said"
    subject <- send lab
    got <- arrives lab subject
    verdictPasses got
    assertEqual "the envelope is the domain's" (String "bounces@app.lab.test") (field "sender" got)
    let message = case field "message" got of String t -> Text.replace "\r" "" t; _ -> ""
    assertEqual "replies" ["Reply-To: ops@big.test"] (filter ("Reply-To:" `Text.isPrefixOf`) (Text.lines message))
    assertBool "the name is the program's" ("From: App <program@app.lab.test>" `Text.isInfixOf` message)
    accepted <- about subject <$> events lab "provider" "accepted"
    assertEqual "over TLS, logged in" [(Bool True, Bool True)] [(field "tls" v, field "login" v) | v <- accepted]
    said <- drop before <$> events lab "provider" "said"
    assertEqual "before TLS" [String "EHLO", String "STARTTLS"] [field "word" v | v <- said, field "tls" v == Bool False]

wrongCertificate :: Lab -> IO ()
wrongCertificate lab = do
    usually lab
    forM_ ["stranger", "name"] $ \which -> do
        subject <- withCertificate which $ do
            before <- length <$> events lab "provider" "said"
            s <- send lab
            deferred lab "Server certificate not verified"
            said <- drop before <$> events lab "provider" "said"
            assertEqual (which <> ": what the provider heard") [String "EHLO", String "STARTTLS"] (map (field "word") said)
            pure s
        flush lab
        arrives lab subject
  where
    withCertificate which = bracket_ (providerOff lab >> useCertificate lab which >> providerOn lab) (providerOff lab >> useCertificate lab "good" >> providerOn lab)

providerAway :: Lab -> IO ()
providerAway lab = do
    usually lab
    subject <- without lab $ do
        s <- send lab
        deferred lab "Connection refused"
        flush lab
        threadDelay 2000000
        length <$> queued lab >>= assertEqual "it waits" 1
        pure s
    flush lab
    void (arrives lab subject)

closed :: Lab -> IO ()
closed lab = do
    usually lab
    address <- trim <$> sh lab "sender" "hostname -I"
    listening <- filter (":25" `isInfixOf`) . map (concat . take 1 . drop 3 . words) . lines <$> sh lab "sender" "ss -ltnH"
    assertEqual "listens" ["127.0.0.1:25"] listening
    (reached, _) <- shTry lab "receiver" ("nc -z -w 3 " <> address <> " 25")
    assertBool "another container reaches port 25" (not reached)
    -- so that the refusal above means something
    (control, why) <- shTry lab "receiver" ("nc -z -w 3 " <> Text.unpack lab.labProvider <> " 587")
    assertBool ("another container reaches nothing at all: " <> why) control
    (_, other) <- submitFrom lab "127.0.0.2" "a@app.lab.test" "user@big.test"
    assertBool other ("554" `isInfixOf` other)

restarts :: Lab -> IO ()
restarts lab = do
    usually lab
    first <- incarnation lab
    up lab (usual lab)
    second <- incarnation lab
    assertEqual "the same Postfix" first second
    setLogin lab "sender" password2
    providerLogin lab password2
    finallyDo
        ( do
            up lab (usual lab)
            third <- incarnation lab
            assertBool "restarted" (third /= second)
            up lab (usual lab)
            incarnation lab >>= assertEqual "once" third
            send lab >>= void . arrives lab
        )
        (providerLogin lab password >> usually lab)

{- | What @postfix.service@ is up to Debian 12: a wrapper around @\/bin\/true@,
active whatever became of Postfix.
-}
silentUnit :: Lab -> IO ()
silentUnit lab = do
    usually lab
    finallyDo
        ( do
            void . sh lab "sender" $
                "systemctl stop postfix; printf '[Service]\\nType=oneshot\\nRemainAfterExit=yes\\nExecStart=/bin/true\\n' >/etc/systemd/system/postfix.service; systemctl daemon-reload"
            -- once when up starts the unit, once when it finds it active
            forM_ [1, 2 :: Int] $ \_ -> do
                (ok, out) <- salmon lab "sender" "up" (usual lab)
                assertBool out (not ok && "Postfix does not run" `isInfixOf` out)
                active <- trim <$> sh lab "sender" "systemctl is-active postfix"
                assertEqual "" "active" active
        )
        (void (sh lab "sender" "systemctl stop postfix; rm /etc/systemd/system/postfix.service; systemctl daemon-reload") >> usually lab)

bounces :: Lab -> IO ()
bounces lab = do
    usually lab
    (subject, r) <- submit lab "program@app.lab.test" "nobody@big.test"
    assertEqual "" "sent" r
    awaiting "the notice" (not . null . notices subject <$> events lab "receiver" "received")
    told <- notices subject <$> events lab "receiver" "received"
    assertEqual "to the declared address, once" [Aeson.toJSON ["ops@big.test" :: Text]] (map (field "to") told)
    -- and when nobody takes the notice
    up lab (usual lab){mail_replies = "nobody@big.test"}
    before <- length <$> events lab "provider" "said"
    (_, r2) <- submit lab "program@app.lab.test" "nobody@big.test"
    assertEqual "" "sent" r2
    threadDelay 5000000
    awaiting "an empty queue" (null <$> queued lab)
    mails <- length . filter ((== String "MAIL") . field "word") . drop before <$> events lab "provider" "said"
    assertBool ("the message, a notice, and no loop: " <> show mails) (mails >= 1 && mails <= 3)
    usually lab
  where
    notices subject vs = [v | v <- about subject vs, field "sender" v == String ""]

names :: Lab -> IO ()
names lab = do
    usually lab
    forM_ ["a@evil.test", "\"x@app.lab.test\" <a@evil.test>", "a@app.lab.test.evil.test", "a@evil.test (b@app.lab.test)"] $ \from -> do
        (_, r) <- submit lab from "user@big.test"
        assertBool (from <> ": " <> r) ("the From address must be at app.lab.test" `isInfixOf` r)
    (byRoot, why) <- sendmail "0"
    assertBool why byRoot
    awaiting "root's message" (not . null . about "by-sendmail" <$> events lab "receiver" "received")
    (byOther, refusal) <- sendmail "65534"
    assertBool refusal (not byOther && "not allowed to submit mail" `isInfixOf` refusal)
  where
    sendmail who = shTry lab "sender" ("printf 'Subject: by-sendmail\\n\\nhello\\n' | setpriv --reuid " <> who <> " --clear-groups /usr/sbin/sendmail user@big.test")

limits :: Lab -> IO ()
limits lab = do
    up lab (usual lab){mail_per_hour = 3}
    rs <- mapM (const (snd <$> submit lab "a@app.lab.test" "user@big.test")) [1 .. 4 :: Int]
    assertEqual "three" ["sent", "sent", "sent"] (take 3 rs)
    assertBool (last rs) ("450" `isInfixOf` last rs)
    usually lab

longKey :: Lab -> IO ()
longKey lab = do
    publish lab (usual lab)
    out <- sh lab "receiver" ("dig +short @" <> Text.unpack lab.labDns <> " TXT s1._domainkey.app.lab.test")
    let wanted = [r.record_value | r <- mailRecords "app.lab.test" (usual lab).mail_dns, r.record_name == "s1._domainkey.app.lab.test"]
    assertEqual "longer than one string" [True] (map ((> 255) . Text.length) wanted)
    assertEqual "" wanted [CloudDns.txtContent (Text.pack l) | l <- lines out]

{- | Someone asks for both keys all the time, from before the change until after
it. An answer without the key that signs is the gap that may not be. No answer
at all is something else: microdns starts again for a new zone, and a resolver
asks again; those are counted and printed.
-}
rotation :: Lab -> IO ()
rotation lab = do
    publish lab (withSelectors lab ["s1"])
    usually lab
    void (sh lab "receiver" "rm -f /lab/stop /lab/polls /lab/done /lab/use")
    void (podman ["exec", "-d", lab.labName <> "-receiver", "python3", "-c", poller])
    finallyDo
        ( do
            passes
            change ["s1", "s2"]
            passes
            use "s2"
            passes
            change ["s2"]
            passes
            void (sh lab "receiver" "touch /lab/stop")
            awaiting "the last question" (fst <$> shTry lab "receiver" "test -e /lab/done")
            polls <- map words . lines <$> sh lab "receiver" "cat /lab/polls"
            let answered = [p | p <- polls, "silent" `notElem` p]
            hPutStrLn stderr ("salmon-mail-sending lab: both selectors were asked for " <> show (length polls) <> " times, " <> show (length polls - length answered) <> " without an answer, while microdns was started again")
            assertBool "asked often enough" (length answered > 100)
            assertEqual "answers without the key in use" [] [p | p@(inUse : there) <- answered, inUse `notElem` there]
            assertBool "both were there for a while" (any ((== 3) . length) answered)
        )
        (void (sh lab "receiver" "touch /lab/stop") >> signWith lab "s1" >> publish lab (usual lab) >> usually lab)
  where
    passes = send lab >>= arrives lab >>= verdictPasses
    change ss = publish lab (withSelectors lab ss) >> up lab (withSelectors lab ss)
    use s = signWith lab s >> void (sh lab "receiver" ("printf " <> Text.unpack s <> " >/lab/use.new; mv /lab/use.new /lab/use"))
    poller =
        unlines
            [ "import os, time, dns.message, dns.query, dns.rcode"
            , "server = open('/etc/resolv.conf').read().split()[1]"
            , "def there(s):"
            , "    try: a = dns.query.udp(dns.message.make_query(s + '._domainkey.app.lab.test', 'TXT'), server, timeout=0.5)"
            , "    except Exception: return 'silent'"
            , "    if a.rcode() not in (dns.rcode.NOERROR, dns.rcode.NXDOMAIN): return 'silent'"
            , "    return s if a.answer else ''"
            , "def in_use():"
            , "    try: return open('/lab/use').read()"
            , "    except OSError: return 's1'"
            , "with open('/lab/polls', 'w') as out:"
            , "    while not os.path.exists('/lab/stop'):"
            , "        a, s1, s2, b = in_use(), there('s1'), there('s2'), in_use()"
            , "        if a == b: print(a, s1, s2, file=out, flush=True)"
            , "        time.sleep(0.02)"
            , "open('/lab/done', 'w')"
            ]

downKeepsQueue :: Lab -> IO ()
downKeepsQueue lab = do
    usually lab
    -- of another domain, first: it finds the same paths and the same service
    before <- incarnation lab
    down lab (usual lab){mail_domain = "other.lab.test"}
    incarnation lab >>= assertEqual "another domain's run down" before
    void (sh lab "sender" "test -s /etc/postfix/salmon-login && test -s /etc/postfix/salmon-headers && test -s /etc/postfix/main.cf")
    subject <- without lab $ do
        s <- send lab
        deferred lab "Connection refused"
        down lab (usual lab)
        left <- lines <$> sh lab "sender" "ls /etc/postfix; systemctl is-active postfix || true"
        assertEqual "removed" [] [f | f <- ["main.cf", "salmon-login", "salmon-headers"], f `elem` left]
        assertBool (unwords left) ("inactive" `elem` left)
        kept <- sh lab "sender" ("grep -rl " <> s <> " /var/spool/postfix/deferred | wc -l")
        assertEqual "the queue" "1" (trim kept)
        down lab (usual lab)
        pure s
    usually lab
    flush lab
    void (arrives lab subject)

secrets :: Lab -> IO ()
secrets lab = do
    usually lab
    mode <- trim <$> sh lab "sender" "stat -c '%U %G %a' /etc/postfix/salmon-login"
    assertEqual "" "root root 600" mode
    forM_ ["tree", "dag"] $ \way -> salmon lab "sender" way (usual lab) >>= \(ok, out) -> assertBool out ok
    -- a login that cannot be used is refused without being quoted
    put lab "sender" "/etc/lab/login" (LChar8.pack (password <> "\n"))
    (ok, why) <- salmon lab "sender" "up" (usual lab)
    assertBool why (not ok && "is not USER:PASSWORD" `isInfixOf` why)
    usually lab
    said <- concat <$> readIORef lab.labSaid
    logs <- sh lab "sender" "journalctl --no-pager; cat /etc/postfix/main.cf /etc/postfix/salmon-headers /etc/lab/server.json; systemctl show postfix; ps axeww"
    digests <- concat <$> mapM (digestsOf lab) [p' <> end | p <- [password, password2], p' <- [p, "apikey:" <> p, "[smtp.provider.test]:587 apikey:" <> p], end <- ["", "\n"]]
    assertEqual "digests to look for" (12 * 11) (length (filter ((>= 16) . length) digests))
    assertBool "something was said" (length said > 1000 && length logs > 1000)
    assertEqual "" [] [take 6 w | w <- [password, password2] <> map (take 10) (digests <> map (map urlSafe) digests), w `isInfixOf` said || w `isInfixOf` logs]
  where
    -- salmon's own fingerprints are twelve characters of this
    urlSafe c = case c of '+' -> '-'; '/' -> '_'; _ -> c

-- | A text in base64, and its digests in hexadecimal and base64.
digestsOf :: Lab -> String -> IO [String]
digestsOf lab = fmap lines . podmanWith ["exec", "-i", lab.labName <> "-provider", "sh", "-ec", "cat >/tmp/x; base64 -w0 /tmp/x; echo; for h in md5 sha1 sha256 sha512 blake2b512; do openssl dgst -$h -r /tmp/x | cut -d' ' -f1; openssl dgst -$h -binary /tmp/x | base64 -w0; echo; done; rm /tmp/x"]
