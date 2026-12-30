{- | "SreBox.MailStack" as a whole (Layer 2, rootless podman): one @run up@ of
@salmon-mail-server config stack@ on a machine with nothing on it, with the
real Postgres, Postfix, Dovecot, rspamd and policyd-rate-limit from Debian.

The program is @test\/mail\/program.py@, a stand-in for projectz's server; no
part of projectz is here. gcloud is the stand-in of "Test.MailSendingLabSpec",
and what it is told is served by a real microdns. The rest is the closed
network of "Test.MailServerLabSpec", whose machine @fresh@ this one is about.
-}
module Test.MailStackLabSpec (tests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (SomeException, bracket, onException, try)
import Control.Monad (forM, forM_, forever, void, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.ByteString.Lazy.Char8 as LChar8
import Data.IORef
import Data.List (isInfixOf, isSuffixOf, nub, sort, stripPrefix)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.IO (hPutStrLn, stderr)
import Test.Tasty (TestTree, inOrderTestGroup, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Builtin.Nodes.DnsAnswers (DnsRecord (..), RecordKind (..))
import qualified Salmon.Builtin.Nodes.Gcp.CloudDns as CloudDns
import SreBox.MailSending.Dns
import SreBox.MailServer hiding (Report)
import SreBox.MailStack

import Test.MailSendingLabSpec (Lab (..), awaiting, digestsOf, fakeGcloud, put, sh, shTry, trim)
import Test.MailServerLabSpec (Net (..), arrives, messageOf, names, passes, publishOnly, reversed, startNet, stopNet, tries, usual, usualNames, with)

tests :: TestTree
tests =
    testGroup
        "salmon-mail-stack"
        [ withResource (startNet "salmon-mailstack-" >>= traverse prepared) stopNet $ \get ->
            inOrderTestGroup "a program, its database and its mail server, in containers with no way out (Layer 2)" [testCase name (get >>= either skipped (told act)) | (name, act) <- cases]
        ]
  where
    skipped why = hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
    told :: (Net -> IO ()) -> Net -> IO ()
    told act net =
        act net `onException` do
            (_, out) <- shTry net.lab "fresh" "journalctl --no-pager -o cat | grep -v 'systemd\\|dbus' | tail -n 60 | cut -c1-300; tail -n 20 /lab/gcloud/calls"
            hPutStrLn stderr ("salmon-mail-stack lab, fresh:\n" <> out)

-- | gcloud's stand-in, and names that lead to @fresh@; DNS has no record for mail yet.
prepared :: Net -> IO Net
prepared net =
    ( do
        names net (("mail.lab.test A", [net.netFresh]) : (reversed net.netFresh, ["mail.lab.test."]) : drop 1 (usualNames net))
        publishOnly net []
        put net.lab "fresh" "/usr/local/bin/gcloud" (LChar8.pack (fakeGcloud "/lab/gcloud/sets"))
        net <$ sh net.lab "fresh" "chmod 755 /usr/local/bin/gcloud; mkdir -p /lab/gcloud/sets"
    )
        `onException` stopNet (Right net)

stack :: Net -> Stack
stack net =
    Stack
        { stack_name = "projectz"
        , stack_command = ["/usr/bin/python3", "/usr/local/lib/program.py"]
        , stack_env = Map.fromList [("SSL_CERT_FILE", "/etc/lab-ca.pem")]
        , stack_env_file = Nothing
        , stack_variables = usualVariables
        , stack_senders = ["login@app.lab.test"]
        , stack_per_hour = 1000
        , stack_passwords = [1]
        , stack_port = 587
        , stack_mail_server = m{server_accounts = [], server_delivery = Directly (Direct [net.netFresh] "mx.big.test"), server_dns = m.server_dns{dns_google = Just (GoogleZone "project" "zone" "lab.test")}}
        }
  where
    m = usual net

service :: String
service = "salmon-app-projectz"

-- | One @run@ of the stack, while microdns gets whatever gcloud is told.
apply :: Net -> String -> Stack -> IO (Bool, String)
apply net way s = do
    put net.lab "fresh" "/etc/lab/stack.json" (Aeson.encode s)
    r@(_, out) <- bracket (forkIO served) killThread $ \_ ->
        shTry net.lab "fresh" ("cd /etc/lab; /opt/salmon-mail-server config stack --file stack.json >directive.json; /opt/salmon-mail-server run " <> way <> " <directive.json")
    modifyIORef' net.lab.labSaid (out :)
    pure r
  where
    served = do
        last_ <- newIORef []
        forever $ do
            found <- try (recordSets net)
            case found of
                Right rs -> do
                    before <- readIORef last_
                    when (rs /= before) (publishOnly net rs >> writeIORef last_ rs)
                Left (_ :: SomeException) -> pure ()
            threadDelay 500000

up :: Net -> Stack -> IO ()
up net s = apply net "up" s >>= \(ok, out) -> assertBool ("run up: " <> out) ok

-- | What is in Google's DNS, as far as the stand-in is that.
recordSets :: Net -> IO [DnsRecord]
recordSets net = do
    files <- words <$> sh net.lab "fresh" "ls /lab/gcloud/sets"
    fmap concat . forM files $ \f -> do
        content <- sh net.lab "fresh" ("cat /lab/gcloud/sets/" <> f)
        d <- either assertFailure pure (CloudDns.parseRecordDescribe (Text.encodeUtf8 (Text.pack content)))
        let kind = if ".CNAME" `isSuffixOf` f then CNAME else TXT
            name = Text.dropEnd 1 (Text.dropWhileEnd (/= '.') (Text.pack f))
        pure [DnsRecord (Text.dropWhileEnd (== '.') name) kind (CloudDns.txtContent t) | t <- d.describedRrdatas]

-- | How often the program started, from its database.
starts :: Net -> IO Int
starts net = read <$> psql net "projectz" "SELECT count(*) FROM outbox WHERE subject LIKE 'started-%'"

psql :: Net -> String -> String -> IO String
psql net db q = trim <$> sh net.lab "fresh" ("cd /; setpriv --reuid postgres --regid postgres --clear-groups psql -XAtq -v ON_ERROR_STOP=1 -d " <> db <> " -c \"" <> q <> "\"")

-- | The program writes to the receiver, from what is put in its database.
writes :: Net -> IO ()
writes net = do
    n <- atomicModifyIORef' net.lab.labCounter (\k -> (k + 1, k))
    let subject = "asked-" <> show n <> "-"
    void (psql net "projectz" ("INSERT INTO outbox (subject) VALUES ('" <> subject <> "')"))
    awaiting "the program" ((/= "waits") <$> state subject)
    state subject >>= assertEqual "what the program says" "sent"
    arrives net subject >>= passes
  where
    state s = psql net "projectz" ("SELECT state FROM outbox WHERE subject = '" <> s <> "'")

passwordOf :: Net -> IO String
passwordOf net = trim <$> sh net.lab "fresh" "cat /etc/salmon-stack/projectz/mail-password"

incarnations :: Net -> IO [String]
incarnations net = forM (service : "postfix" : "postgresql@*" : map Text.unpack unitNames) $ \u -> (\o -> u <> " " <> unwords (words o)) <$> sh net.lab "fresh" ("systemctl show -p MainPID,ActiveEnterTimestampMonotonic,NRestarts --value '" <> u <> "'")

-- | What came of a login by hand, as the program's account.
login :: Net -> String -> IO String
login net p = concatMap snd <$> tries net "client" [messageOf (Account "projectz" ["login@app.lab.test"] 1 [1] "" "") p `with` [Key.fromString "only_login" Aeson..= True]]

-------------------------------------------------------------------------------

cases :: [(String, Net -> IO ())]
cases =
    [ ("one run up on an empty machine: a message from the program is with the receiver", oneRun)
    , ("a second run up changes nothing", nothingChanged)
    , ("a changed password reaches the program with the same command, and the old one is refused", changedPassword)
    , ("a password of any characters reaches the program, on port 465 and under other names too", oddPassword)
    , ("somebody else's database, somebody else's login and half a configuration are refused", refused)
    , ("no password or digest of one is said, or can be read by others", secrets)
    , ("run down takes away what the recipe made and nothing else; run up goes on where it was", runDown)
    ]

oneRun :: Net -> IO ()
oneRun net = do
    let l = net.lab
    -- what somebody else has on this machine and in this zone
    void (sh l "fresh" "mkdir -p /etc/theirs /etc/salmon-stack/theirs; echo theirs >/etc/theirs/file; echo theirs >/etc/salmon-stack/theirs/file; printf '[Service]\\nExecStart=/bin/sleep infinity\\n' >/etc/systemd/system/theirs.service; systemctl daemon-reload; systemctl start theirs")
    put l "fresh" "/lab/gcloud/sets/other.lab.test.TXT" "{\"ttl\": 300, \"rrdatas\": [\"\\\"theirs\\\"\"]}"
    empty <- sh l "fresh" "for b in postfix dovecot rspamd psql pg_lsclusters; do command -v $b || true; done; ls /etc/salmon-mail /etc/salmon-stack/projectz /var/lib/salmon-mail 2>/dev/null || true"
    assertEqual "nothing of it is here" "" (trim empty)
    up net (stack net)
    arrives net "started-1-" >>= passes
    starts net >>= assertEqual "started once" 1
    writes net

nothingChanged :: Net -> IO ()
nothingChanged net = do
    up net (stack net)
    before <- (,,) <$> incarnations net <*> files <*> rows
    calls <- sh net.lab "fresh" "grep -vc '^describe' /lab/gcloud/calls || true"
    up net (stack net)
    up net (stack net)
    after_ <- (,,) <$> incarnations net <*> files <*> rows
    assertEqual "" before after_
    sh net.lab "fresh" "grep -vc '^describe' /lab/gcloud/calls || true" >>= assertEqual "nothing is written in DNS" calls
    starts net >>= assertEqual "started" 1
  where
    files = sh net.lab "fresh" "find /etc/salmon-stack /etc/salmon-mail /etc/postfix /etc/systemd/system /var/lib/salmon-mail /etc/postgresql -type f -exec stat -c '%n %z %U %a' {} + | sort"
    -- a row that is written again has another xmin
    rows = psql net "postgres" "SELECT oid, xmin, rolname FROM pg_authid UNION ALL SELECT oid, xmin, datname FROM pg_database ORDER BY 1"

changedPassword :: Net -> IO ()
changedPassword net = do
    let s = stack net
    old <- passwordOf net
    before <- starts net
    up net s{stack_passwords = [2, 1]}
    new <- passwordOf net
    assertBool "another password" (new /= old)
    awaiting "its start" ((== before + 1) <$> starts net)
    writes net
    mapM (login net) [old, new] >>= assertEqual "both are good" ["sent", "sent"]
    up net s{stack_passwords = [2]}
    mapM (login net) [old, new] >>= assertEqual "the old one is refused" ["AUTH 535", "sent"]
    starts net >>= assertEqual "restarted once in all" (before + 1)
    writes net
    -- at once, without a time in which both are good
    up net s{stack_passwords = [3]}
    login net new >>= assertEqual "refused" "AUTH 535"
    awaiting "its start" ((== before + 2) <$> starts net)
    writes net
    -- and the database's
    void (sh net.lab "fresh" "printf 'Another-for-the-database-1' >/etc/salmon-stack/projectz/database-password")
    up net s{stack_passwords = [3]}
    awaiting "its start" ((== before + 3) <$> starts net)
    writes net

oddPassword :: Net -> IO ()
oddPassword net = do
    put net.lab "fresh" "/etc/salmon-stack/projectz/mail-password" "Odd\"$HOME`id`\\n\\\\{host}#;'%h!=\n"
    up net s
    writes net
    given <- LChar8.pack <$> environ "SMTP_PASSWORD"
    assertEqual "to the letter" "Odd\"$HOME`id`\\n\\\\{host}#;'%h!=" given
    -- the program starts by the names it knows; the other one is what another program would read
    up net s{stack_port = 465, stack_variables = Map.insert "MAIL_URL" "smtps://{user}:{password_in_url}@{host}:{port}" usualVariables}
    environ "SMTP_TLS" >>= assertEqual "" "tls"
    environ "MAIL_URL" >>= assertEqual "" "smtps://projectz:Odd%22%24HOME%60id%60%5Cn%5C%5C%7Bhost%7D%23%3B%27%25h%21%3D@mail.lab.test:465"
    writes net
    void (sh net.lab "fresh" "rm /etc/salmon-stack/projectz/mail-password")
    -- another secret of the program, in a file of the operator's
    forM_ ["first", "second"] $ \v -> do
        put net.lab "fresh" "/etc/lab/other.env" (LChar8.pack ("OTHER_SECRET=" <> v))
        up net s{stack_env_file = Just "/etc/lab/other.env"}
        environ "OTHER_SECRET" >>= assertEqual "" v
    writes net
    up net s
  where
    s = stack net
    -- as the service's own user: root of a container may not
    environ k = concat . mapMaybe (stripPrefix (k <> "=")) . lines <$> sh net.lab "fresh" ("p=$(systemctl show -p MainPID --value " <> service <> "); setpriv --reuid $(stat -c %u /proc/$p) --regid $(stat -c %g /proc/$p) --clear-groups cat /proc/$p/environ | tr '\\0' '\\n'")

refused :: Net -> IO ()
refused net = do
    let s = stack net
        no what why s' = do
            (ok, out) <- apply net "up" s'
            assertBool (what <> ": " <> out) (not ok && why `isInfixOf` out)
        roles = psql net "postgres" "SELECT xmin, rolname, rolpassword FROM pg_authid WHERE rolname LIKE 'their%' UNION ALL SELECT xmin, datname, '' FROM pg_database WHERE datname LIKE 'their%'"
    void (psql net "postgres" "CREATE ROLE their_login LOGIN PASSWORD 'Theirs-and-not-ours'")
    void (psql net "postgres" "CREATE DATABASE their_db")
    before <- roles
    no "their login" "Postgres has the login their_login already" s{stack_name = "their-login"}
    no "their database" "Postgres has the database their_db already" s{stack_name = "their-db"}
    roles >>= assertEqual "as they were" before
    (there, _) <- shTry net.lab "fresh" "ls /etc/systemd/system/salmon-app-their* /etc/salmon-stack/their-*/environment 2>/dev/null"
    assertBool "no program" (not there)
    -- the program says no to half of it, and so does run up
    no "half a configuration" "does not stay up" s{stack_variables = Map.delete "SMTP_PASSWORD" usualVariables}
    sh net.lab "fresh" ("journalctl --no-pager -o cat -u " <> service) >>= assertBool "with the reason" . isInfixOf "half a configuration, without SMTP_PASSWORD"
    up net s
    writes net

secrets :: Net -> IO ()
secrets net = do
    let l = net.lab
        s = stack net
    up net s
    old <- passwordOf net
    up net s{stack_passwords = [2, 1]}
    ps <- (<> [old]) <$> mapM (\f -> trim <$> sh l "fresh" ("cat /etc/salmon-stack/projectz/" <> f)) ["mail-password", "database-password"]
    forM_ ["tree", "dag"] $ \way -> apply net way s >>= \(ok, out) -> assertBool out ok
    sh l "fresh" "stat -c '%n %U %G %a' /etc/salmon-stack/projectz/*" >>= assertEqual "" ["/etc/salmon-stack/projectz/" <> f | f <- ["database-password root root 600", "environment root root 600", "mail-password root root 400"]] . lines
    said <- concat <$> readIORef l.labSaid
    logs <- sh l "fresh" "journalctl --no-pager; cat /etc/lab/directive.json /var/log/postgresql/*; systemctl show 'postfix*' 'salmon-*'; systemctl cat 'salmon-*'; ps axww; cat /lab/gcloud/calls"
    -- everything that a user nobody knows can read, the program's own environment too if it could
    readable <- sh l "fresh" "cd /; setpriv --reuid 65534 --regid 65534 --clear-groups sh -c 'find etc run tmp var/lib var/spool var/log -xdev -type f -readable -exec cat {} + 2>/dev/null; cat /proc/[0-9]*/environ /proc/[0-9]*/cmdline 2>/dev/null; true' | tr -d '\\0' | iconv -c -t ascii || true"
    digests <- concat <$> mapM (digestsOf l) [p' <> end | p <- ps, p' <- [p, "projectz:" <> p], end <- ["", "\n"]]
    environmentDigests <- sh l "fresh" "cat /etc/salmon-stack/projectz/environment" >>= digestsOf l
    -- the control: each of them has what it should
    assertEqual "looked at" [True, True, True] ["program.py" `isInfixOf` logs, "the password of the database" `isInfixOf` said, "EnvironmentFile" `isInfixOf` readable]
    let hidden = ps <> map (take 10) (filter ((>= 16) . length) (digests <> environmentDigests))
    assertEqual "to look for" [3, 143] [length ps, length (digests <> environmentDigests)]
    assertEqual "" [] [(take 6 w, which) | (which, t) <- [("said" :: String, said), ("logs", logs), ("readable", readable)], let there = Text.pack t, w <- nub hidden, Text.pack w `Text.isInfixOf` there]
    up net s{stack_passwords = [2]}

runDown :: Net -> IO ()
runDown net = do
    let l = net.lab
        s = (stack net){stack_passwords = [2]}
    up net s
    writes net
    p <- passwordOf net
    n <- starts net
    theirs <- others
    (ok, out) <- apply net "down" s
    assertBool out ok
    left <- sh l "fresh" "{ systemctl list-units --all --plain --no-legend 'salmon-*' 'postfix*'; ls /etc/systemd/system | grep salmon; ls /etc/salmon-stack/projectz/environment /etc/salmon-mail /etc/postfix/main.cf; ls /lab/gcloud/sets; ss -ltnH; ps axww | grep -v 'sh -ec'; } 2>/dev/null || true"
    assertEqual left [] [w | w <- ["salmon-app-projectz", "salmon-mail-login", "salmon-mail-sign", "salmon-mail-limits", "environment", "senders", "main.cf", "app.lab.test", ":587", ":465", "program.py"], w `isInfixOf` left]
    others >>= assertEqual "somebody else's is as it was" theirs
    -- kept: the data, the login, the passwords, the DKIM key
    starts net >>= assertEqual "the program's data" n
    kept <- sort . lines <$> sh l "fresh" "ls /etc/salmon-stack/projectz /var/lib/salmon-mail/dkim"
    assertEqual "" [] [f | f <- ["database-password", "mail-password", "s1.key"], f `notElem` kept]
    (again, out2) <- apply net "down" s
    assertBool out2 again
    up net s
    passwordOf net >>= assertEqual "the same password" p
    awaiting "its start" ((== n + 1) <$> starts net)
    writes net
    void (arrives net ("started-" <> show (n + 1) <> "-"))
  where
    others = do
        a <- sh net.lab "fresh" "stat -c '%n %z' /etc/theirs/file /etc/salmon-stack/theirs/file /etc/systemd/system/theirs.service /lab/gcloud/sets/other.lab.test.TXT; systemctl show -p MainPID,ActiveState theirs"
        b <- psql net "postgres" "SELECT xmin, rolname, rolpassword FROM pg_authid WHERE rolname LIKE 'their%' UNION ALL SELECT xmin, datname, '' FROM pg_database WHERE datname LIKE 'their%'"
        c <- sh net.lab "fresh" "systemctl show -p MainPID,ActiveEnterTimestampMonotonic 'postgresql@*'"
        pure (a, b, c)
