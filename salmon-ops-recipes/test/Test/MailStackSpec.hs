{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for "SreBox.MailStack": the declaration, the file of variables, the
order of the graph. Nothing is run here; the whole of it, with a stand-in for
the program, is @Test.MailStackLabSpec@ in salmon-apps.
-}
module Test.MailStackSpec (tests) where

import Control.Monad (forM_)
import Data.Aeson (decode, encode, object, (.=))
import Data.Char (digitToInt)
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Reporter (silent)
import SreBox.MailSending.Dns
import SreBox.MailServer hiding (Report)
import SreBox.MailServer.Files (stateDir)
import SreBox.MailStack
import qualified SreBox.Recipes as Recipes

import Test.MailSendingSpec (belowOf, fold)

tests :: TestTree
tests =
    testGroup
        "SreBox.MailStack"
        [ testGroup "the declaration" declaration
        , testGroup "the file of variables" variables
        , testGroup "the graph" graph
        ]

stack :: Stack
stack =
    Stack
        { stack_name = "shop-server"
        , stack_command = ["/opt/shop/server", "serve"]
        , stack_env = Map.fromList [("PORT", "8080")]
        , stack_env_file = Nothing
        , stack_variables = usualVariables
        , stack_senders = ["no-reply@app.example.test", "shop@app.example.test"]
        , stack_per_hour = 100
        , stack_passwords = [1]
        , stack_port = 587
        , stack_mail_server = server
        }

server :: MailServer
server =
    MailServer
        { server_domain = "app.example.test"
        , server_host = "mail.example.test"
        , server_certificate = Certificate "/etc/tls/mail.pem" "/etc/tls/mail.key"
        , server_notices = "ops@else.test"
        , server_accounts = [Account "backup" ["backup@app.example.test"] 5 [1] "/etc/backup/mail" "root"]
        , server_delivery = Directly (Direct ["192.0.2.25"] "mx.else.test")
        , server_selectors = ["s1"]
        , server_dns = MailDns [] [] (Dmarc "none" "dmarc@app.example.test") [] [] Nothing Nothing
        }

inGoogle :: Stack
inGoogle = stack{stack_mail_server = server{server_dns = server.server_dns{dns_google = Just (GoogleZone "project-1" "zone-1" "example.test")}}}

-------------------------------------------------------------------------------

declaration :: [TestTree]
declaration =
    [ testCase "the short form has projectz-server's variables; it is read back; an unknown word is refused" $ do
        let short extra = object (["name" .= ("shop-server" :: Text), "command" .= ["/opt/shop/server" :: Text], "senders" .= ["no-reply@app.example.test" :: Text], "mail_server" .= server] <> extra)
            wanted = stack{stack_command = ["/opt/shop/server"], stack_env = Map.empty, stack_senders = ["no-reply@app.example.test"]}
        assertEqual "" (Just wanted) (decode (encode (short [])))
        assertEqual "" ([], Just inGoogle) (stackProblems wanted, decode (encode inGoogle))
        assertEqual "" Nothing (decode (encode (short ["smtp_password" .= ("x" :: Text)])) :: Maybe Stack)
    , testCase "the program's account is added to those that are there, with its password for root alone" $ do
        let accounts = (serverOf stack).server_accounts
        assertEqual "" ["backup", "shop-server"] (map (.account_name) accounts)
        assertEqual "" [Account "shop-server" stack.stack_senders 100 [1] (mailPasswordPath stack) "root"] (drop 1 accounts)
    , testCase "refusals, one each" $ do
        assertEqual "the control" [] (stackProblems stack)
        forM_
            [ stack{stack_name = "Shop"}
            , stack{stack_name = "../shop"}
            , stack{stack_name = "shop'; DROP"}
            , stack{stack_name = "postgres"}
            , stack{stack_name = "pg-shop"}
            , stack{stack_name = "backup"}
            , stack{stack_command = []}
            , stack{stack_command = ["server"]}
            , stack{stack_env = Map.fromList [("API_TOKEN", "x")]}
            , stack{stack_env = Map.fromList [("SMTP_HOST", "elsewhere.test")]}
            , stack{stack_env_file = Just "shop.env"}
            , stack{stack_env_file = Just (environmentPath stack)}
            , stack{stack_senders = []}
            , stack{stack_senders = ["shop@else.test"]}
            , stack{stack_passwords = []}
            , stack{stack_per_hour = 0}
            , stack{stack_port = 25}
            , stack{stack_variables = Map.fromList [("A B", "{host}")]}
            , stack{stack_variables = Map.fromList [("A", "{hots}")]}
            , stack{stack_variables = Map.fromList [("A", "{host")]}
            , stack{stack_variables = Map.fromList [("A", "a\nB=b")]}
            , stack{stack_mail_server = server{server_selectors = []}}
            ]
            $ \s -> assertBool (show s) (not (null (stackProblems s)))
    ]

-------------------------------------------------------------------------------

variables :: [TestTree]
variables =
    [ testCase "projectz-server's, whole" $
        assertEqual
            ""
            ( Right . Text.unlines $
                [ "# written by salmon (SreBox.MailStack); edits are overwritten"
                , "DATABASE_URL=\"postgresql://shop_server:Database-Passw0rd@127.0.0.1:5432/shop_server\""
                , "MAIL_FROM=\"no-reply@app.example.test\""
                , "SMTP_HOST=\"mail.example.test\""
                , "SMTP_PASSWORD=\"Mail-Passw0rd-16\""
                , "SMTP_PORT=\"587\""
                , "SMTP_TLS=\"starttls\""
                , "SMTP_USER=\"shop-server\""
                ]
            )
            (variablesFile stack "Mail-Passw0rd-16" "Database-Passw0rd")
    , testCase "465 is TLS from the start; and there is no third way" $ do
        let tls p = lookup "tls" (placeholders stack{stack_port = p} "" "")
        assertEqual "" [Just "tls", Just "starttls"] (map tls [465, 587])
    , testProperty "whatever is in a value, systemd reads it back" $ forAll genValue $ \v ->
        counterexample (Text.unpack (quoted v)) (systemdReads (quoted v) === Just v)
    , testProperty "a password is put in as it is, and what looks like a name in it is not one" $ forAll genValue $ \p ->
        fill (placeholders stack p "") "a{password}b{user}" === Right ("a" <> p <> "bshop-server")
    , testProperty "in a URL a password is only what a URL may have, and is read back" $ forAll genValue $ \p ->
        case fill (placeholders stack p "") "{password_in_url}" of
            Right t -> (decoded (Text.unpack t) === Text.unpack p) .&&. property (Text.all (`elem` (['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "%-._~")) t)
            Left why -> counterexample (Text.unpack why) False
    , testProperty "text without a brace stays; a name nobody knows is refused, wherever it is" $ forAll (Text.filter (/= '{') <$> genValue) $ \a -> forAll (elements ["{}", "{x}", "{", "{host", "{Host}", "{ host}"]) $ \bad ->
        conjoin [fill (placeholders stack "" "") a === Right a, property (isLeft (fill (placeholders stack "" "") (a <> bad)))]
    , testProperty "each variable is one line, whatever the passwords are" $ forAll genValue $ \p -> forAll genValue $ \q ->
        case variablesFile stack p q of
            Right t -> map (Text.takeWhile (/= '=')) (drop 1 (Text.lines t)) === Map.keys usualVariables
            Left why -> counterexample (Text.unpack why) False
    ]

decoded :: String -> String
decoded ('%' : a : b : cs) = toEnum (digitToInt a * 16 + digitToInt b) : decoded cs
decoded (c : cs) = c : decoded cs
decoded [] = []

-- | What a password may be made of.
genValue :: Gen Text
genValue = Text.pack <$> listOf (frequency [(1, elements ['!' .. '~']), (1, elements "\"\\`$'{}#%;=")])

-- | systemd's reading of a value in double quotes (@parse_env_file_internal@); the lab has the real one.
systemdReads :: Text -> Maybe Text
systemdReads t = do
    inside <- Text.stripPrefix "\"" t
    Text.pack <$> go (Text.unpack inside)
  where
    go "\"" = Just ""
    go ('"' : _) = Nothing
    go ('\\' : c : cs)
        | c `elem` ("\"\\`$" :: String) = (c :) <$> go cs
        | otherwise = (\r -> '\\' : c : r) <$> go cs
    go (c : cs) = (c :) <$> go cs
    go "" = Nothing

-------------------------------------------------------------------------------

graph :: [TestTree]
graph =
    [ testCase "DNS, the mail server, the account and the database come before the file, and that before the program" $
        forM_ [stack, inGoogle] $ \s -> do
            let dag = dagOf s
                below = belowOf dag
                service = mkRef "systemd-unit" ("salmon-app-shop-server.service" :: Text)
                file = mkRef "mail-stack-environment" (environmentPath s)
                password = mkRef "mail-stack-database-password" (databasePasswordPath s)
                answers = mkRef "dns-published" ("app.example.test" :: Text)
                records = mkRef "deferred" ("the mail records of app.example.test" :: Text)
                keys = mkRef "mail-signing-keys" ("/var/lib/salmon-mail/dkim" :: FilePath)
                before a b = assertBool (show (a, b)) (a `Set.member` below b)
            assertEqual "conflicts" 0 (length (Dag.dagConflicts dag))
            file `before` service
            forM_ [mkRef "mail-server" ("app.example.test" :: Text), mkRef "mail-accounts" stateDir, answers, password] (`before` file)
            forM_ (helped ["create db shop_server", "set user password for shop_server from file at " <> Text.pack (databasePasswordPath s), "grant shop_server ownership to shop_server"] dag) $ \r -> do
                password `before` r
                r `before` file
            assertEqual "the database's nodes" 3 (length (helped ["create db", "set user password", "grant shop_server"] dag))
            if s == stack
                then assertBool "no records of ours" (not (records `Map.member` Dag.dagNodes dag))
                else keys `before` records >> records `before` answers
    , testCase "the service is restarted for the file, runs as an account of its own, and names no secret" $ do
        let s = serviceOf stack
        assertEqual "" [environmentPath stack] (Recipes.serviceReads Recipes.noRecipes s)
        let text = Recipes.serviceDropIn s
        assertBool (Text.unpack text) (all (`Text.isInfixOf` text) ["DynamicUser=yes", "EnvironmentFile=/etc/salmon-stack/shop-server/environment"])
    , testCase "an invalid declaration is one node that says why" $
        assertEqual "" [["the port is 25, and the mail server has 587 and 465"]] [n.extension.notes | n <- Map.elems (Dag.dagNodes (dagOf stack{stack_port = 25}))]
    , testProperty "the numbers of the passwords change neither the unit nor its file of variables' node" $ forAll (elements [[1], [2, 1], [2], [7, 3]]) $ \ns ->
        let shown x = [n.extension.notes | (r, n) <- Map.toList (Dag.dagNodes (dagOf x)), r `elem` [mkRef "file-contents" ("/etc/systemd/system/salmon-app-shop-server.service" :: FilePath), mkRef "mail-stack-environment" (environmentPath x)]]
         in shown stack{stack_passwords = ns} === shown stack
    ]
  where
    dagOf s = fold (mailStackOp silent Core.gcloud s)
    helped :: [Text] -> Dag.Dag Extension -> [Ref]
    helped whats dag = [r | (r, n) <- Map.toList (Dag.dagNodes dag), any (`Text.isPrefixOf` n.extension.help) whats]
