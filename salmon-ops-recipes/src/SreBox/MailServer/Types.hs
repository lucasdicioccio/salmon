{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The declaration of "SreBox.MailServer", and what is wrong with one.
module SreBox.MailServer.Types (
    MailServer (..),
    Certificate (..),
    Account (..),
    Delivery (..),
    Direct (..),
    Company (..),
    serverProblems,
    addressesOf,
    ownerOf,
    recordsWith,
    serverDns,
) where

import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Char as Char
import Data.List (group, sort)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)

import SreBox.MailSending (Provider (..), accountName, host, loginPath, providerProblems, safePath)
import SreBox.MailSending.Dns

-------------------------------------------------------------------------------

data MailServer = MailServer
    { server_domain :: Text
    -- ^ what is after the @\@@ of every sender
    , server_host :: Text
    -- ^ the server's own name: programs connect to it, its certificate has
    -- it, and it is the reverse name of its address
    , server_certificate :: Certificate
    , server_notices :: Text
    -- ^ an address read elsewhere, for what could not be delivered
    , server_accounts :: [Account]
    , server_delivery :: Delivery
    , server_selectors :: [Text]
    -- ^ of our DKIM keys: the first signs, all of them are in DNS
    , server_dns :: MailDns
    }
    deriving (Eq, Show, Generic)

-- | Files of somebody else, who also renews them.
data Certificate = Certificate
    { certificate_chain :: FilePath
    , certificate_key :: FilePath
    }
    deriving (Eq, Show, Generic)

-- | A program that may send.
data Account = Account
    { account_name :: Text
    -- ^ what it logs in as
    , account_senders :: [Text]
    -- ^ the addresses it may write from, and no other
    , account_per_hour :: Int
    -- ^ messages, each counted once per recipient; 100 when not said
    , account_passwords :: [Int]
    -- ^ numbers: the first is in use, a second is one that is still good.
    -- @[1]@ when not said; @[2, 1]@ and then @[2]@ change it without a gap.
    , account_password_file :: FilePath
    -- ^ on this machine; made with a password if there is none
    , account_password_owner :: Text
    -- ^ the only user who may read it; @root@ when not said
    }
    deriving (Eq, Show, Generic)

data Delivery
    = -- | to the servers of the receivers
      Directly Direct
    | -- | to a mail company, which delivers
      Through Company
    deriving (Eq, Show, Generic)

data Direct = Direct
    { direct_addresses :: [Text]
    -- ^ the public addresses the machine sends from
    , direct_port_25_probe :: Text
    -- ^ a mail server elsewhere to see whether port 25 is open outwards.
    -- Nothing is sent to it.
    }
    deriving (Eq, Show, Generic)

data Company = Company
    { company_provider :: Provider
    , company_login_file :: FilePath
    -- ^ on this machine: @USER:PASSWORD@ on one line
    }
    deriving (Eq, Show, Generic)

instance FromJSON MailServer where
    parseJSON = Aeson.withObject "mail server" $ \o -> Aeson.genericParseJSON (options 7) (Aeson.Object (KeyMap.mapWithKey senders o <> KeyMap.fromList [("accounts", toJSON ([] :: [Text])), ("selectors", toJSON ["s1" :: Text])]))
      where
        -- the addresses of a server that delivers itself are added to these
        senders "dns" (Aeson.Object d) = Aeson.Object (d <> KeyMap.fromList [("spf", toJSON ([] :: [Text]))])
        senders _ v = v
instance ToJSON MailServer where toJSON = Aeson.genericToJSON (options 7)
instance FromJSON Certificate where parseJSON = Aeson.genericParseJSON (options 12)
instance ToJSON Certificate where toJSON = Aeson.genericToJSON (options 12)
instance FromJSON Account where
    parseJSON = Aeson.withObject "account" $ \o -> Aeson.genericParseJSON (options 8) (Aeson.Object (o <> KeyMap.fromList [("per_hour", toJSON (100 :: Int)), ("passwords", toJSON [1 :: Int]), ("password_owner", "root")]))
instance ToJSON Account where toJSON = Aeson.genericToJSON (options 8)
instance FromJSON Delivery where parseJSON = Aeson.genericParseJSON deliveryOptions
instance ToJSON Delivery where toJSON = Aeson.genericToJSON deliveryOptions
instance FromJSON Direct where parseJSON = Aeson.genericParseJSON (options 7)
instance ToJSON Direct where toJSON = Aeson.genericToJSON (options 7)
instance FromJSON Company where parseJSON = Aeson.genericParseJSON (options 8)
instance ToJSON Company where toJSON = Aeson.genericToJSON (options 8)

options :: Int -> Aeson.Options
options n = Aeson.defaultOptions{Aeson.fieldLabelModifier = drop n, Aeson.rejectUnknownFields = True, Aeson.omitNothingFields = True}

-- | @{"directly": {...}}@ or @{"through": {...}}@.
deliveryOptions :: Aeson.Options
deliveryOptions = Aeson.defaultOptions{Aeson.sumEncoding = Aeson.ObjectWithSingleField, Aeson.constructorTagModifier = map Char.toLower}

-------------------------------------------------------------------------------

addressesOf :: MailServer -> [Text]
addressesOf m = case m.server_delivery of
    Directly d -> d.direct_addresses
    Through _ -> []

-- | Whose the machine's Postfix is ("Salmon.Builtin.Nodes.Postfix").
ownerOf :: MailServer -> Text
ownerOf m = "the mail server of " <> m.server_domain

{- | The domain's records, given ours of DKIM. SPF names the addresses of a
server that delivers itself, besides what is declared.
-}
recordsWith :: [Dkim] -> MailServer -> MailDns
recordsWith ours m = d{dns_spf = [t | t <- own, t `notElem` d.dns_spf] <> d.dns_spf, dns_dkim = ours <> d.dns_dkim}
  where
    d = m.server_dns
    own = [(if Text.any (== ':') a then "ip6:" else "ip4:") <> a | a <- addressesOf m]

-- | Our selectors with the texts of their keys.
serverDns :: (Text -> Text) -> MailServer -> MailDns
serverDns text m = recordsWith [Dkim s (Just (text s)) Nothing | s <- m.server_selectors] m

-------------------------------------------------------------------------------

-- | What is wrong with a declaration; empty when it can be applied.
serverProblems :: MailServer -> [Text]
serverProblems m =
    concat
        [ ["the domain " <> quoted m.server_domain <> " is not a domain in lower case" | not (host m.server_domain)]
        , ["the host " <> quoted m.server_host <> " is not a name in lower case; the certificate and the reverse name are held to it" | not (host m.server_host) || numbers m.server_host]
        , [what <> " " <> quoted (Text.pack f) <> " is not an absolute path of letters, digits and . _ - + @" | (what, f) <- paths, not (safePath f)]
        , ["two things are declared in the file " <> Text.pack f | f <- twice (map snd paths)]
        , [what <> " is in " <> Text.pack d <> ", which is the server's own" | (what, f) <- paths, d <- ["/etc/salmon-mail", "/var/lib/salmon-mail", loginPath], (d <> "/") == take (length d + 1) f || d == f]
        , ["the address for notices " <> quoted m.server_notices <> " is not a plain NAME@DOMAIN" | not (mailbox m.server_notices)]
        , ["the address for notices " <> m.server_notices <> " is one whose mail goes to the address for notices" | Text.toLower m.server_notices `elem` [w <> "@" <> m.server_domain | w <- ["bounces", "root", "postmaster"]]]
        , ["the account " <> quoted a <> " is there twice" | a <- twice (map account_name m.server_accounts)]
        , concatMap account m.server_accounts
        , ["selectors is empty: nothing could sign" | null m.server_selectors]
        , ["the selector " <> quoted s <> " is not lowercase letters, digits and dashes" | s <- m.server_selectors, not (selectorOk s)]
        , case m.server_delivery of
            Directly d ->
                ["addresses is empty: SPF and the reverse name are about the address the machine sends from" | null d.direct_addresses]
                    <> ["the address " <> quoted a <> " is not an IP address" | a <- d.direct_addresses, not (spfTermOk ((if Text.any (== ':') a then "ip6:" else "ip4:") <> a)) || Text.any (== '/') a]
                    <> ["the address " <> quoted a <> " is there twice" | a <- twice d.direct_addresses]
                    <> ["port_25_probe " <> quoted d.direct_port_25_probe <> " is not the name of a mail server elsewhere" | not (host d.direct_port_25_probe)]
            Through c -> providerProblems c.company_provider
        , -- whatever our keys are, so that this can be asked anywhere
          dnsProblems m.server_domain (recordsWith [Dkim s Nothing (Just "key.invalid") | s <- if null m.server_selectors then ["any"] else m.server_selectors] m)
        ]
  where
    numbers = Text.all (\c -> Char.isDigit c || c == '.')
    paths =
        [("the certificate", m.server_certificate.certificate_chain), ("the certificate's key", m.server_certificate.certificate_key)]
            <> [("the password file of " <> a.account_name, a.account_password_file) | a <- m.server_accounts]
            <> case m.server_delivery of
                Directly _ -> []
                Through c -> ("the login file", c.company_login_file) : [("the authorities' file", f) | Just f <- [c.company_provider.provider_ca_file]]
    selectorOk s = not (Text.null s) && Text.length s <= 63 && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '-') s && not ("-" `Text.isPrefixOf` s) && not ("-" `Text.isSuffixOf` s)
    account :: Account -> [Text]
    account a =
        map (("the account " <> quoted a.account_name <> ": ") <>) $
            concat
                [ ["the name is not lowercase letters, digits, dashes or underscores" | not (accountName a.account_name)]
                , ["it has no address to write from" | null a.account_senders]
                , ["the address " <> quoted s <> " is not a plain NAME@" <> m.server_domain <> " in lower case" | s <- a.account_senders, not (mailbox s) || Text.toLower s /= s || Text.drop 1 (Text.dropWhile (/= '@') s) /= m.server_domain]
                , ["the address " <> quoted s <> " is there twice" | s <- twice a.account_senders]
                , ["per_hour is " <> tshow a.account_per_hour <> ", which is not in 1..100000" | a.account_per_hour < 1 || a.account_per_hour > 100000]
                , ["passwords is " <> tshow a.account_passwords <> ": it takes one number from 1 on, or two different ones" | length a.account_passwords `notElem` [1, 2] || any (< 1) a.account_passwords || not (null (twice a.account_passwords))]
                , ["the user " <> quoted a.account_password_owner <> " is not lowercase letters, digits, dashes or underscores" | not (accountName a.account_password_owner)]
                ]
    twice :: (Ord a) => [a] -> [a]
    twice xs = [x | (x : _ : _) <- group (sort xs)]
    quoted t = "\"" <> t <> "\""

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
