{-# LANGUAGE FlexibleContexts #-}

{- | Google's sign-in consent screen and the web client behind it, asked of a
person ("Salmon.Builtin.Question") because no program may make them.

= What Google allows a program to do (read on 2026-12-23)

* The IAP OAuth Admin API (@gcloud iap oauth-brands@, @gcloud iap
  oauth-clients@) was the one API that made a brand and a client. It is
  deprecated since 22 January 2025, and Google's own page says it can no longer
  create or manage them and sends custom ones to the console:
  <https://docs.cloud.google.com/iap/docs/deprecations/migrate-oauth-client>,
  <https://docs.cloud.google.com/iap/docs/deprecations>.
* @gcloud iam oauth-clients@ is for workforce identity federation, not for
  signing in with a Google account:
  <https://docs.cloud.google.com/iam/docs/workforce-manage-oauth-app>.
* No other public API for an ordinary web client was found, which is not the
  same as Google saying there is none.

So nothing here calls Google. The node states the console steps with the values
to copy, takes the client id and the client secret, and is in place when both
were given and the secret's file is where it should be. __It does not verify
that the client exists or that the screen looks right__, and says so
(@basis: answer@). Google shows the full secret once, when the client is made
(<https://support.google.com/cloud/answer/15549257>), and deletes a client that
goes unused for six months; neither is seen from here.
-}
module Salmon.Builtin.Nodes.Gcp.ConsentScreen (
    ConsentScreen (..),
    Audience (..),
    consentScreen,
    consentQuestion,
    consentProblems,
    clientIdField,
    clientSecretField,
) where

import Data.Char (isAlphaNum, isAscii, isDigit, isLower, isSpace)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as Text

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Question

-- | Who may be shown the screen.
data Audience
    = -- | the members of the project's Google Workspace organization
      Internal
    | -- | anyone with a Google account; left in testing, only these test
      -- users are certain to get through
      External [Text]
    deriving (Show, Eq)

data ConsentScreen = ConsentScreen
    { consentName :: Text
    -- ^ the question's name, so one per client in an answer directory
    , consentProject :: Text
    -- ^ the project id
    , consentAppName :: Text
    , consentSupportEmail :: Text
    , consentAudience :: Audience
    , consentDomains :: [Text]
    -- ^ the registered domains the redirect URIs are under (@example.com@,
    -- not @www.example.com@)
    , consentRedirectUris :: [Text]
    , consentClientName :: Text
    , consentScopes :: [Text]
    , consentAnswers :: FilePath
    -- ^ the answer directory
    , consentSecret :: SecretPlace
    -- ^ where the client secret goes, on the machine that runs this graph
    }
    deriving (Show, Eq)

clientIdField, clientSecretField :: Text
clientIdField = "client_id"
clientSecretField = "client_secret"

{- | The node. A 'ConsentScreen' that 'consentProblems' refuses is one whose
@up@ fails, with the reasons: nobody is sent to type values Google would refuse.
-}
consentScreen :: ConsentScreen -> Op
consentScreen c = case consentProblems c of
    [] -> questionOp (consentQuestion c)
    why -> amendNode (\e -> e{up = refuse why, check = pure (failing why)}) (questionOp (consentQuestion c))
  where
    refuse = ioError . userError . Text.unpack . text
    failing = Failure . text
    text why = "consent screen " <> c.consentName <> ": " <> Text.intercalate "; " why

-- | The question itself, for a consumer of its answer
-- ('Salmon.Builtin.Question.answerEnvFile') and for its views.
consentQuestion :: ConsentScreen -> Question
consentQuestion c =
    Question
        { questionName = c.consentName
        , questionTitle = "Google consent screen and web client for " <> c.consentAppName
        , questionSteps =
            [ (at "branding" "Branding: \"Get started\" if this project has no screen yet, otherwise edit it. Fill in, then save")
                { stepCopy =
                    [("App name", c.consentAppName), ("User support email", c.consentSupportEmail)]
                        <> [("Authorized domain", d) | d <- c.consentDomains]
                }
            , (at "audience" "Audience")
                { stepCopy = case c.consentAudience of
                    Internal -> [("User type", "Internal")]
                    External users -> ("User type", "External") : [("Test user", u) | u <- users]
                }
            , (at "scopes" "Data Access: \"Add or remove scopes\", tick these and no other, then save")
                { stepCopy = [("Scope", s) | s <- c.consentScopes]
                }
            , (at "clients" "Clients: \"Create client\"")
                { stepCopy =
                    [("Application type", "Web application"), ("Name", c.consentClientName)]
                        <> [("Authorized redirect URI", u) | u <- c.consentRedirectUris]
                }
            , step "Keep the page that shows the client open: Google shows the whole client secret only this once. Its ID and its secret are what is asked for here"
            ]
        , questionAbout = ("project", c.consentProject) : [("redirect URI", u) | u <- c.consentRedirectUris]
        , questionFields =
            [ Field clientIdField "Client ID" ("an ID that ends in " <> clientIdSuffix) (TextField token{shapeSuffix = clientIdSuffix, shapeMin = Text.length clientIdSuffix + 1})
            , Field clientSecretField "Client secret" "a Google client secret, one word, not the client ID" (SecretField c.consentSecret token{shapeNotSuffix = [clientIdSuffix], shapeMin = 16})
            ]
        , questionProbe = Nothing
        , questionUndo = [at "clients" ("delete the client \"" <> c.consentClientName <> "\" if nothing else uses it")]
        , questionDir = c.consentAnswers
        }
  where
    at page t = Step t (Just ("https://console.cloud.google.com/auth/" <> page <> "?project=" <> c.consentProject)) []

clientIdSuffix :: Text
clientIdSuffix = ".apps.googleusercontent.com"

{- | What Google would refuse, or what would not make sense in the steps: its
rules for redirect URIs are HTTPS except on localhost, no bare address, no
fragment, user info or wildcard.
-}
consentProblems :: ConsentScreen -> [Text]
consentProblems c =
    concat
        [ ["not a project id: " <> c.consentProject | not (projectOk c.consentProject)]
        , ["the app has no name" | Text.null (Text.strip c.consentAppName)]
        , ["the client has no name" | Text.null (Text.strip c.consentClientName)]
        , ["not an email address: " <> e | e <- c.consentSupportEmail : testers, not (emailOk e)]
        , ["there is no redirect URI" | null c.consentRedirectUris]
        , ["a redirect URI is given twice" | nub c.consentRedirectUris /= c.consentRedirectUris]
        , ["there is no scope" | null c.consentScopes]
        , concatMap uri c.consentRedirectUris
        ]
  where
    testers = case c.consentAudience of
        External us -> us
        Internal -> []
    projectOk p = Text.length p >= 6 && Text.length p <= 30 && Text.all (\ch -> isAscii ch && (isLower ch || isDigit ch || ch `elem` ("-:." :: String))) p
    emailOk e = case Text.splitOn "@" e of
        [l, d] -> not (Text.null l) && Text.any (== '.') d && not (Text.any isSpace e)
        _ -> False
    uri u =
        ["not a redirect URI Google takes (" <> why <> "): " <> u | Just why <- [uriProblem u]]
            <> ["the redirect URI is under none of the authorized domains: " <> u | Nothing <- [uriProblem u], not (localhost (hostOf u)), not (any (`covers` hostOf u) c.consentDomains)]
    covers d h = h == d || ("." <> d) `Text.isSuffixOf` h

uriProblem :: Text -> Maybe Text
uriProblem u
    | Text.any (\ch -> isSpace ch || not (isAscii ch)) u = Just "a space or a non-ASCII character"
    | Text.any (`elem` ("*#\\" :: String)) u = Just "a wildcard, a fragment or a backslash"
    | "/.." `Text.isInfixOf` u = Just "a path going up"
    | Text.any (== '@') (authority u) = Just "user info"
    | Text.null (hostOf u) || not (hostOk (hostOf u)) = Just "no host name"
    | localhost (hostOf u) = if any (`Text.isPrefixOf` u) ["http://", "https://"] then Nothing else Just "not http or https"
    | not ("https://" `Text.isPrefixOf` u) = Just "not https"
    | Text.all (\ch -> isDigit ch || ch == '.') (hostOf u) = Just "an address and not a name"
    | not (Text.any (== '.') (hostOf u)) = Just "not a public name"
    | otherwise = Nothing
  where
    hostOk = Text.all (\ch -> isAlphaNum ch || ch `elem` ("-." :: String))

authority, hostOf :: Text -> Text
authority u = Text.takeWhile (`notElem` ("/?" :: String)) (Text.drop 3 (snd (Text.breakOn "://" u)))
hostOf = Text.takeWhile (/= ':') . authority

localhost :: Text -> Bool
localhost h = h `elem` ["localhost", "127.0.0.1"]
