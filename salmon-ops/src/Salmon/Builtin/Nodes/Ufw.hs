{- | One allow rule of Ubuntu's @ufw@, for a port on one local address.

The node adds and removes its own rule and nothing else. It never enables,
disables, reloads or resets ufw, and never changes a default policy: turning
a firewall on is how a machine loses its ssh access, so that is the
operator's step. On an inactive ufw the rule is stored (@ufw show added@
lists it) and takes effect the day ufw is enabled.

A rule carries a comment ('allowComment'), which is how @down@ knows it made
the rule: one for the same address, port and protocol under another comment,
or under none, satisfies the @check@ and is left alone by @down@.
-}
module Salmon.Builtin.Nodes.Ufw (
    Report (..),
    Allow (..),
    Protocol (..),
    allow,

    -- * the pure half
    UfwCommand (..),
    ufwArgs,
    RuleState (..),
    ruleState,
    ruleProblem,
) where

import Control.Exception (IOException, throwIO, try)
import Control.Monad (when)
import Data.List (stripPrefix)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import System.Exit (ExitCode (..))
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (proc)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), withBinary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter

-------------------------------------------------------------------------------
data Report
    = RunUfw !UfwCommand !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------

data Protocol = Udp | Tcp
    deriving (Eq, Ord, Show)

protocolText :: Protocol -> Text
protocolText Udp = "udp"
protocolText Tcp = "tcp"

-- | Incoming traffic from anywhere to this local address and port.
data Allow
    = Allow
    { allowTo :: Text
    -- ^ a local address, as ufw prints it back
    , allowPort :: Int
    , allowProtocol :: Protocol
    , allowComment :: Text
    -- ^ marks the rule as this declaration's; public, no quotes
    }
    deriving (Eq, Show)

{- | The rule is there after @up@, and gone after @down@ if it was ours.

Adding a rule under a comment for one that exists would rewrite the comment,
and with it the ownership; the @check@ skips @up@ there. @down@ asks again
which rule is there before it deletes, because @ufw delete@ matches the rule
and ignores the comment.
-}
allow :: Reporter Report -> Track' (Binary "ufw") -> Allow -> Op
allow r bin rule =
    withBinary bin ufwCommand (Add rule) $ \add ->
        withBinary bin ufwCommand (Delete rule) $ \delete ->
            op "ufw-allow" nodeps $ \actions ->
                actions
                    { help = "allows " <> describe rule <> " in ufw"
                    , notes =
                        [ "never enables ufw: on an inactive one the rule waits for it"
                        , "down removes the rule only if it carries the comment: " <> rule.allowComment
                        ]
                    , ref = mkRef "ufw-allow" (rule.allowTo, rule.allowPort, protocolText rule.allowProtocol)
                    , check = maybe Unknown verdict <$> readState
                    , up = do
                        mapM_ (throwIO . userError . Text.unpack) (ruleProblem rule)
                        add (contramap (RunUfw (Add rule)) r)
                    , down = do
                        found <- readState
                        case found of
                            Nothing -> throwIO (userError "cannot list ufw's rules (ufw show added)")
                            Just st -> when (st == Ours) $ delete (contramap (RunUfw (Delete rule)) r)
                    }
  where
    verdict :: RuleState -> CheckResult
    verdict Absent = Failure ("no ufw rule for " <> describe rule)
    verdict _ = Success

    readState :: IO (Maybe RuleState)
    readState = do
        res <- try (readCreateProcessWithExitCode (proc "ufw" ["show", "added"]) "")
        pure $ case res of
            Right (ExitSuccess, out, _) -> Just (ruleState rule (Text.decodeUtf8With Text.lenientDecode out))
            Right _ -> Nothing
            Left (_ :: IOException) -> Nothing

describe :: Allow -> Text
describe a = protocolText a.allowProtocol <> " " <> a.allowTo <> " port " <> Text.pack (show a.allowPort)

-------------------------------------------------------------------------------

data UfwCommand
    = Add Allow
    | Delete Allow
    deriving (Show)

ufwCommand :: Command "ufw" UfwCommand
ufwCommand = Command $ proc "ufw" . fmap Text.unpack . ufwArgs

ufwArgs :: UfwCommand -> [Text]
ufwArgs cmd = case cmd of
    Add a -> ("allow" : rule a) <> ["comment", a.allowComment]
    Delete a -> "delete" : "allow" : rule a
  where
    rule :: Allow -> [Text]
    rule a = ["proto", protocolText a.allowProtocol, "to", a.allowTo, "port", Text.pack (show a.allowPort)]

-- | Whether a rule for this address, port and protocol is stored, and whose.
data RuleState
    = Absent
    | -- | under this declaration's comment
      Ours
    | -- | under another comment, or none
      Foreign
    deriving (Eq, Show)

{- | Reads @ufw show added@, whose lines for this shape of rule are
@ufw allow to ADDR port N proto P@, then @ comment \'TEXT\'@ when there is one.
A broader rule (any address, @53@ for both protocols) is not recognised: the
check then adds this one beside it, which changes nothing for the traffic.
-}
ruleState :: Allow -> Text -> RuleState
ruleState a out =
    case listToMaybe (mapMaybe (stripPrefix expected . Text.words) (Text.lines out)) of
        Nothing -> Absent
        Just rest
            | Text.unwords rest == "comment '" <> a.allowComment <> "'" -> Ours
            | otherwise -> Foreign
  where
    expected = ["ufw", "allow", "to", a.allowTo, "port", Text.pack (show a.allowPort), "proto", protocolText a.allowProtocol]

-- | Why this rule cannot be written so that it is recognised again.
ruleProblem :: Allow -> Maybe Text
ruleProblem a
    | Text.null a.allowComment = Just "a ufw rule needs a comment, to be told apart on down"
    | Text.unwords (Text.words a.allowComment) /= a.allowComment = Just "a ufw comment must be words separated by single spaces"
    | Text.any (`elem` ("'\"" :: String)) a.allowComment = Just "a ufw comment cannot hold quotes"
    | otherwise = Nothing
