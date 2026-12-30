{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What a machine needs, besides its own settings, to give mail to the
receivers itself: its address leads back to its name, the name leads to the
address, and port 25 is open outwards. All three are the host's or the DNS
owner's to arrange. 'directMail' asks, and says which is missing before any
mail is sent.
-}
module Salmon.Builtin.Nodes.DirectMail (
    DirectMail (..),
    directMail,

    -- * Parts
    namesWanting,
    greetingWanting,
    sameAddress,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, throwIO, try)
import qualified Data.ByteString as ByteString
import qualified Data.Char as Char
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import qualified Network.Socket as Net
import qualified Network.Socket.ByteString as Net
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (proc)
import System.Timeout (timeout)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, justInstall)
import Salmon.Builtin.Nodes.DnsAnswers (DigAnswer (..), DigRecord (..), normalizeName, parseDig)
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)

data DirectMail = DirectMail
    { direct_host :: Text
    -- ^ the name the machine gives when it speaks to a receiver
    , direct_from :: [Text]
    -- ^ the public addresses it sends from
    , direct_probe :: Text
    -- ^ a mail server elsewhere that answers on port 25. Nothing is sent to
    -- it: its greeting is read, and it is told @QUIT@.
    , direct_within :: Int
    -- ^ seconds @up@ goes on asking
    }
    deriving (Eq, Show)

{- | Satisfied when all three hold. What is missing is a 'Failure' that names
it, all of it at once. The addresses are those declared: a machine behind
another one's address cannot see its own.
-}
directMail :: Track' (Binary "dig") -> DirectMail -> Op
directMail dig d = node `inject` justInstall dig
  where
    node =
        op "direct-mail" nodeps $ \actions ->
            actions
                { help = "receivers will talk to " <> d.direct_host <> ": its reverse name, its address, port 25 outwards"
                , notes =
                    ["reverse name of " <> a <> " is " <> d.direct_host | a <- d.direct_from]
                        <> ["port 25 is tried with " <> d.direct_probe <> ", which is sent nothing", "asks for up to " <> tshow d.direct_within <> " seconds; down does nothing"]
                , ref = mkRef "direct-mail" d.direct_host
                , check = verdict <$> wanting
                , up = attempts (max 1 (d.direct_within `div` 3))
                }
    verdict [] = Success
    verdict ws = Failure (said ws)
    said ws = "not ready to give mail to receivers: " <> Text.intercalate "; " ws
    attempts :: Int -> IO ()
    attempts n =
        wanting >>= \ws -> case ws of
            [] -> pure ()
            _ | n <= 1 -> throwIO (userError (Text.unpack (said ws)))
            _ -> threadDelay 3000000 >> attempts (n - 1)
    wanting = do
        names <- mapM (\a -> namesWanting d.direct_host a <$> digged ["-x", a] <*> digged ["-t", if Text.any (== ':') a then "AAAA" else "A", "-q", d.direct_host <> "."]) d.direct_from
        port <- greetingWanting d.direct_probe <$> greeting (Text.unpack d.direct_probe)
        pure (concat names <> port)
    digged :: [Text] -> IO DigAnswer
    digged args = do
        res <- try (readCreateProcessWithExitCode (proc "dig" (map Text.unpack (["+noall", "+comments", "+answer", "+time=3", "+tries=2"] <> args))) "")
        pure $ case res of
            Left (_ :: IOException) -> parseDig ""
            Right (_, out, _) -> parseDig (Text.decodeUtf8With Text.lenientDecode out)

-- | What is wrong with the names of an address: from the answers for its reverse name, and for the name's addresses.
namesWanting :: Text -> Text -> DigAnswer -> DigAnswer -> [Text]
namesWanting name address reverse_ forward = back <> forth
  where
    back = case (answered reverse_, [normalizeName r.recData | r <- reverse_.digRecords, r.recType == "PTR"]) of
        (False, _) -> ["DNS did not say which name " <> address <> " leads back to"]
        (_, []) -> [address <> " has no reverse name: whoever owns the address sets it, to " <> name]
        (_, ns)
            | ns == [normalizeName name] -> []
            | otherwise -> ["the reverse name of " <> address <> " is " <> Text.intercalate " and " ns <> ", not " <> name <> ": whoever owns the address sets it"]
    forth = case (answered forward, [r.recData | r <- forward.digRecords, r.recType `elem` ["A", "AAAA"]]) of
        (False, _) -> ["DNS did not say which address " <> name <> " has"]
        (_, as)
            | any (sameAddress address) as -> []
            | null as -> [name <> " has no address in DNS: it should be " <> address]
            | otherwise -> [name <> " is " <> Text.intercalate " and " as <> " in DNS, not " <> address]
    answered :: DigAnswer -> Bool
    answered a = a.digStatus `elem` [Just "NOERROR", Just "NXDOMAIN"]

-- | The same address however it is written (IPv6 has many ways).
sameAddress :: Text -> Text -> Bool
sameAddress a b = expand a == expand b
  where
    expand t
        | Text.any (== ':') t = case Text.breakOn "::" (Text.toLower t) of
            (l, "") -> map digits (groups l)
            (l, r) -> let (ls, rs) = (groups l, groups (Text.drop 2 r)) in map digits (ls <> replicate (8 - length ls - length rs) "0" <> rs)
        | otherwise = [t]
    groups t = filter (not . Text.null) (Text.splitOn ":" t)
    digits g = let d = Text.dropWhile (== '0') g in if Text.null d then "0" else d

-- | What is wrong with port 25, from what the other server said first.
greetingWanting :: Text -> Either Text Text -> [Text]
greetingWanting probe got = case got of
    Right line | "220" `Text.isPrefixOf` line -> []
    Right line -> ["port 25 of " <> probe <> " was reached but does not greet like a mail server: " <> tshow (Text.filter Char.isPrint (Text.take 60 line))]
    Left why -> ["port 25 is closed outwards, or " <> probe <> " is no mail server (" <> why <> "): most hosts close it until they are asked"]

-- | The first line on port 25, then @QUIT@. Ten seconds at most.
greeting :: String -> IO (Either Text Text)
greeting there = do
    got <- timeout 10000000 (try talk)
    pure $ case got of
        Nothing -> Left "no answer in ten seconds"
        Just (Left (_ :: IOException)) -> Left "no connection"
        Just (Right line) -> Right (Text.decodeUtf8With Text.lenientDecode line)
  where
    talk = do
        found <- Net.getAddrInfo (Just Net.defaultHints{Net.addrSocketType = Net.Stream, Net.addrFamily = Net.AF_INET}) (Just there) (Just "25")
        case found of
            [] -> throwIO (userError "no address")
            a : _ -> bracket (Net.openSocket a) Net.close $ \s -> do
                Net.connect s (Net.addrAddress a)
                line <- Net.recv s 512
                if ByteString.null line then pure () else Net.sendAll s "QUIT\r\n"
                pure line

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
