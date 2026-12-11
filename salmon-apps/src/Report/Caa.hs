{-# LANGUAGE OverloadedStrings #-}

{- | The pure half of @salmon-report@'s CAA probe (RFC 8659): may a declared
certificate authority issue for a domain and for its wildcard? No IO here;
"Report" holds the @dig@ calls.

The case it exists for is the self-hosted tunnel's preflight
(@specs/self-hosted-tunnel.md@): the edge asks a CA for @*.tun.example.com@,
and a CAA record the operator (or a parent zone's owner) set long ago, naming
another CA, makes that order fail late and far from its cause.

What a CA does, and what this module copies:

* The /relevant/ record set is the first non-empty CAA set found climbing
  from the name towards the root, the root excluded ('walkCaa'). A wildcard
  @*.D@ is looked up as @D@. A name that does not exist, or exists without
  CAA records, sends the walk one label up.
* For @D@ only @issue@ records count; for @*.D@ the @issuewild@ records when
  the set has any, else the @issue@ records ('permissionFor'). No record of
  the tag that counts means any CA may issue.
* A record whose critical flag (128) is set on a tag this module does not
  know forbids issuance by a CA that does not know it either.
* A lookup that fails (SERVFAIL) is a refusal for Let's Encrypt, so it is
  reported as one; a resolver refusing to answer this host says nothing of
  the zone and is @unknown@.

Not looked at: @accounturi@/@validationmethods@ parameters are reported, not
judged (this report does not know the requesting account), and DNSSEC is not
checked.
-}
module Report.Caa (
    -- * Records
    CaaRecord (..),
    parseCaaRecord,
    caaRecords,
    renderCaaRecord,
    parseIssueValue,

    -- * The walk to the relevant set
    caaNames,
    CaaStep (..),
    caaStep,
    CaaRelevant (..),
    walkCaa,

    -- * Judgement
    Permission (..),
    permissionFor,
    criticalUnknown,
    caaQuestion,
    judgeCaa,
) where

import Data.Bits ((.&.))
import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as Text
import Text.Read (readMaybe)

import Report.Dns (DigAnswer (..), DigRecord (..), Judgement (..), normalizeName, parentCandidates)

-------------------------------------------------------------------------------
-- Records

-- | One CAA record: flags, the tag (lower-cased) and the value, unquoted.
data CaaRecord = CaaRecord
    { caaFlags :: Int
    , caaTag :: Text
    , caaValue :: Text
    }
    deriving (Eq, Show)

-- | Reads the data @dig@ prints for a CAA record: @0 issue "letsencrypt.org"@.
parseCaaRecord :: Text -> Maybe CaaRecord
parseCaaRecord t = case Text.words t of
    (f : tag : _)
        | Text.all isDigit f
        , Just flags <- readMaybe (Text.unpack f)
        , flags <= 255
        , Text.all (\c -> c /= '"' && c /= '\\') tag ->
            let rest = Text.strip (Text.drop (Text.length tag) (Text.stripStart (Text.drop (Text.length f) (Text.stripStart t))))
             in Just (CaaRecord flags (Text.toLower tag) (unquote rest))
    _ -> Nothing
  where
    unquote v = maybe v id (Text.stripPrefix "\"" v >>= Text.stripSuffix "\"")

{- | The CAA records of an answer, whatever their owner (a resolver that
followed an alias gives the target's), and the data it could not read.
-}
caaRecords :: DigAnswer -> ([CaaRecord], [Text])
caaRecords ans = foldr split ([], []) [recData r | r <- digRecords ans, recType r == "CAA"]
  where
    split d (ok, bad) = maybe (ok, d : bad) (\r -> (r : ok, bad)) (parseCaaRecord d)

renderCaaRecord :: CaaRecord -> Text
renderCaaRecord r = Text.pack (show (caaFlags r)) <> " " <> caaTag r <> " \"" <> caaValue r <> "\""

{- | An @issue@/@issuewild@ value: the issuer's domain ('Nothing' when the
record names none, i.e. forbids every CA) and its parameters, as written.
-}
parseIssueValue :: Text -> (Maybe Text, [Text])
parseIssueValue v = (if Text.null issuer then Nothing else Just issuer, params)
  where
    (d, rest) = Text.breakOn ";" v
    issuer = normalizeName d
    params = filter (not . Text.null) (Text.strip <$> Text.splitOn ";" (Text.drop 1 rest))

-------------------------------------------------------------------------------
-- The walk

-- | The names asked, in order: the domain (without a leading @*.@), then its parents up to the TLD.
caaNames :: Text -> [Text]
caaNames domain = baseName domain : parentCandidates (baseName domain)

-- | The domain, normalised, without a leading @*.@: a wildcard is looked up at its base.
baseName :: Text -> Text
baseName domain = let n = normalizeName domain in maybe n id (Text.stripPrefix "*." n)

-- | What one name's CAA answer says about the walk.
data CaaStep
    = -- | records here: the relevant set (and data that did not read as CAA)
      StepFound [CaaRecord] [Text]
    | -- | nothing here, go one label up (what was answered)
      StepClimb Text
    | -- | the lookup failed in a way a CA takes as a refusal
      StepFailed Text
    | -- | nothing usable came back (why)
      StepSilent Text
    deriving (Eq, Show)

-- | Reads one @dig CAA@ answer; a 'Left' is a command that could not run.
caaStep :: Either Text DigAnswer -> CaaStep
caaStep (Left why) = StepSilent why
caaStep (Right ans) = case digStatus ans of
    Nothing -> StepSilent "no answer"
    Just "NOERROR" -> case caaRecords ans of
        ([], []) -> StepClimb "NOERROR, no CAA record"
        (rs, bad) -> StepFound rs bad
    Just "NXDOMAIN" -> StepClimb "NXDOMAIN"
    Just "SERVFAIL" -> StepFailed "SERVFAIL"
    Just other -> StepSilent ("the resolver answers " <> other)

{- | Where the walk stopped. Each carries the names passed on the way, with
what they answered, as evidence.
-}
data CaaRelevant
    = -- | the relevant set, at this name
      RelevantAt Text [CaaRecord] [Text] [(Text, Text)]
    | -- | no name up to the TLD has a CAA record
      NoCaa [(Text, Text)]
    | -- | the lookup of this name failed (status)
      WalkFailed Text Text [(Text, Text)]
    | -- | this name could not be asked (why)
      WalkSilent Text Text [(Text, Text)]
    deriving (Eq, Show)

-- | Climbs the names ('caaNames') asking each with the action, stopping at the first that is not a 'StepClimb'.
walkCaa :: (Monad m) => (Text -> m CaaStep) -> [Text] -> m CaaRelevant
walkCaa ask = go []
  where
    go passed [] = pure (NoCaa (reverse passed))
    go passed (n : ns) = do
        s <- ask n
        case s of
            StepClimb what -> go ((n, what) : passed) ns
            StepFound rs bad -> pure (RelevantAt n rs bad (reverse passed))
            StepFailed st -> pure (WalkFailed n st (reverse passed))
            StepSilent why -> pure (WalkSilent n why (reverse passed))

-------------------------------------------------------------------------------
-- Judgement

data Permission
    = -- | no record of the tag that counts: any CA may issue
      Unrestricted
    | -- | this tag names the issuer, with these parameters
      PermittedBy Text [Text]
    | -- | records of this tag exist and none names the issuer
      Forbidden Text
    deriving (Eq, Show)

{- | Whether the relevant set lets this issuer issue, for the domain
('False') or its wildcard ('True').
-}
permissionFor :: Bool -> Text -> [CaaRecord] -> Permission
permissionFor wildcard issuer rs
    | null ofTag = Unrestricted
    | (params : _) <- [ps | r <- ofTag, (Just i, ps) <- [parseIssueValue (caaValue r)], i == normalizeName issuer] = PermittedBy tag params
    | otherwise = Forbidden tag
  where
    tag
        | wildcard, any ((== "issuewild") . caaTag) rs = "issuewild"
        | otherwise = "issue"
    ofTag = filter ((== tag) . caaTag) rs

-- | Records with the critical flag on a tag a CA may not know.
criticalUnknown :: [CaaRecord] -> [CaaRecord]
criticalUnknown = filter (\r -> caaFlags r .&. 128 /= 0 && caaTag r `notElem` known)
  where
    known = ["issue", "issuewild", "iodef", "issuemail", "issuevmc", "contactemail", "contactphone"]

caaQuestion :: Text -> Text -> Text
caaQuestion domain issuer = "May " <> normalizeName issuer <> " issue certificates for " <> d <> " and *." <> d <> " (CAA)?"
  where
    d = baseName domain

-- | The finding for one issuer, from where the walk stopped.
judgeCaa :: Text -> Text -> CaaRelevant -> Judgement
judgeCaa domain issuer0 relevant = case relevant of
    NoCaa passed ->
        Judgement
            (Just True)
            (walked passed <> ["no CAA record from " <> d <> " up to its TLD: any CA may issue"])
            (Just ("Nothing restricts issuance. A CAA record on " <> d <> " or a parent zone, such as `" <> parentOf <> ". CAA 0 issue \"" <> issuer <> "\"`, would leave it to this CA alone (recommended, not required)."))
    WalkFailed n st passed ->
        Judgement
            (Just False)
            (walked passed <> ["the CAA lookup for " <> n <> " fails: " <> st])
            (Just ("A CA must find out whether CAA records exist, and Let's Encrypt refuses to issue when the lookup fails. The servers of " <> n <> " should answer NOERROR with no record when there is none."))
    WalkSilent n why passed ->
        Judgement Nothing (walked passed <> [n <> ": " <> why]) Nothing
    RelevantAt n rs bad passed
        | not (null bad) ->
            Judgement Nothing (common n rs passed <> ["data not read as CAA: " <> Text.intercalate ", " bad]) Nothing
        | (c : _) <- criticalUnknown rs ->
            Judgement
                (Just False)
                (common n rs passed <> ["critical flag on an unknown tag: " <> renderCaaRecord c])
                (Just "A record carries the critical flag on a property tag a CA may not know, and RFC 8659 has such a CA refuse to issue. Remove the flag, or the record.")
        | otherwise ->
            let forName = permissionFor False issuer rs
                forWild = permissionFor True issuer rs
                ok = all allowed [forName, forWild]
             in Judgement
                    (Just ok)
                    (common n rs passed <> ["for " <> d <> ": " <> describe forName, "for *." <> d <> ": " <> describe forWild])
                    (if ok then Nothing else Just (fix n [forName, forWild]))
  where
    issuer = normalizeName issuer0
    d = baseName domain
    parentOf = case parentCandidates d of
        (p : _ : _) -> p
        _ -> d
    walked passed = [n <> ": " <> what | (n, what) <- passed]
    common n rs passed = walked passed <> ["the relevant CAA set is at " <> n <> ": " <> Text.intercalate ", " (renderCaaRecord <$> rs)]
    allowed (Forbidden _) = False
    allowed _ = True
    describe Unrestricted = "no record restricts it"
    describe (PermittedBy tag []) = "named by " <> tag
    describe (PermittedBy tag ps) = "named by " <> tag <> ", only for requests matching " <> Text.intercalate "; " ps
    describe (Forbidden tag) = tag <> " records exist and none names " <> issuer
    fix n ps =
        "The CAA records at "
            <> n
            <> " leave out "
            <> issuer
            <> ", so it will refuse to issue. Add "
            <> Text.intercalate " and " ["`" <> n <> ". CAA 0 " <> t <> " \"" <> issuer <> "\"`" | Forbidden t <- dedupe ps]
            <> " to that zone."
    dedupe ps = foldr (\p acc -> if p `elem` acc then acc else p : acc) [] ps
