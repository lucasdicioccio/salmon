module Salmon.Builtin.Nodes.Netfilter where

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), withBinary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

import System.IO (IOMode (ReadMode, WriteMode), withFile)

import Control.Monad (forM_, void)
import Data.Char (isDigit)
import Data.Dynamic (toDyn)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, maybeToList)
import Data.Unique (hashUnique, newUnique)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import qualified Data.Text.IO as Text
import GHC.IO.Exception (ExitCode (..))
import GHC.IO.Handle (Handle)

import System.FilePath (takeDirectory, (</>))
import System.Posix.Process (getProcessID)
import System.Process (StdStream (UseHandle), waitForProcess)
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (CreateProcess (..), proc)
import System.IO.Unsafe (unsafePerformIO)

-------------------------------------------------------------------------------
data Report
    = RunNftCommand !NftCommand !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------

data NetFamily
    = Inet
    deriving (Show)

-- TODO: Ip, Ip6, Arp, Bridge, NetDev

netFamily :: NetFamily -> Text
netFamily Inet = "inet"

data Table
    = Table
    { tableName :: Text
    , tableFamily :: NetFamily
    }
    deriving (Show)

{- | A base chain is one hooked into the netfilter packet path (as opposed to a
regular chain, which only runs when jumped to explicitly). Needed for e.g. NAT
postrouting or forwarding decisions to actually fire.
-}
data ChainType
    = FilterChain
    | NatChain
    deriving (Show)

chainTypeTxt :: ChainType -> Text
chainTypeTxt FilterChain = "filter"
chainTypeTxt NatChain = "nat"

data Hook
    = PreRouting
    | Input
    | Forward
    | Output
    | PostRouting
    deriving (Show)

hookTxt :: Hook -> Text
hookTxt PreRouting = "prerouting"
hookTxt Input = "input"
hookTxt Forward = "forward"
hookTxt Output = "output"
hookTxt PostRouting = "postrouting"

data ChainPolicy
    = Accept
    | Drop
    deriving (Show)

policyTxt :: ChainPolicy -> Text
policyTxt Accept = "accept"
policyTxt Drop = "drop"

data BaseChainSpec
    = BaseChainSpec
    { baseChainType :: ChainType
    , baseChainHook :: Hook
    , baseChainPriority :: Int
    , baseChainPolicy :: ChainPolicy
    }
    deriving (Show)

data Chain
    = Chain
    { chainName :: Text
    , chainTable :: Table
    , chainBase :: Maybe BaseChainSpec
    }
    deriving (Show)

-- | A regular (non-hooked) chain, only reachable via explicit jumps.
regularChain :: Text -> Table -> Chain
regularChain name t = Chain name t Nothing

-- | A base chain, hooked into the netfilter packet path.
baseChain :: Text -> Table -> BaseChainSpec -> Chain
baseChain name t spec = Chain name t (Just spec)

data Rule
    = RawRule [Text]
    deriving (Show)

data NftCommand
    = AddTable Table
    | AddChain Chain
    | AddRule Chain Rule
    | -- | by the handle @nft -a list chain@ shows; see 'ruleHandles'
      DeleteRule Chain Int
    deriving (Show)

table :: Reporter Report -> Track' (Binary "nft") -> Table -> Op
table r nft t =
    withBinary nft nftcommand cmd $ \add ->
        op "nft-table" nodeps $ \actions ->
            actions
                { help = "creates an Netfilter table"
                , ref = mkRef "nft-table" t.tableName
                , up = add r'
                , dynamics = [toDyn cmd]
                }
  where
    r' = contramap (RunNftCommand cmd) r
    cmd = AddTable t

chain :: Reporter Report -> Track' (Binary "nft") -> Chain -> Op
chain r nft c =
    withBinary nft nftcommand cmd $ \add ->
        op "nft-chain" (deps [table r nft c.chainTable]) $ \actions ->
            actions
                { help = "creates an Netfilter chain"
                , ref = mkRef "nft-chain" (c.chainTable.tableName, c.chainName)
                , up = add r'
                , dynamics = [toDyn cmd]
                }
  where
    r' = contramap (RunNftCommand cmd) r
    cmd = AddChain c

rule :: Reporter Report -> Track' (Binary "nft") -> Chain -> Rule -> Op
rule r nft c nftrule =
    withBinary nft nftcommand cmd $ \add ->
        op "nft-rule" (deps [chain r nft c]) $ \actions ->
            actions
                { help = "creates an Netfilter rule"
                , ref = mkRef "nft-rule" (c.chainTable.tableName, c.chainName, textual nftrule)
                , check = skipIfNftRuleExists c nftrule
                , up = add r'
                , down = deleteNftRule r c nftrule
                , dynamics = [toDyn cmd]
                }
  where
    r' = contramap (RunNftCommand cmd) r
    cmd = AddRule c nftrule
    textual :: Rule -> Text
    textual (RawRule txts) = Text.unwords txts

{- | @nft add rule@ is not idempotent on its own — reapplying the same rule
appends a duplicate each time instead of a no-op (nft rule handles aren't
content-addressed, so there's no equivalent of @ip route replace@ here).
Instead, this checks whether a line matching the rule's own rendered text is
already present in the chain's listing and, if so, reports
'Salmon.Actions.UpDown.Success' — the same "does the effect already exist"
shape as 'Salmon.Actions.UpDown.skipIfFileExists', just backed by a command's
output instead of the filesystem. If the chain itself doesn't exist yet (e.g.
the very first run, before its dependency has created it) a
'Salmon.Actions.UpDown.Failure' is naturally correct too: there is nothing to
find, so nothing to skip.

The match is a substring match ('listedAsSubstring'): the declared words as
they are, as before; then, when those are not found, through
'normaliseRuleText' (counts, quota use and last-used dropped); then, only in
a chain that has rules, @nft@'s own printing of the rule
('cachedCanonicalRuleText', computed at most once per process for each
declared text). So a rule whose words are a part of a longer listed rule is
still taken for present, as it always was; only a rule @nft@ lists in other
words is newly seen.
-}
skipIfNftRuleExists :: Chain -> Rule -> IO CheckResult
skipIfNftRuleExists c nftrule = do
    listing <- readNft (["-a", "list", "chain"] <> chainCoordinates c)
    case listing of
        Nothing -> pure absent
        Just out
            | listedAsSubstring nftrule [] out -> pure Success
            | null (listedRules out) -> pure absent
            | otherwise -> do
                canonical <- cachedCanonicalRuleText c nftrule
                pure $ case canonical of
                    Just t | listedAsSubstring nftrule [t] out -> Success
                    _ -> absent
  where
    absent = Failure ("no such rule in the chain: " <> declaredText nftrule)

{- | 'skipIfNftRuleExists''s match, pure: the rule is listed when

1. its declared words joined by single spaces are a substring of the
   listing with the @# handle N@ suffixes taken off (what @nft list chain@
   prints; the match the check always made), or
2. the declared words, or one of the extra candidates (@nft@'s printing of
   the rule), through 'normaliseRuleText', are a substring of a listed
   rule's text through the same normalisation.
-}
listedAsSubstring :: Rule -> [Text] -> Text -> Bool
listedAsSubstring nftrule@(RawRule terms) extra listing =
    Text.unwords terms `Text.isInfixOf` withoutHandles
        || or [cand `Text.isInfixOf` t | cand <- candidates, (t, _) <- listedRules listing]
  where
    withoutHandles = Text.unlines [fst (splitHandle line) | line <- Text.lines listing]
    candidates = filter (not . Text.null) (fmap normaliseRuleText (declaredText nftrule : extra))

{- | Removes every rule of the chain 'findRuleHandles' says is this rule, by
handle: @nft delete rule@ takes a handle and nothing else. A chain that
cannot be listed (no such table or chain) holds no such rule, so there is
nothing to remove and this succeeds. The table and the chain stay: like a
directory shared by many nodes, they are created and never removed (another
rule may be standing in them).
-}
deleteNftRule :: Reporter Report -> Chain -> Rule -> IO ()
deleteNftRule r c nftrule = do
    found <- findRuleHandles c nftrule
    forM_ (concat found) $ \h -> do
        let cmd = DeleteRule c h
        Binary.untrackedExec nftcommand cmd "" (contramap (RunNftCommand cmd) r)

{- | The handles of the rules in the chain that are this rule, in listing
order; 'Nothing' when the chain cannot be listed. The lookup behind
'deleteNftRule'.

A listed rule is this rule when its text, through 'normaliseRuleText',
equals one of two candidates through the same normalisation:

1. the declared words ('declaredText');
2. only when (1) matched nothing and the chain has rules: the rule as @nft@
   itself prints it back ('cachedCanonicalRuleText'), which catches what @nft@
   rewrites (@meta l4proto tcp th dport 9@ is listed as @tcp dport 9@,
   @iifname eth0@ as @iifname \"eth0\"@, @{80,443}@ as @{ 80, 443 }@, a
   @limit@ grows its default @burst@).

The comparison is of whole rules, never a substring: a rule whose text is a
part of a longer listed rule (@tcp dport 80 drop@ inside
@ip saddr 10.0.0.1 tcp dport 80 drop@) is not that rule, so a @down@ never
deletes another rule. (The check, 'skipIfNftRuleExists', is a substring
match: such a rule is taken for present there and kept here.)
-}
findRuleHandles :: Chain -> Rule -> IO (Maybe [Int])
findRuleHandles c nftrule = do
    listing <- readNft (["-a", "list", "chain"] <> chainCoordinates c)
    case listing of
        Nothing -> pure Nothing
        Just out -> do
            let listed = listedRules out
            case matchingHandles [declaredText nftrule] listed of
                []
                    | not (null listed) -> do
                        canonical <- cachedCanonicalRuleText c nftrule
                        pure (Just (matchingHandles (maybeToList canonical) listed))
                hs -> pure (Just hs)

{- | The rule as @nft@ prints it back, without adding it: in one transaction
(one @nft@ invocation, so all or nothing), create a regular chain of a fresh
name in the rule's own table (so the sets, maps and chains the rule names
resolve), add the rule there, and delete that chain again, with @-e@
(@--echo@) printing what was added. The ruleset is the same before and after
(a regular chain nothing jumps to sees no packet, and it is gone at commit);
only the ruleset's generation moves. @create@, not @add@: a chain of that name
already there fails the whole transaction instead of being deleted.

'Nothing' when @nft@ refuses (an older @nft@, a rule only valid in a base
chain, a name taken): the caller then has only the declared words.
-}
canonicalRuleText :: Chain -> Rule -> IO (Maybe Text)
canonicalRuleText c nftrule = do
    scratch <- scratchChainName
    echoed <- readNft (canonicalArgs c scratch nftrule)
    pure (echoed >>= echoedRule c scratch)

{- | 'canonicalRuleText', at most once per process for each family, table
and declared text ('declaredText'): the first answer @nft@ gives is kept and
reused by every later check and @down@ of that rule, so under @serve@ a rule
declared in other words than @nft@ lists pays for the scratch transaction
once, not on every check. Only an answer is kept: when @nft@ refuses (which
commits nothing, so nothing shows in @nft monitor@), the next call asks again,
since what it refused (a set the rule names not there yet) may be there by
then.
-}
cachedCanonicalRuleText :: Chain -> Rule -> IO (Maybe Text)
cachedCanonicalRuleText c nftrule = do
    known <- Map.lookup key <$> readIORef canonicalCache
    case known of
        Just t -> pure (Just t)
        Nothing -> do
            answer <- canonicalRuleText c nftrule
            forM_ answer $ \t -> atomicModifyIORef' canonicalCache (\m -> (Map.insert key t m, ()))
            pure answer
  where
    key = (netFamily c.chainTable.tableFamily, c.chainTable.tableName, declaredText nftrule)

-- | The process's 'cachedCanonicalRuleText' answers, by (family, table, declared text).
canonicalCache :: IORef (Map.Map (Text, Text, Text) Text)
canonicalCache = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE canonicalCache #-}

-- | A chain name no declaration uses: this process's id and a fresh number.
scratchChainName :: IO Text
scratchChainName = do
    pid <- getProcessID
    u <- newUnique
    pure ("salmon-canonical-" <> Text.pack (show pid) <> "-" <> Text.pack (show (hashUnique u)))

{- | The argv (after @nft@) of 'canonicalRuleText'. The commands are separated
by @;@ words: @nft@ joins its arguments and parses them as one script, so the
three commands are one transaction, and nothing is read from stdin.
-}
canonicalArgs :: Chain -> Text -> Rule -> [String]
canonicalArgs c scratch (RawRule terms) =
    mconcat
        [ ["-e", "create", "chain"]
        , coords
        , [";", "add", "rule"]
        , coords
        , fmap Text.unpack terms
        , [";", "delete", "chain"]
        , coords
        ]
  where
    coords = fmap Text.unpack [netFamily c.chainTable.tableFamily, c.chainTable.tableName, scratch]

{- | The rule's text in @nft -e@'s echo of 'canonicalArgs', e.g. the line
@add rule inet t salmon-canonical-7-1 tcp dport 9 counter packets 0 bytes 0 accept@.
-}
echoedRule :: Chain -> Text -> Text -> Maybe Text
echoedRule c scratch out =
    listToMaybe
        [ fst (splitHandle rest)
        | line <- Text.lines out
        , Just rest <- [Text.stripPrefix prefix (Text.strip line)]
        ]
  where
    prefix = Text.unwords ["add", "rule", netFamily c.chainTable.tableFamily, c.chainTable.tableName, scratch] <> " "

-- | The declared words as one text, each word's own spaces collapsed.
declaredText :: Rule -> Text
declaredText (RawRule terms) = Text.unwords (concatMap Text.words terms)

{- | The one normalisation every rule text goes through before two are
compared (the declared words, @nft@'s echo of them, each listed rule):
whitespace collapsed to single spaces, and the state @nft@ prints inside a
rule dropped, since it changes while the rule stays the same rule:

* @counter packets N bytes M@ is @counter@;
* a quota's @used N bytes@ (or @kbytes@, @mbytes@, @gbytes@) goes;
* @last used never@ / @last used 1ms@ is @last@.

Nothing else is rewritten: the forms @nft@ prints differently from how they
are written are left to 'canonicalRuleText', which asks @nft@.
-}
normaliseRuleText :: Text -> Text
normaliseRuleText = Text.unwords . go . Text.words
  where
    go ("counter" : "packets" : p : "bytes" : b : rest)
        | numeric p && numeric b = "counter" : go rest
    go ("used" : n : unit : rest)
        | numeric n && unit `elem` ["bytes", "kbytes", "mbytes", "gbytes"] = go rest
    go ("last" : "used" : _ : rest) = "last" : go rest
    go (w : rest) = w : go rest
    go [] = []
    numeric t = not (Text.null t) && Text.all isDigit t

{- | The rules of an @nft -a list chain@ listing, as (normalised text, handle),
in listing order. Lines look like @ip saddr 10.0.0.1 drop # handle 7@; the
handle is the last @# handle N@ of the line. The chain's own line
(@chain input { # handle 1@) is skipped, as is any line opening a block: no
rule's last word is @{@.
-}
listedRules :: Text -> [(Text, Int)]
listedRules listing =
    [ (normaliseRuleText body, h)
    | line <- Text.lines listing
    , let (body, handle) = splitHandle (Text.strip line)
    , take 1 (reverse (Text.words body)) /= ["{"]
    , Just h <- [handle]
    ]

-- | A listed line's text and its handle, when it ends with @# handle N@.
splitHandle :: Text -> (Text, Maybe Int)
splitHandle line =
    case Text.breakOnEnd handleMarker line of
        (before, digits)
            | not (Text.null before)
            , not (Text.null digits)
            , Text.all isDigit digits ->
                (Text.dropEnd (Text.length handleMarker) before, Just (read (Text.unpack digits)))
        _ -> (line, Nothing)
  where
    handleMarker = " # handle "

-- | The handles of the listed rules equal to one of the candidates, both through 'normaliseRuleText'.
matchingHandles :: [Text] -> [(Text, Int)] -> [Int]
matchingHandles candidates listed = [h | (t, h) <- listed, t `elem` wanted]
  where
    wanted = filter (not . Text.null) (fmap normaliseRuleText candidates)

{- | The handles of the rules in an @nft -a list chain@ listing that are the
declared words through 'normaliseRuleText' (no 'canonicalRuleText': pure),
in listing order.
-}
ruleHandles :: Rule -> Text -> [Int]
ruleHandles nftrule listing = matchingHandles [declaredText nftrule] (listedRules listing)

chainCoordinates :: Chain -> [String]
chainCoordinates c =
    fmap Text.unpack [netFamily c.chainTable.tableFamily, c.chainTable.tableName, c.chainName]

-- | Runs @nft@ with these arguments (stdin empty); its stdout when it exits 0.
readNft :: [String] -> IO (Maybe Text)
readNft args = do
    (code, out, _err) <- readCreateProcessWithExitCode (proc "nft" args) ""
    pure $ case code of
        ExitSuccess -> Just (Text.decodeUtf8With Text.lenientDecode out)
        _ -> Nothing

baseChainSpecTerms :: BaseChainSpec -> [Text]
baseChainSpecTerms spec =
    [ "{"
    , "type"
    , chainTypeTxt spec.baseChainType
    , "hook"
    , hookTxt spec.baseChainHook
    , "priority"
    , Text.pack (show spec.baseChainPriority)
    , ";"
    , "policy"
    , policyTxt spec.baseChainPolicy
    , ";"
    , "}"
    ]

nftcommand :: Command "nft" NftCommand
nftcommand = Command $ \cmd -> case cmd of
    (AddTable table) ->
        proc
            "nft"
            [ "add"
            , "table"
            , Text.unpack $ netFamily table.tableFamily
            , Text.unpack table.tableName
            ]
    (AddChain chain) ->
        proc "nft" $
            mconcat
                [
                    [ "add"
                    , "chain"
                    , Text.unpack $ netFamily chain.chainTable.tableFamily
                    , Text.unpack chain.chainTable.tableName
                    , Text.unpack chain.chainName
                    ]
                , maybe [] (fmap Text.unpack . baseChainSpecTerms) chain.chainBase
                ]
    (AddRule chain (RawRule terms)) ->
        proc "nft" $
            mconcat
                [
                    [ "add"
                    , "rule"
                    , Text.unpack $ netFamily chain.chainTable.tableFamily
                    , Text.unpack chain.chainTable.tableName
                    , Text.unpack chain.chainName
                    ]
                , fmap Text.unpack terms
                ]
    (DeleteRule chain handle) ->
        proc
            "nft"
            [ "delete"
            , "rule"
            , Text.unpack $ netFamily chain.chainTable.tableFamily
            , Text.unpack chain.chainTable.tableName
            , Text.unpack chain.chainName
            , "handle"
            , show handle
            ]

-- todo: ruleset turning chains into single-run
