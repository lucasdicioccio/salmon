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
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import qualified Data.Text.IO as Text
import GHC.IO.Exception (ExitCode (..))
import GHC.IO.Handle (Handle)

import System.FilePath (takeDirectory, (</>))
import System.Process (StdStream (UseHandle), waitForProcess)
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (CreateProcess (..), proc)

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
already present in @nft list chain@'s output and, if so, reports
'Salmon.Actions.UpDown.Success' — the same "does the effect already exist"
shape as 'Salmon.Actions.UpDown.skipIfFileExists', just backed by a command's
output instead of the filesystem. If the chain itself doesn't exist yet (e.g.
the very first run, before its dependency has created it) a
'Salmon.Actions.UpDown.Failure' is naturally correct too: there is nothing to
find, so nothing to skip.
-}
skipIfNftRuleExists :: Chain -> Rule -> IO CheckResult
skipIfNftRuleExists c (RawRule terms) = do
    (code, out, _err) <-
        readCreateProcessWithExitCode
            ( proc
                "nft"
                [ "list"
                , "chain"
                , Text.unpack (netFamily c.chainTable.tableFamily)
                , Text.unpack c.chainTable.tableName
                , Text.unpack c.chainName
                ]
            )
            ""
    pure $ case code of
        ExitSuccess | wanted `Text.isInfixOf` Text.decodeUtf8With Text.lenientDecode out -> Success
        _ -> Failure ("no such rule in the chain: " <> wanted)
  where
    wanted :: Text
    wanted = Text.unwords terms

{- | Removes every rule of the chain whose listed text is exactly this rule's
rendered text, by handle: @nft delete rule@ takes a handle and nothing else.
A chain that cannot be listed (no such table or chain) holds no such rule,
so there is nothing to remove and this succeeds. The table and the chain
stay: like a directory shared by many nodes, they are created and never
removed (another rule may be standing in them).

The match is exact where 'skipIfNftRuleExists' looks for a substring: a
@down@ deletes only what is certainly this rule (two rules whose texts
overlap, @tcp dport 80 drop@ and @... tcp dport 80 drop@ with a saddr, stay
apart), at the cost that a rule nft lists in other words than it was written
in (@counter@ grows its counts) is seen by neither.
-}
deleteNftRule :: Reporter Report -> Chain -> Rule -> IO ()
deleteNftRule r c nftrule = do
    (code, out, _err) <-
        readCreateProcessWithExitCode
            ( proc
                "nft"
                [ "-a"
                , "list"
                , "chain"
                , Text.unpack (netFamily c.chainTable.tableFamily)
                , Text.unpack c.chainTable.tableName
                , Text.unpack c.chainName
                ]
            )
            ""
    case code of
        ExitSuccess ->
            forM_ (ruleHandles nftrule (Text.decodeUtf8With Text.lenientDecode out)) $ \h -> do
                let cmd = DeleteRule c h
                Binary.untrackedExec nftcommand cmd "" (contramap (RunNftCommand cmd) r)
        _ -> pure ()

{- | The handles of the rules in an @nft -a list chain@ listing whose text is
exactly the rule's rendered text (the words joined by single spaces, as
@nft@ prints them back), in listing order. Lines look like
@ip saddr 10.0.0.1 drop # handle 7@. The chain's own line
(@chain input { # handle 1@) is skipped, as is any line opening a block:
no rule's last word is @{@.
-}
ruleHandles :: Rule -> Text -> [Int]
ruleHandles (RawRule terms) listing =
    [ h
    | line <- Text.lines listing
    , let (body, rest) = Text.breakOn handleMarker (Text.strip line)
    , take 1 (reverse (Text.words body)) /= ["{"]
    , Text.unwords (Text.words body) == wanted
    , Just digits <- [Text.stripPrefix handleMarker rest]
    , not (Text.null digits)
    , Text.all isDigit digits
    , h <- [read (Text.unpack digits)]
    ]
  where
    wanted = Text.unwords (concatMap Text.words terms)
    handleMarker = " # handle "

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
