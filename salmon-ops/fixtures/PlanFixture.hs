{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The binary "Test.PlanOnlySpec" and "Test.PlanDownSpec"
(@salmon-ops-recipes@) drive @query plan@, @run up --plan@ and @run down
--plan@ with: a real salmon command line over a graph written in the
directive, node by node.

> {"nodes": [ {"name": "app", "needs": ["conf"], "marks": []}
>           , {"name": "conf", "needs": [], "marks": ["unchecked"]} ]}

The first node is the root. Bringing a node up creates a file of its name in
the working directory and appends the name to @applied.log@; the node's check
looks for the file. Taking it down removes the file and appends the name to
@removed.log@. A mark changes that:

[@unchecked@] the node has no check
[@fails@] its @up@ throws
[@stays@] its @down@ throws
[@disruptive@] it waits for a maintenance window
[@build@, @deploy@] its phase of a two-phase pass
[@guarded@] it does not start without a file named @go@
[@batch@] a rewrite collects these nodes into one, called @batch@
[@greedy@] the same by a rewrite that does not heed what a pass leaves alone,
    which is a mistake a rewrite can make
-}
module Main (main) where

import Control.Monad (when)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeFileStrict)
import Data.Dynamic (toDyn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Options.Applicative (help, info, metavar, progDesc, strArgument)
import Options.Generic (ParseRecord (..))
import System.Directory (doesFileExist, removeFile)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension (Extension, Op, Track', deps, inBuildPhase, inDeployPhase, nodeps, op, opAct)
import qualified Salmon.Builtin.Extension as Extension
import Salmon.Builtin.Guarded (Precondition (..), defaultGuarding, guarded)
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Rewrite (Phase (..), Rewrite)
import qualified Salmon.Op.Rewrite as Rewrite
import Salmon.Op.Track (Track (..))
import Salmon.Op.Window (disruptive)
import Salmon.Reporter (reportPrint)
import qualified Salmon.Reporter.UpDownText as UpDownText

newtype Seed = Seed FilePath

instance ParseRecord Seed where
    parseRecord = Seed <$> strArgument (metavar "FILE" <> help "a directive, printed as it is read")

newtype Spec = Spec {nodes :: [Node]}
    deriving (Generic)

data Node = Node
    { name :: Text
    , needs :: [Text]
    , marks :: [Text]
    }
    deriving (Generic)

instance FromJSON Spec
instance ToJSON Spec
instance FromJSON Node
instance ToJSON Node

-- | What a collecting rewrite reads off a node: whether it is of the greedy
-- kind, how to apply it and how to take it down.
data Collected = Collected Bool (IO ()) (IO ())

program :: Track' Spec
program = Track $ \spec ->
    let byName = Map.fromList [(n.name, n) | n <- spec.nodes]
        build n = op n.name (deps [build d | k <- n.needs, Just d <- [Map.lookup k byName]]) (dress n)
     in case spec.nodes of
            [] -> op "nothing" nodeps id
            (root : _) -> build root

dress :: Node -> Extension -> Extension
dress n x = foldr mark plain n.marks
  where
    file = Text.unpack n.name
    apply = do
        when ("fails" `elem` n.marks) $ ioError (userError "told to fail")
        appendFile "applied.log" (file <> "\n")
        writeFile file ""
    remove = do
        when ("stays" `elem` n.marks) $ ioError (userError "told to stay")
        appendFile "removed.log" (file <> "\n")
        there <- doesFileExist file
        when there $ removeFile file
    plain =
        x
            { Extension.ref = mkRef "plan-fixture" n.name
            , Extension.help = "creates " <> n.name
            , Extension.up = apply
            , Extension.down = remove
            , Extension.check = present file
            }
    mark :: Text -> Extension -> Extension
    mark m e = case m of
        "unchecked" -> e{Extension.check = pure Immaterial}
        "disruptive" -> disruptive e
        "build" -> inBuildPhase e
        "deploy" -> inDeployPhase e
        "guarded" -> guarded defaultGuarding (go <$> doesFileExist "go") e
        "batch" -> e{Extension.dynamics = toDyn (Collected False apply remove) : e.dynamics}
        "greedy" -> e{Extension.dynamics = toDyn (Collected True apply remove) : e.dynamics}
        _ -> e
    go there = if there then Met else Unmet "no file named go"

present :: FilePath -> IO CheckResult
present file = do
    there <- doesFileExist file
    pure (if there then Success else Failure ("there is no " <> Text.pack file))

collect :: Rewrite Extension
collect phase computed = case opAct batch of
    Just act | not (null members) -> Rewrite.introduce act (Set.fromList (map fst members)) computed
    _ -> computed
  where
    members :: [(Ref, (IO (), IO ()))]
    members =
        [ (r, (sequence_ [apply | Collected _ apply _ <- cs], sequence_ [remove | Collected _ _ remove <- cs]))
        | (r, cs) <- Rewrite.collectDynamic computed
        , or [greedy | Collected greedy _ _ <- cs] || Set.notMember r phase.phaseIgnored
        ]
    batch :: Op
    batch = op "batch" nodeps $ \x ->
        x
            { Extension.ref = mkRef "plan-fixture-batch" ()
            , Extension.help = "creates " <> Text.pack (show (length members)) <> " files"
            , Extension.up = mapM_ (fst . snd) members
            , Extension.down = mapM_ (snd . snd) members
            }

main :: IO ()
main = do
    cmd <- CLI.parseCommandLine (info parseRecord (progDesc "a graph written in the directive, for the tests of query plan"))
    CLI.execCommandOrSeedWithRewrites reportPrint UpDownText.reportText [collect] configure program cmd
  where
    configure = Configure $ \(Seed path) -> either fail pure =<< eitherDecodeFileStrict path
