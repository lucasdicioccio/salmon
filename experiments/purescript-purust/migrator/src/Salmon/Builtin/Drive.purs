-- | The drivers over an `Op`: fold, report collisions, rewrite, walk.
module Salmon.Builtin.Drive
  ( folded
  , upTree
  , runUp
  , runDown
  , printReport
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.List as List
import Data.String as String
import Effect (Effect)
import Effect.Console (log)
import Salmon.Actions.UpDown (Outcome(..), Report(..), downDag, upDag)
import Salmon.Builtin.Extension (Extension, Op, sameRepresentative)
import Salmon.Builtin.Nodes.Debian.Package (batchPackages)
import Salmon.Op.DagCompact (Dag, foldDag)

folded :: Op -> Effect (Dag Extension)
folded o = do
  let dag = foldDag sameRepresentative o
  for_ (List.reverse dag.conflicts) \c ->
    line "conflicting" c.kept.shorthand c.kept.extension.help
  pure dag

-- | The nested walk a node runs from inside its own `up`: no rewrite, as in Haskell.
upTree :: Op -> Effect Boolean
upTree o = folded o >>= upDag printReport

runUp :: Op -> Effect Boolean
runUp o = folded o >>= batchPackages >>> upDag printReport

-- | Going down no package is wanted, and none is removed: nothing to batch.
runDown :: Op -> Effect Boolean
runDown o = folded o >>= downDag printReport

printReport :: Report Extension -> Effect Unit
printReport (Report outcome act) = case outcome of
  Skip -> say "skip"
  Eval -> say "eval"
  Done -> say "done"
  Blocked -> say "blocked"
  Failed why -> do
    say "failed"
    for_ (Array.filter (_ /= "") (String.split (String.Pattern "\n") why)) \l -> log ("  " <> l)
  where
  say verb = line verb act.shorthand act.extension.help

line :: String -> String -> String -> Effect Unit
line verb short help = log (String.joinWith "\t" [ verb, short, help ])
