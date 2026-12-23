-- | Port of the part of `Salmon.Builtin.Nodes.Debian.Package` the migrator
-- | uses: a package node, the apt index node it stands on, and the rewrite
-- | that batches both. As in Haskell a package is never removed on `down`.
module Salmon.Builtin.Nodes.Debian.Package
  ( deb
  , debs
  , batchPackages
  ) where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Salmon.Actions.UpDown (CheckResult(..))
import Salmon.Builtin.Extension (Extension, Op, deps, nodeps, op)
import Salmon.Builtin.Nodes.Binary (Command, exec, output, proc)
import Salmon.Op.Actions (Act, Actions(..))
import Salmon.Op.DagCompact (Dag, edgeList, nodeCount)
import Salmon.Op.DagCompact as Dag
import Salmon.Op.OpGraph (node)
import Salmon.Op.Ref (mkRef)

deb :: String -> Op
deb pkg = op "deb" (deps \_ -> [ aptIndex [ pkg ] ]) _
  { help = "installs " <> pkg
  , ref = mkRef "debian-deb" pkg
  , check = checkInstalled [ pkg ]
  , up = install [ pkg ]
  , packages = [ pkg ]
  }

-- | Several packages, one apt-get.
debs :: Array String -> Op
debs pkgs = op "debs" (deps \_ -> [ aptIndex pkgs ]) _
  { help = "installs " <> show (Array.length pkgs) <> " packages"
  , notes = pkgs
  , ref = mkRef "debian-deb-set" (String.joinWith "\n" pkgs)
  , check = checkInstalled pkgs
  , up = install pkgs
  }

aptIndex :: Array String -> Op
aptIndex pkgs = op "apt-index" nodeps _
  { help = "refreshes apt's package lists unless they already offer " <> case pkgs of
      [ one ] -> one
      many -> show (Array.length many) <> " packages"
  , notes = pkgs
  , ref = mkRef "debian-apt-index" (String.joinWith "\n" pkgs)
  , check = checkIndex pkgs
  , up = exec (noninteractive (proc "apt-get" [ "update", "-q" ]))
  , indexFor = pkgs
  }

noninteractive :: Command -> Command
noninteractive c = c { set = [ { name: "DEBIAN_FRONTEND", value: "noninteractive" } ] }

install :: Array String -> Effect Unit
install pkgs = exec (noninteractive (proc "apt-get" ([ "install", "-y", "-q" ] <> pkgs)))

lines :: String -> Array String
lines = String.split (String.Pattern "\n")

before :: String -> String -> String
before mark text = String.trim (fromMaybe "" (Array.head (String.split (String.Pattern mark) text)))

-- | Installed: an installed package is it, or `Provides` it.
checkInstalled :: Array String -> Effect CheckResult
checkInstalled wanted = do
  done <- output (proc "dpkg-query" [ "-W", "-f=${db:Status-Status}|${binary:Package}|${Provides}\n" ])
  pure
    if done.code /= 0 then Unknown
    else case Array.filter (\p -> not (Set.member p (available done.out))) wanted of
      [] -> Success
      missing -> Failure ("not installed: " <> String.joinWith ", " missing)
  where
  available :: String -> Set String
  available out = Set.fromFoldable (Array.concatMap names (lines out))
  names line = case String.split (String.Pattern "|") line of
    [ status, name, provides ]
      | String.trim status == "installed" ->
          Array.cons (before ":" name) (map (before ":" <<< before "(") (String.split (String.Pattern ",") provides))
    _ -> []

-- | Every package installed, or apt has a candidate for each.
checkIndex :: Array String -> Effect CheckResult
checkIndex wanted = do
  installed <- checkInstalled wanted
  case installed of
    Success -> pure Success
    _ -> do
      done <- output (proc "apt-cache" (Array.cons "policy" wanted)) { set = [ { name: "LC_ALL", value: "C" } ] }
      pure
        if done.code /= 0 then Unknown
        else case Array.filter (\p -> not (Array.elem p (candidates (lines done.out)))) wanted of
          [] -> Success
          missing -> Failure ("no installation candidate in the apt index for: " <> String.joinWith ", " missing)
  where
  candidates ls = foldl step { current: "", found: [] } ls # _.found
  step acc line
    | String.take 1 line /= " " && CodeUnits.takeRight 1 line == ":" = acc { current = CodeUnits.dropRight 1 line }
    | otherwise = case String.stripPrefix (String.Pattern "Candidate:") (String.trim line) of
        Just v | String.trim v /= "(none)" && acc.current /= "" -> { current: "", found: Array.snoc acc.found acc.current }
        _ -> acc

-------------------------------------------------------------------------------

-- | One index node for every index node, one install for every package node,
-- | with their edges. The Haskell rewrite also batches removals; no package
-- | node in this port asks for one.
batchPackages :: Dag Extension -> Dag Extension
batchPackages = batch _.packages install' <<< batch _.indexFor index'
  where
  install' pkgs = amended (debs pkgs) \ext -> ext
    { ref = mkRef "debian-deb-batch" (String.joinWith "\n" (Array.cons "install" pkgs))
    , help = "installs " <> show (Array.length pkgs) <> " packages in one apt-get"
    }
  index' pkgs = amended (aptIndex pkgs) _ { ref = mkRef "debian-apt-index-batch" (String.joinWith "\n" pkgs) }

amended :: Op -> (Extension -> Extension) -> Maybe (Act Extension)
amended o f = case node o of
  Actions act -> Just act { extension = f act.extension }
  Actionless -> Nothing

-- | Replace every node with some `of'` by one node over all of them.
batch :: (Extension -> Array String) -> (Array String -> Maybe (Act Extension)) -> Dag Extension -> Dag Extension
batch of' make dag = case make pkgs of
  Just act | not (Array.null pkgs) -> Dag.fromNodes (Array.cons act kept) dag.conflicts
    { dependency: map _.a edges, dependant: map _.b edges }
  _ -> dag
  where
  pkgs = Array.nub (Array.sort (Array.concatMap (\act -> of' act.extension) dag.acts))
  member act = not (Array.null (of' act.extension))
  -- in walk order, so that the new graph is applied in the old one's order
  ordered = Array.mapMaybe (\i -> { i, act: _ } <$> Array.index dag.acts i) dag.order
  survivors = Array.filter (not member <<< _.act) ordered
  kept = map _.act survivors
  -- first, so that packages go before what only assumes them: a file handed
  -- to the `postgres` group has no edge on the package that makes the group
  joint = 0
  renumbered :: Array Int
  renumbered = ST.run do
    out <- STArray.thaw (Array.replicate (nodeCount dag) joint)
    k <- STRef.new 1
    ST.foreach survivors \s -> do
      n <- STRef.read k
      _ <- STArray.poke s.i n out
      void (STRef.write (n + 1) k)
    STArray.unsafeFreeze out
  new i = fromMaybe joint (Array.index renumbered i)
  old = edgeList dag
  -- through a Set: `Array.nub` is quadratic under purust (see the report)
  edges = Array.fromFoldable (Set.fromFoldable (Array.filter (\e -> e.a /= e.b) (Array.zipWith (\a b -> { a: new a, b: new b }) old.dependency old.dependant)))
