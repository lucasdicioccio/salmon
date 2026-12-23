-- | Port of the three `Salmon.Builtin.Nodes.Filesystem` nodes the migrator's
-- | graph holds.
module Salmon.Builtin.Nodes.Filesystem
  ( dir
  , fileCopyFor
  , takeDirectory
  , takeFileName
  , (</>)
  , combine
  ) where

import Prelude

import Data.Either (either)
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Effect.Exception (throw, try)
import Salmon.Actions.UpDown (CheckResult(..))
import Salmon.Builtin.Extension (Op, deps, nodeps, op)
import Salmon.Host as Host
import Salmon.Op.Ref (mkRef)

infixr 5 combine as </>

combine :: String -> String -> String
combine a b
  | String.take 1 b == "/" = b
  | a == "" = b
  | CodeUnits.takeRight 1 a == "/" = a <> b
  | otherwise = a <> "/" <> b

takeDirectory :: String -> String
takeDirectory path = case String.lastIndexOf (String.Pattern "/") path of
  Nothing -> "."
  Just 0 -> "/"
  Just i -> String.take i path

takeFileName :: String -> String
takeFileName path = case String.lastIndexOf (String.Pattern "/") path of
  Nothing -> path
  Just i -> String.drop (i + 1) path

dir :: String -> Op
dir path = op "directory" nodeps _
  { help = "ensures " <> path <> " exists, including subdirs"
  , notes =
      [ "create dir recursively"
      , "does not delete contents of the directory"
      , "reapplies rather than parking under supervision; see supReapply"
      ]
  , ref = mkRef "directory" path
  , up = Host.createDirectories path
  , down = Host.removeDirectoryIfPresent path
  }

-- | `fileCopyWith` for a group and a mode: the shape `adminScript` uses.
fileCopyFor :: { group :: String, mode :: Int, modeText :: String } -> String -> String -> Op
fileCopyFor who src tgt = op "file-copy" (deps \_ -> [ dir (takeDirectory tgt) ]) _
  { help = "copies " <> src <> " " <> tgt
  , notes = [ "replaced whole, created with its owner and mode", "group " <> who.group, "mode " <> who.modeText ]
  , ref = mkRef "file-copy" (src <> "\n" <> tgt)
  , check = either (const Unknown) (if _ then Success else Failure ("not current: " <> tgt)) <$> try (Host.copyIsCurrent src tgt who.group who.mode)
  , up = do
      same <- Host.sameFile src tgt
      when same (throw ("refusing to copy " <> src <> " onto itself, " <> tgt))
      Host.copyOwned src tgt who.group who.mode
  , down = do
      same <- Host.sameFile src tgt
      unless same (Host.removeFileIfPresent tgt)
  }
