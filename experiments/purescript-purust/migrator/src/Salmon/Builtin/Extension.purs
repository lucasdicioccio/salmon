-- | Port of `Salmon.Builtin.Extension` (salmon-ops), reduced to what the
-- | one-shot drivers read. `dynamics :: [Dynamic]` has no counterpart: the two
-- | markers the migrator's graph is rewritten on are fields.
module Salmon.Builtin.Extension
  ( Extension
  , Op
  , Track'
  , File(..)
  , op
  , deps
  , nodeps
  , noop
  , realNoop
  , ignoreTrack
  , placeholder
  , fileOp
  , filePath
  , withFile
  , sameRepresentative
  ) where

import Prelude

import Effect (Effect)
import Salmon.Actions.UpDown (CheckResult(..))
import Salmon.Op.Actions (Act, Actions(..))
import Salmon.Op.Graph (Graph(..))
import Salmon.Op.Later (Later(..))
import Salmon.Op.OpGraph (OpGraph(..), inject)
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track(..), run)

type Extension =
  { help :: String
  , notes :: Array String
  , ref :: Ref
  , up :: Effect Unit
  , check :: Effect CheckResult
  , down :: Effect Unit
  -- | what a Debian package node installs, and what an apt index node asks after
  , packages :: Array String
  , indexFor :: Array String
  }

type Op = OpGraph Later (Actions Extension)

type Track' a = Track Later (Actions Extension) a

nodeps :: Later (Graph Op)
nodeps = pure (Vertices [])

-- | The predecessors are a function: PureScript is strict, and building them
-- | with the node would build the whole graph once per path.
deps :: (Unit -> Array Op) -> Later (Graph Op)
deps xs = Later \_ -> Vertices (xs unit)

realNoop :: Op
realNoop = OpGraph { predecessors: nodeps, node: Actionless }

ignoreTrack :: forall a. Track' a
ignoreTrack = Track (const realNoop)

noop :: String -> Op
noop short = op short nodeps identity

op :: String -> Later (Graph Op) -> (Extension -> Extension) -> Op
op short predecessors f = OpGraph
  { predecessors
  , node: Actions
      { shorthand: short
      , extension: f
          { help: ""
          , notes: []
          , ref: mkRef "noop" short
          , up: pure unit
          , check: pure Immaterial
          , down: pure unit
          , packages: []
          , indexFor: []
          }
      }
  }

placeholder :: String -> String -> Op
placeholder short t = op short nodeps _ { ref = mkRef short t }

-- | What `Salmon.Op.Dag.sameRepresentative` compares.
sameRepresentative :: Act Extension -> Act Extension -> Boolean
sameRepresentative a b =
  a.shorthand == b.shorthand
    && a.extension.help == b.extension.help
    && a.extension.notes == b.extension.notes
    && a.extension.packages == b.extension.packages
    && a.extension.indexFor == b.extension.indexFor

-- | `Salmon.Builtin.Nodes.Filesystem.File`: a path, and what makes it.
data File
  = PreExisting String
  | Generated (Track' String) String

filePath :: File -> String
filePath = case _ of
  PreExisting path -> path
  Generated _ path -> path

fileOp :: File -> Op
fileOp = case _ of
  PreExisting path -> placeholder "pre-existing-file" path
  Generated t path -> run t path

withFile :: File -> (String -> Op) -> Op
withFile file f = f (filePath file) `inject` fileOp file
