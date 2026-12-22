-- | Port of `Salmon.Op.GraphFold` (salmon-core). Ported as is.
module Salmon.Op.GraphFold
  ( Shape(..)
  , Branch(..)
  , foldWithContext
  ) where

import Prelude

import Control.Comonad.Cofree (Cofree, head, tail)
import Data.Foldable (foldMap)
import Salmon.Op.Graph (Graph(..))

data Shape = SVertices | SOverlay | SConnect

derive instance eqShape :: Eq Shape
derive instance ordShape :: Ord Shape

data Branch
  = FromVertices
  | FromOverlayL
  | FromOverlayR
  | FromConnectL
  | FromConnectR

derive instance eqBranch :: Eq Branch
derive instance ordBranch :: Ord Branch

foldWithContext
  :: forall a ctx r
   . Monoid r
  => ctx
  -> (ctx -> Shape -> a -> r)
  -> (ctx -> Branch -> a -> ctx)
  -> Cofree Graph a
  -> r
foldWithContext ctx0 onNode nextCtx = go ctx0
  where
  go ctx c =
    let
      x = head c
      gr = tail c
    in
      onNode ctx (shapeOf gr) x <> descend ctx x gr

  shapeOf :: forall b. Graph b -> Shape
  shapeOf (Vertices _) = SVertices
  shapeOf (Overlay _ _) = SOverlay
  shapeOf (Connect _ _) = SConnect

  descend ctx x (Vertices cs) = foldMap (go (nextCtx ctx FromVertices x)) cs
  descend ctx x (Overlay c1 c2) =
    foldMap (go (nextCtx ctx FromOverlayL x)) c1
      <> foldMap (go (nextCtx ctx FromOverlayR x)) c2
  descend ctx x (Connect c1 c2) =
    foldMap (go (nextCtx ctx FromConnectL x)) c1
      <> foldMap (go (nextCtx ctx FromConnectR x)) c2
