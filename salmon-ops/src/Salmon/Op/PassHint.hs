{-# LANGUAGE FlexibleContexts #-}

{- | What a node tells the pass about how it is best run, on @dynamics@: the
tag alone, so that "Salmon.Op.Dag" can leave it out of a node's
representative without importing what reads it ("Salmon.Op.Gather" and the
drivers).

A hint is scheduling, not effect. A pass that ignores every hint does the
same things, slower: a node may not rely on one for being right.
-}
module Salmon.Op.PassHint (
    PassHint (..),
    withPassHint,
    passHintsOf,
    isPassHint,
    standsAside,
) where

import Data.Dynamic (Dynamic, fromDynamic, toDyn)
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)

data PassHint
    = -- | this node prepares what every 'Uses' node of that name uses: a
      -- pass does all of these first where the graph's edges allow it
      -- (a unit file, before the services whose start has systemd read it)
      Prepares !Text
    | -- | this node uses what the 'Prepares' nodes of that name prepare
      Uses !Text
    | -- | this node's @up@ ends in a wait that needs nobody's turn
      -- ("Salmon.Op.Aside"): the sequential driver goes on with others then
      StandsAside
    deriving (Show, Eq, Ord)

-- | Add a hint to a node's @dynamics@, once.
withPassHint :: PassHint -> [Dynamic] -> [Dynamic]
withPassHint h ds
    | h `elem` passHintsOf ds = ds
    | otherwise = toDyn h : ds

passHintsOf :: [Dynamic] -> [PassHint]
passHintsOf = mapMaybe fromDynamic

isPassHint :: Dynamic -> Bool
isPassHint d = isJust (fromDynamic d :: Maybe PassHint)

standsAside :: [Dynamic] -> Bool
standsAside = elem StandsAside . passHintsOf
