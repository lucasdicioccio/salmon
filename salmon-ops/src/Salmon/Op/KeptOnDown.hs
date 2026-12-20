{-# LANGUAGE FlexibleContexts #-}

{- | A node whose @down@ was made a no-op on purpose: its effect is the
machine's, not the declaration's, so retiring the declaration leaves it in
place.

The writers are 'Salmon.Builtin.Nodes.Debian.Package.deb' and @debs@
themselves: since the owner's answer to escalation @adaf4623@ (2026-12-20,
option C) a package node's @down@ removes nothing unless the graph asks with
'Salmon.Builtin.Nodes.Debian.Package.packagesRemovedOnDown', which takes the
marker away. ('Salmon.Builtin.Nodes.Debian.Package.packagesKept' writes it
too, which is now what a package node already has.) The marker exists for
two readers that cannot see that a function is @pure ()@:

* 'Salmon.Builtin.Nodes.Debian.Package.batchPackages', which on the way down
  would otherwise replace the kept nodes with one @apt-get remove@ batch built
  from their 'Salmon.Builtin.Nodes.Debian.Package.Package's;
* tests asserting that a recipe's package nodes are kept.

Like "Salmon.Op.Contained", it is left out of 'Salmon.Op.Dag.Representative'
(it is teardown policy, not node identity), so adopting 'packagesKept' renders
nothing different and restarts nothing under @run serve@. A consequence: two
declarations of one package, one kept and one not, compare equal, and the fold
keeps whichever it met first; wrap the whole binary's graph so they agree.

'RemovalOnDown' is its companion: the @down@ a kept package node would run if
asked (the guarded removal), carried on @dynamics@ so that
'Salmon.Builtin.Nodes.Debian.Package.packagesRemovedOnDown' can put it back.
It is left out of 'Salmon.Op.Dag.Representative' for the same reason.
-}
module Salmon.Op.KeptOnDown (
    KeptOnDown (..),
    isKeptOnDownDynamic,
    isKeptOnDown,
    RemovalOnDown (..),
    isRemovalOnDownDynamic,
    removalOnDown,
) where

import Data.Dynamic (Dynamic, fromDynamic)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import GHC.Records (HasField (..))

-- | Marker: this node's @down@ is deliberately nothing. See the module header.
data KeptOnDown = KeptOnDown
    deriving (Show, Eq)

isKeptOnDownDynamic :: Dynamic -> Bool
isKeptOnDownDynamic d = isJust (fromDynamic d :: Maybe KeptOnDown)

isKeptOnDown :: (HasField "dynamics" ext [Dynamic]) => ext -> Bool
isKeptOnDown ext = any isKeptOnDownDynamic (getField @"dynamics" ext)

{- | The @down@ a node marked 'KeptOnDown' would run, were it not kept. A
function, so it renders as nothing ('Salmon.Op.Dag.Representative' leaves it
out). See the module header.
-}
newtype RemovalOnDown = RemovalOnDown (IO ())

isRemovalOnDownDynamic :: Dynamic -> Bool
isRemovalOnDownDynamic d = isJust (fromDynamic d :: Maybe RemovalOnDown)

-- | The first 'RemovalOnDown' on a node's @dynamics@, if any.
removalOnDown :: (HasField "dynamics" ext [Dynamic]) => ext -> Maybe (IO ())
removalOnDown ext = listToMaybe (mapMaybe (\d -> (\(RemovalOnDown act) -> act) <$> fromDynamic d) (getField @"dynamics" ext))
