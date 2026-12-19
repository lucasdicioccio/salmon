{-# LANGUAGE FlexibleContexts #-}

{- | A node whose @down@ was made a no-op on purpose: its effect is the
machine's, not the declaration's, so retiring the declaration leaves it in
place.

The only writer is 'Salmon.Builtin.Nodes.Debian.Package.packagesKept' (a
recipe's Debian packages, kept on @run down@: the owner's answer on PR 405).
The marker exists for two readers that cannot see that a function is
@pure ()@:

* 'Salmon.Builtin.Nodes.Debian.Package.batchPackages', which on the way down
  would otherwise replace the kept nodes with one @apt-get remove@ batch built
  from their 'Salmon.Builtin.Nodes.Debian.Package.Package's;
* tests asserting that a recipe's package nodes are kept.

Like "Salmon.Op.Contained", it is left out of 'Salmon.Op.Dag.Representative'
(it is teardown policy, not node identity), so adopting 'packagesKept' renders
nothing different and restarts nothing under @run serve@. A consequence: two
declarations of one package, one kept and one not, compare equal, and the fold
keeps whichever it met first; wrap the whole binary's graph so they agree.
-}
module Salmon.Op.KeptOnDown (
    KeptOnDown (..),
    isKeptOnDownDynamic,
    isKeptOnDown,
) where

import Data.Dynamic (Dynamic, fromDynamic)
import Data.Maybe (isJust)
import GHC.Records (HasField (..))

-- | Marker: this node's @down@ is deliberately nothing. See the module header.
data KeptOnDown = KeptOnDown
    deriving (Show, Eq)

isKeptOnDownDynamic :: Dynamic -> Bool
isKeptOnDownDynamic d = isJust (fromDynamic d :: Maybe KeptOnDown)

isKeptOnDown :: (HasField "dynamics" ext [Dynamic]) => ext -> Bool
isKeptOnDown ext = any isKeptOnDownDynamic (getField @"dynamics" ext)
