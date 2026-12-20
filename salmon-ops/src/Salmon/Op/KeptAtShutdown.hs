{-# LANGUAGE FlexibleContexts #-}

{- | A node whose @down@ destroys data, opted out of the full down at
shutdown ('Salmon.Actions.Serve.ShutdownFullDown', a role's
@RoleSupervisor.roleDownAtShutdown@).

A machine shutting down is not an operator deciding a database is no
longer wanted. The identity guards of these nodes (a Postgres system
identifier, a @salmon-template:@\/@salmon-clone:@ comment, a GCP ownership
label) prove salmon made the data; they do not prove anybody wants it gone,
and a full down at every reboot would drop it at every reboot. So the full
down's pass does not run the @down@ of a node marked here, __nor of anything
it stands on__ (its transitive dependencies): what such an effect needs (its
cluster, its directory, its user) is left too, because a dependency's own
@down@ may take the data with it without being marked itself (an @rm -rf@ of
a parent directory). The exception is a held service (@managed@): stopping a
process destroys nothing, so it is still let go when the pass reaches it.

Only the shutdown reads it: @run down@, @serve@'s @down@\/@clear@\/@only@
and every other pass run the node's @down@ as before. Like
"Salmon.Op.KeptOnDown", it is left out of 'Salmon.Op.Dag.Representative'
(it is shutdown policy, not node identity), so marking a builtin renders
nothing different and restarts nothing under @run serve@.

Writers: 'keptAtShutdown' in a node's @dynamics@ (every builtin whose
@down@ destroys data does it, see @resources\/module-notes.md@, "Full down at
shutdown"), or @amendNode withKeptAtShutdown@
("Salmon.Builtin.Extension") on a node someone else wrote.
-}
module Salmon.Op.KeptAtShutdown (
    KeptAtShutdown (..),
    keptAtShutdown,
    isKeptAtShutdownDynamic,
    isKeptAtShutdown,
) where

import Data.Dynamic (Dynamic, fromDynamic, toDyn)
import Data.Maybe (isJust)
import GHC.Records (HasField (..))

-- | Marker: the full down at shutdown leaves this node and what it stands on.
data KeptAtShutdown = KeptAtShutdown
    deriving (Show, Eq)

-- | The marker, for a node's @dynamics@.
keptAtShutdown :: Dynamic
keptAtShutdown = toDyn KeptAtShutdown

isKeptAtShutdownDynamic :: Dynamic -> Bool
isKeptAtShutdownDynamic d = isJust (fromDynamic d :: Maybe KeptAtShutdown)

isKeptAtShutdown :: (HasField "dynamics" ext [Dynamic]) => ext -> Bool
isKeptAtShutdown ext = any isKeptAtShutdownDynamic (getField @"dynamics" ext)
