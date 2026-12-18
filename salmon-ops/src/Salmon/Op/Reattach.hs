{-# LANGUAGE FlexibleContexts #-}

{- | A /re-attaching/ managed node: one whose
'Salmon.Builtin.Extension.managed' action may be run while its effect is
already in place, because running it then attaches to that effect rather
than starting a second copy.

"Salmon.Actions.Upkeep" reads a node's @check@ before holding its managed
action, and an effect already in place settles the node without holding
anything: it is then an unowned effect, polled. That is right for
"Salmon.Builtin.Nodes.Daemon", whose action starts a process of its own (a
@check@ that says up there means something else is holding the port, and a
second process is the last thing wanted). It is wrong for
"Salmon.Builtin.Nodes.SalmonInit", whose process is PID 1's: a supervisor
restarted under salmon-init finds every service running, and the node should
then /subscribe/ to the one PID 1 holds (its action's spawn request is
answered "running" and starts nothing) so that the exit is seen when it
happens rather than on the next poll, a minute later, without its status.

A node marks itself 'Reattach' (a marker on @dynamics@, like
"Salmon.Op.Contained") and Upkeep then holds its action whatever its check
answered on the way in. Nothing else changes: a node without the marker is
tended exactly as before. The marker shows in 'Salmon.Op.Dag.Representative'
by type name, like any other dynamic; it is set by the node constructor, so a
declaration never changes by gaining or losing it.
-}
module Salmon.Op.Reattach (
    Reattach (..),
    isReattachDynamic,
    reattaches,
) where

import Data.Dynamic (Dynamic, fromDynamic)
import Data.Maybe (isJust)
import GHC.Records (HasField (..))

-- | Marker: this node's managed action attaches to an effect already there.
data Reattach = Reattach
    deriving (Show, Eq)

isReattachDynamic :: Dynamic -> Bool
isReattachDynamic d = isJust (fromDynamic d :: Maybe Reattach)

reattaches :: (HasField "dynamics" ext [Dynamic]) => ext -> Bool
reattaches ext = any isReattachDynamic (getField @"dynamics" ext)
