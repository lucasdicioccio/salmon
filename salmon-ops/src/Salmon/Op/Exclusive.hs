{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | A name for something only one node may use at a time.

Two nodes of one machine can fight over a thing neither of them is: the
@dpkg@ lock, a build directory, a database that takes one migration at a
time. Each says so by name, on @dynamics@:

@
op "webserver-package" nodeps $ \\actions ->
    actions { ..., dynamics = [exclusive ["dpkg"]] }
@

(on a node somebody else wrote, through 'Salmon.Builtin.Extension.amendNode';
an @fmap@ would give the name to its dependencies too). Of the nodes that say
one name, one acts at a time. Nodes that share no name are not held up.

A name is not an order. Where one of the two has to go first, that is an edge,
and with the edge the name is not needed. It is not a width either: how many
nodes may act at once is "Salmon.Op.Concurrency"'s question. So a name has one
holder, not a number of them. And where hundreds of nodes share a name, one
node that does the work of all ("Salmon.Op.Rewrite") is better than a queue.

= What is covered

* A pass ("Salmon.Actions.Concurrent"), either way: a node waits for its
  neighbours first and for its names then, holding nothing. The names cover
  whether to act as well as the action (its gate, its @check@, its @up@ or
  @down@), so it never acts on an answer from before its wait.
* Tending ("Salmon.Actions.Upkeep"): @up@, @down@ and a re-apply. Not the
  check a node at rest is asked now and then: it would wait as long as the
  longest @up@. The wait ends early when an instruction arrives or tending
  stops.
* The sequential driver ("Salmon.Actions.UpDown") has one node at a time and
  reads no name. (Only a wait set 'Salmon.Op.Aside.aside' overlaps others.)
* __Not a held action__ ('Salmon.Builtin.Extension.managed'): it is the effect
  for as long as it runs, and would keep the name from everybody else.

= Names are one namespace per process

The table is process-wide, as the things named are the machine's: a pass and
the machines tended meanwhile share it, and so do two graphs in one process.
Another process is not in it (another @apt-get@ on the machine still gets in
the way).

A name is public: it is in the rendered @dynamics@, and in the line a waiting
node says. 'Salmon.Op.Dag.Representative' has the names by value, so two
declarations of one node that differ in them are reported as a conflict.

= Why nobody waits forever

A node takes all of its names in one transaction or none of them, so nobody
holds one name while waiting for another. Whoever has them is running its
action, or waits for a place of the 'Salmon.Op.Concurrency.ConcurrencyLimit',
which only running nodes hold: names are taken before the place, never after.
(An @up@ that stands 'Salmon.Op.Aside.aside' gives its place back and keeps its
names.) There is no queue: a node that wants two names may see each go to
others several times before both are free at once.

__An action that runs a graph itself__ ("Salmon.Builtin.Nodes.Deferred", any
nested 'Salmon.Actions.UpDown.upTree') runs it with the sequential driver,
which reads no names: it can't wait for a name its own node has. For the same
reason the names inside are not honoured against the nodes outside, so the
outer node has to declare what its sub-graph needs. A nested /concurrent/ pass
(there is none in this repository) whose nodes want a name the outer node has
would wait for it forever.
-}
module Salmon.Op.Exclusive (
    -- * Declaring
    Exclusive (..),
    exclusive,
    exclusiveNames,

    -- * For a driver
    holding,
    holdingUnless,
) where

import Control.Concurrent.STM (STM, TVar, atomically, modifyTVar', newTVarIO, orElse, readTVar, retry, writeTVar)
import Control.Exception (finally, mask)
import Data.Dynamic (Dynamic, fromDynamic, toDyn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Void (Void, absurd)
import GHC.Records (HasField, getField)
import System.IO.Unsafe (unsafePerformIO)

-- | The names a node needs to itself while it acts. See 'exclusive'.
newtype Exclusive = Exclusive (Set Text)
    deriving (Show, Eq)

-- | For a node's @dynamics@. Said twice on one node, it needs both.
exclusive :: [Text] -> Dynamic
exclusive = toDyn . Exclusive . Set.fromList

-- | Every name a node declares.
exclusiveNames :: (HasField "dynamics" ext [Dynamic]) => ext -> Set Text
exclusiveNames ext =
    Set.unions [names | Exclusive names <- mapMaybe fromDynamic (getField @"dynamics" ext)]

-- | Each name that is taken, and by whom.
taken :: TVar (Map Text Text)
taken = unsafePerformIO (newTVarIO Map.empty)
{-# NOINLINE taken #-}

{- | Run an action with these names to itself, waiting for them first. They
are free again however it ends.
-}
holding ::
    -- | said once, before a wait: what for, and who has it
    (Text -> IO ()) ->
    -- | who takes them, for the others to say
    Text ->
    Set Text ->
    IO a ->
    IO a
holding waits who names act =
    either absurd id <$> holdingUnless (retry :: STM Void) waits who names (const act)

{- | 'holding', giving up the wait for whatever the first argument answers.
The action is told whether there was a wait. Names that are free are taken
without asking the first argument.
-}
holdingUnless ::
    STM w ->
    (Text -> IO ()) ->
    Text ->
    Set Text ->
    (Bool -> IO a) ->
    IO (Either w a)
holdingUnless instead waits who names act
    | Set.null names = Right <$> act False
    | otherwise = mask $ \restore -> do
        first <- atomically ((Nothing <$ takeAll) `orElse` (Just <$> inTheWay))
        got <- case first of
            Nothing -> pure (Right False)
            Just others -> do
                restore (waits (waitingFor others))
                atomically ((Left <$> instead) `orElse` (Right True <$ takeAll))
        case got of
            Left w -> pure (Left w)
            Right waited -> Right <$> (restore (act waited) `finally` giveBack)
  where
    takeAll :: STM ()
    takeAll = do
        now <- readTVar taken
        if Map.disjoint now mine then writeTVar taken (Map.union now mine) else retry

    inTheWay :: STM (Map Text Text)
    inTheWay = (`Map.restrictKeys` names) <$> readTVar taken

    giveBack :: IO ()
    giveBack = atomically (modifyTVar' taken (`Map.withoutKeys` names))

    mine :: Map Text Text
    mine = Map.fromSet (const who) names

waitingFor :: Map Text Text -> Text
waitingFor others =
    "waiting for " <> Text.intercalate ", " [name <> " (" <> who <> " has it)" | (name, who) <- Map.toList others]
