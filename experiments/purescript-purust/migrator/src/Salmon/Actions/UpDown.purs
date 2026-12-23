-- | Port of `Salmon.Actions.UpDown` (salmon-ops): the sequential driver. No
-- | STM is involved there either; what changes is that the walk keeps its
-- | own stack, over the numbered graph of `Salmon.Op.DagCompact`.
-- |
-- | Not ported: gates (maintenance windows, plans, `--phase`), containment,
-- | and the reports only the concurrent driver emits.
module Salmon.Actions.UpDown
  ( CheckResult(..)
  , Report(..)
  , Outcome(..)
  , Runnable
  , required
  , upDag
  , downDag
  , stackOf
  ) where

import Prelude

import Control.Monad.ST (ST)
import Control.Monad.ST.Global (Global, toEffect)
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect, foreachE, whileE)
import Effect.Exception (message, try)
import Effect.Ref as Ref
import Salmon.Op.Actions (Act)
import Salmon.Op.DagCompact (Dag, dependantsOf, dependenciesOf, leaves, nodeCount, roots)
import Salmon.Op.Ref (Ref)

data CheckResult
  = Success
  | Skipped
  | Completed
  | Failure String
  | Unknown
  | Immaterial

-- | Whether `up` has to run after this answer (`requirement`).
required :: CheckResult -> Boolean
required = case _ of
  Success -> false
  Skipped -> false
  Completed -> false
  Failure _ -> true
  Unknown -> true
  Immaterial -> true

data Outcome
  = Skip
  | Eval
  | Done
  | Failed String
  | Blocked

data Report ext = Report Outcome (Act ext)

type Runnable r = { ref :: Ref, up :: Effect Unit, check :: Effect CheckResult, down :: Effect Unit | r }

upDag :: forall r. (Report (Runnable r) -> Effect Unit) -> Dag (Runnable r) -> Effect Boolean
upDag report dag = walk report dag (dependenciesOf dag) (dependantsOf dag) (leaves dag) \act -> do
  answer <- try act.extension.check
  let
    wanted = case answer of
      Left e -> Failure (message e)
      Right x -> x
  if required wanted then attempt report act act.extension.up
  else do
    report (Report Skip act)
    pure false

downDag :: forall r. (Report (Runnable r) -> Effect Unit) -> Dag (Runnable r) -> Effect Boolean
downDag report dag = walk report dag (dependantsOf dag) (dependenciesOf dag) (roots dag) \act ->
  attempt report act act.extension.down

-- | Run it; true iff it failed.
attempt :: forall ext. (Report ext -> Effect Unit) -> Act ext -> Effect Unit -> Effect Boolean
attempt report act action = do
  report (Report Eval act)
  result <- try action
  case result of
    Left e -> report (Report (Failed (message e)) act) $> true
    Right _ -> report (Report Done act) $> false

-- | One pass, one attempt per node. A node is applied once everything it
-- | waits on (`ready`) is done; when it failed or was blocked, what it would
-- | release is blocked. A node a cycle keeps waiting is reported `Blocked`.
-- | True iff every node came through. The order is that of the Haskell
-- | `walk`: a released node, and what it releases, before the next sibling.
walk
  :: forall ext
   . (Report ext -> Effect Unit)
  -> Dag ext
  -> (Int -> Array Int)
  -> (Int -> Array Int)
  -> Array Int
  -> (Act ext -> Effect Boolean)
  -> Effect Boolean
walk report dag ready release start apply = do
  let ids = if nodeCount dag == 0 then [] else Array.range 0 (nodeCount dag - 1)
  waiting <- toEffect (STArray.thaw (map (Array.length <<< ready) ids))
  blocked <- toEffect (STArray.thaw (Array.replicate (nodeCount dag) 0))
  reached <- toEffect (STArray.thaw (Array.replicate (nodeCount dag) 0))
  allOk <- Ref.new true
  frames <- toEffect STArray.new
  let
    -- apply a node whose turn has come, then line up what it releases
    enter i = do
      _ <- toEffect (STArray.poke i 1 reached)
      isBlocked <- toEffect (peekInt i blocked)
      stop <- case Array.index dag.acts i of
        Nothing -> pure false
        Just act
          | isBlocked == 1 -> report (Report Blocked act) $> true
          | otherwise -> apply act
      when stop (Ref.write false allOk)
      void (toEffect (STArray.push { stop, next: 0, releases: release i } frames))

    release' stop i = do
      when stop (void (toEffect (STArray.poke i 1 blocked)))
      k <- toEffect (peekInt i waiting)
      _ <- toEffect (STArray.poke i (k - 1) waiting)
      when (k == 1) (enter i)

  foreachE start \i -> do
    enter i
    stackOf frames \f -> case Array.index f.releases f.next of
      Nothing -> pure unit
      Just d -> do
        _ <- toEffect (STArray.push (f { next = f.next + 1 }) frames)
        release' f.stop d

  foreachE dag.order \i -> do
    seen <- toEffect (peekInt i reached)
    when (seen == 0) do
      Ref.write false allOk
      case Array.index dag.acts i of
        Just act -> report (Report Blocked act)
        Nothing -> pure unit
  Ref.read allOk

peekInt :: Int -> STArray Global Int -> ST Global Int
peekInt i xs = fromMaybe 0 <$> STArray.peek i xs

-- | Pop and use until the stack is empty; the body may push.
stackOf :: forall a. STArray Global a -> (a -> Effect Unit) -> Effect Unit
stackOf stack body = do
  going <- Ref.new true
  whileE (Ref.read going) do
    top <- toEffect (STArray.pop stack)
    case top of
      Nothing -> Ref.write false going
      Just x -> body x
