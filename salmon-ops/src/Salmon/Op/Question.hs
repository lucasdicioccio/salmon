{- | What a node that needs a person throws, and how a one-shot pass that met
one is judged. The part of "Salmon.Builtin.Question" the drivers have to see,
kept free of 'Salmon.Builtin.Extension.Extension' so that they can.
-}
module Salmon.Op.Question (
    AwaitingAnswer (..),

    -- * The verdict of a pass
    Verdict (..),
    Cause,
    waitingFor,
    failure,
    waitsOnly,
) where

import Control.Exception (Exception (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text

import Salmon.Op.Ref (Ref)

{- | What a question's @up@ throws while nobody has answered it. A type of its
own so that a driver can tell "waiting for a person" from "failed": it blocks
dependants like a failure, and is not counted as one. All of it is public.
-}
data AwaitingAnswer = AwaitingAnswer
    { awaitingQuestion :: !Text
    -- ^ the question's name
    , awaitingReason :: !Text
    }
    deriving (Show, Eq)

instance Exception AwaitingAnswer where
    displayException a = Text.unpack a.awaitingReason

-- | How a pass over a graph ended. A failure outranks waiting.
data Verdict
    = PassConverged
    | -- | everything that did not come up is a question nobody answered yet,
      -- or stands on one
      PassWaiting
    | PassFailed
    deriving (Show, Eq, Ord)

{- | Why a node did not come up: the questions below it, and whether anything
else is wrong too. A blocked node's cause is '<>' over the neighbours that
blocked it.
-}
data Cause = Cause !Bool !(Set Ref)
    deriving (Show, Eq)

instance Semigroup Cause where
    Cause a s <> Cause b t = Cause (a || b) (Set.union s t)

instance Monoid Cause where
    mempty = Cause False Set.empty

waitingFor :: Ref -> Cause
waitingFor = Cause False . Set.singleton

failure :: Cause
failure = Cause True Set.empty

-- | The questions waited for, when they are the only cause.
waitsOnly :: Cause -> Maybe (Set Ref)
waitsOnly (Cause failed refs)
    | failed || Set.null refs = Nothing
    | otherwise = Just refs
