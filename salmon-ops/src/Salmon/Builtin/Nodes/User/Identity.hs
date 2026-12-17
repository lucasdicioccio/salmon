{- | The names of an account and of a group, as values.

Their own module so that "Salmon.Builtin.Nodes.Binary" can name them (through
"Salmon.Builtin.Nodes.RunAs.Core": an 'Salmon.Builtin.Nodes.Binary.Invoker'
says whose identity a command runs under) without importing
"Salmon.Builtin.Nodes.User", which itself imports
"Salmon.Builtin.Nodes.Binary". "Salmon.Builtin.Nodes.User" re-exports both,
so every existing import is unchanged.
-}
module Salmon.Builtin.Nodes.User.Identity (
    User (..),
    Group (..),
) where

import Data.Text (Text)

newtype Group = Group {groupName :: Text}
    deriving (Show, Eq, Ord)

newtype User = User {userName :: Text}
    deriving (Show, Eq, Ord)
