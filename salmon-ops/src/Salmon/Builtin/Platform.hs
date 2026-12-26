{-# LANGUAGE DeriveGeneric #-}

{- | The kind of machine a binary is built for, as "Salmon.Builtin.Nodes.Bootstrap"
(a binary sent over ssh) and "Salmon.Actions.Follow.Switch" (a binary a
document names) spell it.
-}
module Salmon.Builtin.Platform (
    Platform (..),
    platformName,
    mkPlatform,
    localPlatform,
    elfProblem,
    elfPlatform,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import qualified System.Info

{- | A kind of machine a binary is built for, named as @uname@ names it with
the aliases folded ('mkPlatform'): @linux@ and @x86_64@, @linux@ and
@aarch64@.
-}
data Platform = Platform
    { platformOs :: Text
    , platformArch :: Text
    }
    deriving (Eq, Ord, Show, Generic)

instance ToJSON Platform
instance FromJSON Platform

-- | @OS-ARCH@: a manifest's key, and part of the name a binary is stored under.
platformName :: Platform -> Text
platformName p = p.platformOs <> "-" <> p.platformArch

mkPlatform :: Text -> Text -> Platform
mkPlatform os arch = Platform (Text.toLower os) (canonical (Text.toLower arch))
  where
    canonical "amd64" = "x86_64"
    canonical "arm64" = "aarch64"
    canonical a = a

-- | What this binary was built for.
localPlatform :: Platform
localPlatform = mkPlatform (Text.pack System.Info.os) (Text.pack System.Info.arch)

{- | Why the first bytes of a file (20 are enough) are not those of a program
for this platform; 'Nothing' when they are. Of an architecture not known here
only the ELF magic is looked at.
-}
elfProblem :: Platform -> ByteString -> Maybe Text
elfProblem p bytes
    | ByteString.take 4 bytes /= "\DELELF" || ByteString.length bytes < 20 = Just "it is not a program (no ELF header)"
    | otherwise = case lookup p.platformArch machines of
        Just wanted
            | wanted /= machine -> Just ("it is built for " <> named machine <> ", not for " <> platformName p)
            | ByteString.index bytes 4 /= 2 || ByteString.index bytes 5 /= 1 -> Just "it is not a 64-bit little-endian program"
        _ -> Nothing
  where
    machine = elfMachine bytes
    named m = case [a | (a, n) <- machines, n == m] of
        (a : _) -> a
        [] -> "another machine"

-- | The platform a program's first bytes (20 are enough) say it is for, if
-- it is one of those known here. The operating system is taken to be Linux.
elfPlatform :: ByteString -> Maybe Platform
elfPlatform bytes = case [p | (a, _) <- machines, let p = mkPlatform "linux" a, elfProblem p bytes == Nothing] of
    (p : _) -> Just p
    [] -> Nothing

-- | @e_machine@ by architecture.
machines :: [(Text, Int)]
machines = [("x86_64", 62), ("aarch64", 183)]

elfMachine :: ByteString -> Int
elfMachine bytes = fromIntegral (ByteString.index bytes 18) + 256 * fromIntegral (ByteString.index bytes 19)
