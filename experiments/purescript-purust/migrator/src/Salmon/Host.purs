-- | Everything the port asks of the machine, as foreign functions in Rust
-- | (`Host.rs`). There is no JavaScript twin: this runs under purust only.
-- |
-- | A function returning `Effect` throws a catchable `Error` when the Rust
-- | side returns `Err`.
module Salmon.Host
  ( Process
  , Finished
  , run
  , Bytes
  , readBytes
  , utf8
  , concatBytes
  , byteLength
  , sha256Hex
  , sha256Short
  , args
  , readStdin
  , complain
  , exit
  , readText
  , exists
  , isAscii
  , createDirectories
  , removeDirectoryIfPresent
  , removeFileIfPresent
  , sameFile
  , copyOwned
  , copyIsCurrent
  , dropNewlines
  , randomSalt
  , scramVerifier
  , scramMatches
  , md5Hex
  , residentPeakKb
  , nowMs
  ) where

import Prelude

import Effect (Effect)

-- | A child process. Its standard input is a pipe holding `stdin` and then
-- | closed, never the one this process has. `set` is added to the
-- | inherited environment.
type Process =
  { program :: String
  , arguments :: Array String
  , set :: Array { name :: String, value :: String }
  , stdin :: String
  }

-- | `code` is -1 for a child ended by a signal. Both streams are captured.
type Finished = { code :: Int, out :: String, err :: String }

-- | Run to completion. Throws only when the program cannot be started.
foreign import run :: Process -> Effect Finished

foreign import data Bytes :: Type

foreign import readBytes :: String -> Effect Bytes
foreign import utf8 :: String -> Bytes
foreign import concatBytes :: Bytes -> Bytes -> Bytes
foreign import byteLength :: Bytes -> Int
foreign import sha256Hex :: Bytes -> String

-- | The first 12 characters of the base64url SHA-256 (`FS.hashBytes`).
foreign import sha256Short :: Bytes -> String

foreign import args :: Effect (Array String)
foreign import readStdin :: Effect String

-- | A line on standard error.
foreign import complain :: String -> Effect Unit
foreign import exit :: Int -> Effect Unit

foreign import readText :: String -> Effect String
foreign import exists :: String -> Effect Boolean
foreign import isAscii :: String -> Boolean
foreign import createDirectories :: String -> Effect Unit
foreign import removeDirectoryIfPresent :: String -> Effect Unit
foreign import removeFileIfPresent :: String -> Effect Unit

-- | The same file on disk: same path, or same device and inode.
foreign import sameFile :: String -> String -> Effect Boolean

-- | `copyOwned source target group mode`: through a temporary file created
-- | with no access for others, given its group and mode, then renamed.
foreign import copyOwned :: String -> String -> String -> Int -> Effect Unit

-- | Whether the target holds the source's bytes, with this group and mode.
foreign import copyIsCurrent :: String -> String -> String -> Int -> Effect Boolean

-- | Rewrite a file without its newlines (`chompNewLines`).
foreign import dropNewlines :: String -> Effect Unit

-- | 16 random bytes, base64.
foreign import randomSalt :: Effect String

-- | `scramVerifier iterations salt password`, as PostgreSQL writes it.
foreign import scramVerifier :: Int -> String -> String -> String

-- | Whether the password makes this SCRAM verifier: 1 yes, 0 no, -1 when
-- | that cannot be told.
foreign import scramMatches :: String -> String -> Int
foreign import md5Hex :: String -> String

foreign import residentPeakKb :: Effect Int
foreign import nowMs :: Effect Number
