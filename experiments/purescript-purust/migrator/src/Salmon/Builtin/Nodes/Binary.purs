-- | Port of the part of `Salmon.Builtin.Nodes.Binary` the migrator uses: run
-- | a command with captured output and a detached standard input, as this
-- | process or as another account, and throw when it does not succeed.
module Salmon.Builtin.Nodes.Binary
  ( Command
  , proc
  , bash
  , withStdin
  , asPostgres
  , exec
  , execTelling
  , output
  ) where

import Prelude

import Data.Array as Array
import Data.String as String
import Effect (Effect)
import Effect.Exception (throw)
import Salmon.Host as Host

type Command = Host.Process

proc :: String -> Array String -> Command
proc program arguments = { program, arguments, set: [], stdin: "" }

bash :: String -> Command
bash script = proc "bash" [ "-c", script ]

withStdin :: String -> Command -> Command
withStdin text c = c { stdin = text }

-- | `runuser -u postgres --`, as `Postgres.postgresAdmin`: this process has
-- | to be root.
asPostgres :: Command -> Command
asPostgres c = c { program = "runuser", arguments = [ "-u", "postgres", "--", c.program ] <> c.arguments }

-- | Run it, and throw when it did not exit 0. The failure text holds the
-- | command line and the end of standard error, never what went on standard
-- | input: that is where secrets are.
exec :: Command -> Effect Unit
exec = void <<< finished

-- | `exec`, then show what the command wrote on standard error although it
-- | exited 0. For commands whose errors hold no secret: `psql -f` goes on
-- | after a statement that failed and exits 0, so this is where it is seen.
execTelling :: Command -> Effect Unit
execTelling c = do
  done <- finished c
  when (done.err /= "") (Host.complain (String.trim done.err))

finished :: Command -> Effect Host.Finished
finished c = do
  done <- Host.run c
  when (done.code /= 0) $ throw $
    String.joinWith " " (Array.cons c.program c.arguments)
      <> " exited with "
      <> show done.code
      <> ": "
      <> lastLines 5 done.err
  pure done

output :: Command -> Effect Host.Finished
output = Host.run

lastLines :: Int -> String -> String
lastLines n text =
  let
    ls = Array.filter (_ /= "") (String.split (String.Pattern "\n") text)
  in
    String.joinWith "\n" (Array.drop (Array.length ls - n) ls)
