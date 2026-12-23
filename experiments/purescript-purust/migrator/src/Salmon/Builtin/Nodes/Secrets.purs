-- | Port of `Salmon.Builtin.Nodes.Secrets.sharedSecretFile`, `Hex` only.
module Salmon.Builtin.Nodes.Secrets (hexSecretFile) where

import Prelude

import Salmon.Actions.UpDown (CheckResult(..))
import Salmon.Builtin.Extension (Op, deps, op)
import Salmon.Builtin.Nodes.Binary (exec, proc)
import Salmon.Builtin.Nodes.Debian.Package (deb)
import Salmon.Builtin.Nodes.Filesystem (dir, takeDirectory)
import Salmon.Host as Host
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)

hexSecretFile :: Int -> String -> Op
hexSecretFile bytes path =
  op "secret:gen" (deps \_ -> [ dir (takeDirectory path) ])
    _
      { help = "generates a secret file for shared-secret"
      , ref = mkRef "gen-secret" path
      , check = Host.exists path <#> if _ then Success else Failure ("missing: " <> path)
      , up = do
          exec (proc "openssl" [ "rand", "-hex", "-out", path, show bytes ])
          Host.dropNewlines path
      }
    `inject` deb "openssl"
