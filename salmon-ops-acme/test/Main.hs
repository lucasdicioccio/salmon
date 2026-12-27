{- | "Salmon.Actions.Serve.Acme": pure properties of the files and of when a
certificate is renewed, the provider with an issuer of its own (no network),
and @run serve@ of @salmon-acme-example@ against pebble (Let's Encrypt's test
server) in a rootless podman container, for both challenge types: a first
certificate, its renewal, and a restart that orders nothing.

The pebble cases need @podman@ and the image already pulled
('Pebble.pebbleImage'); they are skipped, saying so, otherwise. They take
about five minutes each: a renewal has to come due.
-}
module Main (main) where

import Test.Tasty (defaultMain, testGroup)

import qualified Pebble
import qualified Provider

main :: IO ()
main = defaultMain (testGroup "salmon-ops-acme" [Provider.tests, Pebble.tests])
