-- | A port of `salmon-migrator`: `config migrate|template|clone` prints a
-- | directive, `run up|down|tree` reads one on standard input.
module Migrator.Main (main) where

import Prelude

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (message, throw, try)
import Migrator.Ops (fingerprintInputs, prepare, program)
import Migrator.Spec (Spec(..), decodeSpec, encodeSpec)
import Salmon.Builtin.Drive (folded, runDown, runUp)
import Salmon.Builtin.Nodes.Debian.Package (batchPackages)
import Salmon.Builtin.Nodes.Postgres (Retention(..))
import Salmon.Host as Host
import Salmon.Op.DagCompact (edgeList)

main :: Effect Unit
main = do
  words <- Host.args
  outcome <- try case Array.uncons words of
    Just { head: "config", tail } -> true <$ (configure tail >>= encodeSpec >>> stringify >>> log)
    Just { head: "run", tail: [ command ] } -> run command
    _ -> throw usage
  case outcome of
    Right true -> pure unit
    Right false -> Host.exit 1
    Left e -> Host.complain (message e) *> Host.exit 1

usage :: String
usage = String.joinWith "\n"
  [ "usage: config migrate|template --db DB --db-owner USER --db-passfile PATH [--db-extra-user USER]..."
  , "                  [--superuser-root DIR] [--superuser-tip FILE] [--owner-root DIR] [--owner-tip FILE]"
  , "       config clone --db DB --template DB [--db-owner USER] [--retain]"
  , "       run up|down|tree   (a directive on standard input)"
  ]

run :: String -> Effect Boolean
run command = do
  walk <- case command of
    "up" -> pure runUp
    "down" -> pure runDown
    "tree" -> pure \o -> true <$ (folded o >>= printDag <<< batchPackages)
    _ -> throw usage
  text <- Host.readStdin
  case jsonParser text >>= decodeSpec of
    Left why -> throw ("cannot read the directive: " <> why)
    Right spec -> walk (program spec)
  where
  -- every node once, then every edge: what `run up` would walk
  printDag dag = do
    let
      name i = maybe "?" (\act -> act.shorthand <> " " <> act.extension.help) (Array.index dag.acts i)
      edges = edgeList dag
    for_ dag.order \i -> log ("node\t" <> name i)
    for_ (Array.zip edges.dependency edges.dependant) \(Tuple a b) ->
      log ("edge\t" <> name a <> "\t" <> name b)

-------------------------------------------------------------------------------

type Options = { values :: Array (Tuple String String), retain :: Boolean }

configure :: Array String -> Effect Spec
configure words = case Array.uncons words of
  Just { head: "migrate", tail } -> setups tail <#> \(Tuple a b) -> Migrate a b
  Just { head: "template", tail } -> do
    Tuple a b <- setups tail
    BuildTemplate a b <$> fingerprintInputs a b
  Just { head: "clone", tail } -> do
    o <- options [ "--db", "--template", "--db-owner" ] true tail
    database <- needed o "--db"
    template <- needed o "--template"
    pure (CloneTemplate (if o.retain then Retain else Discard) { database, template, owner: Array.last (every o "--db-owner") })
  _ -> throw usage
  where
  setups tail = do
    o <- options
      [ "--db", "--db-owner", "--db-passfile", "--db-extra-user", "--superuser-root", "--superuser-tip", "--owner-root", "--owner-tip" ]
      false
      tail
    database <- needed o "--db"
    user <- needed o "--db-owner"
    passFile <- needed o "--db-passfile"
    let
      set root tip = prepare
        { root, tip, database, user, passFile, extraUsers: every o "--db-extra-user" }
      or fallback name = fromMaybe fallback (Array.last (every o name))
    superuser <- set (or "migrations/superuser" "--superuser-root") (or "tip.sql" "--superuser-tip")
    owner <- set (or "migrations/owner" "--owner-root") (or "tip.sql" "--owner-tip")
    pure (Tuple superuser owner)

  every :: Options -> String -> Array String
  every o name = Array.mapMaybe (\(Tuple k v) -> if k == name then Just v else Nothing) o.values

  needed o name = maybe (throw ("missing " <> name <> "\n" <> usage)) pure (Array.last (every o name))

-- | `--name value` or `--name=value`.
options :: Array String -> Boolean -> Array String -> Effect Options
options known retainable = go { values: [], retain: false }
  where
  go acc words = case Array.uncons words of
    Nothing -> pure acc
    Just { head: "--retain", tail } | retainable -> go acc { retain = true } tail
    Just { head, tail } -> case String.indexOf (String.Pattern "=") head of
      Just i -> take acc (String.take i head) (Array.cons (String.drop (i + 1) head) tail)
      Nothing -> take acc head tail
  take acc name rest = case Array.uncons rest of
    Just { head: value, tail } | Array.elem name known -> go acc { values = Array.snoc acc.values (Tuple name value) } tail
    _ -> throw ("cannot read option " <> name <> "\n" <> usage)
