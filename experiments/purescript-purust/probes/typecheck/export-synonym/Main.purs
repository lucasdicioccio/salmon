-- purs: TransitiveExportError. An exported synonym over one that is not.
module Main (main, Dag, nodes) where

import Prelude

import Effect (Effect)

type Adjacency = { at :: Array Int, to :: Array Int }

type Dag = { dependencies :: Adjacency }

nodes :: Dag -> Array Int
nodes dag = dag.dependencies.at

main :: Effect Unit
main = pure unit
