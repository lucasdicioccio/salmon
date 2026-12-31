module Main where

import Prelude
import Effect (Effect)
import Effect.Console (log)

foreign import doubled :: Int -> Int

-- The function that uses a thread is called: prints 42.
main :: Effect Unit
main = log (show (doubled 21))
