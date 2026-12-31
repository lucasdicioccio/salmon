module Main where

import Prelude
import Effect (Effect)
import Effect.Console (log)

foreign import doubled :: Int -> Int
foreign import greeting :: String -> String

-- `doubled` uses a thread and is not called: prints "hello world".
main :: Effect Unit
main = log (greeting "world")
