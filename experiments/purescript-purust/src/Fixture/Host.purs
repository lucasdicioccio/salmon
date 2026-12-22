-- | The two things the experiment asks of its host: its arguments and a clock.
module Fixture.Host
  ( args
  , nowMs
  ) where

import Effect (Effect)

foreign import args :: Effect (Array String)

-- | Milliseconds on a monotonic clock.
foreign import nowMs :: Effect Number
