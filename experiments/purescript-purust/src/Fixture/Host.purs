-- | The things the experiment asks of its host: its arguments and a clock.
module Fixture.Host
  ( args
  , nowMs
  , statusKb
  ) where

import Effect (Effect)

foreign import args :: Effect (Array String)

-- | Milliseconds on a monotonic clock.
foreign import nowMs :: Effect Number

-- | A line of `/proc/self/status` in kB, by its name: `VmHWM` (peak resident
-- | set so far) or `VmRSS` (resident now). 0 where there is no such file.
foreign import statusKb :: String -> Effect Int
