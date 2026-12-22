-- | Probe: does `Aff` run fibers on several cores, and does `AVar` hand a
-- | value between them? Two CPU-bound loops, in sequence and then forked.
module Main (main) where

import Prelude

import Effect (Effect)
import Effect.Aff (Aff, forkAff, joinFiber, launchAff_)
import Effect.Aff.AVar as AVar
import Effect.Class (liftEffect)
import Effect.Console (log)

foreign import nowMs :: Effect Number
foreign import threadName :: Effect String

spin :: Int -> Int -> Int
spin 0 acc = acc
spin n acc = spin (n - 1) ((acc * 31 + n) `mod` 1000003)

work :: Int -> Aff Int
work seed = do
  t <- liftEffect threadName
  r <- pure unit >>= \_ -> pure (spin 400000000 seed)
  liftEffect (log ("worker " <> show seed <> " on " <> t <> " -> " <> show r))
  pure r

main :: Effect Unit
main = launchAff_ do
  t0 <- liftEffect nowMs
  a <- work 1
  b <- work 2
  t1 <- liftEffect nowMs
  fa <- forkAff (work 1)
  fb <- forkAff (work 2)
  a' <- joinFiber fa
  b' <- joinFiber fb
  t2 <- liftEffect nowMs
  box <- AVar.empty
  _ <- forkAff (AVar.put (a' + b') box)
  got <- AVar.take box
  liftEffect do
    log ("same results: " <> show (a == a' && b == b' && got == a + b))
    log ("sequential ms: " <> show (t1 - t0))
    log ("forked ms: " <> show (t2 - t1))
