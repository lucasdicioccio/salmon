-- | The 64-bit arithmetic of `Test.GraphFixture`, as foreign functions.
-- |
-- | PureScript's `Int` is 32-bit and the fixture draws from splitmix64 on
-- | `Word64`, so these three are implemented in Rust (`Mix.rs`, for purust)
-- | and in JavaScript with `BigInt` (`Mix.js`, for the ordinary toolchain).
-- | They double as the experiment's FFI test.
module Fixture.Mix
  ( drawT
  , drawSalted
  , mulAddMod
  ) where

-- | `drawT seed layer p j`: the `t` of `Test.GraphFixture.drawn`'s `pick`.
foreign import drawT :: Int -> Int -> Int -> Int -> Int

-- | `drawSalted seed which others`: `mix (seed xor salt) mod others`, with
-- | the salt of `isCollider`'s `b` (`which = 0`) or `a` (`which = 1`).
foreign import drawSalted :: Int -> Int -> Int -> Int

-- | `mulAddMod a x b m = (a * x + b) mod m`, without overflowing 32 bits.
foreign import mulAddMod :: Int -> Int -> Int -> Int -> Int
