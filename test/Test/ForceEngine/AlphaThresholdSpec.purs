-- | `onAlphaDecay` reports each alpha threshold once, on the tick that
-- | crosses it.
-- |
-- | `tick` used to compare the new alpha with the alpha from two ticks
-- | before, so every threshold was reported on two ticks in a row: 0.5 at
-- | 0.478 and again at 0.430.
module Test.ForceEngine.AlphaThresholdSpec where

import Prelude

import Data.Array as Array
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref
import Hylograph.ForceEngine.Events (defaultCallbacks, onAlphaDecay)
import Hylograph.ForceEngine.Simulation (createWithCallbacks, defaultConfig, getAlpha, tick)
import Test.Assert (assertEqual)

-- | The thresholds the engine reports, as `onAlphaDecay` documents them.
thresholds :: Array Number
thresholds = [ 0.5, 0.1, 0.01 ]

-- | One tick: its number, and alpha before and after it.
type Step = { number :: Int, before :: Number, after :: Number }

runTests :: Effect Unit
runTests = do
  log "\n--- ForceEngine/Simulation alpha thresholds ---"
  callbacks <- defaultCallbacks
  current <- Ref.new { number: 0, before: 1.0 }
  reported <- Ref.new []
  onAlphaDecay
    ( \alpha -> do
        now <- Ref.read current
        Ref.modify_ (_ <> [ { number: now.number, before: now.before, after: alpha } ]) reported
    )
    callbacks
  simulation <- createWithCallbacks defaultConfig callbacks
  let
    -- Ticks until alpha reaches zero (the default engine's alpha is zero
    -- once it has fallen below alphaMin), at most a thousand.
    run number steps
      | number > 1000 = pure steps
      | otherwise = do
          before <- getAlpha simulation
          Ref.write { number, before } current
          after <- tick simulation
          let taken = steps <> [ { number, before, after } ]
          if after <= 0.0 then pure taken else run (number + 1) taken
  steps <- run 1 []
  let
    crossings :: Step -> Array Step
    crossings step = thresholds
      # Array.filter (\threshold -> step.before >= threshold && step.after < threshold)
      # map (const step)
    expected = steps >>= crossings
  assertEqual { actual: Array.length expected, expected: Array.length thresholds }
  got <- Ref.read reported
  assertEqual { actual: got, expected }
  log "  ✓ each threshold is reported once, on the tick that crosses it"
