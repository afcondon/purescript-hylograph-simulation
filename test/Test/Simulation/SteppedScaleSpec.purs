-- | A stepped simulation of many nodes must step without exhausting the
-- | stack.
-- |
-- | `step` carries the pins of the records last handed out onto the
-- | engine's own, once per node. Written as `for_` over the zipped arrays,
-- | that was a right-nested chain of `Effect` binds as deep as the array:
-- | at 10,000 modules the build dashboard died of a stack overflow on its
-- | first tick. Twenty thousand nodes is well past what that chain
-- | survived in Node or in Chrome.
module Test.Simulation.SteppedScaleSpec where

import Prelude

import Data.Array as Array
import Data.Int (toNumber)
import Data.Nullable (null)
import Effect (Effect)
import Effect.Console (log)
import Hylograph.ForceEngine.Setup (setup)
import Hylograph.ForceEngine.Simulation (SimulationNode)
import Hylograph.Simulation.Stepped (Engine(..), create)
import Test.Assert (assertEqual)

manyNodes :: Int
manyNodes = 20000

runTests :: Effect Unit
runTests = do
  log "\n--- Simulation/Stepped at scale ---"
  let
    nodes :: Array (SimulationNode ())
    nodes = Array.range 0 (manyNodes - 1) <#> \id ->
      { id, x: toNumber id, y: 0.0, vx: 0.0, vy: 0.0, fx: null, fy: null }
  stepped <- create Default (setup "none" []) nodes []
  stepped.step >>= \stepped1 -> assertEqual { actual: Array.length stepped1, expected: manyNodes }
  advanced <- stepped.advance 3
  assertEqual { actual: Array.length advanced, expected: manyNodes }
  log "  ✓ steps and advances 20,000 nodes"
