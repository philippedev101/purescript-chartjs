-- | Low-level FFI bindings to Chart.js for creating, updating, and destroying chart instances.
module Chartjs.FFI
  ( ChartInstance
  , createChart
  , updateChart
  , destroyChart
  , createChartWithCallbacks
  , updateChartWithCallbacks
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, runEffectFn1, runEffectFn2, runEffectFn3)
import Foreign (Foreign)
import Web.HTML.HTMLElement (HTMLElement)

-- | Opaque handle to a Chart.js instance.
foreign import data ChartInstance :: Type

foreign import createChartImpl :: EffectFn2 HTMLElement Json ChartInstance
foreign import updateChartImpl :: EffectFn2 ChartInstance Json Unit
foreign import destroyChartImpl :: EffectFn1 ChartInstance Unit

foreign import createChartWithCallbacksImpl :: EffectFn3 HTMLElement Json Foreign ChartInstance
foreign import updateChartWithCallbacksImpl :: EffectFn3 ChartInstance Json Foreign Unit

-- | Create a new Chart.js instance on a canvas element with a JSON config.
createChart :: HTMLElement -> Json -> Effect ChartInstance
createChart = runEffectFn2 createChartImpl

-- | Update an existing chart with a new JSON config.
updateChart :: ChartInstance -> Json -> Effect Unit
updateChart = runEffectFn2 updateChartImpl

-- | Destroy a chart instance and release its resources.
destroyChart :: ChartInstance -> Effect Unit
destroyChart = runEffectFn1 destroyChartImpl

-- | Create a chart with a JSON config and a callbacks/overlays object.
createChartWithCallbacks :: HTMLElement -> Json -> Foreign -> Effect ChartInstance
createChartWithCallbacks = runEffectFn3 createChartWithCallbacksImpl

-- | Update a chart with a new JSON config and a callbacks/overlays object.
updateChartWithCallbacks :: ChartInstance -> Json -> Foreign -> Effect Unit
updateChartWithCallbacks = runEffectFn3 updateChartWithCallbacksImpl
