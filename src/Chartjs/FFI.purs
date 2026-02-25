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

foreign import data ChartInstance :: Type

foreign import createChartImpl :: EffectFn2 HTMLElement Json ChartInstance
foreign import updateChartImpl :: EffectFn2 ChartInstance Json Unit
foreign import destroyChartImpl :: EffectFn1 ChartInstance Unit

foreign import createChartWithCallbacksImpl :: EffectFn3 HTMLElement Json Foreign ChartInstance
foreign import updateChartWithCallbacksImpl :: EffectFn3 ChartInstance Json Foreign Unit

createChart :: HTMLElement -> Json -> Effect ChartInstance
createChart = runEffectFn2 createChartImpl

updateChart :: ChartInstance -> Json -> Effect Unit
updateChart = runEffectFn2 updateChartImpl

destroyChart :: ChartInstance -> Effect Unit
destroyChart = runEffectFn1 destroyChartImpl

createChartWithCallbacks :: HTMLElement -> Json -> Foreign -> Effect ChartInstance
createChartWithCallbacks = runEffectFn3 createChartWithCallbacksImpl

updateChartWithCallbacks :: ChartInstance -> Json -> Foreign -> Effect Unit
updateChartWithCallbacks = runEffectFn3 updateChartWithCallbacksImpl
