module Chartjs.FFI
  ( ChartInstance
  , createChart
  , updateChart
  , destroyChart
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, runEffectFn1, runEffectFn2)
import Web.HTML.HTMLElement (HTMLElement)

foreign import data ChartInstance :: Type

foreign import createChartImpl :: EffectFn2 HTMLElement Json ChartInstance
foreign import updateChartImpl :: EffectFn2 ChartInstance Json Unit
foreign import destroyChartImpl :: EffectFn1 ChartInstance Unit

createChart :: HTMLElement -> Json -> Effect ChartInstance
createChart = runEffectFn2 createChartImpl

updateChart :: ChartInstance -> Json -> Effect Unit
updateChart = runEffectFn2 updateChartImpl

destroyChart :: ChartInstance -> Effect Unit
destroyChart = runEffectFn1 destroyChartImpl
