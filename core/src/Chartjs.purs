-- | Re-exports all core Chart.js modules (types, config, FFI, callbacks, colors).
module Chartjs
  ( module Chartjs.Types
  , module Chartjs.Config
  , module Chartjs.FFI
  , module Chartjs.Callbacks
  , module Chartjs.Colors
  ) where

import Chartjs.Callbacks (Callbacks, ComponentInput, TooltipCallbacks, TickCallback, ActiveElement, LegendItem, Legend, TooltipItem, defaultCallbacks, defaultTooltipCallbacks, simpleInput, callbacksToForeign, hasCallbacks, buildOverlays, hasOverlays)
import Chartjs.Colors (ColorStop, createLinearGradient, createRadialGradient, createPattern, colorToForeign, indexableColorToForeign, extractDatasetColorOverlays)
import Chartjs.Config (toChartJsConfig)
import Chartjs.FFI (ChartInstance, createChart, updateChart, destroyChart, createChartWithCallbacks, updateChartWithCallbacks)
import Chartjs.Types (ChartConfig, ChartOptions, ChartType(..), Dataset, ParsingConfig, Color(..), CanvasGradient, CanvasPattern, css, chartTypeToString, defaultConfig, defaultDataset, defaultOptions, defaultParsingConfig)
