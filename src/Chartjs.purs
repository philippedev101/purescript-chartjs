-- | Re-exports all core Chart.js modules (types, config, FFI, callbacks,
-- | colors) plus a pair of high-level convenience helpers (`createChartAuto`
-- | and `updateChartAuto`) that automatically route through the overlay
-- | merge path when the config contains non-JSON values.
module Chartjs
  ( module Chartjs.Types
  , module Chartjs.Config
  , module Chartjs.FFI
  , module Chartjs.Callbacks
  , module Chartjs.Colors
  , module Chartjs.Scriptable
  , createChartAuto
  , updateChartAuto
  ) where

import Prelude (Unit)

import Chartjs.Callbacks (Callbacks, ComponentInput, TooltipCallbacks, TickCallback, ActiveElement, LegendItem, Legend, TooltipItem, defaultCallbacks, defaultTooltipCallbacks, simpleInput, callbacksToForeign, hasCallbacks, buildOverlays, hasOverlays)
import Chartjs.Colors (ColorStop, createLinearGradient, createRadialGradient, createPattern, colorToForeign, scriptableIndexableColorToForeign, pointStyleToForeign, indexablePointStyleToForeign, scriptableIndexablePointStyleToForeign, extractDatasetOverlay, extractDatasetOverlays, extractDatasetsDefaultsOverlay)
import Chartjs.Config (toChartJsConfig)
import Chartjs.FFI (ChartInstance, createChart, updateChart, destroyChart, createChartWithCallbacks, updateChartWithCallbacks, stopChart, toBase64Image, setDatasetVisibility, isDatasetVisible, hideDataset, showDataset, renderChart, resetChart, resizeChart, clearChart, getDatasetMeta, getElementsAtEventForMode, interactionOptionsToForeign, toggleDataVisibility, getDataVisibility, getActiveElements, setActiveElements, isPluginEnabled, getSortedVisibleDatasetMetas, getVisibleDatasetCount, chartRegister, chartUnregister, getChartByElement, getChartByCanvasId, chartRegistry)
import Chartjs.Scriptable (scriptableToForeign, scriptableIndexableToForeign, hasScriptable, hasScriptableIndexable)
import Chartjs.Types (ChartConfig, ChartOptions, ChartType(..), ColorsPluginOptions, Dataset, DatasetCommonRow, DatasetDefaults, DatasetsDefaults, FontWeight(..), InteractionItem, InteractionOptions, LineHeight(..), PointStyle(..), Radius, ParsingConfig, ScaleMinMax(..), Scriptable(..), ScriptableContext, ScriptableIndexable(..), ScriptableTooltipContext, Color(..), CanvasGradient, CanvasPattern, css, chartTypeToString, defaultColorsPluginOptions, defaultConfig, defaultDataset, defaultDatasetDefaults, defaultDatasetsDefaults, defaultInteractionOptions, defaultOptions, defaultParsingConfig, psImage, scriptableValue, scriptableFn, siValue, siArray, siFn)
import Data.Maybe (Maybe)
import Effect (Effect)
import Web.HTML.HTMLElement (HTMLElement)

-- | Create a Chart.js instance with automatic overlay routing. Inspects
-- | the config + callbacks via `hasOverlays`; if there are any non-JSON
-- | values (callbacks, gradient/pattern colors, image point styles) it
-- | dispatches to `createChartWithCallbacks`, otherwise it uses the plain
-- | `createChart`. This is the safe default — it produces the same chart
-- | either way and never silently drops an overlay value.
-- |
-- | Consumers with no callbacks can pass `defaultCallbacks`:
-- |
-- | ```purescript
-- | inst <- createChartAuto canvas myConfig defaultCallbacks
-- | ```
createChartAuto :: HTMLElement -> ChartConfig -> Callbacks -> Effect ChartInstance
createChartAuto el cfg cb =
  let json = toChartJsConfig cfg
  in if hasOverlays cb cfg
       then createChartWithCallbacks el json (buildOverlays cb cfg)
       else createChart el json

-- | Update a Chart.js instance with automatic overlay routing. Mirrors
-- | `createChartAuto`: dispatches to `updateChartWithCallbacks` when the
-- | config contains overlays, otherwise uses plain `updateChart`. The
-- | `mode` parameter is forwarded to the underlying `chart.update(mode)`
-- | call — pass `Just "none"` to suppress the animation on update.
updateChartAuto :: ChartInstance -> ChartConfig -> Callbacks -> Maybe String -> Effect Unit
updateChartAuto inst cfg cb mode =
  let json = toChartJsConfig cfg
  in if hasOverlays cb cfg
       then updateChartWithCallbacks inst json (buildOverlays cb cfg) mode
       else updateChart inst json mode
