-- | Callback types and overlays for Chart.js event handling.
module Chartjs.Callbacks
  ( Callbacks
  , TooltipCallbacks
  , TickCallback
  , ScaleCallback
  , ScaleLifecycleCallbacks
  , defaultScaleLifecycleCallbacks
  , ActiveElement
  , LegendItem
  , Legend
  , TooltipItem
  , ComponentInput
  , defaultCallbacks
  , defaultTooltipCallbacks
  , simpleInput
  , callbacksToForeign
  , hasCallbacks
  , buildOverlays
  , hasOverlays
  ) where

import Prelude

import Chartjs.Colors (extractDatasetOverlays, extractDatasetsDefaultsOverlay)
import Chartjs.FFI (ChartInstance)
import Data.Array as Array
import Data.Maybe (Maybe(..), isJust)
import Data.Tuple (Tuple(..))
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, EffectFn4)
import Foreign (Foreign, unsafeToForeign)
import Foreign.Object (Object)
import Foreign.Object as Object
import Chartjs.Types (ChartConfig)
import Web.Event.Event (Event)

-- ============================================================================
-- Opaque Foreign Types
-- ============================================================================

-- | Opaque type for a Chart.js active element in event callbacks.
foreign import data ActiveElement :: Type
-- | Opaque type for a Chart.js legend item in legend callbacks.
foreign import data LegendItem :: Type
-- | Opaque type for the Chart.js legend object in legend callbacks.
foreign import data Legend :: Type
-- | Opaque type for a Chart.js tooltip item in tooltip callbacks.
foreign import data TooltipItem :: Type

-- ============================================================================
-- Callback Types
-- ============================================================================

-- | Scale lifecycle callback: receives the scale/axis object as Foreign.
type ScaleCallback = EffectFn1 Foreign Unit

-- | Scale lifecycle callbacks for a single scale axis. These are set
-- | directly on the scale config (not nested under ticks/grid).
-- |
-- | The four high-value callbacks (`afterBuildTicks`, `beforeFit`,
-- | `afterFit`, `afterDataLimits`) shipped with roadmap item #13. The
-- | remaining 10 (the `before*` / `after*` pairs around update,
-- | dimensions, data limits, build ticks, tick-to-label conversion,
-- | and label rotation) shipped with #26 — Chart.js fires them at
-- | every step of the scale's lifecycle, but in practice they're only
-- | needed for advanced custom scales or debugging.
type ScaleLifecycleCallbacks =
  { -- The high-value four (#13)
    afterBuildTicks :: Maybe ScaleCallback
  , beforeFit :: Maybe ScaleCallback
  , afterFit :: Maybe ScaleCallback
  , afterDataLimits :: Maybe ScaleCallback
  -- The remaining 10 (#26)
  , beforeUpdate :: Maybe ScaleCallback
  , afterUpdate :: Maybe ScaleCallback
  , beforeSetDimensions :: Maybe ScaleCallback
  , afterSetDimensions :: Maybe ScaleCallback
  , beforeDataLimits :: Maybe ScaleCallback
  , beforeBuildTicks :: Maybe ScaleCallback
  , beforeTickToLabelConversion :: Maybe ScaleCallback
  , afterTickToLabelConversion :: Maybe ScaleCallback
  , beforeCalculateLabelRotation :: Maybe ScaleCallback
  , afterCalculateLabelRotation :: Maybe ScaleCallback
  }

-- | Tick formatting callback: (value, index, ticks) -> formatted label
type TickCallback = EffectFn3 Foreign Int (Array Foreign) String

-- | Tooltip formatting callbacks.
-- | Callbacks receiving a single TooltipItem are called per-dataset.
-- | Callbacks receiving an array are called once for the whole tooltip.
type TooltipCallbacks =
  { label :: Maybe (EffectFn1 TooltipItem String)
  , title :: Maybe (EffectFn1 (Array TooltipItem) String)
  , footer :: Maybe (EffectFn1 (Array TooltipItem) String)
  , beforeTitle :: Maybe (EffectFn1 (Array TooltipItem) String)
  , afterTitle :: Maybe (EffectFn1 (Array TooltipItem) String)
  , beforeBody :: Maybe (EffectFn1 (Array TooltipItem) String)
  , afterBody :: Maybe (EffectFn1 (Array TooltipItem) String)
  , beforeLabel :: Maybe (EffectFn1 TooltipItem String)
  , afterLabel :: Maybe (EffectFn1 TooltipItem String)
  , beforeFooter :: Maybe (EffectFn1 (Array TooltipItem) String)
  , afterFooter :: Maybe (EffectFn1 (Array TooltipItem) String)
  , labelColor :: Maybe (EffectFn1 TooltipItem Foreign)
  , labelTextColor :: Maybe (EffectFn1 TooltipItem String)
  , labelPointStyle :: Maybe (EffectFn1 TooltipItem Foreign)
  }

-- | Chart.js event callbacks (click, hover, resize, legend, tooltip, ticks).
type Callbacks =
  { onClick :: Maybe (EffectFn3 Event (Array ActiveElement) ChartInstance Unit)
  , onHover :: Maybe (EffectFn3 Event (Array ActiveElement) ChartInstance Unit)
  , onResize :: Maybe (EffectFn2 ChartInstance { width :: Number, height :: Number } Unit)
  , animationOnProgress :: Maybe (EffectFn1 Foreign Unit)
  , animationOnComplete :: Maybe (EffectFn1 Foreign Unit)
  , tooltipCallbacks :: Maybe TooltipCallbacks
  , tooltipExternal :: Maybe (EffectFn1 Foreign Unit)
  , tooltipFilter :: Maybe (EffectFn4 Foreign Int (Array Foreign) Foreign Boolean)
  , tooltipItemSort :: Maybe (EffectFn3 Foreign Foreign Foreign Int)
  , legendOnClick :: Maybe (EffectFn3 Event LegendItem Legend Unit)
  , legendOnHover :: Maybe (EffectFn3 Event LegendItem Legend Unit)
  , legendOnLeave :: Maybe (EffectFn3 Event LegendItem Legend Unit)
  , legendLabelsFilter :: Maybe (EffectFn2 LegendItem Foreign Boolean)
  , legendLabelsSort :: Maybe (EffectFn3 LegendItem LegendItem Foreign Int)
  , legendGenerateLabels :: Maybe (EffectFn1 ChartInstance (Array Foreign))
  , tickCallbacks :: Maybe (Object TickCallback)
  , scaleCallbacks :: Maybe (Object ScaleLifecycleCallbacks)
  }

-- ============================================================================
-- Component Input
-- ============================================================================

-- | Input for the Halogen chart component: a config, optional callbacks,
-- | and an update mode controlling animation on data changes.
type ComponentInput =
  { config :: ChartConfig
  , callbacks :: Callbacks
  , updateMode :: Maybe String
  }

-- | Create a `ComponentInput` from just a `ChartConfig` (no callbacks).
-- | Defaults to `Just "none"` for updateMode to suppress animation on updates.
simpleInput :: ChartConfig -> ComponentInput
simpleInput cfg = { config: cfg, callbacks: defaultCallbacks, updateMode: Just "none" }

-- ============================================================================
-- Defaults
-- ============================================================================

-- | All optional fields set to `Nothing`.
defaultCallbacks :: Callbacks
defaultCallbacks =
  { onClick: Nothing
  , onHover: Nothing
  , onResize: Nothing
  , animationOnProgress: Nothing
  , animationOnComplete: Nothing
  , tooltipCallbacks: Nothing
  , tooltipExternal: Nothing
  , tooltipFilter: Nothing
  , tooltipItemSort: Nothing
  , legendOnClick: Nothing
  , legendOnHover: Nothing
  , legendOnLeave: Nothing
  , legendLabelsFilter: Nothing
  , legendLabelsSort: Nothing
  , legendGenerateLabels: Nothing
  , tickCallbacks: Nothing
  , scaleCallbacks: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultTooltipCallbacks :: TooltipCallbacks
defaultTooltipCallbacks =
  { label: Nothing
  , title: Nothing
  , footer: Nothing
  , beforeTitle: Nothing
  , afterTitle: Nothing
  , beforeBody: Nothing
  , afterBody: Nothing
  , beforeLabel: Nothing
  , afterLabel: Nothing
  , beforeFooter: Nothing
  , afterFooter: Nothing
  , labelColor: Nothing
  , labelTextColor: Nothing
  , labelPointStyle: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultScaleLifecycleCallbacks :: ScaleLifecycleCallbacks
defaultScaleLifecycleCallbacks =
  { afterBuildTicks: Nothing
  , beforeFit: Nothing
  , afterFit: Nothing
  , afterDataLimits: Nothing
  , beforeUpdate: Nothing
  , afterUpdate: Nothing
  , beforeSetDimensions: Nothing
  , afterSetDimensions: Nothing
  , beforeDataLimits: Nothing
  , beforeBuildTicks: Nothing
  , beforeTickToLabelConversion: Nothing
  , afterTickToLabelConversion: Nothing
  , beforeCalculateLabelRotation: Nothing
  , afterCalculateLabelRotation: Nothing
  }

-- ============================================================================
-- Conversion
-- ============================================================================

-- | Check if any callbacks are set.
hasCallbacks :: Callbacks -> Boolean
hasCallbacks cb =
  isJust cb.onClick || isJust cb.onHover || isJust cb.onResize
    || isJust cb.animationOnProgress || isJust cb.animationOnComplete
    || isJust cb.tooltipCallbacks
    || isJust cb.tooltipExternal || isJust cb.tooltipFilter || isJust cb.tooltipItemSort
    || isJust cb.legendOnClick || isJust cb.legendOnHover || isJust cb.legendOnLeave
    || isJust cb.legendLabelsFilter || isJust cb.legendLabelsSort || isJust cb.legendGenerateLabels
    || isJust cb.tickCallbacks
    || isJust cb.scaleCallbacks

-- | Convert Callbacks to a plain JS object for the FFI merge function.
-- Only non-Nothing fields are included. EffectFn values pass through as
-- plain JS functions.
callbacksToForeign :: Callbacks -> Foreign
callbacksToForeign cb = unsafeToForeign $ Object.fromFoldable $ callbackPairsFromCallbacks cb

-- | Build a combined overlays object containing callbacks plus dataset
-- | overlays (non-CSS colors, scriptable color functions, image point
-- | styles, scriptable non-color fields), plus per-chart-type dataset-
-- | defaults overlays (same categories at `options.datasets.{type}`),
-- | plus inline plugins (#24). This is the main entry point for the
-- | FFI merge function.
buildOverlays :: Callbacks -> ChartConfig -> Foreign
buildOverlays cb cfg =
  let
    callbackPairs = callbackPairsFromCallbacks cb
    datasetPair = extractDatasetOverlays cfg.datasets <#>
      \overlays -> Tuple "datasetOverlays" (unsafeToForeign overlays)
    datasetsDefaultsPair = cfg.options.datasets >>= extractDatasetsDefaultsOverlay <#>
      \overlay -> Tuple "datasetsDefaultsOverlay" overlay
    pluginsPair = cfg.plugins <#>
      \plugins -> Tuple "plugins" (unsafeToForeign plugins)
  in
    unsafeToForeign $ Object.fromFoldable $ Array.catMaybes
      (map Just callbackPairs <> [datasetPair, datasetsDefaultsPair, pluginsPair])

-- | Check if there are any overlays that need to be merged. Returns
-- | `true` for any of: callbacks, non-CSS colors (gradient/pattern),
-- | scriptable color functions (`SIFn`), image point styles, scriptable
-- | non-color fields, per-chart-type dataset-defaults overlays under
-- | `options.datasets`, or inline plugins. Drives the `createChartAuto`
-- | routing decision.
hasOverlays :: Callbacks -> ChartConfig -> Boolean
hasOverlays cb cfg =
  hasCallbacks cb
    || isJust (extractDatasetOverlays cfg.datasets)
    || isJust (cfg.options.datasets >>= extractDatasetsDefaultsOverlay)
    || isJust cfg.plugins

-- Internal helper: extract callback pairs without wrapping in Object
callbackPairsFromCallbacks :: Callbacks -> Array (Tuple String Foreign)
callbackPairsFromCallbacks cb = Array.catMaybes
  [ cb.onClick <#> \f -> Tuple "onClick" (unsafeToForeign f)
  , cb.onHover <#> \f -> Tuple "onHover" (unsafeToForeign f)
  , cb.onResize <#> \f -> Tuple "onResize" (unsafeToForeign f)
  , cb.animationOnProgress <#> \f -> Tuple "animationOnProgress" (unsafeToForeign f)
  , cb.animationOnComplete <#> \f -> Tuple "animationOnComplete" (unsafeToForeign f)
  , do
      tc <- cb.tooltipCallbacks
      let pairs = Array.catMaybes
            [ tc.label <#> \f -> Tuple "label" (unsafeToForeign f)
            , tc.title <#> \f -> Tuple "title" (unsafeToForeign f)
            , tc.footer <#> \f -> Tuple "footer" (unsafeToForeign f)
            , tc.beforeTitle <#> \f -> Tuple "beforeTitle" (unsafeToForeign f)
            , tc.afterTitle <#> \f -> Tuple "afterTitle" (unsafeToForeign f)
            , tc.beforeBody <#> \f -> Tuple "beforeBody" (unsafeToForeign f)
            , tc.afterBody <#> \f -> Tuple "afterBody" (unsafeToForeign f)
            , tc.beforeLabel <#> \f -> Tuple "beforeLabel" (unsafeToForeign f)
            , tc.afterLabel <#> \f -> Tuple "afterLabel" (unsafeToForeign f)
            , tc.beforeFooter <#> \f -> Tuple "beforeFooter" (unsafeToForeign f)
            , tc.afterFooter <#> \f -> Tuple "afterFooter" (unsafeToForeign f)
            , tc.labelColor <#> \f -> Tuple "labelColor" (unsafeToForeign f)
            , tc.labelTextColor <#> \f -> Tuple "labelTextColor" (unsafeToForeign f)
            , tc.labelPointStyle <#> \f -> Tuple "labelPointStyle" (unsafeToForeign f)
            ]
      if Array.null pairs then Nothing
      else Just (Tuple "tooltipCallbacks" (unsafeToForeign (Object.fromFoldable pairs)))
  , cb.tooltipExternal <#> \f -> Tuple "tooltipExternal" (unsafeToForeign f)
  , cb.tooltipFilter <#> \f -> Tuple "tooltipFilter" (unsafeToForeign f)
  , cb.tooltipItemSort <#> \f -> Tuple "tooltipItemSort" (unsafeToForeign f)
  , cb.legendOnClick <#> \f -> Tuple "legendOnClick" (unsafeToForeign f)
  , cb.legendOnHover <#> \f -> Tuple "legendOnHover" (unsafeToForeign f)
  , cb.legendOnLeave <#> \f -> Tuple "legendOnLeave" (unsafeToForeign f)
  , cb.legendLabelsFilter <#> \f -> Tuple "legendLabelsFilter" (unsafeToForeign f)
  , cb.legendLabelsSort <#> \f -> Tuple "legendLabelsSort" (unsafeToForeign f)
  , cb.legendGenerateLabels <#> \f -> Tuple "legendGenerateLabels" (unsafeToForeign f)
  , do
      tc <- cb.tickCallbacks
      if Object.isEmpty tc then Nothing
      else Just (Tuple "tickCallbacks" (unsafeToForeign tc))
  , do
      sc <- cb.scaleCallbacks
      if Object.isEmpty sc then Nothing
      else Just (Tuple "scaleCallbacks" (unsafeToForeign (map scaleLifecycleToForeign sc)))
  ]

-- | Convert a ScaleLifecycleCallbacks record to a Foreign object,
-- | including only non-Nothing fields.
scaleLifecycleToForeign :: ScaleLifecycleCallbacks -> Foreign
scaleLifecycleToForeign slc = unsafeToForeign $ Object.fromFoldable $ Array.catMaybes
  -- The high-value four (#13)
  [ slc.afterBuildTicks <#> \f -> Tuple "afterBuildTicks" (unsafeToForeign f)
  , slc.beforeFit <#> \f -> Tuple "beforeFit" (unsafeToForeign f)
  , slc.afterFit <#> \f -> Tuple "afterFit" (unsafeToForeign f)
  , slc.afterDataLimits <#> \f -> Tuple "afterDataLimits" (unsafeToForeign f)
  -- The remaining 10 (#26)
  , slc.beforeUpdate <#> \f -> Tuple "beforeUpdate" (unsafeToForeign f)
  , slc.afterUpdate <#> \f -> Tuple "afterUpdate" (unsafeToForeign f)
  , slc.beforeSetDimensions <#> \f -> Tuple "beforeSetDimensions" (unsafeToForeign f)
  , slc.afterSetDimensions <#> \f -> Tuple "afterSetDimensions" (unsafeToForeign f)
  , slc.beforeDataLimits <#> \f -> Tuple "beforeDataLimits" (unsafeToForeign f)
  , slc.beforeBuildTicks <#> \f -> Tuple "beforeBuildTicks" (unsafeToForeign f)
  , slc.beforeTickToLabelConversion <#> \f -> Tuple "beforeTickToLabelConversion" (unsafeToForeign f)
  , slc.afterTickToLabelConversion <#> \f -> Tuple "afterTickToLabelConversion" (unsafeToForeign f)
  , slc.beforeCalculateLabelRotation <#> \f -> Tuple "beforeCalculateLabelRotation" (unsafeToForeign f)
  , slc.afterCalculateLabelRotation <#> \f -> Tuple "afterCalculateLabelRotation" (unsafeToForeign f)
  ]
