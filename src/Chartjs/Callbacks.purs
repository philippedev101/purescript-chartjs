-- | Callback types and overlays for Chart.js event handling.
module Chartjs.Callbacks
  ( Callbacks
  , TooltipCallbacks
  , TickCallback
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

import Chartjs.Colors (extractDatasetColorOverlays)
import Chartjs.FFI (ChartInstance)
import Data.Array as Array
import Data.Maybe (Maybe(..), isJust)
import Data.Tuple (Tuple(..))
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3)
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

-- | Tick formatting callback: (value, index, ticks) -> formatted label
type TickCallback = EffectFn3 Foreign Int (Array Foreign) String

-- | Tooltip formatting callbacks for label, title, and footer.
type TooltipCallbacks =
  { label :: Maybe (EffectFn1 TooltipItem String)
  , title :: Maybe (EffectFn1 (Array TooltipItem) String)
  , footer :: Maybe (EffectFn1 (Array TooltipItem) String)
  }

-- | Chart.js event callbacks (click, hover, resize, legend, tooltip, ticks).
type Callbacks =
  { onClick :: Maybe (EffectFn3 Event (Array ActiveElement) ChartInstance Unit)
  , onHover :: Maybe (EffectFn3 Event (Array ActiveElement) ChartInstance Unit)
  , onResize :: Maybe (EffectFn2 ChartInstance { width :: Number, height :: Number } Unit)
  , tooltipCallbacks :: Maybe TooltipCallbacks
  , legendOnClick :: Maybe (EffectFn3 Event LegendItem Legend Unit)
  , legendOnHover :: Maybe (EffectFn3 Event LegendItem Legend Unit)
  , legendOnLeave :: Maybe (EffectFn3 Event LegendItem Legend Unit)
  , tickCallbacks :: Maybe (Object TickCallback)
  }

-- ============================================================================
-- Component Input
-- ============================================================================

-- | Input for the Halogen chart component: a config and optional callbacks.
type ComponentInput =
  { config :: ChartConfig
  , callbacks :: Callbacks
  }

-- | Create a `ComponentInput` from just a `ChartConfig` (no callbacks).
simpleInput :: ChartConfig -> ComponentInput
simpleInput cfg = { config: cfg, callbacks: defaultCallbacks }

-- ============================================================================
-- Defaults
-- ============================================================================

-- | All optional fields set to `Nothing`.
defaultCallbacks :: Callbacks
defaultCallbacks =
  { onClick: Nothing
  , onHover: Nothing
  , onResize: Nothing
  , tooltipCallbacks: Nothing
  , legendOnClick: Nothing
  , legendOnHover: Nothing
  , legendOnLeave: Nothing
  , tickCallbacks: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultTooltipCallbacks :: TooltipCallbacks
defaultTooltipCallbacks =
  { label: Nothing
  , title: Nothing
  , footer: Nothing
  }

-- ============================================================================
-- Conversion
-- ============================================================================

-- | Check if any callbacks are set.
hasCallbacks :: Callbacks -> Boolean
hasCallbacks cb =
  isJust cb.onClick || isJust cb.onHover || isJust cb.onResize
    || isJust cb.tooltipCallbacks
    || isJust cb.legendOnClick || isJust cb.legendOnHover || isJust cb.legendOnLeave
    || isJust cb.tickCallbacks

-- | Convert Callbacks to a plain JS object for the FFI merge function.
-- Only non-Nothing fields are included. EffectFn values pass through as
-- plain JS functions.
callbacksToForeign :: Callbacks -> Foreign
callbacksToForeign cb = unsafeToForeign $ Object.fromFoldable $ Array.catMaybes
  [ cb.onClick <#> \f -> Tuple "onClick" (unsafeToForeign f)
  , cb.onHover <#> \f -> Tuple "onHover" (unsafeToForeign f)
  , cb.onResize <#> \f -> Tuple "onResize" (unsafeToForeign f)
  , do
      tc <- cb.tooltipCallbacks
      let pairs = Array.catMaybes
            [ tc.label <#> \f -> Tuple "label" (unsafeToForeign f)
            , tc.title <#> \f -> Tuple "title" (unsafeToForeign f)
            , tc.footer <#> \f -> Tuple "footer" (unsafeToForeign f)
            ]
      if Array.null pairs then Nothing
      else Just (Tuple "tooltipCallbacks" (unsafeToForeign (Object.fromFoldable pairs)))
  , cb.legendOnClick <#> \f -> Tuple "legendOnClick" (unsafeToForeign f)
  , cb.legendOnHover <#> \f -> Tuple "legendOnHover" (unsafeToForeign f)
  , cb.legendOnLeave <#> \f -> Tuple "legendOnLeave" (unsafeToForeign f)
  , do
      tc <- cb.tickCallbacks
      if Object.isEmpty tc then Nothing
      else Just (Tuple "tickCallbacks" (unsafeToForeign tc))
  ]

-- | Build a combined overlays object with callbacks and dataset color overlays.
-- This is the main entry point for the FFI merge function.
buildOverlays :: Callbacks -> ChartConfig -> Foreign
buildOverlays cb cfg =
  let
    callbackPairs = callbackPairsFromCallbacks cb
    colorPair = extractDatasetColorOverlays cfg.datasets <#>
      \overlays -> Tuple "datasetOverlays" (unsafeToForeign overlays)
  in
    unsafeToForeign $ Object.fromFoldable $ Array.catMaybes
      (map Just callbackPairs <> [colorPair])

-- | Check if there are any overlays that need to be merged (callbacks or non-CSS colors).
hasOverlays :: Callbacks -> ChartConfig -> Boolean
hasOverlays cb cfg = hasCallbacks cb || isJust (extractDatasetColorOverlays cfg.datasets)

-- Internal helper: extract callback pairs without wrapping in Object
callbackPairsFromCallbacks :: Callbacks -> Array (Tuple String Foreign)
callbackPairsFromCallbacks cb = Array.catMaybes
  [ cb.onClick <#> \f -> Tuple "onClick" (unsafeToForeign f)
  , cb.onHover <#> \f -> Tuple "onHover" (unsafeToForeign f)
  , cb.onResize <#> \f -> Tuple "onResize" (unsafeToForeign f)
  , do
      tc <- cb.tooltipCallbacks
      let pairs = Array.catMaybes
            [ tc.label <#> \f -> Tuple "label" (unsafeToForeign f)
            , tc.title <#> \f -> Tuple "title" (unsafeToForeign f)
            , tc.footer <#> \f -> Tuple "footer" (unsafeToForeign f)
            ]
      if Array.null pairs then Nothing
      else Just (Tuple "tooltipCallbacks" (unsafeToForeign (Object.fromFoldable pairs)))
  , cb.legendOnClick <#> \f -> Tuple "legendOnClick" (unsafeToForeign f)
  , cb.legendOnHover <#> \f -> Tuple "legendOnHover" (unsafeToForeign f)
  , cb.legendOnLeave <#> \f -> Tuple "legendOnLeave" (unsafeToForeign f)
  , do
      tc <- cb.tickCallbacks
      if Object.isEmpty tc then Nothing
      else Just (Tuple "tickCallbacks" (unsafeToForeign tc))
  ]
