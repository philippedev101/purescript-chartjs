-- | Low-level FFI bindings to Chart.js for creating, updating, and destroying chart instances.
module Chartjs.FFI
  ( ChartInstance
  , createChart
  , updateChart
  , destroyChart
  , createChartWithCallbacks
  , updateChartWithCallbacks
  , stopChart
  , toBase64Image
  , setDatasetVisibility
  , isDatasetVisible
  , hideDataset
  , showDataset
  , renderChart
  , resetChart
  , resizeChart
  , clearChart
  , getDatasetMeta
  , getElementsAtEventForMode
  , interactionOptionsToForeign
  ) where

import Prelude

import Chartjs.Types (InteractionItem, InteractionMode, InteractionOptions, interactionModeToString)
import Data.Argonaut.Core (Json)
import Data.Array (catMaybes)
import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toNullable)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, EffectFn4, EffectFn5, runEffectFn1, runEffectFn2, runEffectFn3, runEffectFn4, runEffectFn5)
import Foreign (Foreign, unsafeToForeign)
import Foreign.Object as Object
import Web.Event.Event (Event)
import Web.HTML.HTMLElement (HTMLElement)

-- | Opaque handle to a Chart.js instance.
foreign import data ChartInstance :: Type

foreign import createChartImpl :: EffectFn2 HTMLElement Json ChartInstance
foreign import updateChartImpl :: EffectFn3 ChartInstance Json (Nullable String) Unit
foreign import destroyChartImpl :: EffectFn1 ChartInstance Unit

foreign import stopChartImpl :: EffectFn1 ChartInstance ChartInstance
foreign import toBase64ImageImpl :: EffectFn3 ChartInstance (Nullable String) (Nullable Number) String
foreign import setDatasetVisibilityImpl :: EffectFn3 ChartInstance Int Boolean Unit
foreign import isDatasetVisibleImpl :: EffectFn2 ChartInstance Int Boolean
foreign import hideImpl :: EffectFn3 ChartInstance Int (Nullable Int) Unit
foreign import showImpl :: EffectFn3 ChartInstance Int (Nullable Int) Unit

foreign import renderChartImpl :: EffectFn1 ChartInstance Unit
foreign import resetChartImpl :: EffectFn1 ChartInstance Unit
foreign import resizeChartImpl :: EffectFn3 ChartInstance (Nullable Number) (Nullable Number) Unit
foreign import clearChartImpl :: EffectFn1 ChartInstance ChartInstance
foreign import getDatasetMetaImpl :: EffectFn2 ChartInstance Int Foreign
foreign import getElementsAtEventForModeImpl :: EffectFn5 ChartInstance Event String Foreign Boolean (Array InteractionItem)

foreign import createChartWithCallbacksImpl :: EffectFn3 HTMLElement Json Foreign ChartInstance
foreign import updateChartWithCallbacksImpl :: EffectFn4 ChartInstance Json Foreign (Nullable String) Unit

-- | Create a new Chart.js instance on a canvas element with a JSON config.
createChart :: HTMLElement -> Json -> Effect ChartInstance
createChart = runEffectFn2 createChartImpl

-- | Update an existing chart with a new JSON config.
-- | The mode parameter controls animation: Nothing for default animation,
-- | Just "none" to skip animation, or any other Chart.js update mode.
updateChart :: ChartInstance -> Json -> Maybe String -> Effect Unit
updateChart inst json mode = runEffectFn3 updateChartImpl inst json (toNullable mode)

-- | Destroy a chart instance and release its resources.
destroyChart :: ChartInstance -> Effect Unit
destroyChart = runEffectFn1 destroyChartImpl

-- | Create a chart with a JSON config and a callbacks/overlays object.
createChartWithCallbacks :: HTMLElement -> Json -> Foreign -> Effect ChartInstance
createChartWithCallbacks = runEffectFn3 createChartWithCallbacksImpl

-- | Update a chart with a new JSON config and a callbacks/overlays object.
-- | The mode parameter controls animation: Nothing for default animation,
-- | Just "none" to skip animation, or any other Chart.js update mode.
updateChartWithCallbacks :: ChartInstance -> Json -> Foreign -> Maybe String -> Effect Unit
updateChartWithCallbacks inst json overlays mode = runEffectFn4 updateChartWithCallbacksImpl inst json overlays (toNullable mode)

-- | Stop the current animation. Returns the chart instance for chaining.
stopChart :: ChartInstance -> Effect ChartInstance
stopChart = runEffectFn1 stopChartImpl

-- | Export the chart as a base64-encoded image data URL.
-- | The type parameter is a MIME type (e.g. "image/png", "image/jpeg").
-- | The quality parameter is 0-1 for lossy formats like JPEG.
toBase64Image :: ChartInstance -> Maybe String -> Maybe Number -> Effect String
toBase64Image inst imgType quality = runEffectFn3 toBase64ImageImpl inst (toNullable imgType) (toNullable quality)

-- | Set the visibility of a dataset. Call `updateChart` afterward to render.
setDatasetVisibility :: ChartInstance -> Int -> Boolean -> Effect Unit
setDatasetVisibility = runEffectFn3 setDatasetVisibilityImpl

-- | Check whether a dataset is currently visible.
isDatasetVisible :: ChartInstance -> Int -> Effect Boolean
isDatasetVisible = runEffectFn2 isDatasetVisibleImpl

-- | Hide a dataset or a specific data element with animation.
-- | Pass Nothing for dataIndex to hide the entire dataset.
hideDataset :: ChartInstance -> Int -> Maybe Int -> Effect Unit
hideDataset inst datasetIdx dataIdx = runEffectFn3 hideImpl inst datasetIdx (toNullable dataIdx)

-- | Show a dataset or a specific data element with animation.
-- | Pass Nothing for dataIndex to show the entire dataset.
showDataset :: ChartInstance -> Int -> Maybe Int -> Effect Unit
showDataset inst datasetIdx dataIdx = runEffectFn3 showImpl inst datasetIdx (toNullable dataIdx)

-- | Trigger a redraw of existing chart elements. Does NOT update elements
-- | for new data — use `updateChart` when data changes.
renderChart :: ChartInstance -> Effect Unit
renderChart = runEffectFn1 renderChartImpl

-- | Restore the chart to its initial state before animations began. A
-- | subsequent `updateChart` call will trigger new animations.
resetChart :: ChartInstance -> Effect Unit
resetChart = runEffectFn1 resetChartImpl

-- | Adjust canvas dimensions. Pass `Nothing` for both width and height to
-- | resize to match the container. Normally called automatically when the
-- | container resizes; call this explicitly if you changed the container
-- | size imperatively.
resizeChart :: ChartInstance -> Maybe Number -> Maybe Number -> Effect Unit
resizeChart inst w h = runEffectFn3 resizeChartImpl inst (toNullable w) (toNullable h)

-- | Clear the chart canvas. Used internally between animation frames;
-- | rarely needed directly. Returns the chart instance for chaining.
clearChart :: ChartInstance -> Effect ChartInstance
clearChart = runEffectFn1 clearChartImpl

-- | Look up the internal metadata object for a dataset by index. The
-- | returned `Foreign` is Chart.js's `ChartMeta` — a mutable bag of
-- | controller/scale/data references. Consumers who need specific fields
-- | (e.g. `data`, `visible`, `hidden`) coerce via `Foreign` operations.
getDatasetMeta :: ChartInstance -> Int -> Effect Foreign
getDatasetMeta = runEffectFn2 getDatasetMetaImpl

-- | Find chart elements matching an event for a given interaction mode.
-- | Useful for click handlers that need to know which point/bar/arc was
-- | hit. The `useFinalPosition` flag controls whether to use the
-- | animation's final position (`true`) or current position (`false`).
getElementsAtEventForMode
  :: ChartInstance
  -> Event
  -> InteractionMode
  -> InteractionOptions
  -> Boolean
  -> Effect (Array InteractionItem)
getElementsAtEventForMode inst event mode opts useFinalPosition =
  runEffectFn5 getElementsAtEventForModeImpl
    inst
    event
    (interactionModeToString mode)
    (interactionOptionsToForeign opts)
    useFinalPosition

-- | Convert `InteractionOptions` to a plain JS object suitable for passing
-- | to Chart.js's `getElementsAtEventForMode`. `Nothing` fields are dropped
-- | so Chart.js uses its defaults for them. Exported for testing — callers
-- | normally use `getElementsAtEventForMode` directly.
interactionOptionsToForeign :: InteractionOptions -> Foreign
interactionOptionsToForeign opts =
  unsafeToForeign $ Object.fromFoldable $ catMaybes
    [ map (\v -> Tuple "axis" (unsafeToForeign v)) opts.axis
    , map (\v -> Tuple "intersect" (unsafeToForeign v)) opts.intersect
    , map (\v -> Tuple "includeInvisible" (unsafeToForeign v)) opts.includeInvisible
    ]
