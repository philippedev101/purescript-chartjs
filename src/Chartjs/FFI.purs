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
  , toggleDataVisibility
  , getDataVisibility
  , getActiveElements
  , setActiveElements
  , isPluginEnabled
  , getSortedVisibleDatasetMetas
  , getVisibleDatasetCount
  , chartRegister
  , chartUnregister
  , getChartByElement
  , getChartByCanvasId
  , chartRegistry
  -- #39: remaining instance methods
  , isPointInArea
  , getChartContext
  , notifyPlugins
  ) where

import Prelude

import Chartjs.Types (InteractionItem, InteractionMode, InteractionOptions, interactionModeToString)
import Data.Argonaut.Core (Json)
import Data.Array (catMaybes)
import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toNullable)
import Data.Nullable as Nullable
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

foreign import toggleDataVisibilityImpl :: EffectFn2 ChartInstance Int Unit
foreign import getDataVisibilityImpl :: EffectFn2 ChartInstance Int Boolean
foreign import getActiveElementsImpl :: EffectFn1 ChartInstance (Array Foreign)
foreign import setActiveElementsImpl :: EffectFn2 ChartInstance (Array { datasetIndex :: Int, index :: Int }) Unit
foreign import isPluginEnabledImpl :: EffectFn2 ChartInstance String Boolean
foreign import getSortedVisibleDatasetMetasImpl :: EffectFn1 ChartInstance (Array Foreign)
foreign import getVisibleDatasetCountImpl :: EffectFn1 ChartInstance Int

-- #25 — Chart.js static registration / lookup APIs
foreign import chartRegisterImpl :: EffectFn1 (Array Foreign) Unit
foreign import chartUnregisterImpl :: EffectFn1 (Array Foreign) Unit
foreign import getChartByElementImpl :: EffectFn1 HTMLElement (Nullable ChartInstance)
foreign import getChartByCanvasIdImpl :: EffectFn1 String (Nullable ChartInstance)
foreign import chartRegistryImpl :: Effect Foreign

foreign import createChartWithCallbacksImpl :: EffectFn3 HTMLElement Json Foreign ChartInstance
foreign import updateChartWithCallbacksImpl :: EffectFn4 ChartInstance Json Foreign (Nullable String) Unit

-- #39 — remaining instance methods
foreign import isPointInAreaImpl :: EffectFn2 ChartInstance { x :: Number, y :: Number } Boolean
foreign import getChartContextImpl :: EffectFn1 ChartInstance Foreign
foreign import notifyPluginsImpl :: EffectFn3 ChartInstance String Foreign Boolean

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

-- | Toggle the visibility of a single data element by its index within
-- | the dataset. Inverts the current visibility flag on the matching
-- | meta entry. Call `updateChart` afterwards to render the change.
toggleDataVisibility :: ChartInstance -> Int -> Effect Unit
toggleDataVisibility = runEffectFn2 toggleDataVisibilityImpl

-- | Check whether a single data element is currently visible.
getDataVisibility :: ChartInstance -> Int -> Effect Boolean
getDataVisibility = runEffectFn2 getDataVisibilityImpl

-- | Get the array of currently active (hovered or otherwise highlighted)
-- | chart elements. Each entry is an opaque `Foreign` wrapping Chart.js's
-- | `ActiveElement` (which has `datasetIndex`, `index`, and `element`).
getActiveElements :: ChartInstance -> Effect (Array Foreign)
getActiveElements = runEffectFn1 getActiveElementsImpl

-- | Programmatically set the active elements (e.g. to highlight a data
-- | point from outside a hover handler). Each entry must specify a
-- | `datasetIndex` and `index`. Call `updateChart` to apply.
setActiveElements :: ChartInstance -> Array { datasetIndex :: Int, index :: Int } -> Effect Unit
setActiveElements = runEffectFn2 setActiveElementsImpl

-- | Check whether a Chart.js plugin is currently enabled by its plugin id
-- | (the string returned by the plugin's `id` field). Useful for
-- | conditional behavior in custom plugins.
isPluginEnabled :: ChartInstance -> String -> Effect Boolean
isPluginEnabled = runEffectFn2 isPluginEnabledImpl

-- | Get the sorted list of visible dataset metadata objects. Each entry
-- | is the same opaque `Foreign` shape returned by `getDatasetMeta`,
-- | filtered to only the visible datasets and sorted in draw order.
getSortedVisibleDatasetMetas :: ChartInstance -> Effect (Array Foreign)
getSortedVisibleDatasetMetas = runEffectFn1 getSortedVisibleDatasetMetasImpl

-- | Return the number of currently visible datasets.
getVisibleDatasetCount :: ChartInstance -> Effect Int
getVisibleDatasetCount = runEffectFn1 getVisibleDatasetCountImpl

-- | Register one or more Chart.js components (controllers, plugins,
-- | scales, or elements) globally. Each item must be a JS object the
-- | Chart.js registry recognizes — typically a controller class with an
-- | `id` field. After registration, the component is available to all
-- | subsequent chart instances in this process. Pair with `CustomType`
-- | from `Chartjs.Types` (#27) to use a registered controller as a
-- | chart type.
-- |
-- | The PS argument is `Array Foreign` because Chart.js components are
-- | arbitrary JS objects (and registering plugins / controllers / scales
-- | / elements works the same way at the API level). Build the
-- | components in JS or via `unsafeToForeign` from PS.
chartRegister :: Array Foreign -> Effect Unit
chartRegister = runEffectFn1 chartRegisterImpl

-- | Reverse `chartRegister`. Removes the given components from the
-- | global registry. Mostly useful for tests; production code rarely
-- | needs to unregister.
chartUnregister :: Array Foreign -> Effect Unit
chartUnregister = runEffectFn1 chartUnregisterImpl

-- | Look up an existing chart instance by its canvas element. Returns
-- | `Nothing` if no chart is currently bound to the canvas. Useful for
-- | accessing a chart from outside the code that created it (e.g. from
-- | a separate event handler that has only the DOM reference).
getChartByElement :: HTMLElement -> Effect (Maybe ChartInstance)
getChartByElement el = do
  result <- runEffectFn1 getChartByElementImpl el
  pure (Nullable.toMaybe result)

-- | Look up an existing chart instance by canvas element id (the `id`
-- | attribute of the underlying `<canvas>`). Returns `Nothing` if no
-- | matching canvas exists or no chart is bound to it.
getChartByCanvasId :: String -> Effect (Maybe ChartInstance)
getChartByCanvasId canvasId = do
  result <- runEffectFn1 getChartByCanvasIdImpl canvasId
  pure (Nullable.toMaybe result)

-- | Get the global Chart.js registry as an opaque `Foreign` value.
-- | The registry exposes typed sub-registries (`controllers`, `plugins`,
-- | `scales`, `elements`) plus generic `add` / `remove` methods. Use
-- | this for advanced registration scenarios — registering a custom
-- | interaction mode (via `Chart.helpers.registry`) or a custom tooltip
-- | positioner, both of which the typed PureScript API does not yet
-- | model. Consumers using this should reference Chart.js's registry
-- | API docs directly.
chartRegistry :: Effect Foreign
chartRegistry = chartRegistryImpl

-- | Check whether a pixel coordinate falls inside the chart area
-- | (the plotting rectangle, excluding axes/legends/padding). Useful
-- | for custom event handlers that need to distinguish clicks inside
-- | the chart from clicks on surrounding chrome.
isPointInArea :: ChartInstance -> { x :: Number, y :: Number } -> Effect Boolean
isPointInArea = runEffectFn2 isPointInAreaImpl

-- | Return the chart's context object — `{ chart, type }`. The
-- | `chart` field is the Chart.js instance itself; `type` is a string
-- | like `"chart"`. Primarily used inside custom plugins that need to
-- | pass context down. Returned as `Foreign` because the shape is
-- | self-referential.
getChartContext :: ChartInstance -> Effect Foreign
getChartContext = runEffectFn1 getChartContextImpl

-- | Notify all registered plugins of a lifecycle hook. `hook` is the
-- | event name (e.g. `"beforeDraw"`, `"afterUpdate"`). `args` is an
-- | arbitrary JS object passed to each plugin's handler — build via
-- | `unsafeToForeign`. Returns `false` if any plugin returned `false`
-- | to cancel the hook, `true` otherwise. Rarely needed outside
-- | custom plugin authoring.
notifyPlugins :: ChartInstance -> String -> Foreign -> Effect Boolean
notifyPlugins = runEffectFn3 notifyPluginsImpl
