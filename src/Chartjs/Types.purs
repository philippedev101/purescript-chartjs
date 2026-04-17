-- | PureScript types, enums, and default constructors for Chart.js configuration.
module Chartjs.Types
  ( -- Chart Type
    ChartType(..)
  , chartTypeToString
  -- Common Enums
  , Position(..), positionToString
  , TextAlign(..), textAlignToString
  , Axis(..), axisToString
  , PointStyle(..), pointStyleToString
  , BorderSkipped(..), borderSkippedToString
  , BorderAlign(..), borderAlignToString
  , CapStyle(..), capStyleToString
  , JoinStyle(..), joinStyleToString
  , CubicInterpolationMode(..), cubicInterpolationModeToString
  , InteractionMode(..), interactionModeToString
  , ScaleType(..), scaleTypeToString
  , TimeUnit(..), timeUnitToString
  , Easing(..), easingToString
  , DecimationAlgorithm(..), decimationAlgorithmToString
  , DrawTime(..), drawTimeToString
  -- Compound Types
  , Indexable(..)
  , DataPoint(..)
  , Fill(..)
  , Stepped(..)
  , Padding(..)
  , AnimationSetting(..)
  , ScaleDisplay(..)
  , ScaleMinMax(..)
  -- Scriptable Options (#20)
  , ScriptableContext
  , ScriptableTooltipContext
  , ScriptableScaleContext
  , ScriptableScalePointLabelContext
  , Scriptable(..)
  , ScriptableIndexable(..)
  , scriptableValue
  , scriptableFn
  , siValue
  , siArray
  , siFn
  -- Union Types
  , SpanGaps(..)
  , Clip(..)
  , Stacked(..)
  , Cutout(..)
  , BarThickness(..)
  , IsoWeekday(..)
  , BarBorderWidth(..)
  , BarBorderRadius(..)
  , ArcBorderRadius(..)
  , InflateAmount(..)
  , PointLabelDisplay(..)
  , Label(..)
  , TitleText(..)
  -- Color
  , Color(..)
  , CanvasGradient
  , CanvasPattern
  , css
  , psImage
  -- Font
  , Font
  , FontWeight(..)
  , LineHeight(..)
  -- Dataset
  , DatasetCommonRow
  , Dataset
  , DatasetDefaults
  , DatasetsDefaults
  , Radius
  -- Scale
  , ScaleTitleConfig
  , TicksConfig
  , GridConfig
  , ScaleBorderConfig
  , TimeConfig
  , AngleLinesConfig
  , PointLabelsConfig
  , ScaleConfig
  -- Plugins
  , TitleConfig
  , LegendLabelsConfig
  , LegendTitleConfig
  , LegendConfig
  , TooltipConfig
  , DecimationConfig
  , FillerConfig
  , ColorsPluginOptions
  , PluginsConfig
  -- Animation
  , AnimationConfig
  , AnimationType(..)
  , animationTypeToString
  , AnimationValue(..)
  , AnimationPropertySetting(..)
  , AnimationPropertyConfig
  , AnimationsConfig
  , TransitionConfig
  , TransitionsConfig
  , defaultAnimationPropertyConfig
  , defaultTransitionConfig
  -- Interaction
  , InteractionConfig
  , InteractionOptions
  , InteractionItem
  -- Layout
  , LayoutConfig
  -- Elements
  , PointElementConfig
  , LineElementConfig
  , BarElementConfig
  , ArcElementConfig
  , ElementsConfig
  -- Options / Config
  , ChartOptions
  , ChartConfig
  -- Defaults
  , defaultDataset
  , defaultDatasetDefaults
  , defaultDatasetsDefaults
  , defaultFont
  , defaultScaleTitleConfig
  , defaultTicksConfig
  , defaultGridConfig
  , defaultScaleBorderConfig
  , defaultTimeConfig
  , defaultAngleLinesConfig
  , defaultPointLabelsConfig
  , defaultScaleConfig
  , defaultTitleConfig
  , defaultLegendLabelsConfig
  , defaultLegendTitleConfig
  , defaultLegendConfig
  , defaultTooltipConfig
  , defaultDecimationConfig
  , defaultFillerConfig
  , defaultColorsPluginOptions
  , defaultPluginsConfig
  , defaultAnimationConfig
  , defaultInteractionConfig
  , defaultInteractionOptions
  , defaultLayoutConfig
  , defaultPointElementConfig
  , defaultLineElementConfig
  , defaultBarElementConfig
  , defaultArcElementConfig
  , defaultElementsConfig
  , defaultOptions
  , defaultConfig
  -- Parsing
  , ParsingConfig
  , defaultParsingConfig
  -- Smart Constructors
  , single
  , perItem
  , fromNumbers
  , fromXY
  , fromXYString
  , fromBubble
  , fromFloatingBar
  , uniformPadding
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..))
import Data.Show.Generic (genericShow)
import Data.Tuple (Tuple(..))
import Foreign (Foreign, unsafeToForeign)
import Foreign.Object (Object)
import Web.HTML.HTMLImageElement (HTMLImageElement)

-- ============================================================================
-- Chart Type
-- ============================================================================

-- | Supported Chart.js chart types. The 8 named constructors cover all
-- | built-in types; `CustomType` is an escape hatch for chart types
-- | registered at runtime via `Chart.register(MyController)`, where
-- | `MyController` is a controller class (not a plugin) that defines a
-- | new `id` such as `"financial"`, `"candlestick"`, or a custom
-- | doughnut variant. The wrapped string in `CustomType` must match the
-- | controller's `id` field so Chart.js can look it up at draw time.
-- | Pairs naturally with roadmap item #25's registration FFI bindings,
-- | but useful standalone for any consumer who has registered a
-- | controller via raw JS.
data ChartType
  = Line | Bar | Pie | Doughnut | Radar | Scatter | Bubble | PolarArea
  | CustomType String

derive instance Eq ChartType
derive instance Generic ChartType _
instance Show ChartType where show = genericShow

-- | Convert to the Chart.js string representation. `CustomType` passes
-- | the wrapped string through unchanged — Chart.js looks up the
-- | corresponding registered controller at runtime.
chartTypeToString :: ChartType -> String
chartTypeToString = case _ of
  Line -> "line"
  Bar -> "bar"
  Pie -> "pie"
  Doughnut -> "doughnut"
  Radar -> "radar"
  Scatter -> "scatter"
  Bubble -> "bubble"
  PolarArea -> "polarArea"
  CustomType s -> s

-- ============================================================================
-- Common Enums
-- ============================================================================

-- | Element position within the chart.
data Position = PosTop | PosBottom | PosLeft | PosRight | PosCenter | PosChartArea

derive instance Eq Position
derive instance Generic Position _
instance Show Position where show = genericShow

-- | Convert to the Chart.js string representation.
positionToString :: Position -> String
positionToString = case _ of
  PosTop -> "top"
  PosBottom -> "bottom"
  PosLeft -> "left"
  PosRight -> "right"
  PosCenter -> "center"
  PosChartArea -> "chartArea"

-- | Text alignment options.
data TextAlign = AlignStart | AlignCenter | AlignEnd

derive instance Eq TextAlign
derive instance Generic TextAlign _
instance Show TextAlign where show = genericShow

-- | Convert to the Chart.js string representation.
textAlignToString :: TextAlign -> String
textAlignToString = case _ of
  AlignStart -> "start"
  AlignCenter -> "center"
  AlignEnd -> "end"

-- | Chart axis identifier.
data Axis = XAxis | YAxis

derive instance Eq Axis
derive instance Generic Axis _
instance Show Axis where show = genericShow

-- | Convert to the Chart.js string representation.
axisToString :: Axis -> String
axisToString = case _ of
  XAxis -> "x"
  YAxis -> "y"

-- | Point marker styles. `PSFalse` disables the marker. `PSImage` wraps an
-- | `HTMLImageElement` or `HTMLCanvasElement` for image-based point styles —
-- | the referenced element's natural `width` / `height` determine the drawn
-- | size at render time (the `pointRadius` field does not apply).
-- |
-- | Image point styles cannot be JSON-serialized and go through the overlay
-- | mechanism in `Chartjs.Colors` / `Chartjs.Callbacks` — you must create the
-- | chart via `createChartWithCallbacks` (or anything that builds overlays)
-- | for a `PSImage` dataset pointStyle to render. Ensure the wrapped image
-- | has finished loading before the chart is created; Chart.js reads
-- | `width`/`height` at draw time and draws nothing if they are zero.
-- |
-- | Note: `PSImage` is currently supported only on `Dataset.pointStyle`.
-- | Setting it on options-level fields (legend, element defaults) silently
-- | produces a `null` in the JSON config with no overlay replacement.
data PointStyle
  = PSCircle | PSCross | PSCrossRot | PSDash | PSLine
  | PSRect | PSRectRounded | PSRectRot | PSStar | PSTriangle
  | PSFalse
  | PSImage Foreign

-- `PSImage` wraps a `Foreign` reference with no intrinsic equality, so two
-- `PSImage` values always compare not-equal. Consumers who need identity
-- comparison should unwrap via `Foreign` operations themselves.
instance Eq PointStyle where
  eq PSCircle PSCircle = true
  eq PSCross PSCross = true
  eq PSCrossRot PSCrossRot = true
  eq PSDash PSDash = true
  eq PSLine PSLine = true
  eq PSRect PSRect = true
  eq PSRectRounded PSRectRounded = true
  eq PSRectRot PSRectRot = true
  eq PSStar PSStar = true
  eq PSTriangle PSTriangle = true
  eq PSFalse PSFalse = true
  eq (PSImage _) (PSImage _) = false
  eq _ _ = false

instance Show PointStyle where
  show PSCircle = "PSCircle"
  show PSCross = "PSCross"
  show PSCrossRot = "PSCrossRot"
  show PSDash = "PSDash"
  show PSLine = "PSLine"
  show PSRect = "PSRect"
  show PSRectRounded = "PSRectRounded"
  show PSRectRot = "PSRectRot"
  show PSStar = "PSStar"
  show PSTriangle = "PSTriangle"
  show PSFalse = "PSFalse"
  show (PSImage _) = "(PSImage ...)"

-- | Convert to the Chart.js string representation. Returns `""` for
-- | `PSImage`, which has no string form — use `pointStyleToJson` and the
-- | overlay path for serialization.
pointStyleToString :: PointStyle -> String
pointStyleToString = case _ of
  PSCircle -> "circle"
  PSCross -> "cross"
  PSCrossRot -> "crossRot"
  PSDash -> "dash"
  PSLine -> "line"
  PSRect -> "rect"
  PSRectRounded -> "rectRounded"
  PSRectRot -> "rectRot"
  PSStar -> "star"
  PSTriangle -> "triangle"
  PSFalse -> "false"
  PSImage _ -> ""

-- | Which border to skip on bar elements. `BSFalse` draws all borders.
data BorderSkipped
  = BSStart | BSEnd | BSMiddle | BSBottom | BSLeft | BSTop | BSRight | BSFalse

derive instance Eq BorderSkipped
derive instance Generic BorderSkipped _
instance Show BorderSkipped where show = genericShow

-- | Convert to the Chart.js string representation.
borderSkippedToString :: BorderSkipped -> String
borderSkippedToString = case _ of
  BSStart -> "start"
  BSEnd -> "end"
  BSMiddle -> "middle"
  BSBottom -> "bottom"
  BSLeft -> "left"
  BSTop -> "top"
  BSRight -> "right"
  BSFalse -> "false"

-- | Arc border alignment mode.
data BorderAlign = BACenter | BAInner

derive instance Eq BorderAlign
derive instance Generic BorderAlign _
instance Show BorderAlign where show = genericShow

-- | Convert to the Chart.js string representation.
borderAlignToString :: BorderAlign -> String
borderAlignToString = case _ of
  BACenter -> "center"
  BAInner -> "inner"

-- | Canvas line cap style.
data CapStyle = CapButt | CapRound | CapSquare

derive instance Eq CapStyle
derive instance Generic CapStyle _
instance Show CapStyle where show = genericShow

-- | Convert to the Chart.js string representation.
capStyleToString :: CapStyle -> String
capStyleToString = case _ of
  CapButt -> "butt"
  CapRound -> "round"
  CapSquare -> "square"

-- | Canvas line join style.
data JoinStyle = JoinRound | JoinBevel | JoinMiter

derive instance Eq JoinStyle
derive instance Generic JoinStyle _
instance Show JoinStyle where show = genericShow

-- | Convert to the Chart.js string representation.
joinStyleToString :: JoinStyle -> String
joinStyleToString = case _ of
  JoinRound -> "round"
  JoinBevel -> "bevel"
  JoinMiter -> "miter"

-- | Cubic interpolation mode for line charts.
data CubicInterpolationMode = DefaultInterpolation | Monotone

derive instance Eq CubicInterpolationMode
derive instance Generic CubicInterpolationMode _
instance Show CubicInterpolationMode where show = genericShow

-- | Convert to the Chart.js string representation.
cubicInterpolationModeToString :: CubicInterpolationMode -> String
cubicInterpolationModeToString = case _ of
  DefaultInterpolation -> "default"
  Monotone -> "monotone"

-- | Interaction mode for hover and tooltip detection.
data InteractionMode = IMPoint | IMNearest | IMIndex | IMDataset | IMX | IMY

derive instance Eq InteractionMode
derive instance Generic InteractionMode _
instance Show InteractionMode where show = genericShow

-- | Convert to the Chart.js string representation.
interactionModeToString :: InteractionMode -> String
interactionModeToString = case _ of
  IMPoint -> "point"
  IMNearest -> "nearest"
  IMIndex -> "index"
  IMDataset -> "dataset"
  IMX -> "x"
  IMY -> "y"

-- | Scale types supported by Chart.js.
data ScaleType
  = LinearScale | LogarithmicScale | CategoryScale
  | TimeScale | TimeSeriesScale | RadialLinearScale

derive instance Eq ScaleType
derive instance Generic ScaleType _
instance Show ScaleType where show = genericShow

-- | Convert to the Chart.js string representation.
scaleTypeToString :: ScaleType -> String
scaleTypeToString = case _ of
  LinearScale -> "linear"
  LogarithmicScale -> "logarithmic"
  CategoryScale -> "category"
  TimeScale -> "time"
  TimeSeriesScale -> "timeseries"
  RadialLinearScale -> "radialLinear"

-- | Time units for the time scale.
data TimeUnit
  = Millisecond | Second | Minute | Hour | Day | Week | Month | Quarter | Year

derive instance Eq TimeUnit
derive instance Generic TimeUnit _
instance Show TimeUnit where show = genericShow

-- | Convert to the Chart.js string representation.
timeUnitToString :: TimeUnit -> String
timeUnitToString = case _ of
  Millisecond -> "millisecond"
  Second -> "second"
  Minute -> "minute"
  Hour -> "hour"
  Day -> "day"
  Week -> "week"
  Month -> "month"
  Quarter -> "quarter"
  Year -> "year"

-- | Animation easing functions.
data Easing
  = EaseLinear
  | EaseInQuad | EaseOutQuad | EaseInOutQuad
  | EaseInCubic | EaseOutCubic | EaseInOutCubic
  | EaseInQuart | EaseOutQuart | EaseInOutQuart
  | EaseInQuint | EaseOutQuint | EaseInOutQuint
  | EaseInSine | EaseOutSine | EaseInOutSine
  | EaseInExpo | EaseOutExpo | EaseInOutExpo
  | EaseInCirc | EaseOutCirc | EaseInOutCirc
  | EaseInElastic | EaseOutElastic | EaseInOutElastic
  | EaseInBack | EaseOutBack | EaseInOutBack
  | EaseInBounce | EaseOutBounce | EaseInOutBounce

derive instance Eq Easing
derive instance Generic Easing _
instance Show Easing where show = genericShow

-- | Convert to the Chart.js string representation.
easingToString :: Easing -> String
easingToString = case _ of
  EaseLinear -> "linear"
  EaseInQuad -> "easeInQuad"
  EaseOutQuad -> "easeOutQuad"
  EaseInOutQuad -> "easeInOutQuad"
  EaseInCubic -> "easeInCubic"
  EaseOutCubic -> "easeOutCubic"
  EaseInOutCubic -> "easeInOutCubic"
  EaseInQuart -> "easeInQuart"
  EaseOutQuart -> "easeOutQuart"
  EaseInOutQuart -> "easeInOutQuart"
  EaseInQuint -> "easeInQuint"
  EaseOutQuint -> "easeOutQuint"
  EaseInOutQuint -> "easeInOutQuint"
  EaseInSine -> "easeInSine"
  EaseOutSine -> "easeOutSine"
  EaseInOutSine -> "easeInOutSine"
  EaseInExpo -> "easeInExpo"
  EaseOutExpo -> "easeOutExpo"
  EaseInOutExpo -> "easeInOutExpo"
  EaseInCirc -> "easeInCirc"
  EaseOutCirc -> "easeOutCirc"
  EaseInOutCirc -> "easeInOutCirc"
  EaseInElastic -> "easeInElastic"
  EaseOutElastic -> "easeOutElastic"
  EaseInOutElastic -> "easeInOutElastic"
  EaseInBack -> "easeInBack"
  EaseOutBack -> "easeOutBack"
  EaseInOutBack -> "easeInOutBack"
  EaseInBounce -> "easeInBounce"
  EaseOutBounce -> "easeOutBounce"
  EaseInOutBounce -> "easeInOutBounce"

-- | Data decimation algorithms for large datasets.
data DecimationAlgorithm = LTTB | MinMax

derive instance Eq DecimationAlgorithm
derive instance Generic DecimationAlgorithm _
instance Show DecimationAlgorithm where show = genericShow

-- | Convert to the Chart.js string representation.
decimationAlgorithmToString :: DecimationAlgorithm -> String
decimationAlgorithmToString = case _ of
  LTTB -> "lttb"
  MinMax -> "min-max"

-- | When to draw the filler plugin relative to other chart elements.
data DrawTime = BeforeDraw | BeforeDatasetDraw | BeforeDatasetsDraw

derive instance Eq DrawTime
derive instance Generic DrawTime _
instance Show DrawTime where show = genericShow

-- | Convert to the Chart.js string representation.
drawTimeToString :: DrawTime -> String
drawTimeToString = case _ of
  BeforeDraw -> "beforeDraw"
  BeforeDatasetDraw -> "beforeDatasetDraw"
  BeforeDatasetsDraw -> "beforeDatasetsDraw"

-- ============================================================================
-- Compound Types
-- ============================================================================

-- | A value that Chart.js accepts as either a single value or per-data-point array.
data Indexable a = Single a | PerItem (Array a)

derive instance Eq a => Eq (Indexable a)
derive instance (Generic a rep) => Generic (Indexable a) _
instance Show a => Show (Indexable a) where
  show (Single a) = "(Single " <> show a <> ")"
  show (PerItem arr) = "(PerItem " <> show arr <> ")"

-- | Context passed by Chart.js to scriptable option functions at
-- | resolution time. Mirrors Chart.js's `ScriptableContext<TType>`
-- | interface. `chart`, `dataset`, `parsed`, and `raw` are left as
-- | `Foreign` because their shape varies by chart type and parsing
-- | config — consumers inspect them via `Foreign` operations.
type ScriptableContext =
  { active :: Boolean
  , chart :: Foreign
  , dataIndex :: Int
  , dataset :: Foreign
  , datasetIndex :: Int
  , mode :: String
  , parsed :: Foreign
  , raw :: Foreign
  , "type" :: String
  }

-- | Context passed by Chart.js to scriptable tooltip option functions.
-- | Mirrors Chart.js's `ScriptableTooltipContext<TType>`. Different
-- | from dataset-level `ScriptableContext` — has `tooltip` and
-- | `tooltipItems` instead of `dataIndex`, `dataset`, etc. Both
-- | `tooltip` and `tooltipItems` are left as `Foreign` because their
-- | shape is complex (the full `TooltipModel` / `TooltipItem` types).
type ScriptableTooltipContext =
  { chart :: Foreign
  , tooltip :: Foreign
  , tooltipItems :: Array Foreign
  }

-- | Context passed by Chart.js to scriptable scale/tick/grid option
-- | functions. Mirrors Chart.js's `ScriptableScaleContext`. Different
-- | from dataset-level `ScriptableContext` — has `scale` and `tick`
-- | fields instead of `dataset`, `parsed`, etc. `chart` and `scale`
-- | are left as `Foreign` because their shape is complex; `tick` is
-- | also `Foreign` (wraps `{ value :: Number, label? :: String |
-- | String[], major? :: Boolean }`) — consumers inspect via `Foreign`
-- | operations. Note: the `Scriptable` / `ScriptableIndexable` ADTs
-- | are parameterised on `ScriptableContext` in the type, but at
-- | runtime Chart.js passes this context shape for scale options.
type ScriptableScaleContext =
  { chart :: Foreign
  , scale :: Foreign
  , tick :: Foreign
  , index :: Int
  }

-- | Context passed by Chart.js to scriptable point-label option
-- | functions on radial scales. Mirrors Chart.js's
-- | `ScriptableScalePointLabelContext`. Has `label` (the point label
-- | string) instead of `tick`.
type ScriptableScalePointLabelContext =
  { chart :: Foreign
  , scale :: Foreign
  , label :: Foreign
  , index :: Int
  }

-- | A value that Chart.js accepts as either a static value or a
-- | function computed from the resolution context. Chart.js calls
-- | `Scriptable` functions once per affected element at draw time
-- | to pick the concrete value. Use `SVal` for static values and
-- | `SFn` (or the `scriptableFn` smart constructor) for dynamic ones.
-- |
-- | `SFn`-wrapped functions travel through the overlay path: they
-- | cannot be JSON-serialized, so the chart must be created via
-- | `createChartWithCallbacks` or `createChartAuto` for the dynamic
-- | form to take effect. `SVal`-only configurations serialize as
-- | plain JSON and work with the base `createChart` path.
data Scriptable a
  = SVal a
  | SFn (ScriptableContext -> a)

-- `SFn` wraps a PS closure with no intrinsic equality — two `SFn`
-- values always compare not-equal. Mirrors the `Color` / `PointStyle`
-- treatment of opaque constructors.
instance Eq a => Eq (Scriptable a) where
  eq (SVal a) (SVal b) = a == b
  eq _ _ = false

instance Show a => Show (Scriptable a) where
  show (SVal a) = "(SVal " <> show a <> ")"
  show (SFn _) = "(SFn <function>)"

-- | Chart.js's `ScriptableAndArray<T, TContext>` — a value that can be
-- | a single value, a per-item array, or a scriptable function. Note
-- | that Chart.js does **not** allow function entries inside the
-- | array form, so this is a flat ADT rather than
-- | `Indexable (Scriptable a)`.
-- |
-- | Like `Scriptable`, the `SIFn` form cannot be JSON-serialized and
-- | travels through the overlay path — the chart must be created via
-- | `createChartAuto` (or `createChartWithCallbacks`) for an `SIFn`
-- | value to take effect. `SIVal` / `SIArray` serialize as plain JSON
-- | and work with the base `createChart` path.
data ScriptableIndexable a
  = SIVal a
  | SIArray (Array a)
  | SIFn (ScriptableContext -> a)

instance Eq a => Eq (ScriptableIndexable a) where
  eq (SIVal a) (SIVal b) = a == b
  eq (SIArray a) (SIArray b) = a == b
  eq _ _ = false

instance Show a => Show (ScriptableIndexable a) where
  show (SIVal a) = "(SIVal " <> show a <> ")"
  show (SIArray arr) = "(SIArray " <> show arr <> ")"
  show (SIFn _) = "(SIFn <function>)"

-- | Data point formats supported by Chart.js.
data DataPoint
  = Value Number
  | Null
  | XY Number Number
  | XYString String Number           -- for time/category x-axis
  | BubbleXYR Number Number Number
  | FloatingBar Number Number        -- yMin, yMax for range bars
  | ObjectPoint (Object Json)        -- escape hatch for arbitrary data

instance Eq DataPoint where
  eq (Value a) (Value b) = a == b
  eq Null Null = true
  eq (XY x1 y1) (XY x2 y2) = x1 == x2 && y1 == y2
  eq (XYString x1 y1) (XYString x2 y2) = x1 == x2 && y1 == y2
  eq (BubbleXYR x1 y1 r1) (BubbleXYR x2 y2 r2) = x1 == x2 && y1 == y2 && r1 == r2
  eq (FloatingBar lo1 hi1) (FloatingBar lo2 hi2) = lo1 == lo2 && hi1 == hi2
  eq (ObjectPoint _) (ObjectPoint _) = false
  eq _ _ = false

instance Show DataPoint where
  show (Value n) = "(Value " <> show n <> ")"
  show Null = "Null"
  show (XY x y) = "(XY " <> show x <> " " <> show y <> ")"
  show (XYString x y) = "(XYString " <> show x <> " " <> show y <> ")"
  show (BubbleXYR x y r) = "(BubbleXYR " <> show x <> " " <> show y <> " " <> show r <> ")"
  show (FloatingBar lo hi) = "(FloatingBar " <> show lo <> " " <> show hi <> ")"
  show (ObjectPoint _) = "(ObjectPoint ...)"

-- | Fill target for line/area charts.
data Fill
  = FillDisabled
  | FillOrigin
  | FillStart
  | FillEnd
  | FillStack
  | FillShape
  | FillAbsolute Int
  | FillRelative String

derive instance Eq Fill
derive instance Generic Fill _
instance Show Fill where show = genericShow

-- | Stepped line interpolation.
data Stepped
  = SteppedFalse
  | SteppedTrue
  | SteppedBefore
  | SteppedAfter
  | SteppedMiddle

derive instance Eq Stepped
derive instance Generic Stepped _
instance Show Stepped where show = genericShow

-- | Padding: uniform number or per-side.
data Padding
  = UniformPadding Number
  | SidePadding
      { top :: Maybe Number
      , right :: Maybe Number
      , bottom :: Maybe Number
      , left :: Maybe Number
      }

derive instance Eq Padding
derive instance Generic Padding _
instance Show Padding where show = genericShow

-- | Animation can be a config object or `false` to disable.
data AnimationSetting
  = AnimationEnabled AnimationConfig
  | AnimationDisabled

-- Note: Eq/Show derived after AnimationConfig is defined below.

-- | Scale `min` / `max` / `suggestedMin` / `suggestedMax` value. Numeric
-- | for linear/logarithmic/radial scales, string for category scales
-- | (matches a label) and time scales (an ISO date or any string the
-- | configured time adapter parses). Chart.js's `CategoryScaleOptions`
-- | and `TimeScaleOptions` both type these as `string | number`; the
-- | base `CoreScaleOptions` types them as `unknown` (fully untyped).
data ScaleMinMax = SMNumber Number | SMString String

derive instance Eq ScaleMinMax
derive instance Generic ScaleMinMax _
instance Show ScaleMinMax where show = genericShow

-- | Scale display: true, false, or "auto".
data ScaleDisplay = DisplayShown | DisplayHidden | DisplayAuto

derive instance Eq ScaleDisplay
derive instance Generic ScaleDisplay _
instance Show ScaleDisplay where show = genericShow

-- ============================================================================
-- Union Types (for fields that accept multiple JS types)
-- ============================================================================

-- | `spanGaps` accepts boolean or number (max gap size in axis units).
data SpanGaps = SpanGapsEnabled | SpanGapsDisabled | SpanGapsMax Number

derive instance Eq SpanGaps
derive instance Generic SpanGaps _
instance Show SpanGaps where show = genericShow

-- | `clip` accepts number, per-side object, or false.
data Clip
  = ClipUniform Number
  | ClipPerSide { left :: Number, top :: Number, right :: Number, bottom :: Number }
  | ClipDisabled

derive instance Eq Clip
derive instance Generic Clip _
instance Show Clip where show = genericShow

-- | `stacked` accepts boolean or "single" (stacks positive+negative together).
data Stacked = StackedTrue | StackedFalse | StackedSingle

derive instance Eq Stacked
derive instance Generic Stacked _
instance Show Stacked where show = genericShow

-- | `cutout` accepts number (pixels) or string (percentage like "50%").
data Cutout = CutoutPixels Number | CutoutPercent String

derive instance Eq Cutout
derive instance Generic Cutout _
instance Show Cutout where show = genericShow

-- | `barThickness` accepts number or "flex".
data BarThickness = BarThicknessFixed Number | BarThicknessFlex

derive instance Eq BarThickness
derive instance Generic BarThickness _
instance Show BarThickness where show = genericShow

-- | `isoWeekday` accepts boolean or number (0-6 weekday index).
data IsoWeekday = IsoWeekdayEnabled | IsoWeekdayDisabled | IsoWeekdayIndex Int

derive instance Eq IsoWeekday
derive instance Generic IsoWeekday _
instance Show IsoWeekday where show = genericShow

-- | Bar chart `borderWidth` as uniform number or per-side object.
data BarBorderWidth
  = BarBorderWidthUniform Number
  | BarBorderWidthPerSide { top :: Maybe Number, right :: Maybe Number, bottom :: Maybe Number, left :: Maybe Number }

derive instance Eq BarBorderWidth
derive instance Generic BarBorderWidth _
instance Show BarBorderWidth where show = genericShow

-- | Bar chart `borderRadius` as uniform number or per-corner object.
data BarBorderRadius
  = BarBorderRadiusUniform Number
  | BarBorderRadiusPerCorner { topLeft :: Number, topRight :: Number, bottomLeft :: Number, bottomRight :: Number }

derive instance Eq BarBorderRadius
derive instance Generic BarBorderRadius _
instance Show BarBorderRadius where show = genericShow

-- | Arc `borderRadius` as uniform number or per-corner object.
data ArcBorderRadius
  = ArcBorderRadiusUniform Number
  | ArcBorderRadiusPerCorner { outerStart :: Number, outerEnd :: Number, innerStart :: Number, innerEnd :: Number }

derive instance Eq ArcBorderRadius
derive instance Generic ArcBorderRadius _
instance Show ArcBorderRadius where show = genericShow

-- | Bar inflate amount: a pixel count or `'auto'` (0.33px when bars
-- | are tightly packed, 0 otherwise). Chart.js default is `'auto'`.
data InflateAmount = IANumber Number | IAAuto

derive instance Eq InflateAmount
derive instance Generic InflateAmount _
instance Show InflateAmount where show = genericShow

-- | Point label display mode: boolean or `'auto'` (show labels only
-- | when associated data is visible). Chart.js default is `true`.
data PointLabelDisplay = PLDBool Boolean | PLDAuto

derive instance Eq PointLabelDisplay
derive instance Generic PointLabelDisplay _
instance Show PointLabelDisplay where show = genericShow

-- | Multi-line label: single string or array of strings.
data Label = SingleLine String | MultiLine (Array String)

derive instance Eq Label
derive instance Generic Label _
instance Show Label where show = genericShow

-- | Title/subtitle text: single string or array of strings for multi-line.
data TitleText = TitleSingle String | TitleMulti (Array String)

derive instance Eq TitleText
derive instance Generic TitleText _
instance Show TitleText where show = genericShow

-- ============================================================================
-- Color
-- ============================================================================

-- | Opaque type for a CanvasGradient object (from canvas 2D context).
foreign import data CanvasGradient :: Type

-- | Opaque type for a CanvasPattern object (from canvas 2D context).
foreign import data CanvasPattern :: Type

-- | A color value that Chart.js accepts: CSS string, gradient, or pattern.
data Color
  = CSSColor String
  | GradientColor CanvasGradient
  | PatternColor CanvasPattern

instance Eq Color where
  eq (CSSColor a) (CSSColor b) = a == b
  eq _ _ = false

instance Show Color where
  show (CSSColor s) = "(CSSColor " <> show s <> ")"
  show (GradientColor _) = "(GradientColor ...)"
  show (PatternColor _) = "(PatternColor ...)"

-- | Convenience constructor for CSS color strings.
css :: String -> Color
css = CSSColor

-- | Convenience constructor for `PSImage` from a typed `HTMLImageElement`.
-- | Equivalent to `PSImage (unsafeToForeign img)`. For `HTMLCanvasElement`
-- | or other `CanvasImageSource` values, use `PSImage` directly with
-- | `unsafeToForeign`.
-- |
-- | The referenced image must be fully loaded before the chart is created —
-- | Chart.js reads `width`/`height` at draw time and draws nothing if they
-- | are zero. Route the config through `createChartWithCallbacks` so the
-- | overlay merge can substitute the live reference into the config.
psImage :: HTMLImageElement -> PointStyle
psImage img = PSImage (unsafeToForeign img)

-- ============================================================================
-- Font
-- ============================================================================

-- | CSS font-weight value. Mirrors Chart.js's `FontSpec.weight` which
-- | accepts specific keyword strings or a numeric weight (100–900).
data FontWeight
  = FWNormal
  | FWBold
  | FWLighter
  | FWBolder
  | FWNumeric Number

derive instance Eq FontWeight
derive instance Generic FontWeight _
instance Show FontWeight where show = genericShow

-- | CSS line-height value. Mirrors Chart.js's `FontSpec.lineHeight` which
-- | accepts a unitless number or any CSS string (e.g. `"1.5em"`, `"150%"`).
data LineHeight
  = LHNumber Number
  | LHString String

derive instance Eq LineHeight
derive instance Generic LineHeight _
instance Show LineHeight where show = genericShow

-- | Font configuration for Chart.js text elements.
type Font =
  { family :: Maybe String
  , size :: Maybe Number
  , style :: Maybe String    -- "normal" | "italic" | "oblique" | "initial" | "inherit"
  , weight :: Maybe FontWeight
  , lineHeight :: Maybe LineHeight
  }

-- ============================================================================
-- Parsing
-- ============================================================================

-- | Custom parsing keys for mapping data object properties to axes.
-- | Use `xAxisKey`/`yAxisKey` for cartesian charts, `key` for radial charts (pie/doughnut/radar).
type ParsingConfig =
  { xAxisKey :: Maybe String
  , yAxisKey :: Maybe String
  , key :: Maybe String              -- single-value key for pie/doughnut/radar/polarArea
  }

-- ============================================================================
-- Dataset (comprehensive, all chart types unified)
-- ============================================================================

-- | Row of dataset configuration fields shared between instances (`Dataset`)
-- | and per-type defaults (`DatasetDefaults`). Parameterised by `r` so the row
-- | can be extended with identity fields (label/data) to form `Dataset`, or
-- | closed (with `()`) to form `DatasetDefaults`.
type DatasetCommonRow r =
  ( -- Mixed charts (#30): per-dataset type override. `Nothing` inherits
    -- from the chart-level `ChartConfig.chartType`. Set to e.g.
    -- `Just Bar` to render a bar dataset inside a line chart.
    chartType :: Maybe ChartType
  , parsing :: Maybe ParsingConfig
  -- Common styling (#21: colors scriptable + indexable;
  -- #22: borderWidth scriptable + indexable)
  , backgroundColor :: Maybe (ScriptableIndexable Color)
  , borderColor :: Maybe (ScriptableIndexable Color)
  , borderWidth :: Maybe (ScriptableIndexable BarBorderWidth)
  , hidden :: Maybe Boolean
  , order :: Maybe Int
  , stack :: Maybe String
  , clip :: Maybe Clip
  , indexAxis :: Maybe Axis
  -- Hover (common)
  , hoverBackgroundColor :: Maybe (ScriptableIndexable Color)
  , hoverBorderColor :: Maybe (ScriptableIndexable Color)
  , hoverBorderWidth :: Maybe (ScriptableIndexable Number)
  -- Line / Radar
  -- #22: `fill` is Scriptable<Fill>. #31: remaining line-styling fields
  -- now scriptable too. Line-chart TS types them as Scriptable-only;
  -- radar TS types them as ScriptableAndArray. We preserve the existing
  -- indexability dimension (borderJoinStyle was already Indexable →
  -- now ScriptableIndexable; the rest were plain scalars → Scriptable).
  -- tension, stepped, spanGaps, showLine are NOT scriptable in Chart.js.
  , fill :: Maybe (Scriptable Fill)
  , tension :: Maybe Number
  , cubicInterpolationMode :: Maybe (Scriptable CubicInterpolationMode)
  , stepped :: Maybe Stepped
  , spanGaps :: Maybe SpanGaps
  , showLine :: Maybe Boolean
  , borderCapStyle :: Maybe (Scriptable CapStyle)
  , borderDash :: Maybe (Scriptable (Array Number))
  , borderDashOffset :: Maybe (Scriptable Number)
  , borderJoinStyle :: Maybe (ScriptableIndexable JoinStyle)
  -- Line hover
  , hoverBorderCapStyle :: Maybe (Scriptable CapStyle)
  , hoverBorderDash :: Maybe (Scriptable (Array Number))
  , hoverBorderDashOffset :: Maybe (Scriptable Number)
  , hoverBorderJoinStyle :: Maybe (ScriptableIndexable JoinStyle)
  -- Point properties (line, radar, scatter) — all scriptable + indexable
  , pointStyle :: Maybe (ScriptableIndexable PointStyle)
  , pointRadius :: Maybe (ScriptableIndexable Number)
  , pointBackgroundColor :: Maybe (ScriptableIndexable Color)
  , pointBorderColor :: Maybe (ScriptableIndexable Color)
  , pointBorderWidth :: Maybe (ScriptableIndexable Number)
  , pointHitRadius :: Maybe (ScriptableIndexable Number)
  , pointRotation :: Maybe (ScriptableIndexable Number)
  -- Point hover
  , pointHoverRadius :: Maybe (ScriptableIndexable Number)
  , pointHoverBackgroundColor :: Maybe (ScriptableIndexable Color)
  , pointHoverBorderColor :: Maybe (ScriptableIndexable Color)
  , pointHoverBorderWidth :: Maybe (ScriptableIndexable Number)
  -- Bar
  , barPercentage :: Maybe Number
  , categoryPercentage :: Maybe Number
  , barThickness :: Maybe BarThickness
  , maxBarThickness :: Maybe Number
  , minBarLength :: Maybe Number
  , borderSkipped :: Maybe (ScriptableIndexable BorderSkipped)
  , borderRadius :: Maybe (ScriptableIndexable BarBorderRadius)
  , inflateAmount :: Maybe (ScriptableIndexable InflateAmount) -- #38: Number → InflateAmount
  , grouped :: Maybe Boolean
  , base :: Maybe (ScriptableIndexable Number)
  , skipNull :: Maybe Boolean
  -- Bar hover
  , hoverBorderRadius :: Maybe (ScriptableIndexable BarBorderRadius)
  -- Pie / Doughnut
  , circumference :: Maybe Number
  , rotation :: Maybe (ScriptableIndexable Number)
  , offset :: Maybe (ScriptableIndexable Number)
  , spacing :: Maybe Number
  , hoverOffset :: Maybe (ScriptableIndexable Number)
  , weight :: Maybe Number
  -- Arc styling (Pie, Doughnut, PolarArea)
  , borderAlign :: Maybe (ScriptableIndexable BorderAlign)
  -- PolarArea
  , circular :: Maybe (ScriptableIndexable Boolean)
  , angle :: Maybe Number              -- PolarArea arc angle (default: circumference / arc count)
  -- Bubble
  , radius :: Maybe (ScriptableIndexable Number)
  , hitRadius :: Maybe (ScriptableIndexable Number)
  , hoverRadius :: Maybe (ScriptableIndexable Number)
  -- Animation overrides (dataset-level). Resolves against chart-level
  -- defaults in `ChartOptions` when unset. Animation callbacks
  -- (`onProgress` / `onComplete`) are NOT configurable per-dataset —
  -- use the chart-level `Callbacks.animationOnProgress` /
  -- `animationOnComplete` overlay path instead.
  --
  -- Note: Chart.js's TypeScript declines these fields on
  -- `BubbleControllerDatasetOptions` specifically, but the runtime
  -- option resolver walks the scope chain regardless of chart type, so
  -- setting them on a bubble dataset works at runtime via this PS
  -- library — slightly more permissive than Chart.js's TS, matches
  -- runtime behavior.
  , animation :: Maybe AnimationSetting
  , animations :: Maybe AnimationsConfig
  , transitions :: Maybe TransitionsConfig
  -- Per-segment line styling (#23). Line charts only. The expected
  -- shape is a JS object with one or more of `borderColor`,
  -- `borderWidth`, `borderDash`, `borderDashOffset`, `borderCapStyle`,
  -- `borderJoinStyle`, `backgroundColor` — each can be either a static
  -- value OR a function `(ctx: SegmentContext) => value` that picks
  -- a value based on the segment's data context (e.g. dashed lines
  -- between null points, color thresholds).
  --
  -- Because the function form contains JS callables, the field is
  -- typed as `Foreign` and routes through the overlay path. Build via
  -- `unsafeToForeign { borderColor: ctx -> ..., borderDash: [...] }`
  -- and ensure the chart goes through `createChartWithCallbacks` (or
  -- `createChartAuto`, which auto-detects). Reference the Chart.js
  -- segment styling docs for the SegmentContext shape.
  , segment :: Maybe Foreign
  -- Third-party plugins (#28). Typed as `Foreign` because the plugin's
  -- option objects are heavily scriptable (18/20 options) and contain
  -- function-typed fields (`formatter`, `listeners`). Consumers build
  -- via `unsafeToForeign { color: "red", formatter: \v ctx -> show v,
  -- ... }`. Function properties survive the encoder because the config
  -- object is passed directly to `new Chart()` (no `JSON.stringify`),
  -- so no overlay path is needed — works with both `createChart` and
  -- `createChartAuto`. The per-dataset `datalabels` field overrides
  -- the chart-level `options.plugins.datalabels` config.
  , datalabels :: Maybe Foreign
  -- Misc
  , drawActiveElementsOnTop :: Maybe (ScriptableIndexable Boolean)
  , xAxisID :: Maybe String
  , yAxisID :: Maybe String
  | r
  )

-- | Unified dataset configuration covering all Chart.js chart types.
type Dataset =
  { label :: String
  , "data" :: Array DataPoint
  | DatasetCommonRow ()
  }

-- | Dataset defaults — same shape as `Dataset` minus the identity fields
-- | (`label`, `data`). Used as the value type of per-chart-type entries in
-- | `DatasetsDefaults` (`options.datasets.line`, `options.datasets.bar`, ...).
type DatasetDefaults = { | DatasetCommonRow () }

-- | Per-chart-type dataset defaults (`options.datasets` in Chart.js). Each
-- | entry supplies default field values for datasets of that chart type.
type DatasetsDefaults =
  { line :: Maybe DatasetDefaults
  , bar :: Maybe DatasetDefaults
  , bubble :: Maybe DatasetDefaults
  , doughnut :: Maybe DatasetDefaults
  , pie :: Maybe DatasetDefaults
  , polarArea :: Maybe DatasetDefaults
  , radar :: Maybe DatasetDefaults
  , scatter :: Maybe DatasetDefaults
  }

-- | Outer radius for pie/doughnut charts. Same shape as `Cutout`: pixels or
-- | percentage string (e.g. `"100%"`).
type Radius = Cutout

-- ============================================================================
-- Scale Configuration
-- ============================================================================

-- | Scale axis title configuration.
type ScaleTitleConfig =
  { display :: Maybe Boolean
  , align :: Maybe TextAlign
  , text :: Maybe TitleText
  , color :: Maybe Color          -- #42: String → Color
  , font :: Maybe (Scriptable Font) -- #44: Font → Scriptable Font
  , padding :: Maybe Padding
  }

-- | Scale tick mark configuration.
type TicksConfig =
  { display :: Maybe Boolean
  , color :: Maybe (ScriptableIndexable Color) -- #36: String → ScriptableIndexable Color
  , font :: Maybe (Scriptable Font)           -- #44: Font → Scriptable Font
  , padding :: Maybe Number
  -- Cartesian
  , align :: Maybe TextAlign
  , crossAlign :: Maybe String   -- "near", "center", "far"
  , autoSkip :: Maybe Boolean
  , autoSkipPadding :: Maybe Number
  , includeBounds :: Maybe Boolean
  , labelOffset :: Maybe Number
  , maxRotation :: Maybe Number
  , minRotation :: Maybe Number
  , mirror :: Maybe Boolean
  , maxTicksLimit :: Maybe Int
  , sampleSize :: Maybe Int
  -- Linear / Logarithmic / Radial
  , count :: Maybe Int
  , precision :: Maybe Number
  , stepSize :: Maybe Number
  , format :: Maybe Foreign            -- Intl.NumberFormat options
  -- Time
  , source :: Maybe String             -- "auto" | "data" | "labels"
  -- Major ticks
  , major :: Maybe { enabled :: Maybe Boolean }
  -- Radial (#36: showLabelBackdrop, backdropColor, textStrokeColor,
  -- textStrokeWidth now scriptable)
  , showLabelBackdrop :: Maybe (Scriptable Boolean)
  , backdropColor :: Maybe (Scriptable Color)
  , backdropPadding :: Maybe Padding
  -- Appearance
  , textStrokeColor :: Maybe (Scriptable Color)
  , textStrokeWidth :: Maybe (Scriptable Number)
  , z :: Maybe Number
  }

-- | Scale grid line configuration.
-- | #36: `color`, `lineWidth`, `tickColor` are now `ScriptableIndexable`;
-- | `tickBorderDash`, `tickBorderDashOffset` are now `Scriptable`.
type GridConfig =
  { display :: Maybe Boolean
  , color :: Maybe (ScriptableIndexable Color)
  , lineWidth :: Maybe (ScriptableIndexable Number)
  , drawOnChartArea :: Maybe Boolean
  , drawTicks :: Maybe Boolean
  , tickLength :: Maybe Number
  , tickColor :: Maybe (ScriptableIndexable Color)
  , tickWidth :: Maybe Number
  , tickBorderDash :: Maybe (Scriptable (Array Number))
  , tickBorderDashOffset :: Maybe (Scriptable Number)
  , offset :: Maybe Boolean
  , circular :: Maybe Boolean
  , z :: Maybe Number
  }

-- | Scale border line configuration.
-- | #36: `dash`, `dashOffset` are now `Scriptable`.
type ScaleBorderConfig =
  { display :: Maybe Boolean
  , color :: Maybe Color             -- String → Color
  , width :: Maybe Number
  , dash :: Maybe (Scriptable (Array Number))
  , dashOffset :: Maybe (Scriptable Number)
  , z :: Maybe Number
  }

-- | Time scale configuration.
type TimeConfig =
  { unit :: Maybe TimeUnit
  , tooltipFormat :: Maybe String
  , parser :: Maybe String
  , round :: Maybe TimeUnit
  , isoWeekday :: Maybe IsoWeekday
  , minUnit :: Maybe TimeUnit
  , displayFormats :: Maybe (Object String)   -- map of unit to format string
  , offsetAfterAutoskip :: Maybe Boolean
  }

-- | Radial scale angle line configuration.
-- | #40: color, lineWidth, borderDash, borderDashOffset now Scriptable.
type AngleLinesConfig =
  { display :: Maybe Boolean
  , color :: Maybe (Scriptable Color)
  , lineWidth :: Maybe (Scriptable Number)
  , borderDash :: Maybe (Scriptable (Array Number))
  , borderDashOffset :: Maybe (Scriptable Number)
  }

-- | Radial scale point label configuration.
-- | #41: color, backdropColor, borderRadius now Scriptable; font Scriptable (#44).
-- | #45: display accepts PointLabelDisplay (boolean or 'auto').
type PointLabelsConfig =
  { display :: Maybe PointLabelDisplay    -- #45: Boolean → PointLabelDisplay
  , color :: Maybe (Scriptable Color)     -- #41: String → Scriptable Color
  , font :: Maybe (Scriptable Font)       -- #44: Font → Scriptable Font
  , padding :: Maybe Number
  , centerPointLabels :: Maybe Boolean
  , backdropColor :: Maybe (Scriptable Color) -- #41: String → Scriptable Color
  , backdropPadding :: Maybe Number
  , borderRadius :: Maybe (Scriptable Number) -- #41: Number → Scriptable Number
  }

-- | Full scale axis configuration.
type ScaleConfig =
  { "type" :: Maybe ScaleType
  , display :: Maybe ScaleDisplay
  , position :: Maybe Position
  , title :: Maybe ScaleTitleConfig
  , min :: Maybe ScaleMinMax
  , max :: Maybe ScaleMinMax
  , suggestedMin :: Maybe ScaleMinMax
  , suggestedMax :: Maybe ScaleMinMax
  , beginAtZero :: Maybe Boolean
  , reverse :: Maybe Boolean
  , stacked :: Maybe Stacked
  , weight :: Maybe Number
  , bounds :: Maybe String          -- "ticks" | "data"
  , offset :: Maybe Boolean
  , ticks :: Maybe TicksConfig
  , grid :: Maybe GridConfig
  , border :: Maybe ScaleBorderConfig
  -- Time scale
  , time :: Maybe TimeConfig
  -- Radial Linear
  , animate :: Maybe Boolean
  , startAngle :: Maybe Number
  , angleLines :: Maybe AngleLinesConfig
  , pointLabels :: Maybe PointLabelsConfig
  -- Linear
  , grace :: Maybe String           -- number or percentage "5%"
  -- Cartesian
  , clip :: Maybe Boolean
  , stack :: Maybe String
  , stackWeight :: Maybe Number
  , axis :: Maybe String            -- "x" | "y"
  -- Time scale adapters
  , adapters :: Maybe { date :: Maybe Foreign }
  -- Misc
  , alignToPixels :: Maybe Boolean
  , backgroundColor :: Maybe Color   -- String → Color
  }

-- ============================================================================
-- Plugin Configuration
-- ============================================================================

-- | Chart title (or subtitle) plugin configuration.
type TitleConfig =
  { display :: Maybe Boolean
  , text :: Maybe TitleText
  , color :: Maybe Color            -- #42: String → Color
  , font :: Maybe (Scriptable Font) -- #44: Font → Scriptable Font
  , padding :: Maybe Padding
  , align :: Maybe TextAlign
  , position :: Maybe Position
  , fullSize :: Maybe Boolean
  }

-- | Legend label appearance configuration.
type LegendLabelsConfig =
  { boxWidth :: Maybe Number
  , boxHeight :: Maybe Number
  , color :: Maybe Color            -- #42: String → Color
  , font :: Maybe (Scriptable Font) -- #44: Font → Scriptable Font
  , padding :: Maybe Number
  , pointStyle :: Maybe PointStyle
  , textAlign :: Maybe TextAlign
  , usePointStyle :: Maybe Boolean
  , pointStyleWidth :: Maybe Number
  , useBorderRadius :: Maybe Boolean
  , borderRadius :: Maybe Number
  }

-- | Legend title configuration.
type LegendTitleConfig =
  { display :: Maybe Boolean
  , text :: Maybe String
  , color :: Maybe Color            -- #42: String → Color
  , font :: Maybe (Scriptable Font) -- #44: Font → Scriptable Font
  , padding :: Maybe Padding
  }

-- | Chart legend plugin configuration.
type LegendConfig =
  { display :: Maybe Boolean
  , position :: Maybe Position
  , align :: Maybe TextAlign
  , maxHeight :: Maybe Number
  , maxWidth :: Maybe Number
  , fullSize :: Maybe Boolean
  , reverse :: Maybe Boolean
  , rtl :: Maybe Boolean
  , textDirection :: Maybe String
  , labels :: Maybe LegendLabelsConfig
  , title :: Maybe LegendTitleConfig
  }

-- | Tooltip plugin configuration (#35: all fields except `mode`,
-- | `intersect`, and `boxPadding` are `Scriptable<T, ScriptableTooltipContext>`
-- | in Chart.js TS). Color fields widened from `String` to `Color` so
-- | consumers can use gradients or patterns as tooltip colors.
type TooltipConfig =
  { enabled :: Maybe (Scriptable Boolean)
  , mode :: Maybe InteractionMode
  , intersect :: Maybe Boolean
  , position :: Maybe (Scriptable String)         -- "average" | "nearest"
  , backgroundColor :: Maybe (Scriptable Color)
  , borderColor :: Maybe (Scriptable Color)
  , borderWidth :: Maybe (Scriptable Number)
  , padding :: Maybe (Scriptable Padding)
  , cornerRadius :: Maybe (Scriptable Number)
  , caretSize :: Maybe (Scriptable Number)
  , caretPadding :: Maybe (Scriptable Number)
  -- Title
  , titleColor :: Maybe (Scriptable Color)
  , titleFont :: Maybe (Scriptable Font)
  , titleAlign :: Maybe (Scriptable TextAlign)
  , titleSpacing :: Maybe (Scriptable Number)
  , titleMarginBottom :: Maybe (Scriptable Number)
  -- Body
  , bodyColor :: Maybe (Scriptable Color)
  , bodyFont :: Maybe (Scriptable Font)
  , bodyAlign :: Maybe (Scriptable TextAlign)
  , bodySpacing :: Maybe (Scriptable Number)
  -- Footer
  , footerColor :: Maybe (Scriptable Color)
  , footerFont :: Maybe (Scriptable Font)
  , footerAlign :: Maybe (Scriptable TextAlign)
  , footerSpacing :: Maybe (Scriptable Number)
  , footerMarginTop :: Maybe (Scriptable Number)
  -- Display
  , displayColors :: Maybe (Scriptable Boolean)
  , multiKeyBackground :: Maybe (Scriptable Color)
  , boxWidth :: Maybe (Scriptable Number)
  , boxHeight :: Maybe (Scriptable Number)
  , boxPadding :: Maybe Number
  , usePointStyle :: Maybe (Scriptable Boolean)
  -- Alignment
  , xAlign :: Maybe (Scriptable String)           -- "left" | "center" | "right"
  , yAlign :: Maybe (Scriptable String)           -- "top" | "center" | "bottom"
  , rtl :: Maybe (Scriptable Boolean)
  , textDirection :: Maybe (Scriptable String)
  }

-- | Data decimation plugin configuration.
type DecimationConfig =
  { enabled :: Maybe Boolean
  , algorithm :: Maybe DecimationAlgorithm
  , samples :: Maybe Number
  , threshold :: Maybe Number
  }

-- | Filler plugin configuration for area fills.
type FillerConfig =
  { drawTime :: Maybe DrawTime
  , propagate :: Maybe Boolean
  }

-- | Built-in `colors` plugin options. When `enabled` (default `true`), the
-- | plugin auto-assigns colors to datasets from a built-in palette. Set
-- | `forceOverride` to `true` to override any user-set colors.
type ColorsPluginOptions =
  { enabled :: Maybe Boolean
  , forceOverride :: Maybe Boolean
  }

-- | Top-level plugin configuration.
type PluginsConfig =
  { title :: Maybe TitleConfig
  , subtitle :: Maybe TitleConfig
  , legend :: Maybe LegendConfig
  , tooltip :: Maybe TooltipConfig
  , decimation :: Maybe DecimationConfig
  , filler :: Maybe FillerConfig
  , colors :: Maybe ColorsPluginOptions
  , datalabels :: Maybe Foreign
  }

-- ============================================================================
-- Animation
-- ============================================================================

-- | Animation interpolation type.
data AnimationType = ATNumber | ATColor | ATBoolean

derive instance Eq AnimationType
derive instance Generic AnimationType _
instance Show AnimationType where show = genericShow

-- | Convert to the Chart.js string representation.
animationTypeToString :: AnimationType -> String
animationTypeToString = case _ of
  ATNumber -> "number"
  ATColor -> "color"
  ATBoolean -> "boolean"

-- | A value used as animation start/end point.
data AnimationValue
  = AVNumber Number
  | AVColor String
  | AVBoolean Boolean

derive instance Eq AnimationValue
derive instance Generic AnimationValue _
instance Show AnimationValue where show = genericShow

-- | Animation timing and easing configuration (tier 1).
type AnimationConfig =
  { duration :: Maybe Number
  , easing :: Maybe Easing
  , delay :: Maybe Number
  , loop :: Maybe Boolean
  , from :: Maybe AnimationValue
  , to :: Maybe AnimationValue
  , "type" :: Maybe AnimationType
  , properties :: Maybe (Array String)
  -- Pie/Doughnut/PolarArea specific
  , animateRotate :: Maybe Boolean
  , animateScale :: Maybe Boolean
  }

-- AnimationSetting instances (defined after AnimationConfig)
derive instance Eq AnimationSetting
derive instance Generic AnimationSetting _
instance Show AnimationSetting where show = genericShow

-- | Per-property animation config (used in tier 2 `options.animations`).
type AnimationPropertyConfig =
  { duration :: Maybe Number
  , easing :: Maybe Easing
  , delay :: Maybe Number
  , loop :: Maybe Boolean
  , "type" :: Maybe AnimationType
  , from :: Maybe AnimationValue
  , to :: Maybe AnimationValue
  , properties :: Maybe (Array String)
  }

-- | A per-property animation entry: enabled with config, or disabled (`false`).
data AnimationPropertySetting
  = AnimationPropertyEnabled AnimationPropertyConfig
  | AnimationPropertyDisabled

derive instance Eq AnimationPropertySetting
derive instance Generic AnimationPropertySetting _
instance Show AnimationPropertySetting where show = genericShow

-- | Per-property animation configuration (tier 2).
-- | Keys are property names or group names (e.g., "colors", "numbers", "x", "tension").
type AnimationsConfig = Object AnimationPropertySetting

-- | Animation overrides for a specific update mode (tier 3). The
-- | `animation` field is `Maybe AnimationSetting` (not `AnimationConfig`)
-- | so consumers can pass `Just AnimationDisabled` to fully disable a
-- | per-mode animation — the canonical Chart.js idiom for "instant
-- | hover transitions" or "no-animation resize."
type TransitionConfig =
  { animation :: Maybe AnimationSetting
  , animations :: Maybe AnimationsConfig
  }

-- | Per-mode transition overrides (tier 3).
-- | Keys are mode names: "active", "hide", "show", "reset", "resize", or custom.
type TransitionsConfig = Object TransitionConfig

-- ============================================================================
-- Interaction
-- ============================================================================

-- | Hover and tooltip interaction configuration.
type InteractionConfig =
  { mode :: Maybe InteractionMode
  , intersect :: Maybe Boolean
  , axis :: Maybe String             -- "x" | "y" | "xy" | "r"
  , includeInvisible :: Maybe Boolean
  }

-- | Options passed to `getElementsAtEventForMode`. Matches Chart.js's
-- | `InteractionOptions` interface — same fields as `InteractionConfig`
-- | minus `mode` (which is passed as a separate argument to the method).
type InteractionOptions =
  { axis :: Maybe String             -- "x" | "y" | "xy" | "r"
  , intersect :: Maybe Boolean
  , includeInvisible :: Maybe Boolean
  }

-- | Single element returned from `getElementsAtEventForMode`. Matches
-- | Chart.js's `InteractionItem`. `element` is the underlying Chart.js
-- | element (point, bar, arc, etc.) — opaque, consumers inspect via
-- | `Foreign` operations if needed.
type InteractionItem =
  { element :: Foreign
  , datasetIndex :: Int
  , index :: Int
  }

-- ============================================================================
-- Layout
-- ============================================================================

-- | Chart layout configuration. `padding` is `Scriptable<Padding>` in
-- | Chart.js TS — a scriptable function can compute padding based on
-- | the chart context at render time.
type LayoutConfig =
  { autoPadding :: Maybe Boolean
  , padding :: Maybe (Scriptable Padding)
  }

-- ============================================================================
-- Element Defaults
-- ============================================================================

-- | Default styling for point elements.
-- | All fields `ScriptableIndexable` per Chart.js `ScriptableAndArrayOptions`.
-- | #43: added hoverBackgroundColor, hoverBorderColor, drawActiveElementsOnTop.
type PointElementConfig =
  { radius :: Maybe (ScriptableIndexable Number)
  , pointStyle :: Maybe (ScriptableIndexable PointStyle)
  , rotation :: Maybe (ScriptableIndexable Number)
  , backgroundColor :: Maybe (ScriptableIndexable Color)
  , borderWidth :: Maybe (ScriptableIndexable Number)
  , borderColor :: Maybe (ScriptableIndexable Color)
  , hitRadius :: Maybe (ScriptableIndexable Number)
  , hoverRadius :: Maybe (ScriptableIndexable Number)
  , hoverBorderWidth :: Maybe (ScriptableIndexable Number)
  , hoverBackgroundColor :: Maybe (ScriptableIndexable Color)  -- #43
  , hoverBorderColor :: Maybe (ScriptableIndexable Color)      -- #43
  , drawActiveElementsOnTop :: Maybe (ScriptableIndexable Boolean) -- #43
  }

-- | Default styling for line elements.
-- | All fields `ScriptableIndexable`.
-- | #43: added hover fields, spanGaps, segment.
type LineElementConfig =
  { tension :: Maybe (ScriptableIndexable Number)
  , backgroundColor :: Maybe (ScriptableIndexable Color)
  , borderWidth :: Maybe (ScriptableIndexable Number)
  , borderColor :: Maybe (ScriptableIndexable Color)
  , borderCapStyle :: Maybe (ScriptableIndexable CapStyle)
  , borderDash :: Maybe (ScriptableIndexable (Array Number))
  , borderDashOffset :: Maybe (ScriptableIndexable Number)
  , borderJoinStyle :: Maybe (ScriptableIndexable JoinStyle)
  , capBezierPoints :: Maybe (ScriptableIndexable Boolean)
  , cubicInterpolationMode :: Maybe (ScriptableIndexable CubicInterpolationMode)
  , fill :: Maybe (ScriptableIndexable Fill)
  , stepped :: Maybe (ScriptableIndexable Stepped)
  , hoverBackgroundColor :: Maybe (ScriptableIndexable Color)  -- #43
  , hoverBorderColor :: Maybe (ScriptableIndexable Color)      -- #43
  , hoverBorderWidth :: Maybe (ScriptableIndexable Number)     -- #43
  , hoverBorderCapStyle :: Maybe (ScriptableIndexable CapStyle) -- #43
  , hoverBorderDash :: Maybe (ScriptableIndexable (Array Number)) -- #43
  , hoverBorderDashOffset :: Maybe (ScriptableIndexable Number) -- #43
  , hoverBorderJoinStyle :: Maybe (ScriptableIndexable JoinStyle) -- #43
  , spanGaps :: Maybe (ScriptableIndexable SpanGaps)           -- #43
  , segment :: Maybe Foreign                                   -- #43: same as Dataset segment
  }

-- | Default styling for bar elements.
-- | All fields `ScriptableIndexable`.
-- | #43: added base, hover fields.
type BarElementConfig =
  { backgroundColor :: Maybe (ScriptableIndexable Color)
  , borderWidth :: Maybe (ScriptableIndexable BarBorderWidth)
  , borderColor :: Maybe (ScriptableIndexable Color)
  , borderSkipped :: Maybe (ScriptableIndexable BorderSkipped)
  , borderRadius :: Maybe (ScriptableIndexable BarBorderRadius)
  , inflateAmount :: Maybe (ScriptableIndexable InflateAmount)
  , pointStyle :: Maybe (ScriptableIndexable PointStyle)
  , base :: Maybe (ScriptableIndexable Number)                 -- #43
  , hoverBackgroundColor :: Maybe (ScriptableIndexable Color)  -- #43
  , hoverBorderColor :: Maybe (ScriptableIndexable Color)      -- #43
  , hoverBorderWidth :: Maybe (ScriptableIndexable Number)     -- #43
  , hoverBorderRadius :: Maybe (ScriptableIndexable BarBorderRadius) -- #43
  }

-- | Default styling for arc elements (pie, doughnut, polar area).
-- | All fields `ScriptableIndexable`.
-- | #43: added hover fields, spacingMode.
type ArcElementConfig =
  { backgroundColor :: Maybe (ScriptableIndexable Color)
  , borderColor :: Maybe (ScriptableIndexable Color)
  , borderWidth :: Maybe (ScriptableIndexable Number)
  , borderAlign :: Maybe (ScriptableIndexable BorderAlign)
  , borderDash :: Maybe (ScriptableIndexable (Array Number))
  , borderDashOffset :: Maybe (ScriptableIndexable Number)
  , borderJoinStyle :: Maybe (ScriptableIndexable JoinStyle)
  , borderRadius :: Maybe (ScriptableIndexable ArcBorderRadius)
  , circular :: Maybe (ScriptableIndexable Boolean)
  , angle :: Maybe (ScriptableIndexable Number)
  , spacing :: Maybe (ScriptableIndexable Number)
  , offset :: Maybe (ScriptableIndexable Number)
  , selfJoin :: Maybe (ScriptableIndexable Boolean) -- default true; false prevents 100%-arc visual join
  , hoverBackgroundColor :: Maybe (ScriptableIndexable Color)  -- #43
  , hoverBorderColor :: Maybe (ScriptableIndexable Color)      -- #43
  , hoverBorderWidth :: Maybe (ScriptableIndexable Number)     -- #43
  , hoverBorderDash :: Maybe (ScriptableIndexable (Array Number)) -- #43
  , hoverBorderDashOffset :: Maybe (ScriptableIndexable Number) -- #43
  , hoverOffset :: Maybe (ScriptableIndexable Number)          -- #43
  , spacingMode :: Maybe (ScriptableIndexable String)           -- #43: "proportional" | "angular" | "parallel"
  }

-- | Default element styling overrides.
type ElementsConfig =
  { point :: Maybe PointElementConfig
  , line :: Maybe LineElementConfig
  , bar :: Maybe BarElementConfig
  , arc :: Maybe ArcElementConfig
  }

-- ============================================================================
-- Chart Options & Config
-- ============================================================================

-- | Top-level chart options.
type ChartOptions =
  { responsive :: Maybe Boolean
  , maintainAspectRatio :: Maybe Boolean
  , aspectRatio :: Maybe Number
  , resizeDelay :: Maybe Number
  , locale :: Maybe String
  , indexAxis :: Maybe Axis
  , devicePixelRatio :: Maybe Number
  -- Global defaults (#34: chart-level colors now scriptable, matching
  -- CoreChartOptions in Chart.js TS. Uses ScriptableContext, same as
  -- dataset-level scriptable fields.)
  , color :: Maybe (Scriptable Color)                  -- global text/label color
  , font :: Maybe Font                                 -- global font defaults
  , backgroundColor :: Maybe (ScriptableIndexable Color)    -- global background color
  , borderColor :: Maybe (ScriptableIndexable Color)        -- global border color
  , hoverBackgroundColor :: Maybe (ScriptableIndexable Color)
  , hoverBorderColor :: Maybe (ScriptableIndexable Color)
  -- Sub-configs
  , plugins :: Maybe PluginsConfig
  , scales :: Maybe (Object ScaleConfig)
  , animation :: Maybe AnimationSetting
  , animations :: Maybe AnimationsConfig     -- tier 2: per-property animation
  , transitions :: Maybe TransitionsConfig   -- tier 3: per-mode overrides
  , interaction :: Maybe InteractionConfig
  , hover :: Maybe InteractionConfig   -- hover-specific interaction overrides
  , layout :: Maybe LayoutConfig
  , elements :: Maybe ElementsConfig
  -- Events
  , events :: Maybe (Array String)     -- e.g. ['mousemove','mouseout','click','touchstart','touchmove']
  -- Pie/Doughnut top-level
  , cutout :: Maybe Cutout             -- pixels (number) or percentage ("50%")
  , rotation :: Maybe Number
  , circumference :: Maybe Number
  , startAngle :: Maybe Number         -- PolarArea chart-level starting angle in degrees (0 = top)
  -- Structural (chart-level dataset defaults & data behavior)
  , datasets :: Maybe DatasetsDefaults  -- per-chart-type dataset default fields
  , parsing :: Maybe ParsingConfig      -- chart-level parsing config
  , normalized :: Maybe Boolean         -- data-optimization flag
  , clip :: Maybe Clip                  -- chart-level clipping
  , radius :: Maybe Radius              -- pie/doughnut outer radius
  , offset :: Maybe (Indexable Number)  -- pie/doughnut arc offset (number or per-item)
  , spacing :: Maybe Number             -- pie/doughnut arc spacing
  , showLine :: Maybe Boolean           -- line chart default
  , spanGaps :: Maybe SpanGaps          -- line chart default
  }

-- | Complete chart configuration: type, data, and options.
type ChartConfig =
  { chartType :: ChartType
  , labels :: Array Label
  , xLabels :: Maybe (Array String)  -- alternative x-axis labels
  , yLabels :: Maybe (Array String)  -- alternative y-axis labels
  , datasets :: Array Dataset
  , options :: ChartOptions
  -- | Inline plugin objects passed to Chart.js's `new Chart(canvas, config)`
  -- | constructor at the top level (not nested in `options`). Each entry
  -- | is a raw JS plugin object — typically `{ id: "my-plugin",
  -- | beforeDraw(chart, args, options) {...}, ... }`. Because plugin
  -- | objects contain function fields, they cannot be JSON-serialized
  -- | and must go through the overlay merge: build via `unsafeToForeign`
  -- | and route the chart through `createChartWithCallbacks` (or
  -- | `createChartAuto`, which auto-detects). The library does not
  -- | model plugin lifecycle hooks at the type level — consumers
  -- | building inline plugins should reference Chart.js's plugin API
  -- | docs directly. For registered (global) plugins, use
  -- | `Chart.register` from `Chartjs.FFI` instead.
  , plugins :: Maybe (Array Foreign)
  }

-- ============================================================================
-- Defaults
-- ============================================================================

-- | All optional fields set to `Nothing`.
defaultFont :: Font
defaultFont =
  { family: Nothing
  , size: Nothing
  , style: Nothing
  , weight: Nothing
  , lineHeight: Nothing
  }

-- | Default dataset with empty label and data. All optional fields set to `Nothing`.
defaultDataset :: Dataset
defaultDataset =
  { label: ""
  , "data": []
  , chartType: Nothing
  , parsing: Nothing
  , backgroundColor: Nothing
  , borderColor: Nothing
  , borderWidth: Nothing
  , hidden: Nothing
  , order: Nothing
  , stack: Nothing
  , clip: Nothing
  , indexAxis: Nothing
  , hoverBackgroundColor: Nothing
  , hoverBorderColor: Nothing
  , hoverBorderWidth: Nothing
  , fill: Nothing
  , tension: Nothing
  , cubicInterpolationMode: Nothing
  , stepped: Nothing
  , spanGaps: Nothing
  , showLine: Nothing
  , borderCapStyle: Nothing
  , borderDash: Nothing
  , borderDashOffset: Nothing
  , borderJoinStyle: Nothing
  , hoverBorderCapStyle: Nothing
  , hoverBorderDash: Nothing
  , hoverBorderDashOffset: Nothing
  , hoverBorderJoinStyle: Nothing
  , pointStyle: Nothing
  , pointRadius: Nothing
  , pointBackgroundColor: Nothing
  , pointBorderColor: Nothing
  , pointBorderWidth: Nothing
  , pointHitRadius: Nothing
  , pointRotation: Nothing
  , pointHoverRadius: Nothing
  , pointHoverBackgroundColor: Nothing
  , pointHoverBorderColor: Nothing
  , pointHoverBorderWidth: Nothing
  , barPercentage: Nothing
  , categoryPercentage: Nothing
  , barThickness: Nothing
  , maxBarThickness: Nothing
  , minBarLength: Nothing
  , borderSkipped: Nothing
  , borderRadius: Nothing
  , inflateAmount: Nothing
  , grouped: Nothing
  , base: Nothing
  , skipNull: Nothing
  , hoverBorderRadius: Nothing
  , circumference: Nothing
  , rotation: Nothing
  , offset: Nothing
  , spacing: Nothing
  , hoverOffset: Nothing
  , weight: Nothing
  , borderAlign: Nothing
  , circular: Nothing
  , angle: Nothing
  , radius: Nothing
  , hitRadius: Nothing
  , hoverRadius: Nothing
  , animation: Nothing
  , animations: Nothing
  , transitions: Nothing
  , segment: Nothing
  , datalabels: Nothing
  , drawActiveElementsOnTop: Nothing
  , xAxisID: Nothing
  , yAxisID: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultParsingConfig :: ParsingConfig
defaultParsingConfig =
  { xAxisKey: Nothing
  , yAxisKey: Nothing
  , key: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultScaleTitleConfig :: ScaleTitleConfig
defaultScaleTitleConfig =
  { display: Nothing
  , align: Nothing
  , text: Nothing
  , color: Nothing
  , font: Nothing
  , padding: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultTicksConfig :: TicksConfig
defaultTicksConfig =
  { display: Nothing
  , color: Nothing
  , font: Nothing
  , padding: Nothing
  , align: Nothing
  , crossAlign: Nothing
  , autoSkip: Nothing
  , autoSkipPadding: Nothing
  , includeBounds: Nothing
  , labelOffset: Nothing
  , maxRotation: Nothing
  , minRotation: Nothing
  , mirror: Nothing
  , maxTicksLimit: Nothing
  , sampleSize: Nothing
  , count: Nothing
  , precision: Nothing
  , stepSize: Nothing
  , format: Nothing
  , source: Nothing
  , major: Nothing
  , showLabelBackdrop: Nothing
  , backdropColor: Nothing
  , backdropPadding: Nothing
  , textStrokeColor: Nothing
  , textStrokeWidth: Nothing
  , z: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultGridConfig :: GridConfig
defaultGridConfig =
  { display: Nothing
  , color: Nothing
  , lineWidth: Nothing
  , drawOnChartArea: Nothing
  , drawTicks: Nothing
  , tickLength: Nothing
  , tickColor: Nothing
  , tickWidth: Nothing
  , tickBorderDash: Nothing
  , tickBorderDashOffset: Nothing
  , offset: Nothing
  , circular: Nothing
  , z: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultScaleBorderConfig :: ScaleBorderConfig
defaultScaleBorderConfig =
  { display: Nothing
  , color: Nothing
  , width: Nothing
  , dash: Nothing
  , dashOffset: Nothing
  , z: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultTimeConfig :: TimeConfig
defaultTimeConfig =
  { unit: Nothing
  , tooltipFormat: Nothing
  , parser: Nothing
  , round: Nothing
  , isoWeekday: Nothing
  , minUnit: Nothing
  , displayFormats: Nothing
  , offsetAfterAutoskip: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultAngleLinesConfig :: AngleLinesConfig
defaultAngleLinesConfig =
  { display: Nothing
  , color: Nothing
  , lineWidth: Nothing
  , borderDash: Nothing
  , borderDashOffset: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultPointLabelsConfig :: PointLabelsConfig
defaultPointLabelsConfig =
  { display: Nothing
  , color: Nothing
  , font: Nothing
  , padding: Nothing
  , centerPointLabels: Nothing
  , backdropColor: Nothing
  , backdropPadding: Nothing
  , borderRadius: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultScaleConfig :: ScaleConfig
defaultScaleConfig =
  { "type": Nothing
  , display: Nothing
  , position: Nothing
  , title: Nothing
  , min: Nothing
  , max: Nothing
  , suggestedMin: Nothing
  , suggestedMax: Nothing
  , beginAtZero: Nothing
  , reverse: Nothing
  , stacked: Nothing
  , weight: Nothing
  , bounds: Nothing
  , offset: Nothing
  , ticks: Nothing
  , grid: Nothing
  , border: Nothing
  , time: Nothing
  , animate: Nothing
  , startAngle: Nothing
  , angleLines: Nothing
  , pointLabels: Nothing
  , grace: Nothing
  , clip: Nothing
  , stack: Nothing
  , stackWeight: Nothing
  , axis: Nothing
  , adapters: Nothing
  , alignToPixels: Nothing
  , backgroundColor: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultTitleConfig :: TitleConfig
defaultTitleConfig =
  { display: Nothing
  , text: Nothing
  , color: Nothing
  , font: Nothing
  , padding: Nothing
  , align: Nothing
  , position: Nothing
  , fullSize: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultLegendLabelsConfig :: LegendLabelsConfig
defaultLegendLabelsConfig =
  { boxWidth: Nothing
  , boxHeight: Nothing
  , color: Nothing
  , font: Nothing
  , padding: Nothing
  , pointStyle: Nothing
  , textAlign: Nothing
  , usePointStyle: Nothing
  , pointStyleWidth: Nothing
  , useBorderRadius: Nothing
  , borderRadius: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultLegendTitleConfig :: LegendTitleConfig
defaultLegendTitleConfig =
  { display: Nothing
  , text: Nothing
  , color: Nothing
  , font: Nothing
  , padding: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultLegendConfig :: LegendConfig
defaultLegendConfig =
  { display: Nothing
  , position: Nothing
  , align: Nothing
  , maxHeight: Nothing
  , maxWidth: Nothing
  , fullSize: Nothing
  , reverse: Nothing
  , rtl: Nothing
  , textDirection: Nothing
  , labels: Nothing
  , title: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultTooltipConfig :: TooltipConfig
defaultTooltipConfig =
  { enabled: Nothing
  , mode: Nothing
  , intersect: Nothing
  , position: Nothing
  , backgroundColor: Nothing
  , borderColor: Nothing
  , borderWidth: Nothing
  , padding: Nothing
  , cornerRadius: Nothing
  , caretSize: Nothing
  , caretPadding: Nothing
  , titleColor: Nothing
  , titleFont: Nothing
  , titleAlign: Nothing
  , titleSpacing: Nothing
  , titleMarginBottom: Nothing
  , bodyColor: Nothing
  , bodyFont: Nothing
  , bodyAlign: Nothing
  , bodySpacing: Nothing
  , footerColor: Nothing
  , footerFont: Nothing
  , footerAlign: Nothing
  , footerSpacing: Nothing
  , footerMarginTop: Nothing
  , displayColors: Nothing
  , multiKeyBackground: Nothing
  , boxWidth: Nothing
  , boxHeight: Nothing
  , boxPadding: Nothing
  , usePointStyle: Nothing
  , xAlign: Nothing
  , yAlign: Nothing
  , rtl: Nothing
  , textDirection: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultDecimationConfig :: DecimationConfig
defaultDecimationConfig =
  { enabled: Nothing
  , algorithm: Nothing
  , samples: Nothing
  , threshold: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultFillerConfig :: FillerConfig
defaultFillerConfig =
  { drawTime: Nothing
  , propagate: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultPluginsConfig :: PluginsConfig
defaultPluginsConfig =
  { title: Nothing
  , subtitle: Nothing
  , legend: Nothing
  , tooltip: Nothing
  , decimation: Nothing
  , filler: Nothing
  , colors: Nothing
  , datalabels: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultColorsPluginOptions :: ColorsPluginOptions
defaultColorsPluginOptions =
  { enabled: Nothing
  , forceOverride: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultAnimationConfig :: AnimationConfig
defaultAnimationConfig =
  { duration: Nothing
  , easing: Nothing
  , delay: Nothing
  , loop: Nothing
  , from: Nothing
  , to: Nothing
  , "type": Nothing
  , properties: Nothing
  , animateRotate: Nothing
  , animateScale: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultAnimationPropertyConfig :: AnimationPropertyConfig
defaultAnimationPropertyConfig =
  { duration: Nothing
  , easing: Nothing
  , delay: Nothing
  , loop: Nothing
  , "type": Nothing
  , from: Nothing
  , to: Nothing
  , properties: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultTransitionConfig :: TransitionConfig
defaultTransitionConfig =
  { animation: Nothing
  , animations: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultInteractionConfig :: InteractionConfig
defaultInteractionConfig =
  { mode: Nothing
  , intersect: Nothing
  , axis: Nothing
  , includeInvisible: Nothing
  }

-- | All optional fields set to `Nothing`. Default options for
-- | `getElementsAtEventForMode` — Chart.js will use its built-in defaults
-- | for any field left `Nothing`.
defaultInteractionOptions :: InteractionOptions
defaultInteractionOptions =
  { axis: Nothing
  , intersect: Nothing
  , includeInvisible: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultLayoutConfig :: LayoutConfig
defaultLayoutConfig =
  { autoPadding: Nothing
  , padding: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultPointElementConfig :: PointElementConfig
defaultPointElementConfig =
  { radius: Nothing
  , pointStyle: Nothing
  , rotation: Nothing
  , backgroundColor: Nothing
  , borderWidth: Nothing
  , borderColor: Nothing
  , hitRadius: Nothing
  , hoverRadius: Nothing
  , hoverBorderWidth: Nothing
  , hoverBackgroundColor: Nothing
  , hoverBorderColor: Nothing
  , drawActiveElementsOnTop: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultLineElementConfig :: LineElementConfig
defaultLineElementConfig =
  { tension: Nothing
  , backgroundColor: Nothing
  , borderWidth: Nothing
  , borderColor: Nothing
  , borderCapStyle: Nothing
  , borderDash: Nothing
  , borderDashOffset: Nothing
  , borderJoinStyle: Nothing
  , capBezierPoints: Nothing
  , cubicInterpolationMode: Nothing
  , fill: Nothing
  , stepped: Nothing
  , hoverBackgroundColor: Nothing
  , hoverBorderColor: Nothing
  , hoverBorderWidth: Nothing
  , hoverBorderCapStyle: Nothing
  , hoverBorderDash: Nothing
  , hoverBorderDashOffset: Nothing
  , hoverBorderJoinStyle: Nothing
  , spanGaps: Nothing
  , segment: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultBarElementConfig :: BarElementConfig
defaultBarElementConfig =
  { backgroundColor: Nothing
  , borderWidth: Nothing
  , borderColor: Nothing
  , borderSkipped: Nothing
  , borderRadius: Nothing
  , inflateAmount: Nothing
  , pointStyle: Nothing
  , base: Nothing
  , hoverBackgroundColor: Nothing
  , hoverBorderColor: Nothing
  , hoverBorderWidth: Nothing
  , hoverBorderRadius: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultArcElementConfig :: ArcElementConfig
defaultArcElementConfig =
  { backgroundColor: Nothing
  , borderColor: Nothing
  , borderWidth: Nothing
  , borderAlign: Nothing
  , borderDash: Nothing
  , borderDashOffset: Nothing
  , borderJoinStyle: Nothing
  , borderRadius: Nothing
  , circular: Nothing
  , angle: Nothing
  , spacing: Nothing
  , offset: Nothing
  , selfJoin: Nothing
  , hoverBackgroundColor: Nothing
  , hoverBorderColor: Nothing
  , hoverBorderWidth: Nothing
  , hoverBorderDash: Nothing
  , hoverBorderDashOffset: Nothing
  , hoverOffset: Nothing
  , spacingMode: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultElementsConfig :: ElementsConfig
defaultElementsConfig =
  { point: Nothing
  , line: Nothing
  , bar: Nothing
  , arc: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultOptions :: ChartOptions
defaultOptions =
  { responsive: Nothing
  , maintainAspectRatio: Nothing
  , aspectRatio: Nothing
  , resizeDelay: Nothing
  , locale: Nothing
  , indexAxis: Nothing
  , devicePixelRatio: Nothing
  , color: Nothing
  , font: Nothing
  , backgroundColor: Nothing
  , borderColor: Nothing
  , hoverBackgroundColor: Nothing
  , hoverBorderColor: Nothing
  , plugins: Nothing
  , scales: Nothing
  , animation: Nothing
  , animations: Nothing
  , transitions: Nothing
  , interaction: Nothing
  , hover: Nothing
  , layout: Nothing
  , elements: Nothing
  , events: Nothing
  , cutout: Nothing
  , rotation: Nothing
  , circumference: Nothing
  , startAngle: Nothing
  , datasets: Nothing
  , parsing: Nothing
  , normalized: Nothing
  , clip: Nothing
  , radius: Nothing
  , offset: Nothing
  , spacing: Nothing
  , showLine: Nothing
  , spanGaps: Nothing
  }

-- | Default `DatasetDefaults` with all optional fields set to `Nothing`. Use
-- | as a starting point for per-chart-type defaults in `DatasetsDefaults`.
defaultDatasetDefaults :: DatasetDefaults
defaultDatasetDefaults =
  { chartType: Nothing
  , parsing: Nothing
  , backgroundColor: Nothing
  , borderColor: Nothing
  , borderWidth: Nothing
  , hidden: Nothing
  , order: Nothing
  , stack: Nothing
  , clip: Nothing
  , indexAxis: Nothing
  , hoverBackgroundColor: Nothing
  , hoverBorderColor: Nothing
  , hoverBorderWidth: Nothing
  , fill: Nothing
  , tension: Nothing
  , cubicInterpolationMode: Nothing
  , stepped: Nothing
  , spanGaps: Nothing
  , showLine: Nothing
  , borderCapStyle: Nothing
  , borderDash: Nothing
  , borderDashOffset: Nothing
  , borderJoinStyle: Nothing
  , hoverBorderCapStyle: Nothing
  , hoverBorderDash: Nothing
  , hoverBorderDashOffset: Nothing
  , hoverBorderJoinStyle: Nothing
  , pointStyle: Nothing
  , pointRadius: Nothing
  , pointBackgroundColor: Nothing
  , pointBorderColor: Nothing
  , pointBorderWidth: Nothing
  , pointHitRadius: Nothing
  , pointRotation: Nothing
  , pointHoverRadius: Nothing
  , pointHoverBackgroundColor: Nothing
  , pointHoverBorderColor: Nothing
  , pointHoverBorderWidth: Nothing
  , barPercentage: Nothing
  , categoryPercentage: Nothing
  , barThickness: Nothing
  , maxBarThickness: Nothing
  , minBarLength: Nothing
  , borderSkipped: Nothing
  , borderRadius: Nothing
  , inflateAmount: Nothing
  , grouped: Nothing
  , base: Nothing
  , skipNull: Nothing
  , hoverBorderRadius: Nothing
  , circumference: Nothing
  , rotation: Nothing
  , offset: Nothing
  , spacing: Nothing
  , hoverOffset: Nothing
  , weight: Nothing
  , borderAlign: Nothing
  , circular: Nothing
  , angle: Nothing
  , radius: Nothing
  , hitRadius: Nothing
  , hoverRadius: Nothing
  , animation: Nothing
  , animations: Nothing
  , transitions: Nothing
  , segment: Nothing
  , datalabels: Nothing
  , drawActiveElementsOnTop: Nothing
  , xAxisID: Nothing
  , yAxisID: Nothing
  }

-- | Default `DatasetsDefaults` with every per-type entry set to `Nothing`.
defaultDatasetsDefaults :: DatasetsDefaults
defaultDatasetsDefaults =
  { line: Nothing
  , bar: Nothing
  , bubble: Nothing
  , doughnut: Nothing
  , pie: Nothing
  , polarArea: Nothing
  , radar: Nothing
  , scatter: Nothing
  }

-- | Default chart config with `Bar` type, empty labels, and empty datasets.
defaultConfig :: ChartConfig
defaultConfig =
  { chartType: Bar
  , labels: []
  , xLabels: Nothing
  , yLabels: Nothing
  , datasets: []
  , options: defaultOptions
  , plugins: Nothing
  }

-- ============================================================================
-- Smart Constructors
-- ============================================================================

-- | Wrap a single value as an indexable option.
single :: forall a. a -> Maybe (Indexable a)
single = Just <<< Single

-- | Wrap per-item values as an indexable option.
perItem :: forall a. Array a -> Maybe (Indexable a)
perItem = Just <<< PerItem

-- | Wrap a static value as a `Scriptable` field value (`Just (SVal a)`).
-- | Mirrors the `single` / `perItem` convention — returns `Maybe` so the
-- | result can be dropped directly into a `Maybe (Scriptable a)` record
-- | field without a manual `Just`. For pattern matching use the raw
-- | `SVal` constructor instead.
scriptableValue :: forall a. a -> Maybe (Scriptable a)
scriptableValue = Just <<< SVal

-- | Wrap a `ScriptableContext -> a` function as a `Scriptable` field value
-- | (`Just (SFn f)`). Returns `Maybe` for record-literal ergonomics.
scriptableFn :: forall a. (ScriptableContext -> a) -> Maybe (Scriptable a)
scriptableFn = Just <<< SFn

-- | `ScriptableIndexable` field value wrapping a single static value
-- | (`Just (SIVal a)`). Returns `Maybe` for record-literal ergonomics.
siValue :: forall a. a -> Maybe (ScriptableIndexable a)
siValue = Just <<< SIVal

-- | `ScriptableIndexable` field value wrapping a per-item array
-- | (`Just (SIArray xs)`). Returns `Maybe` for record-literal ergonomics.
siArray :: forall a. Array a -> Maybe (ScriptableIndexable a)
siArray = Just <<< SIArray

-- | `ScriptableIndexable` field value wrapping a `ScriptableContext -> a`
-- | function (`Just (SIFn f)`). Returns `Maybe` for record-literal ergonomics.
siFn :: forall a. (ScriptableContext -> a) -> Maybe (ScriptableIndexable a)
siFn = Just <<< SIFn

-- | Convert plain numbers to DataPoint values.
fromNumbers :: Array Number -> Array DataPoint
fromNumbers = map Value

-- | Convert (x, y) tuples to XY data points.
fromXY :: Array (Tuple Number Number) -> Array DataPoint
fromXY = map (\(Tuple x y) -> XY x y)

-- | Convert {x, y, r} records to bubble data points.
fromBubble :: Array { x :: Number, y :: Number, r :: Number } -> Array DataPoint
fromBubble = map (\p -> BubbleXYR p.x p.y p.r)

-- | Convert (label, value) tuples to XYString data points (for time/category x-axis).
fromXYString :: Array (Tuple String Number) -> Array DataPoint
fromXYString = map (\(Tuple x y) -> XYString x y)

-- | Convert (min, max) tuples to floating bar data points (range bars).
fromFloatingBar :: Array (Tuple Number Number) -> Array DataPoint
fromFloatingBar = map (\(Tuple lo hi) -> FloatingBar lo hi)

-- | Create uniform padding.
uniformPadding :: Number -> Maybe Padding
uniformPadding = Just <<< UniformPadding
