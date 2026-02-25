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
  -- Color
  , Color(..)
  , CanvasGradient
  , CanvasPattern
  , css
  -- Font
  , Font
  -- Dataset
  , Dataset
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
  , PluginsConfig
  -- Animation
  , AnimationConfig
  -- Interaction
  , InteractionConfig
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
  , defaultPluginsConfig
  , defaultAnimationConfig
  , defaultInteractionConfig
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
  , fromBubble
  , uniformPadding
  ) where

import Prelude

import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..))
import Data.Show.Generic (genericShow)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)

-- ============================================================================
-- Chart Type
-- ============================================================================

-- | Supported Chart.js chart types.
data ChartType = Line | Bar | Pie | Doughnut | Radar | Scatter | Bubble | PolarArea

derive instance Eq ChartType
derive instance Generic ChartType _
instance Show ChartType where show = genericShow

-- | Convert to the Chart.js string representation.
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

-- | Point marker styles. `PSFalse` disables the marker.
data PointStyle
  = PSCircle | PSCross | PSCrossRot | PSDash | PSLine
  | PSRect | PSRectRounded | PSRectRot | PSStar | PSTriangle
  | PSFalse

derive instance Eq PointStyle
derive instance Generic PointStyle _
instance Show PointStyle where show = genericShow

-- | Convert to the Chart.js string representation.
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

-- | Data point formats supported by Chart.js.
data DataPoint
  = Value Number
  | Null
  | XY Number Number
  | BubbleXYR Number Number Number

derive instance Eq DataPoint
derive instance Generic DataPoint _
instance Show DataPoint where show = genericShow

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

-- | Scale display: true, false, or "auto".
data ScaleDisplay = DisplayShown | DisplayHidden | DisplayAuto

derive instance Eq ScaleDisplay
derive instance Generic ScaleDisplay _
instance Show ScaleDisplay where show = genericShow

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

-- ============================================================================
-- Font
-- ============================================================================

-- | Font configuration for Chart.js text elements.
type Font =
  { family :: Maybe String
  , size :: Maybe Number
  , style :: Maybe String    -- "normal", "italic", "oblique"
  , weight :: Maybe String   -- "normal", "bold", or numeric as string
  , lineHeight :: Maybe Number
  }

-- ============================================================================
-- Parsing
-- ============================================================================

-- | Custom parsing keys for mapping data object properties to axes.
type ParsingConfig =
  { xAxisKey :: Maybe String
  , yAxisKey :: Maybe String
  }

-- ============================================================================
-- Dataset (comprehensive, all chart types unified)
-- ============================================================================

-- | Unified dataset configuration covering all Chart.js chart types.
type Dataset =
  { -- Core
    label :: String
  , "data" :: Array DataPoint
  , parsing :: Maybe ParsingConfig
  -- Common styling
  , backgroundColor :: Maybe (Indexable Color)
  , borderColor :: Maybe (Indexable Color)
  , borderWidth :: Maybe (Indexable Number)
  , hidden :: Maybe Boolean
  , order :: Maybe Int
  , stack :: Maybe String
  , clip :: Maybe Number
  , indexAxis :: Maybe Axis
  -- Hover (common)
  , hoverBackgroundColor :: Maybe (Indexable Color)
  , hoverBorderColor :: Maybe (Indexable Color)
  , hoverBorderWidth :: Maybe (Indexable Number)
  -- Line / Radar
  , fill :: Maybe Fill
  , tension :: Maybe Number
  , cubicInterpolationMode :: Maybe CubicInterpolationMode
  , stepped :: Maybe Stepped
  , spanGaps :: Maybe Boolean
  , showLine :: Maybe Boolean
  , borderCapStyle :: Maybe CapStyle
  , borderDash :: Maybe (Array Number)
  , borderDashOffset :: Maybe Number
  , borderJoinStyle :: Maybe (Indexable JoinStyle)
  -- Line hover
  , hoverBorderCapStyle :: Maybe CapStyle
  , hoverBorderDash :: Maybe (Array Number)
  , hoverBorderDashOffset :: Maybe Number
  , hoverBorderJoinStyle :: Maybe (Indexable JoinStyle)
  -- Point properties (line, radar, scatter)
  , pointStyle :: Maybe (Indexable PointStyle)
  , pointRadius :: Maybe (Indexable Number)
  , pointBackgroundColor :: Maybe (Indexable Color)
  , pointBorderColor :: Maybe (Indexable Color)
  , pointBorderWidth :: Maybe (Indexable Number)
  , pointHitRadius :: Maybe (Indexable Number)
  , pointRotation :: Maybe (Indexable Number)
  -- Point hover
  , pointHoverRadius :: Maybe (Indexable Number)
  , pointHoverBackgroundColor :: Maybe (Indexable Color)
  , pointHoverBorderColor :: Maybe (Indexable Color)
  , pointHoverBorderWidth :: Maybe (Indexable Number)
  -- Bar
  , barPercentage :: Maybe Number
  , categoryPercentage :: Maybe Number
  , barThickness :: Maybe Number
  , maxBarThickness :: Maybe Number
  , minBarLength :: Maybe Number
  , borderSkipped :: Maybe (Indexable BorderSkipped)
  , borderRadius :: Maybe (Indexable Number)
  , inflateAmount :: Maybe (Indexable Number)
  , grouped :: Maybe Boolean
  , base :: Maybe (Indexable Number)
  , skipNull :: Maybe Boolean
  -- Bar hover
  , hoverBorderRadius :: Maybe (Indexable Number)
  -- Pie / Doughnut
  , circumference :: Maybe Number
  , rotation :: Maybe (Indexable Number)
  , offset :: Maybe (Indexable Number)
  , spacing :: Maybe Number
  , hoverOffset :: Maybe (Indexable Number)
  , weight :: Maybe Number
  -- Arc styling (Pie, Doughnut, PolarArea)
  , borderAlign :: Maybe (Indexable BorderAlign)
  -- PolarArea
  , circular :: Maybe (Indexable Boolean)
  -- Bubble
  , radius :: Maybe (Indexable Number)
  , hitRadius :: Maybe (Indexable Number)
  , hoverRadius :: Maybe (Indexable Number)
  -- Misc
  , drawActiveElementsOnTop :: Maybe (Indexable Boolean)
  , xAxisID :: Maybe String
  , yAxisID :: Maybe String
  }

-- ============================================================================
-- Scale Configuration
-- ============================================================================

-- | Scale axis title configuration.
type ScaleTitleConfig =
  { display :: Maybe Boolean
  , align :: Maybe TextAlign
  , text :: Maybe String
  , color :: Maybe String
  , font :: Maybe Font
  , padding :: Maybe Padding
  }

-- | Scale tick mark configuration.
type TicksConfig =
  { display :: Maybe Boolean
  , color :: Maybe String
  , font :: Maybe Font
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
  -- Linear / Logarithmic
  , count :: Maybe Int
  , precision :: Maybe Number
  , stepSize :: Maybe Number
  -- Radial
  , showLabelBackdrop :: Maybe Boolean
  , backdropColor :: Maybe String
  , backdropPadding :: Maybe Padding
  -- Appearance
  , textStrokeColor :: Maybe String
  , textStrokeWidth :: Maybe Number
  , z :: Maybe Number
  }

-- | Scale grid line configuration.
type GridConfig =
  { display :: Maybe Boolean
  , color :: Maybe String
  , lineWidth :: Maybe Number
  , drawOnChartArea :: Maybe Boolean
  , drawTicks :: Maybe Boolean
  , tickLength :: Maybe Number
  , offset :: Maybe Boolean
  , circular :: Maybe Boolean
  , z :: Maybe Number
  }

-- | Scale border line configuration.
type ScaleBorderConfig =
  { display :: Maybe Boolean
  , color :: Maybe String
  , width :: Maybe Number
  , dash :: Maybe (Array Number)
  , dashOffset :: Maybe Number
  , z :: Maybe Number
  }

-- | Time scale configuration.
type TimeConfig =
  { unit :: Maybe TimeUnit
  , tooltipFormat :: Maybe String
  , parser :: Maybe String
  , round :: Maybe TimeUnit
  , isoWeekday :: Maybe Boolean
  , minUnit :: Maybe TimeUnit
  }

-- | Radial scale angle line configuration.
type AngleLinesConfig =
  { display :: Maybe Boolean
  , color :: Maybe String
  , lineWidth :: Maybe Number
  , borderDash :: Maybe (Array Number)
  , borderDashOffset :: Maybe Number
  }

-- | Radial scale point label configuration.
type PointLabelsConfig =
  { display :: Maybe Boolean
  , color :: Maybe String
  , font :: Maybe Font
  , padding :: Maybe Number
  , centerPointLabels :: Maybe Boolean
  }

-- | Full scale axis configuration.
type ScaleConfig =
  { "type" :: Maybe ScaleType
  , display :: Maybe ScaleDisplay
  , position :: Maybe Position
  , title :: Maybe ScaleTitleConfig
  , min :: Maybe Number
  , max :: Maybe Number
  , suggestedMin :: Maybe Number
  , suggestedMax :: Maybe Number
  , beginAtZero :: Maybe Boolean
  , reverse :: Maybe Boolean
  , stacked :: Maybe Boolean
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
  -- Misc
  , alignToPixels :: Maybe Boolean
  , backgroundColor :: Maybe String
  }

-- ============================================================================
-- Plugin Configuration
-- ============================================================================

-- | Chart title (or subtitle) plugin configuration.
type TitleConfig =
  { display :: Maybe Boolean
  , text :: Maybe String
  , color :: Maybe String
  , font :: Maybe Font
  , padding :: Maybe Padding
  , align :: Maybe TextAlign
  , position :: Maybe Position
  , fullSize :: Maybe Boolean
  }

-- | Legend label appearance configuration.
type LegendLabelsConfig =
  { boxWidth :: Maybe Number
  , boxHeight :: Maybe Number
  , color :: Maybe String
  , font :: Maybe Font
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
  , color :: Maybe String
  , font :: Maybe Font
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

-- | Tooltip plugin configuration.
type TooltipConfig =
  { enabled :: Maybe Boolean
  , mode :: Maybe InteractionMode
  , intersect :: Maybe Boolean
  , position :: Maybe String         -- "average" | "nearest"
  , backgroundColor :: Maybe String
  , borderColor :: Maybe String
  , borderWidth :: Maybe Number
  , padding :: Maybe Padding
  , cornerRadius :: Maybe Number
  , caretSize :: Maybe Number
  , caretPadding :: Maybe Number
  -- Title
  , titleColor :: Maybe String
  , titleFont :: Maybe Font
  , titleAlign :: Maybe TextAlign
  , titleSpacing :: Maybe Number
  , titleMarginBottom :: Maybe Number
  -- Body
  , bodyColor :: Maybe String
  , bodyFont :: Maybe Font
  , bodyAlign :: Maybe TextAlign
  , bodySpacing :: Maybe Number
  -- Footer
  , footerColor :: Maybe String
  , footerFont :: Maybe Font
  , footerAlign :: Maybe TextAlign
  , footerSpacing :: Maybe Number
  , footerMarginTop :: Maybe Number
  -- Display
  , displayColors :: Maybe Boolean
  , multiKeyBackground :: Maybe String
  , boxWidth :: Maybe Number
  , boxHeight :: Maybe Number
  , boxPadding :: Maybe Number
  , usePointStyle :: Maybe Boolean
  -- Alignment
  , xAlign :: Maybe String           -- "left" | "center" | "right"
  , yAlign :: Maybe String           -- "top" | "center" | "bottom"
  , rtl :: Maybe Boolean
  , textDirection :: Maybe String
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

-- | Top-level plugin configuration.
type PluginsConfig =
  { title :: Maybe TitleConfig
  , subtitle :: Maybe TitleConfig
  , legend :: Maybe LegendConfig
  , tooltip :: Maybe TooltipConfig
  , decimation :: Maybe DecimationConfig
  , filler :: Maybe FillerConfig
  }

-- ============================================================================
-- Animation
-- ============================================================================

-- | Animation timing and easing configuration.
type AnimationConfig =
  { duration :: Maybe Number
  , easing :: Maybe Easing
  , delay :: Maybe Number
  , loop :: Maybe Boolean
  }

-- AnimationSetting instances (defined after AnimationConfig)
derive instance Eq AnimationSetting
derive instance Generic AnimationSetting _
instance Show AnimationSetting where show = genericShow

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

-- ============================================================================
-- Layout
-- ============================================================================

-- | Chart layout and padding configuration.
type LayoutConfig =
  { autoPadding :: Maybe Boolean
  , padding :: Maybe Padding
  }

-- ============================================================================
-- Element Defaults
-- ============================================================================

-- | Default styling for point elements.
type PointElementConfig =
  { radius :: Maybe Number
  , pointStyle :: Maybe PointStyle
  , rotation :: Maybe Number
  , backgroundColor :: Maybe String
  , borderWidth :: Maybe Number
  , borderColor :: Maybe String
  , hitRadius :: Maybe Number
  , hoverRadius :: Maybe Number
  , hoverBorderWidth :: Maybe Number
  }

-- | Default styling for line elements.
type LineElementConfig =
  { tension :: Maybe Number
  , backgroundColor :: Maybe String
  , borderWidth :: Maybe Number
  , borderColor :: Maybe String
  , borderCapStyle :: Maybe CapStyle
  , borderDash :: Maybe (Array Number)
  , borderDashOffset :: Maybe Number
  , borderJoinStyle :: Maybe JoinStyle
  , capBezierPoints :: Maybe Boolean
  , cubicInterpolationMode :: Maybe CubicInterpolationMode
  , fill :: Maybe Fill
  , stepped :: Maybe Stepped
  }

-- | Default styling for bar elements.
type BarElementConfig =
  { backgroundColor :: Maybe String
  , borderWidth :: Maybe Number
  , borderColor :: Maybe String
  , borderSkipped :: Maybe BorderSkipped
  , borderRadius :: Maybe Number
  , inflateAmount :: Maybe Number
  , pointStyle :: Maybe PointStyle
  }

-- | Default styling for arc elements (pie, doughnut, polar area).
type ArcElementConfig =
  { backgroundColor :: Maybe String
  , borderColor :: Maybe String
  , borderWidth :: Maybe Number
  , borderAlign :: Maybe BorderAlign
  , borderDash :: Maybe (Array Number)
  , borderDashOffset :: Maybe Number
  , borderJoinStyle :: Maybe JoinStyle
  , borderRadius :: Maybe Number
  , circular :: Maybe Boolean
  , angle :: Maybe Number
  , spacing :: Maybe Number
  , offset :: Maybe Number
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
  -- Sub-configs
  , plugins :: Maybe PluginsConfig
  , scales :: Maybe (Object ScaleConfig)
  , animation :: Maybe AnimationSetting
  , interaction :: Maybe InteractionConfig
  , layout :: Maybe LayoutConfig
  , elements :: Maybe ElementsConfig
  -- Pie/Doughnut top-level
  , cutout :: Maybe String           -- e.g. "50%" or pixel number as string
  , rotation :: Maybe Number
  , circumference :: Maybe Number
  }

-- | Complete chart configuration: type, data, and options.
type ChartConfig =
  { chartType :: ChartType
  , labels :: Array String
  , datasets :: Array Dataset
  , options :: ChartOptions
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
  , radius: Nothing
  , hitRadius: Nothing
  , hoverRadius: Nothing
  , drawActiveElementsOnTop: Nothing
  , xAxisID: Nothing
  , yAxisID: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultParsingConfig :: ParsingConfig
defaultParsingConfig =
  { xAxisKey: Nothing
  , yAxisKey: Nothing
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
  }

-- | All optional fields set to `Nothing`.
defaultAnimationConfig :: AnimationConfig
defaultAnimationConfig =
  { duration: Nothing
  , easing: Nothing
  , delay: Nothing
  , loop: Nothing
  }

-- | All optional fields set to `Nothing`.
defaultInteractionConfig :: InteractionConfig
defaultInteractionConfig =
  { mode: Nothing
  , intersect: Nothing
  , axis: Nothing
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
  , plugins: Nothing
  , scales: Nothing
  , animation: Nothing
  , interaction: Nothing
  , layout: Nothing
  , elements: Nothing
  , cutout: Nothing
  , rotation: Nothing
  , circumference: Nothing
  }

-- | Default chart config with `Bar` type, empty labels, and empty datasets.
defaultConfig :: ChartConfig
defaultConfig =
  { chartType: Bar
  , labels: []
  , datasets: []
  , options: defaultOptions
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

-- | Convert plain numbers to DataPoint values.
fromNumbers :: Array Number -> Array DataPoint
fromNumbers = map Value

-- | Convert (x, y) tuples to XY data points.
fromXY :: Array (Tuple Number Number) -> Array DataPoint
fromXY = map (\(Tuple x y) -> XY x y)

-- | Convert {x, y, r} records to bubble data points.
fromBubble :: Array { x :: Number, y :: Number, r :: Number } -> Array DataPoint
fromBubble = map (\p -> BubbleXYR p.x p.y p.r)

-- | Create uniform padding.
uniformPadding :: Number -> Maybe Padding
uniformPadding = Just <<< UniformPadding
