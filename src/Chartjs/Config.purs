-- | Converts PureScript chart configuration records to the JSON format Chart.js expects.
module Chartjs.Config
  ( toChartJsConfig
  ) where

import Prelude

import Chartjs.Types
import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Array (catMaybes)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object

-- ============================================================================
-- Main Entry Point
-- ============================================================================

-- | Convert a ChartConfig to the JSON structure Chart.js expects.
toChartJsConfig :: ChartConfig -> Json
toChartJsConfig cfg =
  jsonObject
    [ Tuple "type" (Json.fromString (chartTypeToString cfg.chartType))
    , Tuple "data" (jsonObject $ catMaybes
        [ Just (Tuple "labels" (Json.fromArray (map Json.fromString cfg.labels)))
        , Just (Tuple "datasets" (Json.fromArray (map datasetToJson cfg.datasets)))
        ])
    , Tuple "options" (optionsToJson cfg.options)
    ]

-- ============================================================================
-- Dataset
-- ============================================================================

datasetToJson :: Dataset -> Json
datasetToJson ds =
  jsonObject $ catMaybes
    [ -- Core
      Just (Tuple "label" (Json.fromString ds.label))
    , Just (Tuple "data" (Json.fromArray (map dataPointToJson ds."data")))
    , opt "parsing" parsingToJson ds.parsing
    -- Common styling
    , optI "backgroundColor" colorToJson ds.backgroundColor
    , optI "borderColor" colorToJson ds.borderColor
    , optI "borderWidth" Json.fromNumber ds.borderWidth
    , optB "hidden" ds.hidden
    , opt "order" (Json.fromNumber <<< toNumber) ds.order
    , optS "stack" ds.stack
    , optN "clip" ds.clip
    , opt "indexAxis" (Json.fromString <<< axisToString) ds.indexAxis
    -- Hover common
    , optI "hoverBackgroundColor" colorToJson ds.hoverBackgroundColor
    , optI "hoverBorderColor" colorToJson ds.hoverBorderColor
    , optI "hoverBorderWidth" Json.fromNumber ds.hoverBorderWidth
    -- Line / Radar
    , opt "fill" fillToJson ds.fill
    , optN "tension" ds.tension
    , opt "cubicInterpolationMode" (Json.fromString <<< cubicInterpolationModeToString) ds.cubicInterpolationMode
    , opt "stepped" steppedToJson ds.stepped
    , optB "spanGaps" ds.spanGaps
    , optB "showLine" ds.showLine
    , opt "borderCapStyle" (Json.fromString <<< capStyleToString) ds.borderCapStyle
    , opt "borderDash" numArrayToJson ds.borderDash
    , optN "borderDashOffset" ds.borderDashOffset
    , optI "borderJoinStyle" (Json.fromString <<< joinStyleToString) ds.borderJoinStyle
    -- Line hover
    , opt "hoverBorderCapStyle" (Json.fromString <<< capStyleToString) ds.hoverBorderCapStyle
    , opt "hoverBorderDash" numArrayToJson ds.hoverBorderDash
    , optN "hoverBorderDashOffset" ds.hoverBorderDashOffset
    , optI "hoverBorderJoinStyle" (Json.fromString <<< joinStyleToString) ds.hoverBorderJoinStyle
    -- Point
    , optI "pointStyle" pointStyleToJson ds.pointStyle
    , optI "pointRadius" Json.fromNumber ds.pointRadius
    , optI "pointBackgroundColor" colorToJson ds.pointBackgroundColor
    , optI "pointBorderColor" colorToJson ds.pointBorderColor
    , optI "pointBorderWidth" Json.fromNumber ds.pointBorderWidth
    , optI "pointHitRadius" Json.fromNumber ds.pointHitRadius
    , optI "pointRotation" Json.fromNumber ds.pointRotation
    -- Point hover
    , optI "pointHoverRadius" Json.fromNumber ds.pointHoverRadius
    , optI "pointHoverBackgroundColor" colorToJson ds.pointHoverBackgroundColor
    , optI "pointHoverBorderColor" colorToJson ds.pointHoverBorderColor
    , optI "pointHoverBorderWidth" Json.fromNumber ds.pointHoverBorderWidth
    -- Bar
    , optN "barPercentage" ds.barPercentage
    , optN "categoryPercentage" ds.categoryPercentage
    , optN "barThickness" ds.barThickness
    , optN "maxBarThickness" ds.maxBarThickness
    , optN "minBarLength" ds.minBarLength
    , optI "borderSkipped" borderSkippedToJson ds.borderSkipped
    , optI "borderRadius" Json.fromNumber ds.borderRadius
    , optI "inflateAmount" Json.fromNumber ds.inflateAmount
    , optB "grouped" ds.grouped
    , optI "base" Json.fromNumber ds.base
    , optB "skipNull" ds.skipNull
    -- Bar hover
    , optI "hoverBorderRadius" Json.fromNumber ds.hoverBorderRadius
    -- Pie / Doughnut
    , optN "circumference" ds.circumference
    , optI "rotation" Json.fromNumber ds.rotation
    , optI "offset" Json.fromNumber ds.offset
    , optN "spacing" ds.spacing
    , optI "hoverOffset" Json.fromNumber ds.hoverOffset
    , optN "weight" ds.weight
    -- Arc
    , optI "borderAlign" (Json.fromString <<< borderAlignToString) ds.borderAlign
    -- PolarArea
    , optI "circular" Json.fromBoolean ds.circular
    -- Bubble
    , optI "radius" Json.fromNumber ds.radius
    , optI "hitRadius" Json.fromNumber ds.hitRadius
    , optI "hoverRadius" Json.fromNumber ds.hoverRadius
    -- Misc
    , optI "drawActiveElementsOnTop" Json.fromBoolean ds.drawActiveElementsOnTop
    , optS "xAxisID" ds.xAxisID
    , optS "yAxisID" ds.yAxisID
    ]

-- ============================================================================
-- Options
-- ============================================================================

optionsToJson :: ChartOptions -> Json
optionsToJson o =
  jsonObject $ catMaybes
    [ optB "responsive" o.responsive
    , optB "maintainAspectRatio" o.maintainAspectRatio
    , optN "aspectRatio" o.aspectRatio
    , optN "resizeDelay" o.resizeDelay
    , optS "locale" o.locale
    , opt "indexAxis" (Json.fromString <<< axisToString) o.indexAxis
    , optN "devicePixelRatio" o.devicePixelRatio
    , opt "plugins" pluginsToJson o.plugins
    , opt "scales" scalesToJson o.scales
    , opt "animation" animationSettingToJson o.animation
    , opt "interaction" interactionToJson o.interaction
    , opt "layout" layoutToJson o.layout
    , opt "elements" elementsToJson o.elements
    -- Pie/Doughnut
    , optS "cutout" o.cutout
    , optN "rotation" o.rotation
    , optN "circumference" o.circumference
    ]

-- ============================================================================
-- Plugins
-- ============================================================================

pluginsToJson :: PluginsConfig -> Json
pluginsToJson p =
  jsonObject $ catMaybes
    [ opt "title" titleToJson p.title
    , opt "subtitle" titleToJson p.subtitle
    , opt "legend" legendToJson p.legend
    , opt "tooltip" tooltipToJson p.tooltip
    , opt "decimation" decimationToJson p.decimation
    , opt "filler" fillerToJson p.filler
    ]

titleToJson :: TitleConfig -> Json
titleToJson t =
  jsonObject $ catMaybes
    [ optB "display" t.display
    , optS "text" t.text
    , optS "color" t.color
    , opt "font" fontToJson t.font
    , opt "padding" paddingToJson t.padding
    , opt "align" (Json.fromString <<< textAlignToString) t.align
    , opt "position" (Json.fromString <<< positionToString) t.position
    , optB "fullSize" t.fullSize
    ]

legendToJson :: LegendConfig -> Json
legendToJson l =
  jsonObject $ catMaybes
    [ optB "display" l.display
    , opt "position" (Json.fromString <<< positionToString) l.position
    , opt "align" (Json.fromString <<< textAlignToString) l.align
    , optN "maxHeight" l.maxHeight
    , optN "maxWidth" l.maxWidth
    , optB "fullSize" l.fullSize
    , optB "reverse" l.reverse
    , optB "rtl" l.rtl
    , optS "textDirection" l.textDirection
    , opt "labels" legendLabelsToJson l.labels
    , opt "title" legendTitleToJson l.title
    ]

legendLabelsToJson :: LegendLabelsConfig -> Json
legendLabelsToJson ll =
  jsonObject $ catMaybes
    [ optN "boxWidth" ll.boxWidth
    , optN "boxHeight" ll.boxHeight
    , optS "color" ll.color
    , opt "font" fontToJson ll.font
    , optN "padding" ll.padding
    , opt "pointStyle" pointStyleToJson ll.pointStyle
    , opt "textAlign" (Json.fromString <<< textAlignToString) ll.textAlign
    , optB "usePointStyle" ll.usePointStyle
    , optN "pointStyleWidth" ll.pointStyleWidth
    , optB "useBorderRadius" ll.useBorderRadius
    , optN "borderRadius" ll.borderRadius
    ]

legendTitleToJson :: LegendTitleConfig -> Json
legendTitleToJson lt =
  jsonObject $ catMaybes
    [ optB "display" lt.display
    , optS "text" lt.text
    , optS "color" lt.color
    , opt "font" fontToJson lt.font
    , opt "padding" paddingToJson lt.padding
    ]

tooltipToJson :: TooltipConfig -> Json
tooltipToJson t =
  jsonObject $ catMaybes
    [ optB "enabled" t.enabled
    , opt "mode" (Json.fromString <<< interactionModeToString) t.mode
    , optB "intersect" t.intersect
    , optS "position" t.position
    , optS "backgroundColor" t.backgroundColor
    , optS "borderColor" t.borderColor
    , optN "borderWidth" t.borderWidth
    , opt "padding" paddingToJson t.padding
    , optN "cornerRadius" t.cornerRadius
    , optN "caretSize" t.caretSize
    , optN "caretPadding" t.caretPadding
    , optS "titleColor" t.titleColor
    , opt "titleFont" fontToJson t.titleFont
    , opt "titleAlign" (Json.fromString <<< textAlignToString) t.titleAlign
    , optN "titleSpacing" t.titleSpacing
    , optN "titleMarginBottom" t.titleMarginBottom
    , optS "bodyColor" t.bodyColor
    , opt "bodyFont" fontToJson t.bodyFont
    , opt "bodyAlign" (Json.fromString <<< textAlignToString) t.bodyAlign
    , optN "bodySpacing" t.bodySpacing
    , optS "footerColor" t.footerColor
    , opt "footerFont" fontToJson t.footerFont
    , opt "footerAlign" (Json.fromString <<< textAlignToString) t.footerAlign
    , optN "footerSpacing" t.footerSpacing
    , optN "footerMarginTop" t.footerMarginTop
    , optB "displayColors" t.displayColors
    , optS "multiKeyBackground" t.multiKeyBackground
    , optN "boxWidth" t.boxWidth
    , optN "boxHeight" t.boxHeight
    , optN "boxPadding" t.boxPadding
    , optB "usePointStyle" t.usePointStyle
    , optS "xAlign" t.xAlign
    , optS "yAlign" t.yAlign
    , optB "rtl" t.rtl
    , optS "textDirection" t.textDirection
    ]

decimationToJson :: DecimationConfig -> Json
decimationToJson d =
  jsonObject $ catMaybes
    [ optB "enabled" d.enabled
    , opt "algorithm" (Json.fromString <<< decimationAlgorithmToString) d.algorithm
    , optN "samples" d.samples
    , optN "threshold" d.threshold
    ]

fillerToJson :: FillerConfig -> Json
fillerToJson f =
  jsonObject $ catMaybes
    [ opt "drawTime" (Json.fromString <<< drawTimeToString) f.drawTime
    , optB "propagate" f.propagate
    ]

-- ============================================================================
-- Scales
-- ============================================================================

scalesToJson :: Object ScaleConfig -> Json
scalesToJson = Json.fromObject <<< map scaleToJson

scaleToJson :: ScaleConfig -> Json
scaleToJson s =
  jsonObject $ catMaybes
    [ opt "type" (Json.fromString <<< scaleTypeToString) s."type"
    , opt "display" scaleDisplayToJson s.display
    , opt "position" (Json.fromString <<< positionToString) s.position
    , opt "title" scaleTitleToJson s.title
    , optN "min" s.min
    , optN "max" s.max
    , optN "suggestedMin" s.suggestedMin
    , optN "suggestedMax" s.suggestedMax
    , optB "beginAtZero" s.beginAtZero
    , optB "reverse" s.reverse
    , optB "stacked" s.stacked
    , optN "weight" s.weight
    , optS "bounds" s.bounds
    , optB "offset" s.offset
    , opt "ticks" ticksToJson s.ticks
    , opt "grid" gridToJson s.grid
    , opt "border" scaleBorderToJson s.border
    , opt "time" timeToJson s.time
    , optB "animate" s.animate
    , optN "startAngle" s.startAngle
    , opt "angleLines" angleLinesToJson s.angleLines
    , opt "pointLabels" pointLabelsToJson s.pointLabels
    , optS "grace" s.grace
    , optB "alignToPixels" s.alignToPixels
    , optS "backgroundColor" s.backgroundColor
    ]

scaleTitleToJson :: ScaleTitleConfig -> Json
scaleTitleToJson st =
  jsonObject $ catMaybes
    [ optB "display" st.display
    , opt "align" (Json.fromString <<< textAlignToString) st.align
    , optS "text" st.text
    , optS "color" st.color
    , opt "font" fontToJson st.font
    , opt "padding" paddingToJson st.padding
    ]

ticksToJson :: TicksConfig -> Json
ticksToJson t =
  jsonObject $ catMaybes
    [ optB "display" t.display
    , optS "color" t.color
    , opt "font" fontToJson t.font
    , optN "padding" t.padding
    , opt "align" (Json.fromString <<< textAlignToString) t.align
    , optS "crossAlign" t.crossAlign
    , optB "autoSkip" t.autoSkip
    , optN "autoSkipPadding" t.autoSkipPadding
    , optB "includeBounds" t.includeBounds
    , optN "labelOffset" t.labelOffset
    , optN "maxRotation" t.maxRotation
    , optN "minRotation" t.minRotation
    , optB "mirror" t.mirror
    , opt "maxTicksLimit" (Json.fromNumber <<< toNumber) t.maxTicksLimit
    , opt "sampleSize" (Json.fromNumber <<< toNumber) t.sampleSize
    , opt "count" (Json.fromNumber <<< toNumber) t.count
    , optN "precision" t.precision
    , optN "stepSize" t.stepSize
    , optB "showLabelBackdrop" t.showLabelBackdrop
    , optS "backdropColor" t.backdropColor
    , opt "backdropPadding" paddingToJson t.backdropPadding
    , optS "textStrokeColor" t.textStrokeColor
    , optN "textStrokeWidth" t.textStrokeWidth
    , optN "z" t.z
    ]

gridToJson :: GridConfig -> Json
gridToJson g =
  jsonObject $ catMaybes
    [ optB "display" g.display
    , optS "color" g.color
    , optN "lineWidth" g.lineWidth
    , optB "drawOnChartArea" g.drawOnChartArea
    , optB "drawTicks" g.drawTicks
    , optN "tickLength" g.tickLength
    , optB "offset" g.offset
    , optB "circular" g.circular
    , optN "z" g.z
    ]

scaleBorderToJson :: ScaleBorderConfig -> Json
scaleBorderToJson b =
  jsonObject $ catMaybes
    [ optB "display" b.display
    , optS "color" b.color
    , optN "width" b.width
    , opt "dash" numArrayToJson b.dash
    , optN "dashOffset" b.dashOffset
    , optN "z" b.z
    ]

timeToJson :: TimeConfig -> Json
timeToJson t =
  jsonObject $ catMaybes
    [ opt "unit" (Json.fromString <<< timeUnitToString) t.unit
    , optS "tooltipFormat" t.tooltipFormat
    , optS "parser" t.parser
    , opt "round" (Json.fromString <<< timeUnitToString) t.round
    , optB "isoWeekday" t.isoWeekday
    , opt "minUnit" (Json.fromString <<< timeUnitToString) t.minUnit
    ]

angleLinesToJson :: AngleLinesConfig -> Json
angleLinesToJson a =
  jsonObject $ catMaybes
    [ optB "display" a.display
    , optS "color" a.color
    , optN "lineWidth" a.lineWidth
    , opt "borderDash" numArrayToJson a.borderDash
    , optN "borderDashOffset" a.borderDashOffset
    ]

pointLabelsToJson :: PointLabelsConfig -> Json
pointLabelsToJson p =
  jsonObject $ catMaybes
    [ optB "display" p.display
    , optS "color" p.color
    , opt "font" fontToJson p.font
    , optN "padding" p.padding
    , optB "centerPointLabels" p.centerPointLabels
    ]

-- ============================================================================
-- Animation, Interaction, Layout
-- ============================================================================

animationSettingToJson :: AnimationSetting -> Json
animationSettingToJson = case _ of
  AnimationDisabled -> Json.fromBoolean false
  AnimationEnabled cfg -> animationToJson cfg

animationToJson :: AnimationConfig -> Json
animationToJson a =
  jsonObject $ catMaybes
    [ optN "duration" a.duration
    , opt "easing" (Json.fromString <<< easingToString) a.easing
    , optN "delay" a.delay
    , optB "loop" a.loop
    ]

interactionToJson :: InteractionConfig -> Json
interactionToJson i =
  jsonObject $ catMaybes
    [ opt "mode" (Json.fromString <<< interactionModeToString) i.mode
    , optB "intersect" i.intersect
    , optS "axis" i.axis
    , optB "includeInvisible" i.includeInvisible
    ]

layoutToJson :: LayoutConfig -> Json
layoutToJson l =
  jsonObject $ catMaybes
    [ optB "autoPadding" l.autoPadding
    , opt "padding" paddingToJson l.padding
    ]

-- ============================================================================
-- Elements
-- ============================================================================

elementsToJson :: ElementsConfig -> Json
elementsToJson e =
  jsonObject $ catMaybes
    [ opt "point" pointElementToJson e.point
    , opt "line" lineElementToJson e.line
    , opt "bar" barElementToJson e.bar
    , opt "arc" arcElementToJson e.arc
    ]

pointElementToJson :: PointElementConfig -> Json
pointElementToJson p =
  jsonObject $ catMaybes
    [ optN "radius" p.radius
    , opt "pointStyle" pointStyleToJson p.pointStyle
    , optN "rotation" p.rotation
    , optS "backgroundColor" p.backgroundColor
    , optN "borderWidth" p.borderWidth
    , optS "borderColor" p.borderColor
    , optN "hitRadius" p.hitRadius
    , optN "hoverRadius" p.hoverRadius
    , optN "hoverBorderWidth" p.hoverBorderWidth
    ]

lineElementToJson :: LineElementConfig -> Json
lineElementToJson l =
  jsonObject $ catMaybes
    [ optN "tension" l.tension
    , optS "backgroundColor" l.backgroundColor
    , optN "borderWidth" l.borderWidth
    , optS "borderColor" l.borderColor
    , opt "borderCapStyle" (Json.fromString <<< capStyleToString) l.borderCapStyle
    , opt "borderDash" numArrayToJson l.borderDash
    , optN "borderDashOffset" l.borderDashOffset
    , opt "borderJoinStyle" (Json.fromString <<< joinStyleToString) l.borderJoinStyle
    , optB "capBezierPoints" l.capBezierPoints
    , opt "cubicInterpolationMode" (Json.fromString <<< cubicInterpolationModeToString) l.cubicInterpolationMode
    , opt "fill" fillToJson l.fill
    , opt "stepped" steppedToJson l.stepped
    ]

barElementToJson :: BarElementConfig -> Json
barElementToJson b =
  jsonObject $ catMaybes
    [ optS "backgroundColor" b.backgroundColor
    , optN "borderWidth" b.borderWidth
    , optS "borderColor" b.borderColor
    , opt "borderSkipped" borderSkippedToJson b.borderSkipped
    , optN "borderRadius" b.borderRadius
    , optN "inflateAmount" b.inflateAmount
    , opt "pointStyle" pointStyleToJson b.pointStyle
    ]

arcElementToJson :: ArcElementConfig -> Json
arcElementToJson a =
  jsonObject $ catMaybes
    [ optS "backgroundColor" a.backgroundColor
    , optS "borderColor" a.borderColor
    , optN "borderWidth" a.borderWidth
    , opt "borderAlign" (Json.fromString <<< borderAlignToString) a.borderAlign
    , opt "borderDash" numArrayToJson a.borderDash
    , optN "borderDashOffset" a.borderDashOffset
    , opt "borderJoinStyle" (Json.fromString <<< joinStyleToString) a.borderJoinStyle
    , optN "borderRadius" a.borderRadius
    , optB "circular" a.circular
    , optN "angle" a.angle
    , optN "spacing" a.spacing
    , optN "offset" a.offset
    ]

-- ============================================================================
-- Compound Type Conversions
-- ============================================================================

parsingToJson :: ParsingConfig -> Json
parsingToJson p = case p.xAxisKey, p.yAxisKey of
  Nothing, Nothing -> Json.fromBoolean false
  _, _ -> jsonObject $ catMaybes
    [ optS "xAxisKey" p.xAxisKey
    , optS "yAxisKey" p.yAxisKey
    ]

dataPointToJson :: DataPoint -> Json
dataPointToJson = case _ of
  Value n -> Json.fromNumber n
  Null -> Json.jsonNull
  XY x y -> jsonObject
    [ Tuple "x" (Json.fromNumber x)
    , Tuple "y" (Json.fromNumber y)
    ]
  BubbleXYR x y r -> jsonObject
    [ Tuple "x" (Json.fromNumber x)
    , Tuple "y" (Json.fromNumber y)
    , Tuple "r" (Json.fromNumber r)
    ]

fillToJson :: Fill -> Json
fillToJson = case _ of
  FillDisabled -> Json.fromBoolean false
  FillOrigin -> Json.fromString "origin"
  FillStart -> Json.fromString "start"
  FillEnd -> Json.fromString "end"
  FillStack -> Json.fromString "stack"
  FillShape -> Json.fromString "shape"
  FillAbsolute n -> Json.fromNumber (toNumber n)
  FillRelative s -> Json.fromString s

steppedToJson :: Stepped -> Json
steppedToJson = case _ of
  SteppedFalse -> Json.fromBoolean false
  SteppedTrue -> Json.fromBoolean true
  SteppedBefore -> Json.fromString "before"
  SteppedAfter -> Json.fromString "after"
  SteppedMiddle -> Json.fromString "middle"

paddingToJson :: Padding -> Json
paddingToJson = case _ of
  UniformPadding n -> Json.fromNumber n
  SidePadding s -> jsonObject $ catMaybes
    [ optN "top" s.top
    , optN "right" s.right
    , optN "bottom" s.bottom
    , optN "left" s.left
    ]

scaleDisplayToJson :: ScaleDisplay -> Json
scaleDisplayToJson = case _ of
  DisplayShown -> Json.fromBoolean true
  DisplayHidden -> Json.fromBoolean false
  DisplayAuto -> Json.fromString "auto"

fontToJson :: Font -> Json
fontToJson f =
  jsonObject $ catMaybes
    [ optS "family" f.family
    , optN "size" f.size
    , optS "style" f.style
    , optS "weight" f.weight
    , optN "lineHeight" f.lineHeight
    ]

-- | Convert a Color to JSON. CSS strings become JSON strings.
-- | Gradient/Pattern produce null (the FFI overlay merge replaces them).
colorToJson :: Color -> Json
colorToJson = case _ of
  CSSColor s -> Json.fromString s
  GradientColor _ -> Json.jsonNull
  PatternColor _ -> Json.jsonNull

pointStyleToJson :: PointStyle -> Json
pointStyleToJson = case _ of
  PSFalse -> Json.fromBoolean false
  ps -> Json.fromString (pointStyleToString ps)

borderSkippedToJson :: BorderSkipped -> Json
borderSkippedToJson = case _ of
  BSFalse -> Json.fromBoolean false
  bs -> Json.fromString (borderSkippedToString bs)

-- ============================================================================
-- Helpers
-- ============================================================================

jsonObject :: Array (Tuple String Json) -> Json
jsonObject = Json.fromObject <<< Object.fromFoldable

-- | Indexable value to JSON: Single emits a scalar, PerItem emits an array.
indexableToJson :: forall a. (a -> Json) -> Indexable a -> Json
indexableToJson f = case _ of
  Single a -> f a
  PerItem arr -> Json.fromArray (map f arr)

numArrayToJson :: Array Number -> Json
numArrayToJson = Json.fromArray <<< map Json.fromNumber

-- | Optional field — omitted when Nothing.
opt :: forall a. String -> (a -> Json) -> Maybe a -> Maybe (Tuple String Json)
opt key f = map (\v -> Tuple key (f v))

-- | Optional string field.
optS :: String -> Maybe String -> Maybe (Tuple String Json)
optS key = opt key Json.fromString

-- | Optional number field.
optN :: String -> Maybe Number -> Maybe (Tuple String Json)
optN key = opt key Json.fromNumber

-- | Optional boolean field.
optB :: String -> Maybe Boolean -> Maybe (Tuple String Json)
optB key = opt key Json.fromBoolean

-- | Optional indexable field.
optI :: forall a. String -> (a -> Json) -> Maybe (Indexable a) -> Maybe (Tuple String Json)
optI key f = opt key (indexableToJson f)
