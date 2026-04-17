-- | Converts PureScript chart configuration records to the JSON format Chart.js expects.
module Chartjs.Config
  ( toChartJsConfig
  ) where

import Prelude (map, ($), (<<<), (<>))

import Chartjs.Types (AngleLinesConfig, AnimationConfig, AnimationPropertyConfig, AnimationPropertySetting(..), AnimationSetting(..), AnimationValue(..), AnimationsConfig, ArcBorderRadius(..), ArcElementConfig, BarBorderRadius(..), BarBorderWidth(..), BarElementConfig, BarThickness(..), InflateAmount(..), PointLabelDisplay(..), BorderSkipped(..), ChartConfig, ChartOptions, Clip(..), Color(..), ColorsPluginOptions, Cutout(..), DataPoint(..), Dataset, DatasetCommonRow, DatasetDefaults, DatasetsDefaults, DecimationConfig, ElementsConfig, Fill(..), FillerConfig, Font, FontWeight(..), GridConfig, Indexable(..), InteractionConfig, IsoWeekday(..), Label(..), LayoutConfig, LegendConfig, LegendLabelsConfig, LegendTitleConfig, LineElementConfig, LineHeight(..), Padding(..), ParsingConfig, PluginsConfig, PointElementConfig, PointLabelsConfig, PointStyle(..), Radius, ScaleBorderConfig, ScaleConfig, ScaleDisplay(..), ScaleMinMax(..), ScaleTitleConfig, Scriptable(..), ScriptableIndexable(..), SpanGaps(..), Stacked(..), Stepped(..), TicksConfig, TimeConfig, TitleConfig, TitleText(..), TooltipConfig, TransitionConfig, TransitionsConfig, animationTypeToString, axisToString, borderAlignToString, borderSkippedToString, capStyleToString, chartTypeToString, cubicInterpolationModeToString, decimationAlgorithmToString, drawTimeToString, easingToString, interactionModeToString, joinStyleToString, pointStyleToString, positionToString, scaleTypeToString, textAlignToString, timeUnitToString)
import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Array (catMaybes)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object
import Unsafe.Coerce (unsafeCoerce)

-- ============================================================================
-- Main Entry Point
-- ============================================================================

-- | Convert a ChartConfig to the JSON structure Chart.js expects.
toChartJsConfig :: ChartConfig -> Json
toChartJsConfig cfg =
  jsonObject
    [ Tuple "type" (Json.fromString (chartTypeToString cfg.chartType))
    , Tuple "data" (jsonObject $ catMaybes
        [ Just (Tuple "labels" (Json.fromArray (map labelToJson cfg.labels)))
        , opt "xLabels" (\ls -> Json.fromArray (map Json.fromString ls)) cfg.xLabels
        , opt "yLabels" (\ls -> Json.fromArray (map Json.fromString ls)) cfg.yLabels
        , Just (Tuple "datasets" (Json.fromArray (map datasetToJson cfg.datasets)))
        ])
    , Tuple "options" (optionsToJson cfg.options)
    ]

-- ============================================================================
-- Dataset
-- ============================================================================

datasetToJson :: Dataset -> Json
datasetToJson ds =
  jsonObject $ catMaybes $
    [ Just (Tuple "label" (Json.fromString ds.label))
    , Just (Tuple "data" (Json.fromArray (map dataPointToJson ds."data")))
    ] <> datasetCommonFields ds

-- | Serialize the fields shared between `Dataset` and `DatasetDefaults`. Used
-- | by both `datasetToJson` (dataset instances) and `datasetDefaultsToJson`
-- | (per-chart-type defaults under `options.datasets`).
datasetCommonFields
  :: forall r
   . { | DatasetCommonRow r }
  -> Array (Maybe (Tuple String Json))
datasetCommonFields ds =
  [ -- Mixed charts (#30): emits "type" (the Chart.js key), not "chartType"
    opt "type" (Json.fromString <<< chartTypeToString) ds.chartType
  , opt "parsing" parsingToJson ds.parsing
  -- Common styling (#21: colors, #22: borderWidth)
  , optSI "backgroundColor" colorToJson ds.backgroundColor
  , optSI "borderColor" colorToJson ds.borderColor
  , optSI "borderWidth" barBorderWidthToJson ds.borderWidth
  , optB "hidden" ds.hidden
  , opt "order" (Json.fromNumber <<< toNumber) ds.order
  , optS "stack" ds.stack
  , opt "clip" clipToJson ds.clip
  , opt "indexAxis" (Json.fromString <<< axisToString) ds.indexAxis
  -- Hover common (#22: hoverBorderWidth)
  , optSI "hoverBackgroundColor" colorToJson ds.hoverBackgroundColor
  , optSI "hoverBorderColor" colorToJson ds.hoverBorderColor
  , optSI "hoverBorderWidth" Json.fromNumber ds.hoverBorderWidth
  -- Line / Radar (#22: fill, #31: remaining line-styling fields scriptable)
  , optSc "fill" fillToJson ds.fill
  , optN "tension" ds.tension
  , optSc "cubicInterpolationMode" (Json.fromString <<< cubicInterpolationModeToString) ds.cubicInterpolationMode
  , opt "stepped" steppedToJson ds.stepped
  , opt "spanGaps" spanGapsToJson ds.spanGaps
  , optB "showLine" ds.showLine
  , optSc "borderCapStyle" (Json.fromString <<< capStyleToString) ds.borderCapStyle
  , optSc "borderDash" numArrayToJson ds.borderDash
  , optSc "borderDashOffset" Json.fromNumber ds.borderDashOffset
  , optSI "borderJoinStyle" (Json.fromString <<< joinStyleToString) ds.borderJoinStyle
  -- Line hover
  , optSc "hoverBorderCapStyle" (Json.fromString <<< capStyleToString) ds.hoverBorderCapStyle
  , optSc "hoverBorderDash" numArrayToJson ds.hoverBorderDash
  , optSc "hoverBorderDashOffset" Json.fromNumber ds.hoverBorderDashOffset
  , optSI "hoverBorderJoinStyle" (Json.fromString <<< joinStyleToString) ds.hoverBorderJoinStyle
  -- Point (#22: all point sizing/rotation now scriptable)
  , optSI "pointStyle" pointStyleToJson ds.pointStyle
  , optSI "pointRadius" Json.fromNumber ds.pointRadius
  , optSI "pointBackgroundColor" colorToJson ds.pointBackgroundColor
  , optSI "pointBorderColor" colorToJson ds.pointBorderColor
  , optSI "pointBorderWidth" Json.fromNumber ds.pointBorderWidth
  , optSI "pointHitRadius" Json.fromNumber ds.pointHitRadius
  , optSI "pointRotation" Json.fromNumber ds.pointRotation
  -- Point hover
  , optSI "pointHoverRadius" Json.fromNumber ds.pointHoverRadius
  , optSI "pointHoverBackgroundColor" colorToJson ds.pointHoverBackgroundColor
  , optSI "pointHoverBorderColor" colorToJson ds.pointHoverBorderColor
  , optSI "pointHoverBorderWidth" Json.fromNumber ds.pointHoverBorderWidth
  -- Bar (#22: borderSkipped, borderRadius, inflateAmount, base, hoverBorderRadius)
  , optN "barPercentage" ds.barPercentage
  , optN "categoryPercentage" ds.categoryPercentage
  , opt "barThickness" barThicknessToJson ds.barThickness
  , optN "maxBarThickness" ds.maxBarThickness
  , optN "minBarLength" ds.minBarLength
  , optSI "borderSkipped" borderSkippedToJson ds.borderSkipped
  , optSI "borderRadius" barBorderRadiusToJson ds.borderRadius
  , optSI "inflateAmount" inflateAmountToJson ds.inflateAmount
  , optB "grouped" ds.grouped
  , optSI "base" Json.fromNumber ds.base
  , optB "skipNull" ds.skipNull
  -- Bar hover
  , optSI "hoverBorderRadius" barBorderRadiusToJson ds.hoverBorderRadius
  -- Pie / Doughnut (#22: rotation, offset, hoverOffset)
  , optN "circumference" ds.circumference
  , optSI "rotation" Json.fromNumber ds.rotation
  , optSI "offset" Json.fromNumber ds.offset
  , optN "spacing" ds.spacing
  , optSI "hoverOffset" Json.fromNumber ds.hoverOffset
  , optN "weight" ds.weight
  -- Arc (#22: borderAlign)
  , optSI "borderAlign" (Json.fromString <<< borderAlignToString) ds.borderAlign
  -- PolarArea (#22: circular)
  , optSI "circular" Json.fromBoolean ds.circular
  , optN "angle" ds.angle
  -- Bubble (#22: radius, hitRadius, hoverRadius)
  , optSI "radius" Json.fromNumber ds.radius
  , optSI "hitRadius" Json.fromNumber ds.hitRadius
  , optSI "hoverRadius" Json.fromNumber ds.hoverRadius
  -- Animation overrides (dataset-level)
  , opt "animation" animationSettingToJson ds.animation
  , opt "animations" animationsConfigToJson ds.animations
  , opt "transitions" transitionsConfigToJson ds.transitions
  -- Misc (#22: drawActiveElementsOnTop)
  , optSI "drawActiveElementsOnTop" Json.fromBoolean ds.drawActiveElementsOnTop
  , optS "xAxisID" ds.xAxisID
  , optS "yAxisID" ds.yAxisID
  -- Foreign-typed fields (#23 segment, #28 datalabels). Values pass
  -- through unsafeCoerce because the config object is handed to Chart.js
  -- directly (no JSON.stringify), so function-typed fields survive as-is.
  -- Previously segment went through the overlay path exclusively, but
  -- #32 moved it here for consistency with datalabels.
  , opt "segment" unsafeCoerce ds.segment
  , opt "datalabels" unsafeCoerce ds.datalabels
  ]

datasetDefaultsToJson :: DatasetDefaults -> Json
datasetDefaultsToJson = jsonObject <<< catMaybes <<< datasetCommonFields

datasetsDefaultsToJson :: DatasetsDefaults -> Json
datasetsDefaultsToJson d =
  jsonObject $ catMaybes
    [ opt "line" datasetDefaultsToJson d.line
    , opt "bar" datasetDefaultsToJson d.bar
    , opt "bubble" datasetDefaultsToJson d.bubble
    , opt "doughnut" datasetDefaultsToJson d.doughnut
    , opt "pie" datasetDefaultsToJson d.pie
    , opt "polarArea" datasetDefaultsToJson d.polarArea
    , opt "radar" datasetDefaultsToJson d.radar
    , opt "scatter" datasetDefaultsToJson d.scatter
    ]

radiusToJson :: Radius -> Json
radiusToJson = cutoutToJson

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
    -- Global defaults (#34: chart-level colors now scriptable)
    , optSc "color" colorToJson o.color
    , opt "font" fontToJson o.font
    , optSI "backgroundColor" colorToJson o.backgroundColor
    , optSI "borderColor" colorToJson o.borderColor
    , optSI "hoverBackgroundColor" colorToJson o.hoverBackgroundColor
    , optSI "hoverBorderColor" colorToJson o.hoverBorderColor
    -- Sub-configs
    , opt "plugins" pluginsToJson o.plugins
    , opt "scales" scalesToJson o.scales
    , opt "animation" animationSettingToJson o.animation
    , opt "animations" animationsConfigToJson o.animations
    , opt "transitions" transitionsConfigToJson o.transitions
    , opt "interaction" interactionToJson o.interaction
    , opt "hover" interactionToJson o.hover
    , opt "layout" layoutToJson o.layout
    , opt "elements" elementsToJson o.elements
    -- Events
    , opt "events" (\evts -> Json.fromArray (map Json.fromString evts)) o.events
    -- Pie/Doughnut
    , opt "cutout" cutoutToJson o.cutout
    , optN "rotation" o.rotation
    , optN "circumference" o.circumference
    , optN "startAngle" o.startAngle
    -- Structural
    , opt "datasets" datasetsDefaultsToJson o.datasets
    , opt "parsing" parsingToJson o.parsing
    , optB "normalized" o.normalized
    , opt "clip" clipToJson o.clip
    , opt "radius" radiusToJson o.radius
    , optI "offset" Json.fromNumber o.offset
    , optN "spacing" o.spacing
    , optB "showLine" o.showLine
    , opt "spanGaps" spanGapsToJson o.spanGaps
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
    , opt "colors" colorsPluginToJson p.colors
    , opt "datalabels" unsafeCoerce p.datalabels
    ]

colorsPluginToJson :: ColorsPluginOptions -> Json
colorsPluginToJson c =
  jsonObject $ catMaybes
    [ optB "enabled" c.enabled
    , optB "forceOverride" c.forceOverride
    ]

titleToJson :: TitleConfig -> Json
titleToJson t =
  jsonObject $ catMaybes
    [ optB "display" t.display
    , opt "text" titleTextToJson t.text
    , opt "color" colorToJson t.color                          -- #42
    , optSc "font" fontToJson t.font                           -- #44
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
    , opt "color" colorToJson ll.color                         -- #42
    , optSc "font" fontToJson ll.font                          -- #44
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
    , opt "color" colorToJson lt.color                         -- #42
    , optSc "font" fontToJson lt.font                          -- #44
    , opt "padding" paddingToJson lt.padding
    ]

-- | #35: all tooltip fields except mode/intersect/boxPadding are scriptable.
tooltipToJson :: TooltipConfig -> Json
tooltipToJson t =
  jsonObject $ catMaybes
    [ optSc "enabled" Json.fromBoolean t.enabled
    , opt "mode" (Json.fromString <<< interactionModeToString) t.mode
    , optB "intersect" t.intersect
    , optSc "position" Json.fromString t.position
    , optSc "backgroundColor" colorToJson t.backgroundColor
    , optSc "borderColor" colorToJson t.borderColor
    , optSc "borderWidth" Json.fromNumber t.borderWidth
    , optSc "padding" paddingToJson t.padding
    , optSc "cornerRadius" Json.fromNumber t.cornerRadius
    , optSc "caretSize" Json.fromNumber t.caretSize
    , optSc "caretPadding" Json.fromNumber t.caretPadding
    , optSc "titleColor" colorToJson t.titleColor
    , optSc "titleFont" fontToJson t.titleFont
    , optSc "titleAlign" (Json.fromString <<< textAlignToString) t.titleAlign
    , optSc "titleSpacing" Json.fromNumber t.titleSpacing
    , optSc "titleMarginBottom" Json.fromNumber t.titleMarginBottom
    , optSc "bodyColor" colorToJson t.bodyColor
    , optSc "bodyFont" fontToJson t.bodyFont
    , optSc "bodyAlign" (Json.fromString <<< textAlignToString) t.bodyAlign
    , optSc "bodySpacing" Json.fromNumber t.bodySpacing
    , optSc "footerColor" colorToJson t.footerColor
    , optSc "footerFont" fontToJson t.footerFont
    , optSc "footerAlign" (Json.fromString <<< textAlignToString) t.footerAlign
    , optSc "footerSpacing" Json.fromNumber t.footerSpacing
    , optSc "footerMarginTop" Json.fromNumber t.footerMarginTop
    , optSc "displayColors" Json.fromBoolean t.displayColors
    , optSc "multiKeyBackground" colorToJson t.multiKeyBackground
    , optSc "boxWidth" Json.fromNumber t.boxWidth
    , optSc "boxHeight" Json.fromNumber t.boxHeight
    , optN "boxPadding" t.boxPadding
    , optSc "usePointStyle" Json.fromBoolean t.usePointStyle
    , optSc "xAlign" Json.fromString t.xAlign
    , optSc "yAlign" Json.fromString t.yAlign
    , optSc "rtl" Json.fromBoolean t.rtl
    , optSc "textDirection" Json.fromString t.textDirection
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
    , opt "min" scaleMinMaxToJson s.min
    , opt "max" scaleMinMaxToJson s.max
    , opt "suggestedMin" scaleMinMaxToJson s.suggestedMin
    , opt "suggestedMax" scaleMinMaxToJson s.suggestedMax
    , optB "beginAtZero" s.beginAtZero
    , optB "reverse" s.reverse
    , opt "stacked" stackedToJson s.stacked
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
    , optB "clip" s.clip
    , optS "stack" s.stack
    , optN "stackWeight" s.stackWeight
    , optS "axis" s.axis
    , opt "adapters" (\a -> jsonObject $ catMaybes [opt "date" (\d -> unsafeCoerce d :: Json) a.date]) s.adapters
    , optB "alignToPixels" s.alignToPixels
    , opt "backgroundColor" colorToJson s.backgroundColor
    ]

scaleTitleToJson :: ScaleTitleConfig -> Json
scaleTitleToJson st =
  jsonObject $ catMaybes
    [ optB "display" st.display
    , opt "align" (Json.fromString <<< textAlignToString) st.align
    , opt "text" titleTextToJson st.text
    , opt "color" colorToJson st.color                         -- #42
    , optSc "font" fontToJson st.font                          -- #44
    , opt "padding" paddingToJson st.padding
    ]

ticksToJson :: TicksConfig -> Json
ticksToJson t =
  jsonObject $ catMaybes
    [ optB "display" t.display
    , optSI "color" colorToJson t.color                            -- #36
    , optSc "font" fontToJson t.font                               -- #44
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
    , opt "format" (\f -> unsafeCoerce f :: Json) t.format
    , optS "source" t.source
    , opt "major" (\m -> jsonObject $ catMaybes [optB "enabled" m.enabled]) t.major
    , optSc "showLabelBackdrop" Json.fromBoolean t.showLabelBackdrop -- #36
    , optSc "backdropColor" colorToJson t.backdropColor              -- #36
    , opt "backdropPadding" paddingToJson t.backdropPadding
    , optSc "textStrokeColor" colorToJson t.textStrokeColor          -- #36
    , optSc "textStrokeWidth" Json.fromNumber t.textStrokeWidth      -- #36
    , optN "z" t.z
    ]

gridToJson :: GridConfig -> Json
gridToJson g =
  jsonObject $ catMaybes
    [ optB "display" g.display
    , optSI "color" colorToJson g.color                            -- #36
    , optSI "lineWidth" Json.fromNumber g.lineWidth                -- #36
    , optB "drawOnChartArea" g.drawOnChartArea
    , optB "drawTicks" g.drawTicks
    , optN "tickLength" g.tickLength
    , optSI "tickColor" colorToJson g.tickColor                    -- #36
    , optN "tickWidth" g.tickWidth
    , optSc "tickBorderDash" numArrayToJson g.tickBorderDash       -- #36
    , optSc "tickBorderDashOffset" Json.fromNumber g.tickBorderDashOffset -- #36
    , optB "offset" g.offset
    , optB "circular" g.circular
    , optN "z" g.z
    ]

scaleBorderToJson :: ScaleBorderConfig -> Json
scaleBorderToJson b =
  jsonObject $ catMaybes
    [ optB "display" b.display
    , opt "color" colorToJson b.color
    , optN "width" b.width
    , optSc "dash" numArrayToJson b.dash                           -- #36
    , optSc "dashOffset" Json.fromNumber b.dashOffset              -- #36
    , optN "z" b.z
    ]

timeToJson :: TimeConfig -> Json
timeToJson t =
  jsonObject $ catMaybes
    [ opt "unit" (Json.fromString <<< timeUnitToString) t.unit
    , optS "tooltipFormat" t.tooltipFormat
    , optS "parser" t.parser
    , opt "round" (Json.fromString <<< timeUnitToString) t.round
    , opt "isoWeekday" isoWeekdayToJson t.isoWeekday
    , opt "minUnit" (Json.fromString <<< timeUnitToString) t.minUnit
    , opt "displayFormats" (\df -> Json.fromObject (map Json.fromString df)) t.displayFormats
    , optB "offsetAfterAutoskip" t.offsetAfterAutoskip
    ]

angleLinesToJson :: AngleLinesConfig -> Json
angleLinesToJson a =
  jsonObject $ catMaybes
    [ optB "display" a.display
    , optSc "color" colorToJson a.color                        -- #40
    , optSc "lineWidth" Json.fromNumber a.lineWidth            -- #40
    , optSc "borderDash" numArrayToJson a.borderDash           -- #40
    , optSc "borderDashOffset" Json.fromNumber a.borderDashOffset -- #40
    ]

pointLabelsToJson :: PointLabelsConfig -> Json
pointLabelsToJson p =
  jsonObject $ catMaybes
    [ opt "display" pointLabelDisplayToJson p.display          -- #45
    , optSc "color" colorToJson p.color                        -- #41
    , optSc "font" fontToJson p.font                           -- #44
    , optN "padding" p.padding
    , optB "centerPointLabels" p.centerPointLabels
    , optSc "backdropColor" colorToJson p.backdropColor        -- #41
    , optN "backdropPadding" p.backdropPadding
    , optSc "borderRadius" Json.fromNumber p.borderRadius      -- #41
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
    , opt "from" animationValueToJson a.from
    , opt "to" animationValueToJson a.to
    , opt "type" (Json.fromString <<< animationTypeToString) a."type"
    , opt "properties" (\ps -> Json.fromArray (map Json.fromString ps)) a.properties
    , optB "animateRotate" a.animateRotate
    , optB "animateScale" a.animateScale
    ]

animationValueToJson :: AnimationValue -> Json
animationValueToJson = case _ of
  AVNumber n -> Json.fromNumber n
  AVColor s -> Json.fromString s
  AVBoolean b -> Json.fromBoolean b

animationPropertyConfigToJson :: AnimationPropertyConfig -> Json
animationPropertyConfigToJson a =
  jsonObject $ catMaybes
    [ optN "duration" a.duration
    , opt "easing" (Json.fromString <<< easingToString) a.easing
    , optN "delay" a.delay
    , optB "loop" a.loop
    , opt "type" (Json.fromString <<< animationTypeToString) a."type"
    , opt "from" animationValueToJson a.from
    , opt "to" animationValueToJson a.to
    , opt "properties" (\ps -> Json.fromArray (map Json.fromString ps)) a.properties
    ]

animationPropertySettingToJson :: AnimationPropertySetting -> Json
animationPropertySettingToJson = case _ of
  AnimationPropertyDisabled -> Json.fromBoolean false
  AnimationPropertyEnabled cfg -> animationPropertyConfigToJson cfg

animationsConfigToJson :: AnimationsConfig -> Json
animationsConfigToJson = Json.fromObject <<< map animationPropertySettingToJson

transitionConfigToJson :: TransitionConfig -> Json
transitionConfigToJson t =
  jsonObject $ catMaybes
    [ opt "animation" animationSettingToJson t.animation
    , opt "animations" animationsConfigToJson t.animations
    ]

transitionsConfigToJson :: TransitionsConfig -> Json
transitionsConfigToJson = Json.fromObject <<< map transitionConfigToJson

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
    , optSc "padding" paddingToJson l.padding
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
    [ optSI "radius" Json.fromNumber p.radius
    , optSI "pointStyle" pointStyleToJson p.pointStyle
    , optSI "rotation" Json.fromNumber p.rotation
    , optSI "backgroundColor" colorToJson p.backgroundColor
    , optSI "borderWidth" Json.fromNumber p.borderWidth
    , optSI "borderColor" colorToJson p.borderColor
    , optSI "hitRadius" Json.fromNumber p.hitRadius
    , optSI "hoverRadius" Json.fromNumber p.hoverRadius
    , optSI "hoverBorderWidth" Json.fromNumber p.hoverBorderWidth
    , optSI "hoverBackgroundColor" colorToJson p.hoverBackgroundColor -- #43
    , optSI "hoverBorderColor" colorToJson p.hoverBorderColor        -- #43
    , optSI "drawActiveElementsOnTop" Json.fromBoolean p.drawActiveElementsOnTop -- #43
    ]

lineElementToJson :: LineElementConfig -> Json
lineElementToJson l =
  jsonObject $ catMaybes
    [ optSI "tension" Json.fromNumber l.tension
    , optSI "backgroundColor" colorToJson l.backgroundColor
    , optSI "borderWidth" Json.fromNumber l.borderWidth
    , optSI "borderColor" colorToJson l.borderColor
    , optSI "borderCapStyle" (Json.fromString <<< capStyleToString) l.borderCapStyle
    , optSI "borderDash" numArrayToJson l.borderDash
    , optSI "borderDashOffset" Json.fromNumber l.borderDashOffset
    , optSI "borderJoinStyle" (Json.fromString <<< joinStyleToString) l.borderJoinStyle
    , optSI "capBezierPoints" Json.fromBoolean l.capBezierPoints
    , optSI "cubicInterpolationMode" (Json.fromString <<< cubicInterpolationModeToString) l.cubicInterpolationMode
    , optSI "fill" fillToJson l.fill
    , optSI "stepped" steppedToJson l.stepped
    , optSI "hoverBackgroundColor" colorToJson l.hoverBackgroundColor -- #43
    , optSI "hoverBorderColor" colorToJson l.hoverBorderColor        -- #43
    , optSI "hoverBorderWidth" Json.fromNumber l.hoverBorderWidth    -- #43
    , optSI "hoverBorderCapStyle" (Json.fromString <<< capStyleToString) l.hoverBorderCapStyle -- #43
    , optSI "hoverBorderDash" numArrayToJson l.hoverBorderDash       -- #43
    , optSI "hoverBorderDashOffset" Json.fromNumber l.hoverBorderDashOffset -- #43
    , optSI "hoverBorderJoinStyle" (Json.fromString <<< joinStyleToString) l.hoverBorderJoinStyle -- #43
    , optSI "spanGaps" spanGapsToJson l.spanGaps                     -- #43
    , opt "segment" (\s -> unsafeCoerce s :: Json) l.segment         -- #43
    ]

barElementToJson :: BarElementConfig -> Json
barElementToJson b =
  jsonObject $ catMaybes
    [ optSI "backgroundColor" colorToJson b.backgroundColor
    , optSI "borderWidth" barBorderWidthToJson b.borderWidth
    , optSI "borderColor" colorToJson b.borderColor
    , optSI "borderSkipped" borderSkippedToJson b.borderSkipped
    , optSI "borderRadius" barBorderRadiusToJson b.borderRadius
    , optSI "inflateAmount" inflateAmountToJson b.inflateAmount
    , optSI "pointStyle" pointStyleToJson b.pointStyle
    , optSI "base" Json.fromNumber b.base                            -- #43
    , optSI "hoverBackgroundColor" colorToJson b.hoverBackgroundColor -- #43
    , optSI "hoverBorderColor" colorToJson b.hoverBorderColor        -- #43
    , optSI "hoverBorderWidth" Json.fromNumber b.hoverBorderWidth    -- #43
    , optSI "hoverBorderRadius" barBorderRadiusToJson b.hoverBorderRadius -- #43
    ]

arcElementToJson :: ArcElementConfig -> Json
arcElementToJson a =
  jsonObject $ catMaybes
    [ optSI "backgroundColor" colorToJson a.backgroundColor
    , optSI "borderColor" colorToJson a.borderColor
    , optSI "borderWidth" Json.fromNumber a.borderWidth
    , optSI "borderAlign" (Json.fromString <<< borderAlignToString) a.borderAlign
    , optSI "borderDash" numArrayToJson a.borderDash
    , optSI "borderDashOffset" Json.fromNumber a.borderDashOffset
    , optSI "borderJoinStyle" (Json.fromString <<< joinStyleToString) a.borderJoinStyle
    , optSI "borderRadius" arcBorderRadiusToJson a.borderRadius
    , optSI "circular" Json.fromBoolean a.circular
    , optSI "angle" Json.fromNumber a.angle
    , optSI "spacing" Json.fromNumber a.spacing
    , optSI "offset" Json.fromNumber a.offset
    , optSI "selfJoin" Json.fromBoolean a.selfJoin
    , optSI "hoverBackgroundColor" colorToJson a.hoverBackgroundColor -- #43
    , optSI "hoverBorderColor" colorToJson a.hoverBorderColor        -- #43
    , optSI "hoverBorderWidth" Json.fromNumber a.hoverBorderWidth    -- #43
    , optSI "hoverBorderDash" numArrayToJson a.hoverBorderDash       -- #43
    , optSI "hoverBorderDashOffset" Json.fromNumber a.hoverBorderDashOffset -- #43
    , optSI "hoverOffset" Json.fromNumber a.hoverOffset              -- #43
    , optSI "spacingMode" Json.fromString a.spacingMode              -- #43
    ]

-- ============================================================================
-- Compound Type Conversions
-- ============================================================================

parsingToJson :: ParsingConfig -> Json
parsingToJson p = case p.xAxisKey, p.yAxisKey, p.key of
  Nothing, Nothing, Nothing -> Json.fromBoolean false
  _, _, _ -> jsonObject $ catMaybes
    [ optS "xAxisKey" p.xAxisKey
    , optS "yAxisKey" p.yAxisKey
    , optS "key" p.key
    ]

dataPointToJson :: DataPoint -> Json
dataPointToJson = case _ of
  Value n -> Json.fromNumber n
  Null -> Json.jsonNull
  XY x y -> jsonObject
    [ Tuple "x" (Json.fromNumber x)
    , Tuple "y" (Json.fromNumber y)
    ]
  XYString x y -> jsonObject
    [ Tuple "x" (Json.fromString x)
    , Tuple "y" (Json.fromNumber y)
    ]
  BubbleXYR x y r -> jsonObject
    [ Tuple "x" (Json.fromNumber x)
    , Tuple "y" (Json.fromNumber y)
    , Tuple "r" (Json.fromNumber r)
    ]
  FloatingBar lo hi -> Json.fromArray
    [ Json.fromNumber lo
    , Json.fromNumber hi
    ]
  ObjectPoint obj -> Json.fromObject obj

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
    , opt "weight" fontWeightToJson f.weight
    , opt "lineHeight" lineHeightToJson f.lineHeight
    ]

fontWeightToJson :: FontWeight -> Json
fontWeightToJson = case _ of
  FWNormal -> Json.fromString "normal"
  FWBold -> Json.fromString "bold"
  FWLighter -> Json.fromString "lighter"
  FWBolder -> Json.fromString "bolder"
  FWNumeric n -> Json.fromNumber n

lineHeightToJson :: LineHeight -> Json
lineHeightToJson = case _ of
  LHNumber n -> Json.fromNumber n
  LHString s -> Json.fromString s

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
  PSImage _ -> Json.jsonNull  -- replaced via datasetOverlays in mergeOverlays
  ps -> Json.fromString (pointStyleToString ps)

borderSkippedToJson :: BorderSkipped -> Json
borderSkippedToJson = case _ of
  BSFalse -> Json.fromBoolean false
  bs -> Json.fromString (borderSkippedToString bs)

spanGapsToJson :: SpanGaps -> Json
spanGapsToJson = case _ of
  SpanGapsEnabled -> Json.fromBoolean true
  SpanGapsDisabled -> Json.fromBoolean false
  SpanGapsMax n -> Json.fromNumber n

clipToJson :: Clip -> Json
clipToJson = case _ of
  ClipUniform n -> Json.fromNumber n
  ClipPerSide s -> jsonObject
    [ Tuple "left" (Json.fromNumber s.left)
    , Tuple "top" (Json.fromNumber s.top)
    , Tuple "right" (Json.fromNumber s.right)
    , Tuple "bottom" (Json.fromNumber s.bottom)
    ]
  ClipDisabled -> Json.fromBoolean false

stackedToJson :: Stacked -> Json
stackedToJson = case _ of
  StackedTrue -> Json.fromBoolean true
  StackedFalse -> Json.fromBoolean false
  StackedSingle -> Json.fromString "single"

cutoutToJson :: Cutout -> Json
cutoutToJson = case _ of
  CutoutPixels n -> Json.fromNumber n
  CutoutPercent s -> Json.fromString s

scaleMinMaxToJson :: ScaleMinMax -> Json
scaleMinMaxToJson = case _ of
  SMNumber n -> Json.fromNumber n
  SMString s -> Json.fromString s

barThicknessToJson :: BarThickness -> Json
barThicknessToJson = case _ of
  BarThicknessFixed n -> Json.fromNumber n
  BarThicknessFlex -> Json.fromString "flex"

isoWeekdayToJson :: IsoWeekday -> Json
isoWeekdayToJson = case _ of
  IsoWeekdayEnabled -> Json.fromBoolean true
  IsoWeekdayDisabled -> Json.fromBoolean false
  IsoWeekdayIndex n -> Json.fromNumber (toNumber n)

barBorderWidthToJson :: BarBorderWidth -> Json
barBorderWidthToJson = case _ of
  BarBorderWidthUniform n -> Json.fromNumber n
  BarBorderWidthPerSide s -> jsonObject $ catMaybes
    [ optN "top" s.top
    , optN "right" s.right
    , optN "bottom" s.bottom
    , optN "left" s.left
    ]

barBorderRadiusToJson :: BarBorderRadius -> Json
barBorderRadiusToJson = case _ of
  BarBorderRadiusUniform n -> Json.fromNumber n
  BarBorderRadiusPerCorner c -> jsonObject
    [ Tuple "topLeft" (Json.fromNumber c.topLeft)
    , Tuple "topRight" (Json.fromNumber c.topRight)
    , Tuple "bottomLeft" (Json.fromNumber c.bottomLeft)
    , Tuple "bottomRight" (Json.fromNumber c.bottomRight)
    ]

arcBorderRadiusToJson :: ArcBorderRadius -> Json
arcBorderRadiusToJson = case _ of
  ArcBorderRadiusUniform n -> Json.fromNumber n
  ArcBorderRadiusPerCorner c -> jsonObject
    [ Tuple "outerStart" (Json.fromNumber c.outerStart)
    , Tuple "outerEnd" (Json.fromNumber c.outerEnd)
    , Tuple "innerStart" (Json.fromNumber c.innerStart)
    , Tuple "innerEnd" (Json.fromNumber c.innerEnd)
    ]

inflateAmountToJson :: InflateAmount -> Json
inflateAmountToJson = case _ of
  IANumber n -> Json.fromNumber n
  IAAuto -> Json.fromString "auto"

pointLabelDisplayToJson :: PointLabelDisplay -> Json
pointLabelDisplayToJson = case _ of
  PLDBool b -> Json.fromBoolean b
  PLDAuto -> Json.fromString "auto"

labelToJson :: Label -> Json
labelToJson = case _ of
  SingleLine s -> Json.fromString s
  MultiLine arr -> Json.fromArray (map Json.fromString arr)

titleTextToJson :: TitleText -> Json
titleTextToJson = case _ of
  TitleSingle s -> Json.fromString s
  TitleMulti arr -> Json.fromArray (map Json.fromString arr)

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

-- | `ScriptableIndexable` value to JSON. `SIVal` emits a scalar, `SIArray`
-- | emits an array, and `SIFn` emits `null` — the real value is installed
-- | by `mergeOverlays` in `FFI.js` via `Chartjs.Colors.extractDatasetOverlay`,
-- | which routes the wrapped closure onto the config before `new Chart()`.
scriptableIndexableToJson :: forall a. (a -> Json) -> ScriptableIndexable a -> Json
scriptableIndexableToJson f = case _ of
  SIVal a -> f a
  SIArray arr -> Json.fromArray (map f arr)
  SIFn _ -> Json.jsonNull

-- | `Scriptable` (non-indexable) value to JSON. `SVal` passes through the
-- | encoder, `SFn` emits `null` for the same reason `SIFn` does — the
-- | overlay merge replaces the null with the live JS closure.
scriptableToJson :: forall a. (a -> Json) -> Scriptable a -> Json
scriptableToJson f = case _ of
  SVal a -> f a
  SFn _ -> Json.jsonNull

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

-- | Optional scriptable-indexable field (#21). `SIFn` values serialize
-- | as `null`; the overlay merge replaces them with the real JS closure
-- | before Chart.js reads the config.
optSI :: forall a. String -> (a -> Json) -> Maybe (ScriptableIndexable a) -> Maybe (Tuple String Json)
optSI key f = opt key (scriptableIndexableToJson f)

-- | Optional scriptable (non-indexable) field (#22). Same null-for-SFn
-- | treatment as optSI.
optSc :: forall a. String -> (a -> Json) -> Maybe (Scriptable a) -> Maybe (Tuple String Json)
optSc key f = opt key (scriptableToJson f)
