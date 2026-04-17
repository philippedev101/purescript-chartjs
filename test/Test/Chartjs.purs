module Test.Chartjs where

import Prelude (Unit, bind, discard, map, negate, pure, show, unit, ($), (+), (/=), (<>), (==), (>>=))

import Chartjs (createChartAuto, updateChartAuto)
import Chartjs.Callbacks (Callbacks, buildOverlays, defaultCallbacks, defaultTooltipCallbacks, defaultScaleLifecycleCallbacks, hasCallbacks, hasOverlays, simpleInput, callbacksToForeign)
import Chartjs.Colors (extractDatasetOverlays, extractDatasetsDefaultsOverlay, pointStyleToForeign, indexablePointStyleToForeign, scriptableIndexableColorToForeign)
import Chartjs.Config (toChartJsConfig)
import Chartjs.FFI (ChartInstance, chartRegister, chartRegistry, chartUnregister, clearChart, getActiveElements, getChartByCanvasId, getChartByElement, getChartContext, getDataVisibility, getDatasetMeta, getElementsAtEventForMode, getSortedVisibleDatasetMetas, interactionOptionsToForeign, isPluginEnabled, isPointInArea, notifyPlugins, renderChart, resetChart, resizeChart, setActiveElements, toggleDataVisibility)
import Chartjs.Scriptable (hasScriptable, hasScriptableIndexable, scriptableIndexableToForeign, scriptableToForeign)
import Chartjs.Types (AnimationPropertySetting(..), AnimationSetting(..), AnimationType(..), AnimationValue(..), ArcBorderRadius(..), Axis(..), BarBorderRadius(..), BarBorderWidth(..), BarThickness(..), BorderAlign(..), BorderSkipped(..), CanvasGradient, CapStyle(..), ChartConfig, ChartType(..), Clip(..), Color(..), CubicInterpolationMode(..), Cutout(..), DataPoint(..), Easing(..), Fill(..), FontWeight(..), InflateAmount(..), PointLabelDisplay(..), Indexable(..), InteractionItem, InteractionMode(..), InteractionOptions, IsoWeekday(..), JoinStyle(..), Label(..), LineHeight(..), Padding(..), PointStyle(..), Position(..), ScaleMinMax(..), ScaleType(..), Scriptable(..), ScriptableContext, ScriptableIndexable(..), SpanGaps(..), Stacked(..), Stepped(..), TextAlign(..), TitleText(..), chartTypeToString, css, defaultAngleLinesConfig, defaultAnimationConfig, defaultAnimationPropertyConfig, defaultArcElementConfig, defaultBarElementConfig, defaultColorsPluginOptions, defaultConfig, defaultDataset, defaultDatasetDefaults, defaultDatasetsDefaults, defaultElementsConfig, defaultFont, defaultLineElementConfig, defaultGridConfig, defaultInteractionConfig, defaultInteractionOptions, defaultLegendConfig, defaultLegendLabelsConfig, defaultLegendTitleConfig, defaultOptions, defaultParsingConfig, defaultPluginsConfig, defaultPointElementConfig, defaultPointLabelsConfig, defaultScaleBorderConfig, defaultScaleConfig, defaultScaleTitleConfig, defaultTicksConfig, defaultTimeConfig, defaultTitleConfig, defaultTooltipConfig, defaultTransitionConfig, fromBubble, fromFloatingBar, fromNumbers, fromXY, fromXYString, perItem, pointStyleToString, psImage, scriptableFn, scriptableValue, siArray, siFn, siValue, single)
import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Array as Array
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), isJust, isNothing)
import Partial.Unsafe (unsafePartial)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign (Foreign, unsafeToForeign)
import Web.Event.Event (Event)
import Web.HTML.HTMLElement (HTMLElement)
import Web.HTML.HTMLImageElement (HTMLImageElement)
import Unsafe.Coerce (unsafeCoerce)
import Foreign.Object as Object
import Test.Assert (assertEqual, assertTrue', assertFalse)

runTests :: Effect Unit
runTests = do
  testChartTypeToString
  testDefaultConfig
  testDefaultDataset
  testDefaultOptions
  testToChartJsConfigBasic
  testToChartJsConfigWithTitle
  testDatasetOptionalFields
  testScalesGeneration
  testDataPoints
  testIndexable
  testFillStepped
  testAnimation
  testComprehensiveDataset
  testParsingConfig
  testColorToJson
  testColorIndexable
  testColorMultipleFields
  testColorEqShow
  testDefaultCallbacks
  testSimpleInput
  testHasOverlays
  testColorOverlayExtraction
  testDefaultParsingConfig
  testUpdateMode
  testChartOptionsGlobalDefaults
  testTooltipCallbacksComplete
  testLegendLabelCallbacks
  testAnimationTiers
  testAnimationCallbacks
  testTypeCorrections
  testScaleConfigCompleteness
  testScaleLifecycleCallbacks
  testNewDataPoints
  testParsingConfigKey
  testXYLabels
  testChartOptionsStructural
  testChartOptionsStructuralAdtVariants
  testChartOptionsStructuralDatasetsDefaults
  testChartOptionsStructuralSharedEncoder
  testChartOptionsStructuralCoexistence
  testFFISecondaryMethods
  testInteractionOptionsMarshaling
  testMiscMissingFields
  testPointStyleImage
  testDatasetAnimationOverrides
  testScaleMinMax
  testAutoChartHelpers
  testScriptableInfrastructure
  testScriptableDatasetColors
  testDatasetsDefaultsOverlays
  testScriptableRemainingProperties
  testDatalabelsPlugin
  testMixedCharts
  testChartOptionsScriptableColors
  testTooltipScriptableFields
  testScaleScriptableFields
  testElementScriptableFields
  testPhase8Gaps

testChartTypeToString :: Effect Unit
testChartTypeToString = do
  assertEqual { actual: chartTypeToString Line, expected: "line" }
  assertEqual { actual: chartTypeToString Bar, expected: "bar" }
  assertEqual { actual: chartTypeToString Pie, expected: "pie" }
  assertEqual { actual: chartTypeToString Doughnut, expected: "doughnut" }
  assertEqual { actual: chartTypeToString Radar, expected: "radar" }
  assertEqual { actual: chartTypeToString Scatter, expected: "scatter" }
  assertEqual { actual: chartTypeToString Bubble, expected: "bubble" }
  assertEqual { actual: chartTypeToString PolarArea, expected: "polarArea" }
  -- (#27) CustomType passthrough — wrapped string serializes verbatim
  assertEqual { actual: chartTypeToString (CustomType "candlestick"), expected: "candlestick" }
  assertEqual { actual: chartTypeToString (CustomType "financial"), expected: "financial" }
  -- Eq behavior across CustomType
  assertTrue' "CustomType eq same" (CustomType "x" == CustomType "x")
  assertFalse (CustomType "x" == CustomType "y")
  assertFalse (CustomType "line" == Line)  -- cross-constructor
  -- End-to-end through toChartJsConfig: a CustomType chartType should
  -- produce the exact string at "type" in the JSON config.
  let cfgCustom = defaultConfig { chartType = CustomType "my-derived-doughnut" }
  case Json.toObject (toChartJsConfig cfgCustom) >>= Object.lookup "type" >>= Json.toString of
    Nothing -> assertTrue' "type field present and string" false
    Just t -> assertEqual { actual: t, expected: "my-derived-doughnut" }

testDefaultConfig :: Effect Unit
testDefaultConfig = do
  let json = toChartJsConfig defaultConfig
  case Json.toObject json of
    Nothing -> assertTrue' "defaultConfig should produce an object" false
    Just obj -> do
      assertTrue' "should have type" (isJust (Object.lookup "type" obj))
      assertTrue' "should have data" (isJust (Object.lookup "data" obj))
      assertTrue' "should have options" (isJust (Object.lookup "options" obj))
      case Object.lookup "type" obj >>= Json.toString of
        Just t -> assertEqual { actual: t, expected: "bar" }
        Nothing -> assertTrue' "type should be a string" false

testDefaultDataset :: Effect Unit
testDefaultDataset = do
  assertEqual { actual: defaultDataset.label, expected: "" }
  assertEqual { actual: defaultDataset."data", expected: [] }
  assertEqual { actual: defaultDataset.backgroundColor, expected: Nothing }
  assertEqual { actual: defaultDataset.borderColor, expected: Nothing }
  assertEqual { actual: defaultDataset.borderWidth, expected: Nothing }
  assertEqual { actual: defaultDataset.fill, expected: Nothing }
  assertEqual { actual: defaultDataset.tension, expected: Nothing }
  assertEqual { actual: defaultDataset.pointRadius, expected: Nothing }
  -- Comprehensive fields should also be Nothing
  assertEqual { actual: defaultDataset.barPercentage, expected: Nothing }
  assertEqual { actual: defaultDataset.circumference, expected: Nothing }
  assertEqual { actual: defaultDataset.radius, expected: Nothing }

testDefaultOptions :: Effect Unit
testDefaultOptions = do
  assertEqual { actual: defaultOptions.responsive, expected: Nothing }
  assertEqual { actual: defaultOptions.maintainAspectRatio, expected: Nothing }
  assertTrue' "defaultOptions.plugins is Nothing" (isNothing defaultOptions.plugins)
  assertTrue' "defaultOptions.scales is Nothing" (isNothing defaultOptions.scales)
  assertEqual { actual: defaultOptions.animation, expected: Nothing }
  -- New fields default to Nothing
  assertEqual { actual: defaultOptions.color, expected: Nothing }
  assertEqual { actual: defaultOptions.font, expected: Nothing }
  assertEqual { actual: defaultOptions.backgroundColor, expected: Nothing }
  assertEqual { actual: defaultOptions.borderColor, expected: Nothing }
  assertEqual { actual: defaultOptions.hoverBackgroundColor, expected: Nothing }
  assertEqual { actual: defaultOptions.hoverBorderColor, expected: Nothing }
  assertEqual { actual: defaultOptions.hover, expected: Nothing }
  assertEqual { actual: defaultOptions.events, expected: Nothing }
  assertEqual { actual: defaultOptions.animations, expected: Nothing }
  assertEqual { actual: defaultOptions.transitions, expected: Nothing }

testToChartJsConfigBasic :: Effect Unit
testToChartJsConfigBasic = do
  let cfg = defaultConfig
        { chartType = Line
        , labels = [SingleLine "Jan", SingleLine "Feb"]
        , datasets = [ defaultDataset { label = "Sales", "data" = fromNumbers [10.0, 20.0] } ]
        }
  let json = toChartJsConfig cfg
  case Json.toObject json of
    Nothing -> assertTrue' "should be an object" false
    Just obj -> do
      case Object.lookup "type" obj >>= Json.toString of
        Just t -> assertEqual { actual: t, expected: "line" }
        Nothing -> assertTrue' "type should be line" false
      case Object.lookup "data" obj >>= Json.toObject of
        Nothing -> assertTrue' "should have data object" false
        Just dataObj -> do
          case Object.lookup "labels" dataObj >>= Json.toArray of
            Nothing -> assertTrue' "should have labels" false
            Just labels -> assertEqual { actual: map Json.toString labels, expected: [Just "Jan", Just "Feb"] }

testToChartJsConfigWithTitle :: Effect Unit
testToChartJsConfigWithTitle = do
  let cfg = defaultConfig
        { options = defaultOptions
            { plugins = Just defaultPluginsConfig
                { title = Just defaultTitleConfig
                    { display = Just true
                    , text = Just (TitleSingle "My Chart")
                    }
                , legend = Just defaultLegendConfig
                    { position = Just PosBottom }
                }
            }
        }
  let json = toChartJsConfig cfg
  case Json.toObject json of
    Nothing -> assertTrue' "should be an object" false
    Just obj -> do
      case Object.lookup "options" obj >>= Json.toObject of
        Nothing -> assertTrue' "should have options" false
        Just optObj -> do
          assertTrue' "should have plugins" (isJust (Object.lookup "plugins" optObj))
          case Object.lookup "plugins" optObj >>= Json.toObject of
            Nothing -> assertTrue' "plugins should be object" false
            Just pluginsObj -> do
              assertTrue' "should have title plugin" (isJust (Object.lookup "title" pluginsObj))
              assertTrue' "should have legend plugin" (isJust (Object.lookup "legend" pluginsObj))

testDatasetOptionalFields :: Effect Unit
testDatasetOptionalFields = do
  -- Dataset with no optional fields — JSON should only have "label" and "data"
  let json = toChartJsConfig (defaultConfig { datasets = [defaultDataset] })
  case Json.toObject json of
    Nothing -> assertTrue' "should be an object" false
    Just obj ->
      case Object.lookup "data" obj >>= Json.toObject of
        Nothing -> assertTrue' "should have data" false
        Just dataObj ->
          case Object.lookup "datasets" dataObj >>= Json.toArray of
            Nothing -> assertTrue' "should have datasets" false
            Just dss -> case dss of
              [ds] -> case Json.toObject ds of
                Nothing -> assertTrue' "dataset should be an object" false
                Just dsObj -> do
                  assertFalse (isJust (Object.lookup "backgroundColor" dsObj))
                  assertFalse (isJust (Object.lookup "borderColor" dsObj))
                  assertFalse (isJust (Object.lookup "fill" dsObj))
                  assertFalse (isJust (Object.lookup "tension" dsObj))
                  assertFalse (isJust (Object.lookup "barPercentage" dsObj))
                  assertTrue' "should have label" (isJust (Object.lookup "label" dsObj))
                  assertTrue' "should have data" (isJust (Object.lookup "data" dsObj))
              _ -> assertTrue' "should have exactly one dataset" false

  -- Dataset with some optional fields set
  let ds2 = defaultDataset
        { label = "Test"
        , "data" = fromNumbers [1.0, 2.0]
        , backgroundColor = siValue (css "#ff0000")
        , tension = Just 0.4
        }
  let json2 = toChartJsConfig (defaultConfig { datasets = [ds2] })
  case Json.toObject json2 of
    Nothing -> pure unit
    Just obj2 ->
      case Object.lookup "data" obj2 >>= Json.toObject of
        Nothing -> pure unit
        Just dataObj2 ->
          case Object.lookup "datasets" dataObj2 >>= Json.toArray of
            Nothing -> pure unit
            Just dss2 -> case dss2 of
              [d] -> case Json.toObject d of
                Nothing -> pure unit
                Just dsObj2 -> do
                  assertTrue' "should have backgroundColor" (isJust (Object.lookup "backgroundColor" dsObj2))
                  assertTrue' "should have tension" (isJust (Object.lookup "tension" dsObj2))
                  assertFalse (isJust (Object.lookup "fill" dsObj2))
              _ -> pure unit

testScalesGeneration :: Effect Unit
testScalesGeneration = do
  let cfg = defaultConfig
        { options = defaultOptions
            { scales = Just $ Object.fromFoldable
                [ Tuple "x" $ defaultScaleConfig
                    { stacked = Just StackedTrue
                    , title = Just defaultScaleTitleConfig
                        { display = Just true
                        , text = Just (TitleSingle "Month")
                        }
                    }
                , Tuple "y" $ defaultScaleConfig
                    { beginAtZero = Just true
                    , title = Just defaultScaleTitleConfig
                        { display = Just true
                        , text = Just (TitleSingle "Amount")
                        }
                    }
                ]
            }
        }
  let json = toChartJsConfig cfg
  case Json.toObject json of
    Nothing -> assertTrue' "should be an object" false
    Just obj ->
      case Object.lookup "options" obj >>= Json.toObject of
        Nothing -> assertTrue' "should have options" false
        Just optObj -> do
          assertTrue' "should have scales" (isJust (Object.lookup "scales" optObj))
          case Object.lookup "scales" optObj >>= Json.toObject of
            Nothing -> assertTrue' "scales should be object" false
            Just scalesObj -> do
              assertTrue' "should have x scale" (isJust (Object.lookup "x" scalesObj))
              assertTrue' "should have y scale" (isJust (Object.lookup "y" scalesObj))

  -- No scales when not set
  let json2 = toChartJsConfig defaultConfig
  case Json.toObject json2 of
    Nothing -> pure unit
    Just obj2 ->
      case Object.lookup "options" obj2 >>= Json.toObject of
        Nothing -> pure unit
        Just optObj2 ->
          assertFalse (isJust (Object.lookup "scales" optObj2))

testDataPoints :: Effect Unit
testDataPoints = do
  -- Number data points
  let ds1 = defaultDataset { "data" = fromNumbers [1.0, 2.0, 3.0] }
  let json1 = toChartJsConfig (defaultConfig { datasets = [ds1] })
  case getFirstDatasetData json1 of
    Nothing -> assertTrue' "should have data array" false
    Just arr -> assertEqual { actual: map Json.toNumber arr, expected: [Just 1.0, Just 2.0, Just 3.0] }

  -- XY data points
  let ds2 = defaultDataset { "data" = fromXY [Tuple 1.0 2.0, Tuple 3.0 4.0] }
  let json2 = toChartJsConfig (defaultConfig { datasets = [ds2] })
  case getFirstDatasetData json2 of
    Nothing -> assertTrue' "should have xy data" false
    Just arr -> do
      assertEqual { actual: map Json.isObject arr, expected: [true, true] }

  -- Null data points
  let ds3 = defaultDataset { "data" = [Value 1.0, Null, Value 3.0] }
  let json3 = toChartJsConfig (defaultConfig { datasets = [ds3] })
  case getFirstDatasetData json3 of
    Nothing -> assertTrue' "should have null data" false
    Just arr -> do
      assertTrue' "first should be number" (isJust (Json.toNumber (unsafeIndex arr 0)))
      assertTrue' "second should be null" (Json.isNull (unsafeIndex arr 1))
      assertTrue' "third should be number" (isJust (Json.toNumber (unsafeIndex arr 2)))

  -- Bubble data points
  let ds4 = defaultDataset { "data" = fromBubble [{ x: 1.0, y: 2.0, r: 5.0 }] }
  let json4 = toChartJsConfig (defaultConfig { datasets = [ds4] })
  case getFirstDatasetData json4 of
    Nothing -> assertTrue' "should have bubble data" false
    Just arr -> case arr of
      [p] -> case Json.toObject p of
        Nothing -> assertTrue' "bubble point should be object" false
        Just obj -> do
          assertTrue' "should have x" (isJust (Object.lookup "x" obj))
          assertTrue' "should have y" (isJust (Object.lookup "y" obj))
          assertTrue' "should have r" (isJust (Object.lookup "r" obj))
      _ -> assertTrue' "should have one bubble point" false

testIndexable :: Effect Unit
testIndexable = do
  -- Single color → JSON string
  let ds1 = defaultDataset { backgroundColor = siValue (css "#ff0000") }
  let json1 = toChartJsConfig (defaultConfig { datasets = [ds1] })
  case getFirstDatasetField "backgroundColor" json1 of
    Nothing -> assertTrue' "should have backgroundColor" false
    Just bg -> assertTrue' "single color should be string" (isJust (Json.toString bg))

  -- PerItem colors → JSON array
  let ds2 = defaultDataset { backgroundColor = siArray [css "#ff0000", css "#00ff00"] }
  let json2 = toChartJsConfig (defaultConfig { datasets = [ds2] })
  case getFirstDatasetField "backgroundColor" json2 of
    Nothing -> assertTrue' "should have backgroundColor" false
    Just bg -> assertTrue' "perItem colors should be array" (isJust (Json.toArray bg))

testFillStepped :: Effect Unit
testFillStepped = do
  -- Fill disabled → false
  let ds1 = defaultDataset { fill = Just (SVal FillDisabled) }
  case getFirstDatasetField "fill" (toChartJsConfig (defaultConfig { datasets = [ds1] })) of
    Nothing -> assertTrue' "should have fill" false
    Just f -> assertTrue' "FillDisabled should be false" (Json.toBoolean f == Just false)

  -- Fill origin → "origin"
  let ds2 = defaultDataset { fill = Just (SVal FillOrigin) }
  case getFirstDatasetField "fill" (toChartJsConfig (defaultConfig { datasets = [ds2] })) of
    Nothing -> assertTrue' "should have fill" false
    Just f -> assertEqual { actual: Json.toString f, expected: Just "origin" }

  -- Stepped before → "before"
  let ds3 = defaultDataset { stepped = Just SteppedBefore }
  case getFirstDatasetField "stepped" (toChartJsConfig (defaultConfig { datasets = [ds3] })) of
    Nothing -> assertTrue' "should have stepped" false
    Just s -> assertEqual { actual: Json.toString s, expected: Just "before" }

  -- Stepped false → false
  let ds4 = defaultDataset { stepped = Just SteppedFalse }
  case getFirstDatasetField "stepped" (toChartJsConfig (defaultConfig { datasets = [ds4] })) of
    Nothing -> assertTrue' "should have stepped" false
    Just s -> assertTrue' "SteppedFalse should be false" (Json.toBoolean s == Just false)

testAnimation :: Effect Unit
testAnimation = do
  -- Animation disabled → false
  let cfg1 = defaultConfig { options = defaultOptions { animation = Just AnimationDisabled } }
  case Json.toObject (toChartJsConfig cfg1) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "animation" of
    Nothing -> assertTrue' "should have animation" false
    Just a -> assertTrue' "AnimationDisabled should be false" (Json.toBoolean a == Just false)

  -- Animation enabled → object
  let cfg2 = defaultConfig
        { options = defaultOptions
            { animation = Just (AnimationEnabled (defaultAnimationConfig { duration = Just 500.0 })) }
        }
  case Json.toObject (toChartJsConfig cfg2) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "animation" >>= Json.toObject of
    Nothing -> assertTrue' "should have animation object" false
    Just aObj -> do
      case Object.lookup "duration" aObj >>= Json.toNumber of
        Just d -> assertEqual { actual: d, expected: 500.0 }
        Nothing -> assertTrue' "should have duration" false

testComprehensiveDataset :: Effect Unit
testComprehensiveDataset = do
  -- Test a comprehensive dataset with bar-specific and point-specific fields
  let ds = defaultDataset
        { label = "Revenue"
        , "data" = fromNumbers [100.0, 200.0, 150.0]
        , backgroundColor = siArray [css "#4CAF50", css "#2196F3", css "#FF9800"]
        , borderWidth = siValue (BarBorderWidthUniform 2.0)
        , barPercentage = Just 0.9
        , borderRadius = siValue (BarBorderRadiusUniform 4.0)
        , borderSkipped = siValue BSBottom
        }
  let json = toChartJsConfig (defaultConfig { datasets = [ds] })
  case getFirstDataset json of
    Nothing -> assertTrue' "should have dataset" false
    Just dsObj -> do
      assertTrue' "has barPercentage" (isJust (Object.lookup "barPercentage" dsObj))
      assertTrue' "has borderRadius" (isJust (Object.lookup "borderRadius" dsObj))
      assertTrue' "has borderSkipped" (isJust (Object.lookup "borderSkipped" dsObj))
      assertTrue' "has borderWidth" (isJust (Object.lookup "borderWidth" dsObj))
      case Object.lookup "barPercentage" dsObj >>= Json.toNumber of
        Just bp -> assertEqual { actual: bp, expected: 0.9 }
        Nothing -> assertTrue' "barPercentage should be number" false

testParsingConfig :: Effect Unit
testParsingConfig = do
  -- Parsing disabled (both keys Nothing) → parsing: false
  let ds1 = defaultDataset
        { "data" = fromNumbers [1.0]
        , parsing = Just { xAxisKey: Nothing, yAxisKey: Nothing, key: Nothing }
        }
  case getFirstDatasetField "parsing" (toChartJsConfig (defaultConfig { datasets = [ds1] })) of
    Nothing -> assertTrue' "should have parsing field" false
    Just p -> assertTrue' "empty parsing should be false" (Json.toBoolean p == Just false)

  -- Parsing with keys
  let ds2 = defaultDataset
        { "data" = fromNumbers [1.0]
        , parsing = Just { xAxisKey: Just "date", yAxisKey: Just "value", key: Nothing }
        }
  case getFirstDatasetField "parsing" (toChartJsConfig (defaultConfig { datasets = [ds2] })) of
    Nothing -> assertTrue' "should have parsing field" false
    Just p -> case Json.toObject p of
      Nothing -> assertTrue' "parsing with keys should be object" false
      Just obj -> do
        assertEqual { actual: Object.lookup "xAxisKey" obj >>= Json.toString, expected: Just "date" }
        assertEqual { actual: Object.lookup "yAxisKey" obj >>= Json.toString, expected: Just "value" }

  -- Parsing with only xAxisKey
  let ds3 = defaultDataset
        { "data" = fromNumbers [1.0]
        , parsing = Just { xAxisKey: Just "ts", yAxisKey: Nothing, key: Nothing }
        }
  case getFirstDatasetField "parsing" (toChartJsConfig (defaultConfig { datasets = [ds3] })) of
    Nothing -> assertTrue' "should have parsing field" false
    Just p -> case Json.toObject p of
      Nothing -> assertTrue' "partial parsing should be object" false
      Just obj -> do
        assertEqual { actual: Object.lookup "xAxisKey" obj >>= Json.toString, expected: Just "ts" }
        assertFalse (isJust (Object.lookup "yAxisKey" obj))

  -- No parsing set → field absent
  assertFalse (isJust (getFirstDatasetField "parsing" (toChartJsConfig (defaultConfig { datasets = [defaultDataset] }))))

testColorToJson :: Effect Unit
testColorToJson = do
  -- CSSColor → JSON string with correct value
  let ds1 = defaultDataset { backgroundColor = siValue (css "#ff0000") }
  case getFirstDatasetField "backgroundColor" (toChartJsConfig (defaultConfig { datasets = [ds1] })) of
    Nothing -> assertTrue' "should have backgroundColor" false
    Just bg -> assertEqual { actual: Json.toString bg, expected: Just "#ff0000" }

  -- CSSColor via borderColor
  let ds2 = defaultDataset { borderColor = siValue (css "rgba(0,0,0,0.5)") }
  case getFirstDatasetField "borderColor" (toChartJsConfig (defaultConfig { datasets = [ds2] })) of
    Nothing -> assertTrue' "should have borderColor" false
    Just bc -> assertEqual { actual: Json.toString bc, expected: Just "rgba(0,0,0,0.5)" }

testColorIndexable :: Effect Unit
testColorIndexable = do
  -- Single CSS color → scalar JSON string
  let ds1 = defaultDataset { backgroundColor = siValue (css "#abc") }
  case getFirstDatasetField "backgroundColor" (toChartJsConfig (defaultConfig { datasets = [ds1] })) of
    Nothing -> assertTrue' "should have backgroundColor" false
    Just bg -> do
      assertTrue' "single CSSColor should be string" (isJust (Json.toString bg))
      assertEqual { actual: Json.toString bg, expected: Just "#abc" }

  -- PerItem CSS colors → JSON array of strings
  let ds2 = defaultDataset { backgroundColor = siArray [css "red", css "green", css "blue"] }
  case getFirstDatasetField "backgroundColor" (toChartJsConfig (defaultConfig { datasets = [ds2] })) of
    Nothing -> assertTrue' "should have backgroundColor" false
    Just bg -> case Json.toArray bg of
      Nothing -> assertTrue' "perItem CSSColors should be array" false
      Just arr -> do
        assertEqual { actual: map Json.toString arr, expected: [Just "red", Just "green", Just "blue"] }

  -- Nothing → absent from JSON
  assertFalse (isJust (getFirstDatasetField "backgroundColor" (toChartJsConfig (defaultConfig { datasets = [defaultDataset] }))))

testColorMultipleFields :: Effect Unit
testColorMultipleFields = do
  -- Multiple color fields on the same dataset
  let ds = defaultDataset
        { backgroundColor = siValue (css "#bg")
        , borderColor = siValue (css "#border")
        , hoverBackgroundColor = siValue (css "#hoverBg")
        , pointBackgroundColor = siArray [css "#p1", css "#p2"]
        }
  let json = toChartJsConfig (defaultConfig { datasets = [ds] })
  case getFirstDataset json of
    Nothing -> assertTrue' "should have dataset" false
    Just dsObj -> do
      assertEqual { actual: Object.lookup "backgroundColor" dsObj >>= Json.toString, expected: Just "#bg" }
      assertEqual { actual: Object.lookup "borderColor" dsObj >>= Json.toString, expected: Just "#border" }
      assertEqual { actual: Object.lookup "hoverBackgroundColor" dsObj >>= Json.toString, expected: Just "#hoverBg" }
      assertTrue' "pointBackgroundColor should be array" (isJust (Object.lookup "pointBackgroundColor" dsObj >>= Json.toArray))

testColorEqShow :: Effect Unit
testColorEqShow = do
  -- Eq: same CSS colors are equal
  assertTrue' "same CSSColor should be equal" (css "red" == css "red")
  -- Eq: different CSS colors are not equal
  assertFalse (css "red" == css "blue")
  -- Eq: CSSColor Nothing wrapping
  assertEqual { actual: siValue (css "red"), expected: siValue (css "red") }
  -- Show
  assertTrue' "CSSColor show" (show (css "red") == "(CSSColor \"red\")")

testDefaultCallbacks :: Effect Unit
testDefaultCallbacks = do
  -- All fields are Nothing → hasCallbacks returns false
  assertFalse (hasCallbacks defaultCallbacks)

  -- Verify individual fields are Nothing via isNothing
  assertTrue' "onClick should be Nothing" (isNothing defaultCallbacks.onClick)
  assertTrue' "onHover should be Nothing" (isNothing defaultCallbacks.onHover)
  assertTrue' "onResize should be Nothing" (isNothing defaultCallbacks.onResize)
  assertTrue' "animationOnProgress should be Nothing" (isNothing defaultCallbacks.animationOnProgress)
  assertTrue' "animationOnComplete should be Nothing" (isNothing defaultCallbacks.animationOnComplete)
  assertTrue' "tooltipCallbacks should be Nothing" (isNothing defaultCallbacks.tooltipCallbacks)
  assertTrue' "tooltipExternal should be Nothing" (isNothing defaultCallbacks.tooltipExternal)
  assertTrue' "tooltipFilter should be Nothing" (isNothing defaultCallbacks.tooltipFilter)
  assertTrue' "tooltipItemSort should be Nothing" (isNothing defaultCallbacks.tooltipItemSort)
  assertTrue' "legendOnClick should be Nothing" (isNothing defaultCallbacks.legendOnClick)
  assertTrue' "legendOnHover should be Nothing" (isNothing defaultCallbacks.legendOnHover)
  assertTrue' "legendOnLeave should be Nothing" (isNothing defaultCallbacks.legendOnLeave)
  assertTrue' "legendLabelsFilter should be Nothing" (isNothing defaultCallbacks.legendLabelsFilter)
  assertTrue' "legendLabelsSort should be Nothing" (isNothing defaultCallbacks.legendLabelsSort)
  assertTrue' "legendGenerateLabels should be Nothing" (isNothing defaultCallbacks.legendGenerateLabels)
  assertTrue' "tickCallbacks should be Nothing" (isNothing defaultCallbacks.tickCallbacks)
  assertTrue' "scaleCallbacks should be Nothing" (isNothing defaultCallbacks.scaleCallbacks)

  -- Setting one field makes hasCallbacks true
  let fakeCallback = unsafeCoerce (\_ _ _ -> pure unit :: Effect Unit)
  assertTrue' "hasCallbacks with onClick" (hasCallbacks (defaultCallbacks { onClick = Just fakeCallback }))

testSimpleInput :: Effect Unit
testSimpleInput = do
  let input = simpleInput defaultConfig
  assertEqual { actual: input.config.chartType, expected: Bar }
  assertEqual { actual: input.config.labels, expected: [] }
  assertFalse (hasCallbacks input.callbacks)
  -- simpleInput defaults updateMode to "none" (suppress animation on updates)
  assertEqual { actual: input.updateMode, expected: Just "none" }

testHasOverlays :: Effect Unit
testHasOverlays = do
  -- No callbacks, all CSS colors → no overlays needed
  assertFalse (hasOverlays defaultCallbacks defaultConfig)

  -- No callbacks, CSS color dataset → no overlays
  let cfgCss = defaultConfig
        { datasets = [ defaultDataset { backgroundColor = siValue (css "#fff") } ] }
  assertFalse (hasOverlays defaultCallbacks cfgCss)

  -- Has callbacks → has overlays
  let fakeCallback = unsafeCoerce (\_ _ _ -> pure unit :: Effect Unit)
  let cbWithClick = defaultCallbacks { onClick = Just fakeCallback }
  assertTrue' "callbacks should trigger hasOverlays" (hasOverlays cbWithClick defaultConfig)

testColorOverlayExtraction :: Effect Unit
testColorOverlayExtraction = do
  -- All CSS colors → Nothing (no overlay needed)
  let ds1 = defaultDataset
        { backgroundColor = siValue (css "#fff")
        , borderColor = siArray [css "red", css "blue"]
        }
  assertTrue' "all CSS should yield no overlay" (isNothing (extractDatasetOverlays [ds1]))

  -- Empty dataset → Nothing
  assertTrue' "empty datasets should yield no overlay" (isNothing (extractDatasetOverlays []))

  -- No color fields → Nothing
  assertTrue' "no color fields should yield no overlay" (isNothing (extractDatasetOverlays [defaultDataset]))

  -- Multiple all-CSS datasets → Nothing
  let ds2 = defaultDataset { backgroundColor = siValue (css "green") }
  let ds3 = defaultDataset { borderColor = siArray [css "a", css "b"] }
  assertTrue' "multiple all-CSS datasets should yield no overlay" (isNothing (extractDatasetOverlays [ds2, ds3]))

testUpdateMode :: Effect Unit
testUpdateMode = do
  -- simpleInput defaults to "none"
  let input = simpleInput defaultConfig
  assertEqual { actual: input.updateMode, expected: Just "none" }

  -- Can override to Nothing for default animation
  let animated = input { updateMode = Nothing }
  assertEqual { actual: animated.updateMode, expected: (Nothing :: Maybe String) }

  -- Can set custom mode
  let custom = input { updateMode = Just "active" }
  assertEqual { actual: custom.updateMode, expected: Just "active" }

  -- Can construct ComponentInput directly with any mode
  let direct =
        { config: defaultConfig
        , callbacks: defaultCallbacks
        , updateMode: Just "resize"
        }
  assertEqual { actual: direct.updateMode, expected: Just "resize" }

testChartOptionsGlobalDefaults :: Effect Unit
testChartOptionsGlobalDefaults = do
  -- Global color, font, backgroundColor, borderColor serialize correctly
  let cfg = defaultConfig
        { options = defaultOptions
            { color = Just (SVal (css "#333"))
            , font = Just (defaultFont { size = Just 14.0, family = Just "Arial" })
            , backgroundColor = siValue (css "rgba(0,0,0,0.1)")
            , borderColor = siValue (css "rgba(0,0,0,0.2)")
            , hoverBackgroundColor = siValue (css "blue")
            , hoverBorderColor = siValue (css "red")
            }
        }
  let json = toChartJsConfig cfg
  case Json.toObject json >>= Object.lookup "options" >>= Json.toObject of
    Nothing -> assertTrue' "should have options object" false
    Just opts -> do
      assertEqual { actual: Object.lookup "color" opts >>= Json.toString, expected: Just "#333" }
      assertEqual { actual: Object.lookup "backgroundColor" opts >>= Json.toString, expected: Just "rgba(0,0,0,0.1)" }
      assertEqual { actual: Object.lookup "borderColor" opts >>= Json.toString, expected: Just "rgba(0,0,0,0.2)" }
      assertEqual { actual: Object.lookup "hoverBackgroundColor" opts >>= Json.toString, expected: Just "blue" }
      assertEqual { actual: Object.lookup "hoverBorderColor" opts >>= Json.toString, expected: Just "red" }
      -- font is an object
      case Object.lookup "font" opts >>= Json.toObject of
        Nothing -> assertTrue' "should have font object" false
        Just fontObj -> do
          assertEqual { actual: Object.lookup "size" fontObj >>= Json.toNumber, expected: Just 14.0 }
          assertEqual { actual: Object.lookup "family" fontObj >>= Json.toString, expected: Just "Arial" }

  -- hover serializes as interaction config
  let cfg2 = defaultConfig
        { options = defaultOptions
            { hover = Just (defaultInteractionConfig { mode = Just IMNearest, intersect = Just true })
            }
        }
  case Json.toObject (toChartJsConfig cfg2) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "hover" >>= Json.toObject of
    Nothing -> assertTrue' "should have hover object" false
    Just hoverObj -> do
      assertEqual { actual: Object.lookup "mode" hoverObj >>= Json.toString, expected: Just "nearest" }
      assertEqual { actual: Object.lookup "intersect" hoverObj >>= Json.toBoolean, expected: Just true }

  -- events serializes as string array
  let cfg3 = defaultConfig
        { options = defaultOptions
            { events = Just ["click", "mousemove"]
            }
        }
  case Json.toObject (toChartJsConfig cfg3) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "events" >>= Json.toArray of
    Nothing -> assertTrue' "should have events array" false
    Just evts -> do
      assertEqual { actual: map Json.toString evts, expected: [Just "click", Just "mousemove"] }

  -- Nothing fields are omitted from JSON
  let cfg4 = defaultConfig
        { options = defaultOptions { color = Nothing, hover = Nothing, events = Nothing }
        }
  case Json.toObject (toChartJsConfig cfg4) >>= Object.lookup "options" >>= Json.toObject of
    Nothing -> assertTrue' "should have options" false
    Just opts4 -> do
      assertTrue' "color should be omitted" (isNothing (Object.lookup "color" opts4))
      assertTrue' "hover should be omitted" (isNothing (Object.lookup "hover" opts4))
      assertTrue' "events should be omitted" (isNothing (Object.lookup "events" opts4))

  -- Empty events array serializes as []
  let cfg5 = defaultConfig { options = defaultOptions { events = Just [] } }
  case Json.toObject (toChartJsConfig cfg5) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "events" >>= Json.toArray of
    Nothing -> assertTrue' "should have empty events array" false
    Just evts5 -> assertTrue' "events array should be empty" (Array.null evts5)

  -- hover and interaction can coexist
  let cfg6 = defaultConfig
        { options = defaultOptions
            { interaction = Just (defaultInteractionConfig { mode = Just IMIndex })
            , hover = Just (defaultInteractionConfig { mode = Just IMPoint })
            }
        }
  case Json.toObject (toChartJsConfig cfg6) >>= Object.lookup "options" >>= Json.toObject of
    Nothing -> assertTrue' "should have options" false
    Just opts6 -> do
      case Object.lookup "interaction" opts6 >>= Json.toObject >>= Object.lookup "mode" >>= Json.toString of
        Nothing -> assertTrue' "should have interaction.mode" false
        Just m -> assertEqual { actual: m, expected: "index" }
      case Object.lookup "hover" opts6 >>= Json.toObject >>= Object.lookup "mode" >>= Json.toString of
        Nothing -> assertTrue' "should have hover.mode" false
        Just m -> assertEqual { actual: m, expected: "point" }

  -- Font with all Nothing fields produces an empty object (not omitted)
  let cfg7 = defaultConfig { options = defaultOptions { font = Just defaultFont } }
  case Json.toObject (toChartJsConfig cfg7) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "font" >>= Json.toObject of
    Nothing -> assertTrue' "should have font object even if all fields Nothing" false
    Just fontObj7 -> assertEqual { actual: Object.keys fontObj7, expected: [] }

testLegendLabelCallbacks :: Effect Unit
testLegendLabelCallbacks = do
  -- hasCallbacks detects each legend label callback individually
  let fakeFilter = unsafeCoerce (\_ _ -> true)
  assertTrue' "hasCallbacks with legendLabelsFilter"
    (hasCallbacks (defaultCallbacks { legendLabelsFilter = Just fakeFilter }))

  let fakeSort = unsafeCoerce (\_ _ _ -> 0)
  assertTrue' "hasCallbacks with legendLabelsSort"
    (hasCallbacks (defaultCallbacks { legendLabelsSort = Just fakeSort }))

  let fakeGenerate = unsafeCoerce (\_ -> [])
  assertTrue' "hasCallbacks with legendGenerateLabels"
    (hasCallbacks (defaultCallbacks { legendGenerateLabels = Just fakeGenerate }))

  -- callbacksToForeign includes legend label callback keys at top level
  let cbWithFilter = defaultCallbacks { legendLabelsFilter = Just fakeFilter }
  let obj1 = unsafeCoerce (callbacksToForeign cbWithFilter) :: Object.Object Foreign
  assertTrue' "should have legendLabelsFilter" (isJust (Object.lookup "legendLabelsFilter" obj1))
  assertTrue' "legendLabelsSort absent when not set" (isNothing (Object.lookup "legendLabelsSort" obj1))

  let cbWithSort = defaultCallbacks { legendLabelsSort = Just fakeSort }
  let obj2 = unsafeCoerce (callbacksToForeign cbWithSort) :: Object.Object Foreign
  assertTrue' "should have legendLabelsSort" (isJust (Object.lookup "legendLabelsSort" obj2))

  let cbWithGenerate = defaultCallbacks { legendGenerateLabels = Just fakeGenerate }
  let obj3 = unsafeCoerce (callbacksToForeign cbWithGenerate) :: Object.Object Foreign
  assertTrue' "should have legendGenerateLabels" (isJust (Object.lookup "legendGenerateLabels" obj3))

  -- All three coexist
  let cbAll = defaultCallbacks
        { legendLabelsFilter = Just fakeFilter
        , legendLabelsSort = Just fakeSort
        , legendGenerateLabels = Just fakeGenerate
        }
  let obj4 = unsafeCoerce (callbacksToForeign cbAll) :: Object.Object Foreign
  assertTrue' "all: legendLabelsFilter" (isJust (Object.lookup "legendLabelsFilter" obj4))
  assertTrue' "all: legendLabelsSort" (isJust (Object.lookup "legendLabelsSort" obj4))
  assertTrue' "all: legendGenerateLabels" (isJust (Object.lookup "legendGenerateLabels" obj4))

  -- Legend label callbacks coexist with legend event callbacks
  let fakeEvent = unsafeCoerce (\_ _ _ -> pure unit :: Effect Unit)
  let cbMixed = defaultCallbacks
        { legendOnClick = Just fakeEvent
        , legendLabelsFilter = Just fakeFilter
        }
  let obj5 = unsafeCoerce (callbacksToForeign cbMixed) :: Object.Object Foreign
  assertTrue' "mixed: legendOnClick" (isJust (Object.lookup "legendOnClick" obj5))
  assertTrue' "mixed: legendLabelsFilter" (isJust (Object.lookup "legendLabelsFilter" obj5))

testTooltipCallbacksComplete :: Effect Unit
testTooltipCallbacksComplete = do
  -- defaultTooltipCallbacks has all 14 fields as Nothing
  let tc = defaultTooltipCallbacks
  assertTrue' "label" (isNothing tc.label)
  assertTrue' "title" (isNothing tc.title)
  assertTrue' "footer" (isNothing tc.footer)
  assertTrue' "beforeTitle" (isNothing tc.beforeTitle)
  assertTrue' "afterTitle" (isNothing tc.afterTitle)
  assertTrue' "beforeBody" (isNothing tc.beforeBody)
  assertTrue' "afterBody" (isNothing tc.afterBody)
  assertTrue' "beforeLabel" (isNothing tc.beforeLabel)
  assertTrue' "afterLabel" (isNothing tc.afterLabel)
  assertTrue' "beforeFooter" (isNothing tc.beforeFooter)
  assertTrue' "afterFooter" (isNothing tc.afterFooter)
  assertTrue' "labelColor" (isNothing tc.labelColor)
  assertTrue' "labelTextColor" (isNothing tc.labelTextColor)
  assertTrue' "labelPointStyle" (isNothing tc.labelPointStyle)

  -- hasCallbacks detects tooltipExternal
  let fakeExternal = unsafeCoerce (\_ -> pure unit :: Effect Unit)
  assertTrue' "hasCallbacks with tooltipExternal"
    (hasCallbacks (defaultCallbacks { tooltipExternal = Just fakeExternal }))

  -- hasCallbacks detects tooltipFilter (4 args: item, index, array, data)
  let fakeFilter = unsafeCoerce (\_ _ _ _ -> true)
  assertTrue' "hasCallbacks with tooltipFilter"
    (hasCallbacks (defaultCallbacks { tooltipFilter = Just fakeFilter }))

  -- hasCallbacks detects tooltipItemSort (3 args: a, b, data)
  let fakeSort = unsafeCoerce (\_ _ _ -> 0)
  assertTrue' "hasCallbacks with tooltipItemSort"
    (hasCallbacks (defaultCallbacks { tooltipItemSort = Just fakeSort }))

  -- tooltipCallbacks with only new fields triggers hasCallbacks
  let fakeLabel = unsafeCoerce (\_ -> "text")
  let tcWithBefore = defaultTooltipCallbacks { beforeTitle = Just fakeLabel }
  assertTrue' "hasCallbacks with tooltipCallbacks.beforeTitle"
    (hasCallbacks (defaultCallbacks { tooltipCallbacks = Just tcWithBefore }))

  -- callbacksToForeign includes new tooltip callback keys
  let tcWithMultiple = defaultTooltipCallbacks
        { beforeTitle = Just fakeLabel
        , afterLabel = Just (unsafeCoerce (\_ -> "after"))
        , labelColor = Just (unsafeCoerce (\_ -> unsafeToForeign {}))
        }
  let cbWithTc = defaultCallbacks { tooltipCallbacks = Just tcWithMultiple }
  let foreignObj = callbacksToForeign cbWithTc
  -- The Foreign should be an object containing "tooltipCallbacks" key
  case Object.lookup "tooltipCallbacks" (unsafeCoerce foreignObj :: Object.Object Foreign) of
    Nothing -> assertTrue' "should have tooltipCallbacks in foreign" false
    Just tcForeign -> do
      let tcObj = unsafeCoerce tcForeign :: Object.Object Foreign
      assertTrue' "should have beforeTitle" (isJust (Object.lookup "beforeTitle" tcObj))
      assertTrue' "should have afterLabel" (isJust (Object.lookup "afterLabel" tcObj))
      assertTrue' "should have labelColor" (isJust (Object.lookup "labelColor" tcObj))
      -- Original keys not set should be absent
      assertTrue' "label should be absent" (isNothing (Object.lookup "label" tcObj))

  -- callbacksToForeign includes tooltipExternal at top level
  let cbWithExternal = defaultCallbacks { tooltipExternal = Just fakeExternal }
  let foreignObj2 = callbacksToForeign cbWithExternal
  let obj2 = unsafeCoerce foreignObj2 :: Object.Object Foreign
  assertTrue' "should have tooltipExternal in foreign" (isJust (Object.lookup "tooltipExternal" obj2))
  assertTrue' "should have tooltipFilter absent" (isNothing (Object.lookup "tooltipFilter" obj2))

  -- callbacksToForeign includes tooltipFilter at top level
  let cbWithFilter = defaultCallbacks { tooltipFilter = Just fakeFilter }
  let obj3 = unsafeCoerce (callbacksToForeign cbWithFilter) :: Object.Object Foreign
  assertTrue' "should have tooltipFilter in foreign" (isJust (Object.lookup "tooltipFilter" obj3))
  assertTrue' "should have tooltipExternal absent" (isNothing (Object.lookup "tooltipExternal" obj3))

  -- callbacksToForeign includes tooltipItemSort at top level
  let cbWithSort = defaultCallbacks { tooltipItemSort = Just fakeSort }
  let obj4 = unsafeCoerce (callbacksToForeign cbWithSort) :: Object.Object Foreign
  assertTrue' "should have tooltipItemSort in foreign" (isJust (Object.lookup "tooltipItemSort" obj4))

  -- All three tooltip functions coexist
  let cbWithAll = defaultCallbacks
        { tooltipExternal = Just fakeExternal
        , tooltipFilter = Just fakeFilter
        , tooltipItemSort = Just fakeSort
        }
  let obj5 = unsafeCoerce (callbacksToForeign cbWithAll) :: Object.Object Foreign
  assertTrue' "all three: tooltipExternal" (isJust (Object.lookup "tooltipExternal" obj5))
  assertTrue' "all three: tooltipFilter" (isJust (Object.lookup "tooltipFilter" obj5))
  assertTrue' "all three: tooltipItemSort" (isJust (Object.lookup "tooltipItemSort" obj5))

  -- tooltipCallbacks and tooltip functions coexist
  let cbWithBoth = defaultCallbacks
        { tooltipCallbacks = Just (defaultTooltipCallbacks { label = Just (unsafeCoerce (\_ -> "text")) })
        , tooltipExternal = Just fakeExternal
        }
  let obj6 = unsafeCoerce (callbacksToForeign cbWithBoth) :: Object.Object Foreign
  assertTrue' "both: tooltipCallbacks present" (isJust (Object.lookup "tooltipCallbacks" obj6))
  assertTrue' "both: tooltipExternal present" (isJust (Object.lookup "tooltipExternal" obj6))

testAnimationTiers :: Effect Unit
testAnimationTiers = do
  -- Tier 1: extended AnimationConfig with from/to/type/properties
  let cfg1 = defaultConfig
        { options = defaultOptions
            { animation = Just (AnimationEnabled (defaultAnimationConfig
                { duration = Just 500.0
                , from = Just (AVNumber 0.0)
                , to = Just (AVNumber 1.0)
                , "type" = Just ATNumber
                , properties = Just ["x", "y"]
                , animateRotate = Just true
                , animateScale = Just false
                }))
            }
        }
  case Json.toObject (toChartJsConfig cfg1) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "animation" >>= Json.toObject of
    Nothing -> assertTrue' "should have animation object" false
    Just aObj -> do
      assertEqual { actual: Object.lookup "duration" aObj >>= Json.toNumber, expected: Just 500.0 }
      assertEqual { actual: Object.lookup "from" aObj >>= Json.toNumber, expected: Just 0.0 }
      assertEqual { actual: Object.lookup "to" aObj >>= Json.toNumber, expected: Just 1.0 }
      assertEqual { actual: Object.lookup "type" aObj >>= Json.toString, expected: Just "number" }
      case Object.lookup "properties" aObj >>= Json.toArray of
        Nothing -> assertTrue' "should have properties array" false
        Just ps -> assertEqual { actual: map Json.toString ps, expected: [Just "x", Just "y"] }
      assertEqual { actual: Object.lookup "animateRotate" aObj >>= Json.toBoolean, expected: Just true }
      assertEqual { actual: Object.lookup "animateScale" aObj >>= Json.toBoolean, expected: Just false }

  -- Tier 1: AnimationValue variants
  let cfg1b = defaultConfig
        { options = defaultOptions
            { animation = Just (AnimationEnabled (defaultAnimationConfig
                { from = Just (AVColor "transparent")
                , to = Just (AVBoolean true)
                }))
            }
        }
  case Json.toObject (toChartJsConfig cfg1b) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "animation" >>= Json.toObject of
    Nothing -> assertTrue' "should have animation for value variants" false
    Just aObj -> do
      assertEqual { actual: Object.lookup "from" aObj >>= Json.toString, expected: Just "transparent" }
      assertEqual { actual: Object.lookup "to" aObj >>= Json.toBoolean, expected: Just true }

  -- Tier 2: AnimationsConfig (per-property animation)
  let tensionAnim = AnimationPropertyEnabled (defaultAnimationPropertyConfig
        { duration = Just 1000.0
        , easing = Just EaseLinear
        , from = Just (AVNumber 1.0)
        , to = Just (AVNumber 0.0)
        , loop = Just true
        })
  let colorsAnim = AnimationPropertyEnabled (defaultAnimationPropertyConfig
        { "type" = Just ATColor
        , duration = Just 500.0
        , properties = Just ["color", "borderColor"]
        })
  let animationsObj = Object.fromFoldable
        [ Tuple "tension" tensionAnim
        , Tuple "colors" colorsAnim
        , Tuple "x" AnimationPropertyDisabled
        ]
  let cfg2 = defaultConfig
        { options = defaultOptions { animations = Just animationsObj } }
  case Json.toObject (toChartJsConfig cfg2) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "animations" >>= Json.toObject of
    Nothing -> assertTrue' "should have animations object" false
    Just animsObj -> do
      -- tension entry
      case Object.lookup "tension" animsObj >>= Json.toObject of
        Nothing -> assertTrue' "should have tension entry" false
        Just t -> do
          assertEqual { actual: Object.lookup "duration" t >>= Json.toNumber, expected: Just 1000.0 }
          assertEqual { actual: Object.lookup "easing" t >>= Json.toString, expected: Just "linear" }
          assertEqual { actual: Object.lookup "from" t >>= Json.toNumber, expected: Just 1.0 }
          assertEqual { actual: Object.lookup "to" t >>= Json.toNumber, expected: Just 0.0 }
          assertEqual { actual: Object.lookup "loop" t >>= Json.toBoolean, expected: Just true }
      -- colors entry
      case Object.lookup "colors" animsObj >>= Json.toObject of
        Nothing -> assertTrue' "should have colors entry" false
        Just c -> do
          assertEqual { actual: Object.lookup "type" c >>= Json.toString, expected: Just "color" }
          assertEqual { actual: Object.lookup "duration" c >>= Json.toNumber, expected: Just 500.0 }
          case Object.lookup "properties" c >>= Json.toArray of
            Nothing -> assertTrue' "should have colors properties" false
            Just ps -> assertEqual { actual: map Json.toString ps, expected: [Just "color", Just "borderColor"] }
      -- disabled entry
      assertEqual { actual: Object.lookup "x" animsObj >>= Json.toBoolean, expected: Just false }

  -- Tier 3: TransitionsConfig (per-mode overrides). TransitionConfig.animation
  -- is `Maybe AnimationSetting` (widened in #18 follow-up) so each mode can
  -- be either `AnimationEnabled cfg` (object form) or `AnimationDisabled`
  -- (the JS `false` form) — the canonical "disable hover animation" idiom.
  let activeTransition = defaultTransitionConfig
        { animation = Just (AnimationEnabled (defaultAnimationConfig { duration = Just 400.0 })) }
  let resizeTransition = defaultTransitionConfig
        { animation = Just (AnimationEnabled (defaultAnimationConfig { duration = Just 0.0 })) }
  let showTransition = defaultTransitionConfig
        { animations = Just (Object.fromFoldable
            [ Tuple "colors" (AnimationPropertyEnabled (defaultAnimationPropertyConfig { from = Just (AVColor "transparent") }))
            ])
        }
  let transitionsObj = Object.fromFoldable
        [ Tuple "active" activeTransition
        , Tuple "resize" resizeTransition
        , Tuple "show" showTransition
        ]
  let cfg3 = defaultConfig
        { options = defaultOptions { transitions = Just transitionsObj } }
  case Json.toObject (toChartJsConfig cfg3) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "transitions" >>= Json.toObject of
    Nothing -> assertTrue' "should have transitions object" false
    Just transObj -> do
      -- active
      case Object.lookup "active" transObj >>= Json.toObject >>= Object.lookup "animation" >>= Json.toObject of
        Nothing -> assertTrue' "should have active.animation" false
        Just a -> assertEqual { actual: Object.lookup "duration" a >>= Json.toNumber, expected: Just 400.0 }
      -- resize
      case Object.lookup "resize" transObj >>= Json.toObject >>= Object.lookup "animation" >>= Json.toObject of
        Nothing -> assertTrue' "should have resize.animation" false
        Just a -> assertEqual { actual: Object.lookup "duration" a >>= Json.toNumber, expected: Just 0.0 }
      -- show with nested animations
      case Object.lookup "show" transObj >>= Json.toObject >>= Object.lookup "animations" >>= Json.toObject of
        Nothing -> assertTrue' "should have show.animations" false
        Just sa -> case Object.lookup "colors" sa >>= Json.toObject of
          Nothing -> assertTrue' "should have show.animations.colors" false
          Just c -> assertEqual { actual: Object.lookup "from" c >>= Json.toString, expected: Just "transparent" }

  -- Defaults
  assertEqual { actual: defaultAnimationConfig.from, expected: Nothing }
  assertEqual { actual: defaultAnimationConfig.to, expected: Nothing }
  assertEqual { actual: defaultAnimationConfig."type", expected: Nothing }
  assertEqual { actual: defaultAnimationConfig.properties, expected: Nothing }
  assertEqual { actual: defaultAnimationConfig.animateRotate, expected: Nothing }
  assertEqual { actual: defaultAnimationConfig.animateScale, expected: Nothing }
  assertEqual { actual: defaultAnimationPropertyConfig.duration, expected: Nothing }
  assertEqual { actual: defaultAnimationPropertyConfig."type", expected: Nothing }
  assertEqual { actual: defaultTransitionConfig.animation, expected: Nothing }
  assertEqual { actual: defaultTransitionConfig.animations, expected: Nothing }
  assertEqual { actual: defaultOptions.animations, expected: Nothing }
  assertEqual { actual: defaultOptions.transitions, expected: Nothing }

  -- animation and animations/transitions coexist
  let cfg4 = defaultConfig
        { options = defaultOptions
            { animation = Just AnimationDisabled
            , animations = Just (Object.fromFoldable [Tuple "x" AnimationPropertyDisabled])
            , transitions = Just (Object.fromFoldable [Tuple "active" defaultTransitionConfig])
            }
        }
  case Json.toObject (toChartJsConfig cfg4) >>= Object.lookup "options" >>= Json.toObject of
    Nothing -> assertTrue' "should have options" false
    Just opts -> do
      assertEqual { actual: Object.lookup "animation" opts >>= Json.toBoolean, expected: Just false }
      assertTrue' "animations present" (isJust (Object.lookup "animations" opts))
      assertTrue' "transitions present" (isJust (Object.lookup "transitions" opts))

testAnimationCallbacks :: Effect Unit
testAnimationCallbacks = do
  let fakeOnProgress = unsafeCoerce (\_ -> pure unit :: Effect Unit)
  let fakeOnComplete = unsafeCoerce (\_ -> pure unit :: Effect Unit)

  -- hasCallbacks detects each individually
  assertTrue' "hasCallbacks with animationOnProgress"
    (hasCallbacks (defaultCallbacks { animationOnProgress = Just fakeOnProgress }))
  assertTrue' "hasCallbacks with animationOnComplete"
    (hasCallbacks (defaultCallbacks { animationOnComplete = Just fakeOnComplete }))

  -- callbacksToForeign includes animation callback keys
  let cbWithProgress = defaultCallbacks { animationOnProgress = Just fakeOnProgress }
  let obj1 = unsafeCoerce (callbacksToForeign cbWithProgress) :: Object.Object Foreign
  assertTrue' "should have animationOnProgress" (isJust (Object.lookup "animationOnProgress" obj1))
  assertTrue' "animationOnComplete absent" (isNothing (Object.lookup "animationOnComplete" obj1))

  let cbWithComplete = defaultCallbacks { animationOnComplete = Just fakeOnComplete }
  let obj2 = unsafeCoerce (callbacksToForeign cbWithComplete) :: Object.Object Foreign
  assertTrue' "should have animationOnComplete" (isJust (Object.lookup "animationOnComplete" obj2))

  -- Both coexist
  let cbBoth = defaultCallbacks
        { animationOnProgress = Just fakeOnProgress
        , animationOnComplete = Just fakeOnComplete
        }
  let obj3 = unsafeCoerce (callbacksToForeign cbBoth) :: Object.Object Foreign
  assertTrue' "both: animationOnProgress" (isJust (Object.lookup "animationOnProgress" obj3))
  assertTrue' "both: animationOnComplete" (isJust (Object.lookup "animationOnComplete" obj3))

  -- Coexist with other callback types
  let fakeClick = unsafeCoerce (\_ _ _ -> pure unit :: Effect Unit)
  let cbMixed = defaultCallbacks
        { onClick = Just fakeClick
        , animationOnProgress = Just fakeOnProgress
        }
  let obj4 = unsafeCoerce (callbacksToForeign cbMixed) :: Object.Object Foreign
  assertTrue' "mixed: onClick" (isJust (Object.lookup "onClick" obj4))
  assertTrue' "mixed: animationOnProgress" (isJust (Object.lookup "animationOnProgress" obj4))

testTypeCorrections :: Effect Unit
testTypeCorrections = do
  -- SpanGaps: boolean and number variants
  let ds1 = defaultDataset { spanGaps = Just SpanGapsEnabled }
  case getFirstDatasetField "spanGaps" (toChartJsConfig (defaultConfig { datasets = [ds1] })) of
    Nothing -> assertTrue' "should have spanGaps" false
    Just v -> assertEqual { actual: Json.toBoolean v, expected: Just true }

  let ds1b = defaultDataset { spanGaps = Just (SpanGapsMax 86400000.0) }
  case getFirstDatasetField "spanGaps" (toChartJsConfig (defaultConfig { datasets = [ds1b] })) of
    Nothing -> assertTrue' "should have spanGaps number" false
    Just v -> assertEqual { actual: Json.toNumber v, expected: Just 86400000.0 }

  let ds1c = defaultDataset { spanGaps = Just SpanGapsDisabled }
  case getFirstDatasetField "spanGaps" (toChartJsConfig (defaultConfig { datasets = [ds1c] })) of
    Nothing -> assertTrue' "should have spanGaps false" false
    Just v -> assertEqual { actual: Json.toBoolean v, expected: Just false }

  -- Clip: number, per-side object, disabled
  let ds2a = defaultDataset { clip = Just (ClipUniform 5.0) }
  case getFirstDatasetField "clip" (toChartJsConfig (defaultConfig { datasets = [ds2a] })) of
    Nothing -> assertTrue' "should have clip number" false
    Just v -> assertEqual { actual: Json.toNumber v, expected: Just 5.0 }

  let ds2b = defaultDataset { clip = Just (ClipPerSide { left: 10.0, top: 20.0, right: 30.0, bottom: 40.0 }) }
  case getFirstDatasetField "clip" (toChartJsConfig (defaultConfig { datasets = [ds2b] })) >>= Json.toObject of
    Nothing -> assertTrue' "should have clip object" false
    Just obj -> do
      assertEqual { actual: Object.lookup "left" obj >>= Json.toNumber, expected: Just 10.0 }
      assertEqual { actual: Object.lookup "bottom" obj >>= Json.toNumber, expected: Just 40.0 }

  let ds2c = defaultDataset { clip = Just ClipDisabled }
  case getFirstDatasetField "clip" (toChartJsConfig (defaultConfig { datasets = [ds2c] })) of
    Nothing -> assertTrue' "should have clip false" false
    Just v -> assertEqual { actual: Json.toBoolean v, expected: Just false }

  -- BarThickness: number and flex
  let ds3a = defaultDataset { barThickness = Just (BarThicknessFixed 20.0) }
  case getFirstDatasetField "barThickness" (toChartJsConfig (defaultConfig { datasets = [ds3a] })) of
    Nothing -> assertTrue' "should have barThickness number" false
    Just v -> assertEqual { actual: Json.toNumber v, expected: Just 20.0 }

  let ds3b = defaultDataset { barThickness = Just BarThicknessFlex }
  case getFirstDatasetField "barThickness" (toChartJsConfig (defaultConfig { datasets = [ds3b] })) of
    Nothing -> assertTrue' "should have barThickness flex" false
    Just v -> assertEqual { actual: Json.toString v, expected: Just "flex" }

  -- Stacked: boolean and single
  let cfg4a = defaultConfig
        { options = defaultOptions
            { scales = Just $ Object.fromFoldable
                [ Tuple "x" $ defaultScaleConfig { stacked = Just StackedSingle } ]
            }
        }
  case Json.toObject (toChartJsConfig cfg4a) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "x" >>= Json.toObject
       >>= Object.lookup "stacked" of
    Nothing -> assertTrue' "should have stacked" false
    Just v -> assertEqual { actual: Json.toString v, expected: Just "single" }

  let cfg4b = defaultConfig
        { options = defaultOptions
            { scales = Just $ Object.fromFoldable
                [ Tuple "x" $ defaultScaleConfig { stacked = Just StackedFalse } ]
            }
        }
  case Json.toObject (toChartJsConfig cfg4b) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "x" >>= Json.toObject
       >>= Object.lookup "stacked" of
    Nothing -> assertTrue' "should have stacked false" false
    Just v -> assertEqual { actual: Json.toBoolean v, expected: Just false }

  -- Cutout: pixels and percent
  let cfg5a = defaultConfig { options = defaultOptions { cutout = Just (CutoutPixels 50.0) } }
  case Json.toObject (toChartJsConfig cfg5a) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "cutout" of
    Nothing -> assertTrue' "should have cutout pixels" false
    Just v -> assertEqual { actual: Json.toNumber v, expected: Just 50.0 }

  let cfg5b = defaultConfig { options = defaultOptions { cutout = Just (CutoutPercent "75%") } }
  case Json.toObject (toChartJsConfig cfg5b) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "cutout" of
    Nothing -> assertTrue' "should have cutout percent" false
    Just v -> assertEqual { actual: Json.toString v, expected: Just "75%" }

  -- IsoWeekday: boolean and index
  let tc1 = defaultTimeConfig { isoWeekday = Just IsoWeekdayEnabled }
  let s1 = defaultScaleConfig { time = Just tc1 }
  case Json.toObject (toChartJsConfig (defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s1] } }))
       >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "scales" >>= Json.toObject
       >>= Object.lookup "x" >>= Json.toObject >>= Object.lookup "time" >>= Json.toObject
       >>= Object.lookup "isoWeekday" of
    Nothing -> assertTrue' "should have isoWeekday bool" false
    Just v -> assertEqual { actual: Json.toBoolean v, expected: Just true }

  let tc2 = defaultTimeConfig { isoWeekday = Just (IsoWeekdayIndex 1) }
  let s2 = defaultScaleConfig { time = Just tc2 }
  case Json.toObject (toChartJsConfig (defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s2] } }))
       >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "scales" >>= Json.toObject
       >>= Object.lookup "x" >>= Json.toObject >>= Object.lookup "time" >>= Json.toObject
       >>= Object.lookup "isoWeekday" of
    Nothing -> assertTrue' "should have isoWeekday index" false
    Just v -> assertEqual { actual: Json.toNumber v, expected: Just 1.0 }

  let tc3 = defaultTimeConfig { isoWeekday = Just IsoWeekdayDisabled }
  let s3 = defaultScaleConfig { time = Just tc3 }
  case Json.toObject (toChartJsConfig (defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s3] } }))
       >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "scales" >>= Json.toObject
       >>= Object.lookup "x" >>= Json.toObject >>= Object.lookup "time" >>= Json.toObject
       >>= Object.lookup "isoWeekday" of
    Nothing -> assertTrue' "should have isoWeekday false" false
    Just v -> assertEqual { actual: Json.toBoolean v, expected: Just false }

  -- BarBorderWidth: uniform and per-side
  let ds6a = defaultDataset { borderWidth = siValue (BarBorderWidthUniform 3.0) }
  case getFirstDatasetField "borderWidth" (toChartJsConfig (defaultConfig { datasets = [ds6a] })) of
    Nothing -> assertTrue' "should have borderWidth uniform" false
    Just v -> assertEqual { actual: Json.toNumber v, expected: Just 3.0 }

  let ds6b = defaultDataset { borderWidth = siValue (BarBorderWidthPerSide { top: Just 1.0, right: Nothing, bottom: Just 2.0, left: Nothing }) }
  case getFirstDatasetField "borderWidth" (toChartJsConfig (defaultConfig { datasets = [ds6b] })) >>= Json.toObject of
    Nothing -> assertTrue' "should have borderWidth per-side" false
    Just obj -> do
      assertEqual { actual: Object.lookup "top" obj >>= Json.toNumber, expected: Just 1.0 }
      assertEqual { actual: Object.lookup "bottom" obj >>= Json.toNumber, expected: Just 2.0 }
      assertTrue' "right omitted" (isNothing (Object.lookup "right" obj))

  -- BarBorderRadius: uniform and per-corner
  let ds7a = defaultDataset { borderRadius = siValue (BarBorderRadiusUniform 8.0) }
  case getFirstDatasetField "borderRadius" (toChartJsConfig (defaultConfig { datasets = [ds7a] })) of
    Nothing -> assertTrue' "should have borderRadius uniform" false
    Just v -> assertEqual { actual: Json.toNumber v, expected: Just 8.0 }

  let ds7b = defaultDataset { borderRadius = siValue (BarBorderRadiusPerCorner { topLeft: 4.0, topRight: 4.0, bottomLeft: 0.0, bottomRight: 0.0 }) }
  case getFirstDatasetField "borderRadius" (toChartJsConfig (defaultConfig { datasets = [ds7b] })) >>= Json.toObject of
    Nothing -> assertTrue' "should have borderRadius per-corner" false
    Just obj -> do
      assertEqual { actual: Object.lookup "topLeft" obj >>= Json.toNumber, expected: Just 4.0 }
      assertEqual { actual: Object.lookup "bottomRight" obj >>= Json.toNumber, expected: Just 0.0 }

  -- Multi-line labels
  let cfg8 = defaultConfig { labels = [SingleLine "Jan", MultiLine ["Q1", "2025"], SingleLine "Mar"] }
  case Json.toObject (toChartJsConfig cfg8) >>= Object.lookup "data" >>= Json.toObject >>= Object.lookup "labels" >>= Json.toArray of
    Nothing -> assertTrue' "should have labels array" false
    Just arr -> do
      assertEqual { actual: Json.toString (unsafeIndex arr 0), expected: Just "Jan" }
      case Json.toArray (unsafeIndex arr 1) of
        Nothing -> assertTrue' "multi-line should be array" false
        Just ml -> assertEqual { actual: map Json.toString ml, expected: [Just "Q1", Just "2025"] }
      assertEqual { actual: Json.toString (unsafeIndex arr 2), expected: Just "Mar" }

  -- TitleText: single and multi
  let cfg9a = defaultConfig
        { options = defaultOptions
            { plugins = Just defaultPluginsConfig
                { title = Just defaultTitleConfig { text = Just (TitleSingle "My Chart") } }
            }
        }
  case Json.toObject (toChartJsConfig cfg9a) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "plugins" >>= Json.toObject >>= Object.lookup "title" >>= Json.toObject
       >>= Object.lookup "text" of
    Nothing -> assertTrue' "should have title text" false
    Just v -> assertEqual { actual: Json.toString v, expected: Just "My Chart" }

  let cfg9b = defaultConfig
        { options = defaultOptions
            { plugins = Just defaultPluginsConfig
                { title = Just defaultTitleConfig { text = Just (TitleMulti ["Line 1", "Line 2"]) } }
            }
        }
  case Json.toObject (toChartJsConfig cfg9b) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "plugins" >>= Json.toObject >>= Object.lookup "title" >>= Json.toObject
       >>= Object.lookup "text" >>= Json.toArray of
    Nothing -> assertTrue' "should have title multi-line" false
    Just arr -> assertEqual { actual: map Json.toString arr, expected: [Just "Line 1", Just "Line 2"] }

  -- ArcBorderRadius: Eq instances
  assertTrue' "ArcBorderRadius uniform eq" (ArcBorderRadiusUniform 5.0 == ArcBorderRadiusUniform 5.0)
  assertFalse (ArcBorderRadiusUniform 5.0 == ArcBorderRadiusUniform 6.0)
  let corners = { outerStart: 1.0, outerEnd: 2.0, innerStart: 3.0, innerEnd: 4.0 }
  assertTrue' "ArcBorderRadius per-corner eq" (ArcBorderRadiusPerCorner corners == ArcBorderRadiusPerCorner corners)
  assertFalse (ArcBorderRadiusUniform 5.0 == ArcBorderRadiusPerCorner corners)

testScaleConfigCompleteness :: Effect Unit
testScaleConfigCompleteness = do
  -- GridConfig: tickColor, tickWidth, tickBorderDash, tickBorderDashOffset
  -- #36: tickColor is now ScriptableIndexable Color, tickBorderDash/Offset are Scriptable
  let grid1 = defaultGridConfig
        { tickColor = siValue (css "red")
        , tickWidth = Just 2.0
        , tickBorderDash = Just (SVal [5.0, 5.0])
        , tickBorderDashOffset = Just (SVal 1.0)
        }
  let s1 = defaultScaleConfig { grid = Just grid1 }
  let cfg1 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s1] } }
  case Json.toObject (toChartJsConfig cfg1) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "x" >>= Json.toObject
       >>= Object.lookup "grid" >>= Json.toObject of
    Nothing -> assertTrue' "should have grid object" false
    Just g -> do
      assertEqual { actual: Object.lookup "tickColor" g >>= Json.toString, expected: Just "red" }
      assertEqual { actual: Object.lookup "tickWidth" g >>= Json.toNumber, expected: Just 2.0 }
      case Object.lookup "tickBorderDash" g >>= Json.toArray of
        Nothing -> assertTrue' "should have tickBorderDash" false
        Just a -> assertEqual { actual: map Json.toNumber a, expected: [Just 5.0, Just 5.0] }
      assertEqual { actual: Object.lookup "tickBorderDashOffset" g >>= Json.toNumber, expected: Just 1.0 }

  -- TicksConfig: source, major, format
  let ticks1 = defaultTicksConfig
        { source = Just "data"
        , major = Just { enabled: Just true }
        , format = Just (unsafeToForeign { style: "percent", minimumFractionDigits: 2 })
        }
  let s2 = defaultScaleConfig { ticks = Just ticks1 }
  let cfg2 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s2] } }
  case Json.toObject (toChartJsConfig cfg2) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "x" >>= Json.toObject
       >>= Object.lookup "ticks" >>= Json.toObject of
    Nothing -> assertTrue' "should have ticks object" false
    Just t -> do
      assertEqual { actual: Object.lookup "source" t >>= Json.toString, expected: Just "data" }
      case Object.lookup "major" t >>= Json.toObject of
        Nothing -> assertTrue' "should have major object" false
        Just m -> assertEqual { actual: Object.lookup "enabled" m >>= Json.toBoolean, expected: Just true }
      case Object.lookup "format" t >>= Json.toObject of
        Nothing -> assertTrue' "should have format object" false
        Just f -> do
          assertEqual { actual: Object.lookup "style" f >>= Json.toString, expected: Just "percent" }
          assertEqual { actual: Object.lookup "minimumFractionDigits" f >>= Json.toNumber, expected: Just 2.0 }

  -- TimeConfig: displayFormats, offsetAfterAutoskip
  let time1 = defaultTimeConfig
        { displayFormats = Just (Object.fromFoldable [Tuple "hour" "HH:mm", Tuple "day" "MMM d"])
        , offsetAfterAutoskip = Just true
        }
  let s3 = defaultScaleConfig { time = Just time1 }
  let cfg3 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s3] } }
  case Json.toObject (toChartJsConfig cfg3) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "x" >>= Json.toObject
       >>= Object.lookup "time" >>= Json.toObject of
    Nothing -> assertTrue' "should have time object" false
    Just t -> do
      case Object.lookup "displayFormats" t >>= Json.toObject of
        Nothing -> assertTrue' "should have displayFormats" false
        Just df -> do
          assertEqual { actual: Object.lookup "hour" df >>= Json.toString, expected: Just "HH:mm" }
          assertEqual { actual: Object.lookup "day" df >>= Json.toString, expected: Just "MMM d" }
      assertEqual { actual: Object.lookup "offsetAfterAutoskip" t >>= Json.toBoolean, expected: Just true }

  -- PointLabelsConfig: backdropColor, backdropPadding, borderRadius
  let pl1 = defaultPointLabelsConfig
        { backdropColor = Just (SVal (css "rgba(255,255,255,0.75)"))
        , backdropPadding = Just 4.0
        , borderRadius = Just (SVal 3.0)
        }
  let s4 = defaultScaleConfig { pointLabels = Just pl1 }
  let cfg4 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "r" s4] } }
  case Json.toObject (toChartJsConfig cfg4) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "r" >>= Json.toObject
       >>= Object.lookup "pointLabels" >>= Json.toObject of
    Nothing -> assertTrue' "should have pointLabels object" false
    Just p -> do
      assertEqual { actual: Object.lookup "backdropColor" p >>= Json.toString, expected: Just "rgba(255,255,255,0.75)" }
      assertEqual { actual: Object.lookup "backdropPadding" p >>= Json.toNumber, expected: Just 4.0 }
      assertEqual { actual: Object.lookup "borderRadius" p >>= Json.toNumber, expected: Just 3.0 }

  -- ScaleConfig: clip, stack, stackWeight, axis
  let s5 = defaultScaleConfig
        { clip = Just true
        , stack = Just "stack1"
        , stackWeight = Just 2.0
        , axis = Just "x"
        }
  let cfg5 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s5] } }
  case Json.toObject (toChartJsConfig cfg5) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "x" >>= Json.toObject of
    Nothing -> assertTrue' "should have scale object" false
    Just sc -> do
      assertEqual { actual: Object.lookup "clip" sc >>= Json.toBoolean, expected: Just true }
      assertEqual { actual: Object.lookup "stack" sc >>= Json.toString, expected: Just "stack1" }
      assertEqual { actual: Object.lookup "stackWeight" sc >>= Json.toNumber, expected: Just 2.0 }
      assertEqual { actual: Object.lookup "axis" sc >>= Json.toString, expected: Just "x" }

  -- Defaults: new fields are Nothing (grid scriptable defaults in testScaleScriptableFields)
  assertEqual { actual: defaultGridConfig.tickWidth, expected: Nothing }
  assertEqual { actual: defaultTicksConfig.source, expected: Nothing }
  assertEqual { actual: defaultTicksConfig.major, expected: Nothing }
  assertTrue' "defaultTicksConfig.format is Nothing" (isNothing defaultTicksConfig.format)
  assertEqual { actual: defaultTimeConfig.displayFormats, expected: Nothing }
  assertEqual { actual: defaultTimeConfig.offsetAfterAutoskip, expected: Nothing }
  assertTrue' "defaultPointLabelsConfig.backdropColor" (isNothing defaultPointLabelsConfig.backdropColor)
  assertEqual { actual: defaultPointLabelsConfig.backdropPadding, expected: Nothing }
  assertTrue' "defaultPointLabelsConfig.borderRadius" (isNothing defaultPointLabelsConfig.borderRadius)
  assertEqual { actual: defaultScaleConfig.clip, expected: Nothing }
  assertEqual { actual: defaultScaleConfig.stack, expected: Nothing }
  assertEqual { actual: defaultScaleConfig.stackWeight, expected: Nothing }
  assertEqual { actual: defaultScaleConfig.axis, expected: Nothing }
  assertTrue' "defaultScaleConfig.adapters is Nothing" (isNothing defaultScaleConfig.adapters)

testScaleLifecycleCallbacks :: Effect Unit
testScaleLifecycleCallbacks = do
  -- defaultScaleLifecycleCallbacks has all fields as Nothing
  let slc = defaultScaleLifecycleCallbacks
  -- The high-value four (#13)
  assertTrue' "afterBuildTicks" (isNothing slc.afterBuildTicks)
  assertTrue' "beforeFit" (isNothing slc.beforeFit)
  assertTrue' "afterFit" (isNothing slc.afterFit)
  assertTrue' "afterDataLimits" (isNothing slc.afterDataLimits)
  -- The remaining 10 (#26)
  assertTrue' "beforeUpdate" (isNothing slc.beforeUpdate)
  assertTrue' "afterUpdate" (isNothing slc.afterUpdate)
  assertTrue' "beforeSetDimensions" (isNothing slc.beforeSetDimensions)
  assertTrue' "afterSetDimensions" (isNothing slc.afterSetDimensions)
  assertTrue' "beforeDataLimits" (isNothing slc.beforeDataLimits)
  assertTrue' "beforeBuildTicks" (isNothing slc.beforeBuildTicks)
  assertTrue' "beforeTickToLabelConversion" (isNothing slc.beforeTickToLabelConversion)
  assertTrue' "afterTickToLabelConversion" (isNothing slc.afterTickToLabelConversion)
  assertTrue' "beforeCalculateLabelRotation" (isNothing slc.beforeCalculateLabelRotation)
  assertTrue' "afterCalculateLabelRotation" (isNothing slc.afterCalculateLabelRotation)

  -- hasCallbacks detects scaleCallbacks
  let fakeScaleCb = unsafeCoerce (\_ -> pure unit :: Effect Unit)
  let slcWithAfterBuild = defaultScaleLifecycleCallbacks { afterBuildTicks = Just fakeScaleCb }
  let scaleObj = Object.fromFoldable [Tuple "x" slcWithAfterBuild]
  assertTrue' "hasCallbacks with scaleCallbacks"
    (hasCallbacks (defaultCallbacks { scaleCallbacks = Just scaleObj }))

  -- callbacksToForeign includes scaleCallbacks at top level
  let cb1 = defaultCallbacks { scaleCallbacks = Just scaleObj }
  let obj1 = unsafeCoerce (callbacksToForeign cb1) :: Object.Object Foreign
  assertTrue' "should have scaleCallbacks" (isJust (Object.lookup "scaleCallbacks" obj1))

  -- scaleCallbacks with multiple scales
  let slcY = defaultScaleLifecycleCallbacks
        { beforeFit = Just fakeScaleCb
        , afterFit = Just fakeScaleCb
        }
  let multiScaleObj = Object.fromFoldable
        [ Tuple "x" slcWithAfterBuild
        , Tuple "y" slcY
        ]
  let cb2 = defaultCallbacks { scaleCallbacks = Just multiScaleObj }
  let obj2 = unsafeCoerce (callbacksToForeign cb2) :: Object.Object Foreign
  case Object.lookup "scaleCallbacks" obj2 of
    Nothing -> assertTrue' "should have scaleCallbacks for multi" false
    Just scForeign -> do
      let scObj = unsafeCoerce scForeign :: Object.Object Foreign
      assertTrue' "should have x scale" (isJust (Object.lookup "x" scObj))
      assertTrue' "should have y scale" (isJust (Object.lookup "y" scObj))
      -- x scale should have afterBuildTicks
      case Object.lookup "x" scObj of
        Nothing -> assertTrue' "unreachable" false
        Just xForeign -> do
          let xObj = unsafeCoerce xForeign :: Object.Object Foreign
          assertTrue' "x should have afterBuildTicks" (isJust (Object.lookup "afterBuildTicks" xObj))
          assertTrue' "x should not have beforeFit" (isNothing (Object.lookup "beforeFit" xObj))
      -- y scale should have beforeFit and afterFit
      case Object.lookup "y" scObj of
        Nothing -> assertTrue' "unreachable" false
        Just yForeign -> do
          let yObj = unsafeCoerce yForeign :: Object.Object Foreign
          assertTrue' "y should have beforeFit" (isJust (Object.lookup "beforeFit" yObj))
          assertTrue' "y should have afterFit" (isJust (Object.lookup "afterFit" yObj))
          assertTrue' "y should not have afterBuildTicks" (isNothing (Object.lookup "afterBuildTicks" yObj))

  -- scaleCallbacks coexist with tickCallbacks
  let fakeTickCb = unsafeCoerce (\_ _ _ -> "label")
  let cb3 = defaultCallbacks
        { tickCallbacks = Just (Object.fromFoldable [Tuple "x" fakeTickCb])
        , scaleCallbacks = Just scaleObj
        }
  let obj3 = unsafeCoerce (callbacksToForeign cb3) :: Object.Object Foreign
  assertTrue' "coexist: tickCallbacks" (isJust (Object.lookup "tickCallbacks" obj3))
  assertTrue' "coexist: scaleCallbacks" (isJust (Object.lookup "scaleCallbacks" obj3))

  -- (#26) All 10 remaining lifecycle callbacks. Build a single scale
  -- with every field set (using the same fake function reference for
  -- all of them since the test only verifies key presence + plumbing,
  -- not callback invocation). Pin every key in the serialized overlay.
  let slcAll = defaultScaleLifecycleCallbacks
        { afterBuildTicks = Just fakeScaleCb
        , beforeFit = Just fakeScaleCb
        , afterFit = Just fakeScaleCb
        , afterDataLimits = Just fakeScaleCb
        , beforeUpdate = Just fakeScaleCb
        , afterUpdate = Just fakeScaleCb
        , beforeSetDimensions = Just fakeScaleCb
        , afterSetDimensions = Just fakeScaleCb
        , beforeDataLimits = Just fakeScaleCb
        , beforeBuildTicks = Just fakeScaleCb
        , beforeTickToLabelConversion = Just fakeScaleCb
        , afterTickToLabelConversion = Just fakeScaleCb
        , beforeCalculateLabelRotation = Just fakeScaleCb
        , afterCalculateLabelRotation = Just fakeScaleCb
        }
  let cbAll = defaultCallbacks
        { scaleCallbacks = Just (Object.fromFoldable [Tuple "x" slcAll]) }
  let scAllForeign = unsafeCoerce (callbacksToForeign cbAll) :: Object.Object Foreign
  case Object.lookup "scaleCallbacks" scAllForeign of
    Nothing -> assertTrue' "all-14: scaleCallbacks present" false
    Just sc -> case Object.lookup "x" (unsafeCoerce sc :: Object.Object Foreign) of
      Nothing -> assertTrue' "all-14: x scale present" false
      Just xForeign -> do
        let xObj = unsafeCoerce xForeign :: Object.Object Foreign
        -- Pin all 14 keys present (4 from #13 + 10 from #26)
        assertEqual { actual: Object.size xObj, expected: 14 }
        let expectedKeys =
              [ "afterBuildTicks", "beforeFit", "afterFit", "afterDataLimits"
              , "beforeUpdate", "afterUpdate"
              , "beforeSetDimensions", "afterSetDimensions"
              , "beforeDataLimits", "beforeBuildTicks"
              , "beforeTickToLabelConversion", "afterTickToLabelConversion"
              , "beforeCalculateLabelRotation", "afterCalculateLabelRotation"
              ]
        assertEqual
          { actual: Array.sort (Object.keys xObj)
          , expected: Array.sort expectedKeys
          }

  -- (#26) Partial: only the 10 new fields set, none of the high-value
  -- four. Verifies the encoder doesn't conflate the two groups.
  let slcOnlyNew = defaultScaleLifecycleCallbacks
        { beforeUpdate = Just fakeScaleCb
        , afterUpdate = Just fakeScaleCb
        , beforeBuildTicks = Just fakeScaleCb
        , beforeTickToLabelConversion = Just fakeScaleCb
        }
  let cbOnlyNew = defaultCallbacks
        { scaleCallbacks = Just (Object.fromFoldable [Tuple "x" slcOnlyNew]) }
  case Object.lookup "scaleCallbacks" (unsafeCoerce (callbacksToForeign cbOnlyNew) :: Object.Object Foreign) of
    Nothing -> assertTrue' "only-new: scaleCallbacks present" false
    Just sc -> case Object.lookup "x" (unsafeCoerce sc :: Object.Object Foreign) of
      Nothing -> assertTrue' "only-new: x scale present" false
      Just xForeign -> do
        let xObj = unsafeCoerce xForeign :: Object.Object Foreign
        assertEqual { actual: Object.size xObj, expected: 4 }
        assertTrue' "only-new: beforeUpdate" (isJust (Object.lookup "beforeUpdate" xObj))
        assertTrue' "only-new: afterUpdate" (isJust (Object.lookup "afterUpdate" xObj))
        assertTrue' "only-new: beforeBuildTicks" (isJust (Object.lookup "beforeBuildTicks" xObj))
        assertTrue' "only-new: beforeTickToLabelConversion" (isJust (Object.lookup "beforeTickToLabelConversion" xObj))
        -- High-value four are absent
        assertTrue' "only-new: no afterBuildTicks" (isNothing (Object.lookup "afterBuildTicks" xObj))
        assertTrue' "only-new: no beforeFit" (isNothing (Object.lookup "beforeFit" xObj))
        assertTrue' "only-new: no afterFit" (isNothing (Object.lookup "afterFit" xObj))
        assertTrue' "only-new: no afterDataLimits" (isNothing (Object.lookup "afterDataLimits" xObj))

testNewDataPoints :: Effect Unit
testNewDataPoints = do
  -- XYString data points
  let ds1 = defaultDataset { "data" = fromXYString [Tuple "Jan" 10.0, Tuple "Feb" 20.0] }
  let json1 = toChartJsConfig (defaultConfig { datasets = [ds1] })
  case getFirstDatasetData json1 of
    Nothing -> assertTrue' "should have xystring data" false
    Just arr -> case arr of
      [p1, p2] -> do
        case Json.toObject p1 of
          Nothing -> assertTrue' "xystring point should be object" false
          Just obj -> do
            assertEqual { actual: Object.lookup "x" obj >>= Json.toString, expected: Just "Jan" }
            assertEqual { actual: Object.lookup "y" obj >>= Json.toNumber, expected: Just 10.0 }
        case Json.toObject p2 of
          Nothing -> assertTrue' "xystring point 2 should be object" false
          Just obj -> do
            assertEqual { actual: Object.lookup "x" obj >>= Json.toString, expected: Just "Feb" }
            assertEqual { actual: Object.lookup "y" obj >>= Json.toNumber, expected: Just 20.0 }
      _ -> assertTrue' "should have two xystring points" false

  -- FloatingBar data points
  let ds2 = defaultDataset { "data" = fromFloatingBar [Tuple 5.0 15.0, Tuple (-3.0) 7.0] }
  let json2 = toChartJsConfig (defaultConfig { datasets = [ds2] })
  case getFirstDatasetData json2 of
    Nothing -> assertTrue' "should have floating bar data" false
    Just arr -> case arr of
      [p1, p2] -> do
        case Json.toArray p1 of
          Nothing -> assertTrue' "floating bar should be array" false
          Just a -> assertEqual { actual: map Json.toNumber a, expected: [Just 5.0, Just 15.0] }
        case Json.toArray p2 of
          Nothing -> assertTrue' "floating bar 2 should be array" false
          Just a -> assertEqual { actual: map Json.toNumber a, expected: [Just (-3.0), Just 7.0] }
      _ -> assertTrue' "should have two floating bar points" false

  -- ObjectPoint data points
  let objData = Object.fromFoldable
        [ Tuple "sales" (Json.fromNumber 100.0)
        , Tuple "region" (Json.fromString "North")
        ]
  let ds3 = defaultDataset { "data" = [ObjectPoint objData] }
  let json3 = toChartJsConfig (defaultConfig { datasets = [ds3] })
  case getFirstDatasetData json3 of
    Nothing -> assertTrue' "should have object data" false
    Just arr -> case arr of
      [p] -> case Json.toObject p of
        Nothing -> assertTrue' "object point should be object" false
        Just obj -> do
          assertEqual { actual: Object.lookup "sales" obj >>= Json.toNumber, expected: Just 100.0 }
          assertEqual { actual: Object.lookup "region" obj >>= Json.toString, expected: Just "North" }
      _ -> assertTrue' "should have one object point" false

  -- Eq instances for new constructors
  assertTrue' "XYString eq" (XYString "a" 1.0 == XYString "a" 1.0)
  assertFalse (XYString "a" 1.0 == XYString "b" 1.0)
  assertTrue' "FloatingBar eq" (FloatingBar 1.0 2.0 == FloatingBar 1.0 2.0)
  assertFalse (FloatingBar 1.0 2.0 == FloatingBar 1.0 3.0)
  assertFalse (ObjectPoint objData == ObjectPoint objData)  -- ObjectPoint never equals
  -- Cross-constructor inequality
  assertFalse (Value 1.0 == XYString "1" 1.0)
  assertFalse (XY 1.0 2.0 == XYString "1" 2.0)

  -- Mixed data array
  let ds4 = defaultDataset { "data" = [Value 1.0, Null, XYString "Mar" 3.0, FloatingBar 0.0 10.0] }
  let json4 = toChartJsConfig (defaultConfig { datasets = [ds4] })
  case getFirstDatasetData json4 of
    Nothing -> assertTrue' "should have mixed data" false
    Just arr -> do
      assertEqual { actual: Json.toNumber (unsafeIndex arr 0), expected: Just 1.0 }
      assertTrue' "null in mixed" (Json.isNull (unsafeIndex arr 1))
      assertTrue' "xystring in mixed" (Json.isObject (unsafeIndex arr 2))
      case Json.toArray (unsafeIndex arr 3) of
        Nothing -> assertTrue' "floating bar in mixed should be array" false
        Just a -> assertEqual { actual: map Json.toNumber a, expected: [Just 0.0, Just 10.0] }

testParsingConfigKey :: Effect Unit
testParsingConfigKey = do
  -- Default has key as Nothing
  assertEqual { actual: defaultParsingConfig.key, expected: Nothing }

  -- key field serializes correctly for radial charts
  let p1 = defaultParsingConfig { key = Just "value" }
  let ds = defaultDataset { parsing = Just p1 }
  let json = toChartJsConfig (defaultConfig { datasets = [ds] })
  case getFirstDatasetField "parsing" json >>= Json.toObject of
    Nothing -> assertTrue' "should have parsing object" false
    Just obj -> assertEqual { actual: Object.lookup "key" obj >>= Json.toString, expected: Just "value" }

  -- key alone (no xAxisKey/yAxisKey) produces object, not false
  let p2 = defaultParsingConfig { key = Just "amount" }
  let ds2 = defaultDataset { parsing = Just p2 }
  let json2 = toChartJsConfig (defaultConfig { datasets = [ds2] })
  case getFirstDatasetField "parsing" json2 of
    Nothing -> assertTrue' "should have parsing field" false
    Just pJson -> do
      -- Should be an object, not false
      assertTrue' "parsing with key should be object" (Json.isObject pJson)
      case Json.toObject pJson of
        Nothing -> assertTrue' "unreachable" false
        Just obj -> do
          assertEqual { actual: Object.lookup "key" obj >>= Json.toString, expected: Just "amount" }
          assertTrue' "xAxisKey absent" (isNothing (Object.lookup "xAxisKey" obj))

  -- All three Nothing still produces false
  let p3 = defaultParsingConfig
  let ds3 = defaultDataset { parsing = Just p3 }
  let json3 = toChartJsConfig (defaultConfig { datasets = [ds3] })
  case getFirstDatasetField "parsing" json3 of
    Nothing -> assertTrue' "should have parsing field for all-nothing" false
    Just pJson3 -> assertEqual { actual: Json.toBoolean pJson3, expected: Just false }

testXYLabels :: Effect Unit
testXYLabels = do
  -- Default has xLabels/yLabels as Nothing
  assertEqual { actual: defaultConfig.xLabels, expected: Nothing }
  assertEqual { actual: defaultConfig.yLabels, expected: Nothing }

  -- xLabels/yLabels omitted from JSON when Nothing
  let json1 = toChartJsConfig defaultConfig
  case Json.toObject json1 >>= Object.lookup "data" >>= Json.toObject of
    Nothing -> assertTrue' "should have data object" false
    Just dataObj -> do
      assertTrue' "xLabels absent" (isNothing (Object.lookup "xLabels" dataObj))
      assertTrue' "yLabels absent" (isNothing (Object.lookup "yLabels" dataObj))

  -- xLabels serializes when set
  let cfg2 = defaultConfig { xLabels = Just ["A", "B", "C"] }
  let json2 = toChartJsConfig cfg2
  case Json.toObject json2 >>= Object.lookup "data" >>= Json.toObject >>= Object.lookup "xLabels" >>= Json.toArray of
    Nothing -> assertTrue' "should have xLabels array" false
    Just arr -> assertEqual { actual: map Json.toString arr, expected: [Just "A", Just "B", Just "C"] }

  -- yLabels serializes when set
  let cfg3 = defaultConfig { yLabels = Just ["X", "Y"] }
  let json3 = toChartJsConfig cfg3
  case Json.toObject json3 >>= Object.lookup "data" >>= Json.toObject >>= Object.lookup "yLabels" >>= Json.toArray of
    Nothing -> assertTrue' "should have yLabels array" false
    Just arr -> assertEqual { actual: map Json.toString arr, expected: [Just "X", Just "Y"] }

  -- Both coexist with labels
  let cfg4 = defaultConfig { labels = [SingleLine "1", SingleLine "2"], xLabels = Just ["a"], yLabels = Just ["b"] }
  let json4 = toChartJsConfig cfg4
  case Json.toObject json4 >>= Object.lookup "data" >>= Json.toObject of
    Nothing -> assertTrue' "should have data" false
    Just dataObj -> do
      assertTrue' "labels present" (isJust (Object.lookup "labels" dataObj))
      assertTrue' "xLabels present" (isJust (Object.lookup "xLabels" dataObj))
      assertTrue' "yLabels present" (isJust (Object.lookup "yLabels" dataObj))

testChartOptionsStructural :: Effect Unit
testChartOptionsStructural = do
  -- Simple scalar/ADT fields round-trip through optionsToJson
  let cfg1 = defaultConfig
        { options = defaultOptions
            { normalized = Just true
            , clip = Just ClipDisabled
            , radius = Just (CutoutPercent "100%")
            , offset = single 20.0
            , spacing = Just 5.0
            , showLine = Just false
            , spanGaps = Just (SpanGapsMax 10.0)
            , parsing = Just (defaultParsingConfig { xAxisKey = Just "x", yAxisKey = Just "y" })
            }
        }
  case Json.toObject (toChartJsConfig cfg1) >>= Object.lookup "options" >>= Json.toObject of
    Nothing -> assertTrue' "should have options" false
    Just o -> do
      assertEqual { actual: Object.lookup "normalized" o >>= Json.toBoolean, expected: Just true }
      assertEqual { actual: Object.lookup "clip" o >>= Json.toBoolean, expected: Just false }
      assertEqual { actual: Object.lookup "radius" o >>= Json.toString, expected: Just "100%" }
      assertEqual { actual: Object.lookup "offset" o >>= Json.toNumber, expected: Just 20.0 }
      assertEqual { actual: Object.lookup "spacing" o >>= Json.toNumber, expected: Just 5.0 }
      assertEqual { actual: Object.lookup "showLine" o >>= Json.toBoolean, expected: Just false }
      assertEqual { actual: Object.lookup "spanGaps" o >>= Json.toNumber, expected: Just 10.0 }
      case Object.lookup "parsing" o >>= Json.toObject of
        Nothing -> assertTrue' "parsing should be object" false
        Just p -> do
          assertEqual { actual: Object.lookup "xAxisKey" p >>= Json.toString, expected: Just "x" }
          assertEqual { actual: Object.lookup "yAxisKey" p >>= Json.toString, expected: Just "y" }

  -- DatasetsDefaults: per-chart-type defaults under options.datasets
  let lineDefaults = defaultDatasetDefaults
        { borderWidth = siValue (BarBorderWidthUniform 2.0)
        , tension = Just 0.4
        , showLine = Just true
        }
  let barDefaults = defaultDatasetDefaults
        { backgroundColor = siValue (css "#ff0000")
        , barPercentage = Just 0.8
        }
  let cfg2 = defaultConfig
        { options = defaultOptions
            { datasets = Just (defaultDatasetsDefaults
                { line = Just lineDefaults
                , bar = Just barDefaults
                })
            }
        }
  case Json.toObject (toChartJsConfig cfg2) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "datasets" >>= Json.toObject of
    Nothing -> assertTrue' "should have datasets defaults" false
    Just dsRoot -> do
      -- Only the non-Nothing chart types appear
      assertTrue' "line entry present" (isJust (Object.lookup "line" dsRoot))
      assertTrue' "bar entry present" (isJust (Object.lookup "bar" dsRoot))
      assertTrue' "bubble entry absent" (isNothing (Object.lookup "bubble" dsRoot))
      assertTrue' "doughnut entry absent" (isNothing (Object.lookup "doughnut" dsRoot))
      -- line defaults: shared encoder produces the same keys as dataset instances
      case Object.lookup "line" dsRoot >>= Json.toObject of
        Nothing -> assertTrue' "line should be object" false
        Just l -> do
          assertEqual { actual: Object.lookup "borderWidth" l >>= Json.toNumber, expected: Just 2.0 }
          assertEqual { actual: Object.lookup "tension" l >>= Json.toNumber, expected: Just 0.4 }
          assertEqual { actual: Object.lookup "showLine" l >>= Json.toBoolean, expected: Just true }
          -- Unset fields do NOT appear (catMaybes pruning works)
          assertTrue' "line.fill absent" (isNothing (Object.lookup "fill" l))
          assertTrue' "line.label absent (identity field not in defaults)" (isNothing (Object.lookup "label" l))
          assertTrue' "line.data absent (identity field not in defaults)" (isNothing (Object.lookup "data" l))
      case Object.lookup "bar" dsRoot >>= Json.toObject of
        Nothing -> assertTrue' "bar should be object" false
        Just b -> do
          assertEqual { actual: Object.lookup "backgroundColor" b >>= Json.toString, expected: Just "#ff0000" }
          assertEqual { actual: Object.lookup "barPercentage" b >>= Json.toNumber, expected: Just 0.8 }

  -- defaultOptions has all new fields as Nothing
  assertTrue' "defaultOptions.normalized" (isNothing defaultOptions.normalized)
  assertTrue' "defaultOptions.clip" (isNothing defaultOptions.clip)
  assertTrue' "defaultOptions.radius" (isNothing defaultOptions.radius)
  assertTrue' "defaultOptions.offset" (isNothing defaultOptions.offset)
  assertTrue' "defaultOptions.spacing" (isNothing defaultOptions.spacing)
  assertTrue' "defaultOptions.showLine" (isNothing defaultOptions.showLine)
  assertTrue' "defaultOptions.spanGaps" (isNothing defaultOptions.spanGaps)
  assertTrue' "defaultOptions.parsing" (isNothing defaultOptions.parsing)
  assertTrue' "defaultOptions.datasets" (isNothing defaultOptions.datasets)

testChartOptionsStructuralAdtVariants :: Effect Unit
testChartOptionsStructuralAdtVariants = do
  -- clip: ClipUniform produces a number
  let cfgClipUniform = defaultConfig
        { options = defaultOptions { clip = Just (ClipUniform 5.0) } }
  case Json.toObject (toChartJsConfig cfgClipUniform) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "clip" of
    Nothing -> assertTrue' "clip uniform present" false
    Just v -> assertEqual { actual: Json.toNumber v, expected: Just 5.0 }

  -- clip: ClipPerSide produces a per-side object
  let cfgClipPer = defaultConfig
        { options = defaultOptions
            { clip = Just (ClipPerSide { left: 1.0, top: 2.0, right: 3.0, bottom: 4.0 }) }
        }
  case Json.toObject (toChartJsConfig cfgClipPer) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "clip" >>= Json.toObject of
    Nothing -> assertTrue' "clip per-side object" false
    Just c -> do
      assertEqual { actual: Object.lookup "left" c >>= Json.toNumber, expected: Just 1.0 }
      assertEqual { actual: Object.lookup "top" c >>= Json.toNumber, expected: Just 2.0 }
      assertEqual { actual: Object.lookup "right" c >>= Json.toNumber, expected: Just 3.0 }
      assertEqual { actual: Object.lookup "bottom" c >>= Json.toNumber, expected: Just 4.0 }

  -- radius: CutoutPixels produces a number
  let cfgRadiusPx = defaultConfig
        { options = defaultOptions { radius = Just (CutoutPixels 80.0) } }
  case Json.toObject (toChartJsConfig cfgRadiusPx) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "radius" of
    Nothing -> assertTrue' "radius pixels present" false
    Just v -> assertEqual { actual: Json.toNumber v, expected: Just 80.0 }

  -- spanGaps: SpanGapsEnabled produces true, SpanGapsDisabled produces false
  let cfgSpanOn = defaultConfig
        { options = defaultOptions { spanGaps = Just SpanGapsEnabled } }
  case Json.toObject (toChartJsConfig cfgSpanOn) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "spanGaps" of
    Nothing -> assertTrue' "spanGaps enabled present" false
    Just v -> assertEqual { actual: Json.toBoolean v, expected: Just true }

  let cfgSpanOff = defaultConfig
        { options = defaultOptions { spanGaps = Just SpanGapsDisabled } }
  case Json.toObject (toChartJsConfig cfgSpanOff) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "spanGaps" of
    Nothing -> assertTrue' "spanGaps disabled present" false
    Just v -> assertEqual { actual: Json.toBoolean v, expected: Just false }

  -- offset: perItem form produces an array
  let cfgOffsetArr = defaultConfig
        { options = defaultOptions { offset = perItem [10.0, 20.0, 30.0] } }
  case Json.toObject (toChartJsConfig cfgOffsetArr) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "offset" >>= Json.toArray of
    Nothing -> assertTrue' "offset per-item array" false
    Just arr -> assertEqual { actual: map Json.toNumber arr, expected: [Just 10.0, Just 20.0, Just 30.0] }

  -- parsing at options level with all keys Nothing serializes as false (shared with dataset parsing)
  let cfgParsingFalse = defaultConfig
        { options = defaultOptions { parsing = Just defaultParsingConfig } }
  case Json.toObject (toChartJsConfig cfgParsingFalse) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "parsing" of
    Nothing -> assertTrue' "options.parsing present" false
    Just v -> assertEqual { actual: Json.toBoolean v, expected: Just false }

  -- parsing at options level with only `key` set (radial charts)
  let cfgParsingKey = defaultConfig
        { options = defaultOptions { parsing = Just (defaultParsingConfig { key = Just "amount" }) } }
  case Json.toObject (toChartJsConfig cfgParsingKey) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "parsing" >>= Json.toObject of
    Nothing -> assertTrue' "options.parsing key object" false
    Just p -> assertEqual { actual: Object.lookup "key" p >>= Json.toString, expected: Just "amount" }

testChartOptionsStructuralDatasetsDefaults :: Effect Unit
testChartOptionsStructuralDatasetsDefaults = do
  -- All 8 DatasetsDefaults chart types serialize when set, using the shared encoder.
  -- We give each a distinct field so we can verify the wiring didn't cross-contaminate.
  let ddLine      = defaultDatasetDefaults { tension = Just 0.1 }
  let ddBar       = defaultDatasetDefaults { barPercentage = Just 0.2 }
  let ddBubble    = defaultDatasetDefaults { radius = siValue 3.0 }
  let ddDoughnut  = defaultDatasetDefaults { circumference = Just 180.0 }
  let ddPie       = defaultDatasetDefaults { rotation = siValue 90.0 }
  let ddPolarArea = defaultDatasetDefaults { circular = siValue true }
  let ddRadar     = defaultDatasetDefaults { spanGaps = Just SpanGapsEnabled }
  let ddScatter   = defaultDatasetDefaults { pointRadius = siValue 4.0 }

  let cfg = defaultConfig
        { options = defaultOptions
            { datasets = Just
                { line: Just ddLine
                , bar: Just ddBar
                , bubble: Just ddBubble
                , doughnut: Just ddDoughnut
                , pie: Just ddPie
                , polarArea: Just ddPolarArea
                , radar: Just ddRadar
                , scatter: Just ddScatter
                }
            }
        }
  case Json.toObject (toChartJsConfig cfg) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "datasets" >>= Json.toObject of
    Nothing -> assertTrue' "all 8 datasets present" false
    Just ds -> do
      -- Every chart type key is present
      assertTrue' "line key present" (isJust (Object.lookup "line" ds))
      assertTrue' "bar key present" (isJust (Object.lookup "bar" ds))
      assertTrue' "bubble key present" (isJust (Object.lookup "bubble" ds))
      assertTrue' "doughnut key present" (isJust (Object.lookup "doughnut" ds))
      assertTrue' "pie key present" (isJust (Object.lookup "pie" ds))
      assertTrue' "polarArea key present" (isJust (Object.lookup "polarArea" ds))
      assertTrue' "radar key present" (isJust (Object.lookup "radar" ds))
      assertTrue' "scatter key present" (isJust (Object.lookup "scatter" ds))
      -- Each type's distinctive field lands in the right sub-object (no cross-contamination)
      assertEqual
        { actual: Object.lookup "line" ds >>= Json.toObject >>= Object.lookup "tension" >>= Json.toNumber
        , expected: Just 0.1
        }
      assertEqual
        { actual: Object.lookup "bar" ds >>= Json.toObject >>= Object.lookup "barPercentage" >>= Json.toNumber
        , expected: Just 0.2
        }
      assertEqual
        { actual: Object.lookup "bubble" ds >>= Json.toObject >>= Object.lookup "radius" >>= Json.toNumber
        , expected: Just 3.0
        }
      assertEqual
        { actual: Object.lookup "doughnut" ds >>= Json.toObject >>= Object.lookup "circumference" >>= Json.toNumber
        , expected: Just 180.0
        }
      assertEqual
        { actual: Object.lookup "pie" ds >>= Json.toObject >>= Object.lookup "rotation" >>= Json.toNumber
        , expected: Just 90.0
        }
      assertEqual
        { actual: Object.lookup "polarArea" ds >>= Json.toObject >>= Object.lookup "circular" >>= Json.toBoolean
        , expected: Just true
        }
      assertEqual
        { actual: Object.lookup "radar" ds >>= Json.toObject >>= Object.lookup "spanGaps" >>= Json.toBoolean
        , expected: Just true
        }
      assertEqual
        { actual: Object.lookup "scatter" ds >>= Json.toObject >>= Object.lookup "pointRadius" >>= Json.toNumber
        , expected: Just 4.0
        }
      -- Cross-contamination check: line should NOT have bar's barPercentage
      assertTrue' "line has no barPercentage"
        (isNothing (Object.lookup "line" ds >>= Json.toObject >>= Object.lookup "barPercentage"))

  -- All-Nothing DatasetsDefaults serializes as empty object (catMaybes drops all entries)
  let cfgEmpty = defaultConfig
        { options = defaultOptions { datasets = Just defaultDatasetsDefaults } }
  case Json.toObject (toChartJsConfig cfgEmpty) >>= Object.lookup "options" >>= Json.toObject >>= Object.lookup "datasets" >>= Json.toObject of
    Nothing -> assertTrue' "empty datasets present" false
    Just ds -> do
      assertTrue' "no line key" (isNothing (Object.lookup "line" ds))
      assertTrue' "no bar key" (isNothing (Object.lookup "bar" ds))
      assertTrue' "no bubble key" (isNothing (Object.lookup "bubble" ds))
      assertTrue' "no doughnut key" (isNothing (Object.lookup "doughnut" ds))
      assertTrue' "no pie key" (isNothing (Object.lookup "pie" ds))
      assertTrue' "no polarArea key" (isNothing (Object.lookup "polarArea" ds))
      assertTrue' "no radar key" (isNothing (Object.lookup "radar" ds))
      assertTrue' "no scatter key" (isNothing (Object.lookup "scatter" ds))

testChartOptionsStructuralSharedEncoder :: Effect Unit
testChartOptionsStructuralSharedEncoder = do
  -- Shared-encoder invariant: any field set on DatasetDefaults must serialize
  -- through datasetCommonFields the same way it would on a Dataset instance.
  -- Build a DatasetDefaults touching many categories at once and verify every
  -- field lands with the correct encoder output.
  let richDefaults = defaultDatasetDefaults
        { parsing = Just (defaultParsingConfig { xAxisKey = Just "x", yAxisKey = Just "y" })
        , backgroundColor = siValue (css "#112233")
        , borderColor = siValue (css "#445566")
        , borderWidth = siValue (BarBorderWidthUniform 1.5)
        , hidden = Just false
        , order = Just 3
        , stack = Just "stack-a"
        , clip = Just ClipDisabled
        , indexAxis = Just YAxis
        , fill = Just (SVal FillOrigin)
        , tension = Just 0.25
        , stepped = Just SteppedMiddle
        , spanGaps = Just (SpanGapsMax 7.5)
        , showLine = Just true
        , borderDash = Just (SVal [2.0, 4.0])
        , borderDashOffset = Just (SVal 0.5)
        , pointRadius = siValue 6.0
        , pointBackgroundColor = siValue (css "#778899")
        , barPercentage = Just 0.7
        , categoryPercentage = Just 0.9
        , barThickness = Just BarThicknessFlex
        , maxBarThickness = Just 40.0
        , grouped = Just true
        , circumference = Just 270.0
        , rotation = siValue 45.0
        , offset = siValue 12.0
        , spacing = Just 8.0
        , weight = Just 2.0
        , angle = Just 36.0
        , radius = siValue 5.0
        , hitRadius = siValue 10.0
        , animation = Just (AnimationEnabled (defaultAnimationConfig { duration = Just 333.0 }))
        , xAxisID = Just "xAxis0"
        , yAxisID = Just "yAxis0"
        }
  let cfg = defaultConfig
        { options = defaultOptions
            { datasets = Just (defaultDatasetsDefaults { line = Just richDefaults }) }
        }
  case Json.toObject (toChartJsConfig cfg) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "datasets" >>= Json.toObject >>= Object.lookup "line" >>= Json.toObject of
    Nothing -> assertTrue' "rich line defaults object" false
    Just l -> do
      -- parsing (object form — both keys set)
      case Object.lookup "parsing" l >>= Json.toObject of
        Nothing -> assertTrue' "parsing object" false
        Just p -> do
          assertEqual { actual: Object.lookup "xAxisKey" p >>= Json.toString, expected: Just "x" }
          assertEqual { actual: Object.lookup "yAxisKey" p >>= Json.toString, expected: Just "y" }
      assertEqual { actual: Object.lookup "backgroundColor" l >>= Json.toString, expected: Just "#112233" }
      assertEqual { actual: Object.lookup "borderColor" l >>= Json.toString, expected: Just "#445566" }
      assertEqual { actual: Object.lookup "borderWidth" l >>= Json.toNumber, expected: Just 1.5 }
      assertEqual { actual: Object.lookup "hidden" l >>= Json.toBoolean, expected: Just false }
      assertEqual { actual: Object.lookup "order" l >>= Json.toNumber, expected: Just 3.0 }
      assertEqual { actual: Object.lookup "stack" l >>= Json.toString, expected: Just "stack-a" }
      -- clip: ClipDisabled → false
      assertEqual { actual: Object.lookup "clip" l >>= Json.toBoolean, expected: Just false }
      assertEqual { actual: Object.lookup "indexAxis" l >>= Json.toString, expected: Just "y" }
      -- fill: FillOrigin → "origin"
      assertEqual { actual: Object.lookup "fill" l >>= Json.toString, expected: Just "origin" }
      assertEqual { actual: Object.lookup "tension" l >>= Json.toNumber, expected: Just 0.25 }
      -- stepped: SteppedMiddle → "middle"
      assertEqual { actual: Object.lookup "stepped" l >>= Json.toString, expected: Just "middle" }
      -- spanGaps: SpanGapsMax → number
      assertEqual { actual: Object.lookup "spanGaps" l >>= Json.toNumber, expected: Just 7.5 }
      assertEqual { actual: Object.lookup "showLine" l >>= Json.toBoolean, expected: Just true }
      -- borderDash: number array
      case Object.lookup "borderDash" l >>= Json.toArray of
        Nothing -> assertTrue' "borderDash array" false
        Just arr -> assertEqual { actual: map Json.toNumber arr, expected: [Just 2.0, Just 4.0] }
      assertEqual { actual: Object.lookup "borderDashOffset" l >>= Json.toNumber, expected: Just 0.5 }
      assertEqual { actual: Object.lookup "pointRadius" l >>= Json.toNumber, expected: Just 6.0 }
      assertEqual { actual: Object.lookup "pointBackgroundColor" l >>= Json.toString, expected: Just "#778899" }
      assertEqual { actual: Object.lookup "barPercentage" l >>= Json.toNumber, expected: Just 0.7 }
      assertEqual { actual: Object.lookup "categoryPercentage" l >>= Json.toNumber, expected: Just 0.9 }
      -- barThickness: BarThicknessFlex → "flex"
      assertEqual { actual: Object.lookup "barThickness" l >>= Json.toString, expected: Just "flex" }
      assertEqual { actual: Object.lookup "maxBarThickness" l >>= Json.toNumber, expected: Just 40.0 }
      assertEqual { actual: Object.lookup "grouped" l >>= Json.toBoolean, expected: Just true }
      assertEqual { actual: Object.lookup "circumference" l >>= Json.toNumber, expected: Just 270.0 }
      assertEqual { actual: Object.lookup "rotation" l >>= Json.toNumber, expected: Just 45.0 }
      assertEqual { actual: Object.lookup "offset" l >>= Json.toNumber, expected: Just 12.0 }
      assertEqual { actual: Object.lookup "spacing" l >>= Json.toNumber, expected: Just 8.0 }
      assertEqual { actual: Object.lookup "weight" l >>= Json.toNumber, expected: Just 2.0 }
      assertEqual { actual: Object.lookup "angle" l >>= Json.toNumber, expected: Just 36.0 }
      assertEqual { actual: Object.lookup "radius" l >>= Json.toNumber, expected: Just 5.0 }
      assertEqual { actual: Object.lookup "hitRadius" l >>= Json.toNumber, expected: Just 10.0 }
      -- animation field (roadmap #18) flows through the shared encoder too
      case Object.lookup "animation" l >>= Json.toObject of
        Nothing -> assertTrue' "rich animation object" false
        Just a -> assertEqual { actual: Object.lookup "duration" a >>= Json.toNumber, expected: Just 333.0 }
      assertEqual { actual: Object.lookup "xAxisID" l >>= Json.toString, expected: Just "xAxis0" }
      assertEqual { actual: Object.lookup "yAxisID" l >>= Json.toString, expected: Just "yAxis0" }

testChartOptionsStructuralCoexistence :: Effect Unit
testChartOptionsStructuralCoexistence = do
  -- options.datasets.line defaults coexist with the actual data.datasets array —
  -- they live in different parts of the emitted config and must not conflict.
  let ds = defaultDataset
        { label = "Series A"
        , "data" = fromNumbers [1.0, 2.0, 3.0]
        , backgroundColor = siValue (css "#ff0000")
        }
  let cfg = defaultConfig
        { chartType = Line
        , labels = [SingleLine "a", SingleLine "b", SingleLine "c"]
        , datasets = [ds]
        , options = defaultOptions
            { datasets = Just (defaultDatasetsDefaults
                { line = Just (defaultDatasetDefaults
                    { tension = Just 0.5
                    , borderColor = siValue (css "#0000ff")
                    })
                })
            }
        }
  let json = toChartJsConfig cfg
  -- data.datasets[0] still holds the actual dataset instance
  case Json.toObject json >>= Object.lookup "data" >>= Json.toObject >>= Object.lookup "datasets" >>= Json.toArray of
    Nothing -> assertTrue' "data.datasets is array" false
    Just arr -> case arr of
      [d] -> case Json.toObject d of
        Nothing -> assertTrue' "data.datasets[0] object" false
        Just dObj -> do
          assertEqual { actual: Object.lookup "label" dObj >>= Json.toString, expected: Just "Series A" }
          assertEqual { actual: Object.lookup "backgroundColor" dObj >>= Json.toString, expected: Just "#ff0000" }
      _ -> assertTrue' "exactly one dataset" false
  -- options.datasets.line holds the defaults — unchanged by the instance
  case Json.toObject json >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "datasets" >>= Json.toObject >>= Object.lookup "line" >>= Json.toObject of
    Nothing -> assertTrue' "options.datasets.line object" false
    Just l -> do
      assertEqual { actual: Object.lookup "tension" l >>= Json.toNumber, expected: Just 0.5 }
      assertEqual { actual: Object.lookup "borderColor" l >>= Json.toString, expected: Just "#0000ff" }
      -- Identity fields from the instance must NOT leak into defaults
      assertTrue' "defaults has no label" (isNothing (Object.lookup "label" l))
      assertTrue' "defaults has no data" (isNothing (Object.lookup "data" l))

testDefaultParsingConfig :: Effect Unit
testDefaultParsingConfig = do
  assertEqual { actual: defaultParsingConfig.xAxisKey, expected: Nothing }
  assertEqual { actual: defaultParsingConfig.yAxisKey, expected: Nothing }
  assertEqual { actual: defaultParsingConfig.key, expected: Nothing }
  -- defaultDataset.parsing is Nothing
  assertEqual { actual: defaultDataset.parsing, expected: Nothing }

-- | Covers roadmap item #17 — `PSImage Foreign` constructor on `PointStyle`
-- | for image-based point markers. Verifies:
-- |
-- |   (a) JSON path: a `PSImage` dataset `pointStyle` serializes as `null`
-- |       in the config (no schema change — image references come back
-- |       through the overlay merge).
-- |   (b) Overlay path: `extractDatasetOverlays` picks up a dataset with a
-- |       `PSImage` and includes `pointStyle` in its overlay object. The
-- |       overlay value is the live reference in single form, or an array
-- |       with the live reference in per-item form.
-- |   (c) `PointStyle` instances: `eq`, `show`, and `pointStyleToString`
-- |       all handle `PSImage` without crashing.
-- |   (d) Interop with existing color overlays: a dataset with both a
-- |       gradient color AND a PSImage emits BOTH keys in one overlay.
-- |   (e) The `psImage` typed helper has the expected signature.
testPointStyleImage :: Effect Unit
testPointStyleImage = do
  -- Build a fake image reference — we can't construct a real
  -- HTMLImageElement without a DOM, but any Foreign value is enough for
  -- the JSON-path assertions. The integration test suite exercises the
  -- round-trip with a real JSDOM Image.
  let fakeImg = unsafeToForeign { tag: "fake-image-ref" }

  -- (c) Instances don't crash on PSImage.
  assertFalse (PSImage fakeImg == PSImage fakeImg)        -- conservative Foreign eq
  assertTrue' "PSImage shown without crash" (show (PSImage fakeImg) == "(PSImage ...)")
  assertTrue' "pointStyleToString PSImage is empty" (pointStyleToString (PSImage fakeImg) == "")
  -- String variants still work as before.
  assertTrue' "PSCircle eq itself" (PSCircle == PSCircle)
  assertTrue' "PSFalse eq itself" (PSFalse == PSFalse)
  assertTrue' "PSCircle /= PSStar" (PSCircle /= PSStar)
  assertEqual { actual: pointStyleToString PSCircle, expected: "circle" }
  assertEqual { actual: pointStyleToString PSFalse, expected: "false" }

  -- (a) JSON path: single PSImage → pointStyle: null
  let ds1 = defaultDataset
        { "data" = fromNumbers [1.0, 2.0]
        , pointStyle = siValue (PSImage fakeImg)
        }
  case getFirstDatasetField "pointStyle" (toChartJsConfig (defaultConfig { datasets = [ds1] })) of
    Nothing -> assertTrue' "pointStyle key present" false
    Just v -> assertTrue' "single PSImage serializes as null" (Json.isNull v)

  -- (a) JSON path: per-item mixed array → ["circle", null, "star"]
  let ds2 = defaultDataset
        { "data" = fromNumbers [1.0, 2.0, 3.0]
        , pointStyle = siArray [PSCircle, PSImage fakeImg, PSStar]
        }
  case getFirstDatasetField "pointStyle" (toChartJsConfig (defaultConfig { datasets = [ds2] })) >>= Json.toArray of
    Nothing -> assertTrue' "pointStyle mixed array" false
    Just arr -> do
      assertEqual { actual: map Json.toString arr, expected: [Just "circle", Nothing, Just "star"] }
      case arr of
        [_, nullSlot, _] -> assertTrue' "middle slot is null" (Json.isNull nullSlot)
        _ -> assertTrue' "array length 3" false

  -- (a) JSON path: unchanged behavior for string/false variants
  let ds3 = defaultDataset
        { "data" = fromNumbers [1.0]
        , pointStyle = siValue PSCircle
        }
  case getFirstDatasetField "pointStyle" (toChartJsConfig (defaultConfig { datasets = [ds3] })) of
    Nothing -> assertTrue' "string pointStyle present" false
    Just v -> assertEqual { actual: Json.toString v, expected: Just "circle" }

  let ds4 = defaultDataset
        { "data" = fromNumbers [1.0]
        , pointStyle = siValue PSFalse
        }
  case getFirstDatasetField "pointStyle" (toChartJsConfig (defaultConfig { datasets = [ds4] })) of
    Nothing -> assertTrue' "false pointStyle present" false
    Just v -> assertEqual { actual: Json.toBoolean v, expected: Just false }

  -- (b) Overlay path: all-string datasets produce no overlay.
  assertTrue' "all-string pointStyle yields no overlay"
    (isNothing (extractDatasetOverlays [ds3, ds4]))

  -- (b) Overlay path: single PSImage produces an overlay with pointStyle.
  case extractDatasetOverlays [ds1] of
    Nothing -> assertTrue' "PSImage dataset yields overlay" false
    Just overlays -> do
      assertEqual { actual: Array.length overlays, expected: 1 }
      let overlayObj = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      assertTrue' "overlay has pointStyle key" (isJust (Object.lookup "pointStyle" overlayObj))
      -- No other keys leak in (ds1 has no non-CSS colors)
      assertEqual { actual: Object.size overlayObj, expected: 1 }

  -- (b) Overlay path: per-item mixed array produces an overlay whose
  -- pointStyle value is itself a 3-element array.
  case extractDatasetOverlays [ds2] of
    Nothing -> assertTrue' "mixed PSImage yields overlay" false
    Just overlays -> do
      let overlayObj = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      case Object.lookup "pointStyle" overlayObj of
        Nothing -> assertTrue' "pointStyle key in overlay" false
        Just fgn -> do
          let arr = unsafeCoerce fgn :: Array Foreign
          assertEqual { actual: Array.length arr, expected: 3 }
          -- index 0 is the string "circle" (passed through unsafeToForeign)
          assertEqual
            { actual: (unsafeCoerce (unsafePartial (Array.unsafeIndex arr 0)) :: String)
            , expected: "circle"
            }
          -- index 2 is the string "star"
          assertEqual
            { actual: (unsafeCoerce (unsafePartial (Array.unsafeIndex arr 2)) :: String)
            , expected: "star"
            }

  -- (d) Interop: dataset with BOTH gradient color AND PSImage emits both
  -- overlay keys. Fake a gradient via unsafeCoerce since constructing a
  -- real CanvasGradient requires a DOM context.
  let fakeGradient = unsafeCoerce { fake: "gradient" } :: CanvasGradient
  let ds5 = defaultDataset
        { "data" = fromNumbers [1.0]
        , backgroundColor = siValue (GradientColor fakeGradient)
        , pointStyle = siValue (PSImage fakeImg)
        }
  case extractDatasetOverlays [ds5] of
    Nothing -> assertTrue' "combined overlay" false
    Just overlays -> do
      let overlayObj = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      assertTrue' "has backgroundColor" (isJust (Object.lookup "backgroundColor" overlayObj))
      assertTrue' "has pointStyle" (isJust (Object.lookup "pointStyle" overlayObj))
      assertEqual { actual: Object.size overlayObj, expected: 2 }

  -- (b) pointStyleToForeign exhaustively exercises every branch.
  let fCircle = pointStyleToForeign PSCircle
  assertEqual { actual: (unsafeCoerce fCircle :: String), expected: "circle" }
  let fFalse = pointStyleToForeign PSFalse
  assertEqual { actual: (unsafeCoerce fFalse :: Boolean), expected: false }
  -- PSImage passes through unchanged
  let fImg = pointStyleToForeign (PSImage fakeImg)
  -- Can't directly compare Foreign references, but we can coerce back to
  -- the original shape and check the tag.
  let imgObj = unsafeCoerce fImg :: { tag :: String }
  assertEqual { actual: imgObj.tag, expected: "fake-image-ref" }

  -- indexablePointStyleToForeign Single form
  let iSingle = indexablePointStyleToForeign (Single PSCircle)
  assertEqual { actual: (unsafeCoerce iSingle :: String), expected: "circle" }
  -- PerItem form produces an array
  let iPer = indexablePointStyleToForeign (PerItem [PSCircle, PSRect])
  let iArr = unsafeCoerce iPer :: Array Foreign
  assertEqual { actual: Array.length iArr, expected: 2 }

  -- (e) `psImage` typed helper: forces the compiler to verify the
  -- signature. No runtime call since we have no real HTMLImageElement.
  let _psImageSig = psImage :: HTMLImageElement -> PointStyle

  -- (#23/#32) Per-segment line styling. `segment :: Maybe Foreign` now
  -- goes through the JSON path (not overlay), same as `datalabels`.
  -- Function properties survive because no JSON.stringify.
  let fakeSegment = unsafeToForeign { borderColor: "#ff0000", borderDash: [4, 4] }
  let dsSegment = defaultDataset
        { "data" = fromNumbers [1.0, 2.0, 3.0]
        , segment = Just fakeSegment
        }
  -- segment no longer appears in the overlay...
  assertTrue' "segment-only dataset yields no overlay"
    (isNothing (extractDatasetOverlays [dsSegment]))
  -- ...but it appears in the JSON config at data.datasets[0].segment
  case getFirstDataset (toChartJsConfig (defaultConfig { datasets = [dsSegment] })) of
    Nothing -> assertTrue' "segment dataset in JSON" false
    Just obj -> do
      case Object.lookup "segment" obj >>= Json.toObject of
        Nothing -> assertTrue' "segment key in JSON" false
        Just seg -> do
          assertEqual
            { actual: Object.lookup "borderColor" seg >>= Json.toString
            , expected: Just "#ff0000"
            }

  -- All-CSS dataset with no segment still yields no overlay.
  let dsNoSegment = defaultDataset
        { "data" = fromNumbers [1.0]
        , backgroundColor = siValue (css "#abc")
        }
  assertTrue' "no segment yields no overlay" (isNothing (extractDatasetOverlays [dsNoSegment]))

  -- defaultDataset.segment is Nothing
  assertTrue' "defaultDataset.segment is Nothing" (isNothing defaultDataset.segment)
  assertTrue' "defaultDatasetDefaults.segment is Nothing" (isNothing defaultDatasetDefaults.segment)

  -- (f) Multi-dataset alignment: `extractDatasetOverlays` walks an
  -- `Array Dataset` and must return per-index overlays with the same
  -- cardinality as the input, using empty objects for datasets that
  -- have no non-JSON values. This exercises the `toOverlayOrEmpty`
  -- helper's alignment behavior that no existing test pinned.
  let dsA = defaultDataset
        { label = "has-image"
        , "data" = fromNumbers [1.0]
        , pointStyle = siValue (PSImage fakeImg)
        }
  let dsB = defaultDataset
        { label = "all-css"
        , "data" = fromNumbers [2.0]
        , backgroundColor = siValue (css "#abcdef")
        , pointStyle = siValue PSCircle
        }
  let dsC = defaultDataset
        { label = "also-image"
        , "data" = fromNumbers [3.0]
        , pointStyle = siArray [PSCircle, PSImage fakeImg]
        }
  case extractDatasetOverlays [dsA, dsB, dsC] of
    Nothing -> assertTrue' "multi-dataset overlay" false
    Just overlays -> do
      -- Cardinality matches the input array.
      assertEqual { actual: Array.length overlays, expected: 3 }
      -- Index 0 has a pointStyle overlay entry.
      let o0 = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      assertTrue' "ds[0] has pointStyle" (isJust (Object.lookup "pointStyle" o0))
      assertEqual { actual: Object.size o0, expected: 1 }
      -- Index 1 is an empty object (the `toOverlayOrEmpty Nothing` case).
      let o1 = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 1)) :: Object.Object Foreign
      assertEqual { actual: Object.size o1, expected: 0 }
      -- Index 2 has a pointStyle overlay entry (per-item form).
      let o2 = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 2)) :: Object.Object Foreign
      assertTrue' "ds[2] has pointStyle" (isJust (Object.lookup "pointStyle" o2))
      assertEqual { actual: Object.size o2, expected: 1 }

  -- (g) Options-level PSImage silent-failure pin. The doc comment on
  -- `PointStyle` says setting `PSImage` on options-level fields
  -- (`LegendLabelsConfig.pointStyle`, `PointElementConfig.pointStyle`,
  -- `BarElementConfig.pointStyle`) silently produces `null` in the JSON
  -- with no overlay replacement. This is a *known unsupported scope*,
  -- but pinning the behavior in a test makes sure a future refactor
  -- can't quietly start emitting something else (e.g. `""` from the
  -- catchall branch in `pointStyleToJson`) without breaking this test.
  --
  -- LegendLabelsConfig.pointStyle
  let cfgLegend = defaultConfig
        { options = defaultOptions
            { plugins = Just (defaultPluginsConfig
                { legend = Just (defaultLegendConfig
                    { labels = Just (defaultLegendLabelsConfig
                        { pointStyle = Just (PSImage fakeImg) })
                    })
                })
            }
        }
  case Json.toObject (toChartJsConfig cfgLegend) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "plugins" >>= Json.toObject
       >>= Object.lookup "legend" >>= Json.toObject
       >>= Object.lookup "labels" >>= Json.toObject
       >>= Object.lookup "pointStyle" of
    Nothing -> assertTrue' "legend.labels.pointStyle key present" false
    Just v -> assertTrue' "legend.labels.pointStyle PSImage serializes as null" (Json.isNull v)

  -- PointElementConfig.pointStyle (#37: now ScriptableIndexable)
  let cfgPoint = defaultConfig
        { options = defaultOptions
            { elements = Just (defaultElementsConfig
                { point = Just (defaultPointElementConfig
                    { pointStyle = siValue (PSImage fakeImg) })
                })
            }
        }
  case Json.toObject (toChartJsConfig cfgPoint) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "point" >>= Json.toObject
       >>= Object.lookup "pointStyle" of
    Nothing -> assertTrue' "elements.point.pointStyle key present" false
    Just v -> assertTrue' "elements.point.pointStyle PSImage serializes as null" (Json.isNull v)

  -- BarElementConfig.pointStyle (rare but supported by the type; #37: now ScriptableIndexable)
  let cfgBar = defaultConfig
        { options = defaultOptions
            { elements = Just (defaultElementsConfig
                { bar = Just (defaultBarElementConfig
                    { pointStyle = siValue (PSImage fakeImg) })
                })
            }
        }
  case Json.toObject (toChartJsConfig cfgBar) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "bar" >>= Json.toObject
       >>= Object.lookup "pointStyle" of
    Nothing -> assertTrue' "elements.bar.pointStyle key present" false
    Just v -> assertTrue' "elements.bar.pointStyle PSImage serializes as null" (Json.isNull v)

  pure unit

-- | Covers roadmap item #18 — per-dataset animation overrides. Adds
-- | `animation`, `animations`, `transitions` fields to `DatasetCommonRow`
-- | so they flow through both `Dataset` instances and per-chart-type
-- | defaults via `DatasetsDefaults`. All three reuse the existing
-- | encoders that previously only ran for chart-level `ChartOptions`.
-- |
-- | Scope: dataset-level animation callbacks (`onProgress` /
-- | `onComplete`) are NOT supported — use the chart-level overlay path
-- | in `Chartjs.Callbacks` instead. This test only exercises the JSON
-- | path; there is no overlay involvement.
testDatasetAnimationOverrides :: Effect Unit
testDatasetAnimationOverrides = do
  -- (1) animation = AnimationDisabled → "animation": false
  let dsDisabled = defaultDataset
        { "data" = fromNumbers [1.0, 2.0]
        , animation = Just AnimationDisabled
        }
  case getFirstDatasetField "animation" (toChartJsConfig (defaultConfig { datasets = [dsDisabled] })) of
    Nothing -> assertTrue' "disabled animation key present" false
    Just v -> assertEqual { actual: Json.toBoolean v, expected: Just false }

  -- (2) animation = AnimationEnabled { duration, easing, delay } → object form
  let dsEnabled = defaultDataset
        { "data" = fromNumbers [1.0, 2.0]
        , animation = Just (AnimationEnabled (defaultAnimationConfig
            { duration = Just 750.0
            , easing = Just EaseLinear
            , delay = Just 100.0
            }))
        }
  case getFirstDatasetField "animation" (toChartJsConfig (defaultConfig { datasets = [dsEnabled] })) >>= Json.toObject of
    Nothing -> assertTrue' "enabled animation object" false
    Just a -> do
      assertEqual { actual: Object.lookup "duration" a >>= Json.toNumber, expected: Just 750.0 }
      assertEqual { actual: Object.lookup "easing" a >>= Json.toString, expected: Just "linear" }
      assertEqual { actual: Object.lookup "delay" a >>= Json.toNumber, expected: Just 100.0 }

  -- (2.5) animation = AnimationEnabled defaultAnimationConfig → empty
  -- object {}. This is the "use all defaults" boundary case — distinct
  -- from `Nothing` (key absent) and `AnimationDisabled` (the JS `false`
  -- form). All three states need to round-trip distinctly so consumers
  -- can express each one explicitly.
  let dsEnabledDefaults = defaultDataset
        { "data" = fromNumbers [1.0]
        , animation = Just (AnimationEnabled defaultAnimationConfig)
        }
  case getFirstDatasetField "animation" (toChartJsConfig (defaultConfig { datasets = [dsEnabledDefaults] })) of
    Nothing -> assertTrue' "enabled-defaults animation key present" false
    Just v -> case Json.toObject v of
      Nothing -> assertTrue' "enabled-defaults animation is object (not false, not absent)" false
      Just o -> assertEqual { actual: Object.size o, expected: 0 }

  -- (3) animations: per-property settings (tier 2)
  let tensionProp = AnimationPropertyEnabled (defaultAnimationPropertyConfig
        { duration = Just 1000.0
        , easing = Just EaseInOutCubic
        , from = Just (AVNumber 0.0)
        , to = Just (AVNumber 1.0)
        })
  let colorsProp = AnimationPropertyEnabled (defaultAnimationPropertyConfig
        { "type" = Just ATColor
        , duration = Just 500.0
        })
  let animationsMap = Object.fromFoldable
        [ Tuple "tension" tensionProp
        , Tuple "colors" colorsProp
        , Tuple "x" AnimationPropertyDisabled
        ]
  let dsAnims = defaultDataset
        { "data" = fromNumbers [1.0, 2.0]
        , animations = Just animationsMap
        }
  case getFirstDatasetField "animations" (toChartJsConfig (defaultConfig { datasets = [dsAnims] })) >>= Json.toObject of
    Nothing -> assertTrue' "animations object" false
    Just a -> do
      -- three keys present
      assertEqual { actual: Object.size a, expected: 3 }
      assertTrue' "tension present" (isJust (Object.lookup "tension" a))
      assertTrue' "colors present" (isJust (Object.lookup "colors" a))
      -- x is AnimationPropertyDisabled → false, not an object
      case Object.lookup "x" a of
        Nothing -> assertTrue' "x key present" false
        Just v -> assertEqual { actual: Json.toBoolean v, expected: Just false }
      -- tension entry has duration/easing/from/to
      case Object.lookup "tension" a >>= Json.toObject of
        Nothing -> assertTrue' "tension is object" false
        Just t -> do
          assertEqual { actual: Object.lookup "duration" t >>= Json.toNumber, expected: Just 1000.0 }
          assertEqual { actual: Object.lookup "easing" t >>= Json.toString, expected: Just "easeInOutCubic" }
          assertEqual { actual: Object.lookup "from" t >>= Json.toNumber, expected: Just 0.0 }
          assertEqual { actual: Object.lookup "to" t >>= Json.toNumber, expected: Just 1.0 }

  -- (4) transitions: per-mode overrides (tier 3). `TransitionConfig.animation`
  -- accepts `AnimationSetting`, so each mode can use `AnimationEnabled cfg`
  -- (object form) or `AnimationDisabled` (the JS `false` form). The
  -- "instant transition" idiom uses AnimationDisabled below.
  let activeTrans = defaultTransitionConfig
        { animation = Just (AnimationEnabled (defaultAnimationConfig { duration = Just 400.0 })) }
  let hideTrans = defaultTransitionConfig
        { animation = Just AnimationDisabled }
  let transitionsMap = Object.fromFoldable
        [ Tuple "active" activeTrans
        , Tuple "hide" hideTrans
        ]
  let dsTrans = defaultDataset
        { "data" = fromNumbers [1.0, 2.0]
        , transitions = Just transitionsMap
        }
  case getFirstDatasetField "transitions" (toChartJsConfig (defaultConfig { datasets = [dsTrans] })) >>= Json.toObject of
    Nothing -> assertTrue' "transitions object" false
    Just t -> do
      assertEqual { actual: Object.size t, expected: 2 }
      assertTrue' "active mode present" (isJust (Object.lookup "active" t))
      assertTrue' "hide mode present" (isJust (Object.lookup "hide" t))
      -- active mode: animation is AnimationEnabled → object with duration
      case Object.lookup "active" t >>= Json.toObject >>= Object.lookup "animation" >>= Json.toObject of
        Nothing -> assertTrue' "active.animation object" false
        Just aConfig ->
          assertEqual { actual: Object.lookup "duration" aConfig >>= Json.toNumber, expected: Just 400.0 }
      -- hide mode: animation is AnimationDisabled → JS boolean false
      -- (not an object). This is the new behavior unlocked by widening
      -- TransitionConfig.animation to AnimationSetting.
      case Object.lookup "hide" t >>= Json.toObject >>= Object.lookup "animation" of
        Nothing -> assertTrue' "hide.animation present" false
        Just v -> assertEqual { actual: Json.toBoolean v, expected: Just false }

  -- (5) All three fields on the same dataset simultaneously.
  let dsAll = defaultDataset
        { "data" = fromNumbers [1.0]
        , animation = Just (AnimationEnabled (defaultAnimationConfig { duration = Just 200.0 }))
        , animations = Just (Object.fromFoldable [Tuple "y" AnimationPropertyDisabled])
        , transitions = Just (Object.fromFoldable [Tuple "resize" defaultTransitionConfig])
        }
  case getFirstDataset (toChartJsConfig (defaultConfig { datasets = [dsAll] })) of
    Nothing -> assertTrue' "all-three dataset" false
    Just d -> do
      assertTrue' "animation present" (isJust (Object.lookup "animation" d))
      assertTrue' "animations present" (isJust (Object.lookup "animations" d))
      assertTrue' "transitions present" (isJust (Object.lookup "transitions" d))

  -- (6) Per-chart-type defaults via DatasetsDefaults.line (shared encoder
  -- flow) — pins the row-polymorphism invariant for the new fields.
  let cfgDefaults = defaultConfig
        { options = defaultOptions
            { datasets = Just (defaultDatasetsDefaults
                { line = Just (defaultDatasetDefaults
                    { animation = Just (AnimationEnabled (defaultAnimationConfig
                        { duration = Just 1500.0 }))
                    , animations = Just (Object.fromFoldable [Tuple "y" AnimationPropertyDisabled])
                    , transitions = Just (Object.fromFoldable
                        [ Tuple "show" (defaultTransitionConfig
                            { animation = Just (AnimationEnabled (defaultAnimationConfig { duration = Just 600.0 })) })
                        ])
                    })
                })
            }
        }
  case Json.toObject (toChartJsConfig cfgDefaults) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "datasets" >>= Json.toObject
       >>= Object.lookup "line" >>= Json.toObject of
    Nothing -> assertTrue' "line defaults present" false
    Just l -> do
      -- animation field lands via the shared encoder
      case Object.lookup "animation" l >>= Json.toObject of
        Nothing -> assertTrue' "line.animation object" false
        Just a ->
          assertEqual { actual: Object.lookup "duration" a >>= Json.toNumber, expected: Just 1500.0 }
      -- animations field lands
      assertTrue' "line.animations present" (isJust (Object.lookup "animations" l))
      -- transitions field lands
      case Object.lookup "transitions" l >>= Json.toObject >>= Object.lookup "show"
           >>= Json.toObject >>= Object.lookup "animation" >>= Json.toObject of
        Nothing -> assertTrue' "line.transitions.show.animation object" false
        Just a ->
          assertEqual { actual: Object.lookup "duration" a >>= Json.toNumber, expected: Just 600.0 }

  -- (7) Coexistence with chart-level animation: both land in their
  -- respective paths without interfering.
  let cfgCoexist = defaultConfig
        { datasets =
            [ defaultDataset
                { label = "coexist"
                , "data" = fromNumbers [1.0]
                , animation = Just (AnimationEnabled (defaultAnimationConfig { duration = Just 111.0 }))
                }
            ]
        , options = defaultOptions
            { animation = Just (AnimationEnabled (defaultAnimationConfig { duration = Just 999.0 }))
            }
        }
  let json = toChartJsConfig cfgCoexist
  -- chart-level animation at options.animation
  case Json.toObject json >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "animation" >>= Json.toObject of
    Nothing -> assertTrue' "chart-level animation present" false
    Just a ->
      assertEqual { actual: Object.lookup "duration" a >>= Json.toNumber, expected: Just 999.0 }
  -- dataset-level animation at data.datasets[0].animation
  case getFirstDatasetField "animation" json >>= Json.toObject of
    Nothing -> assertTrue' "dataset-level animation present" false
    Just a ->
      assertEqual { actual: Object.lookup "duration" a >>= Json.toNumber, expected: Just 111.0 }

  -- (8) Defaults are Nothing for all three new fields
  assertTrue' "defaultDataset.animation is Nothing" (isNothing defaultDataset.animation)
  assertTrue' "defaultDataset.animations is Nothing" (isNothing defaultDataset.animations)
  assertTrue' "defaultDataset.transitions is Nothing" (isNothing defaultDataset.transitions)
  assertTrue' "defaultDatasetDefaults.animation is Nothing" (isNothing defaultDatasetDefaults.animation)
  assertTrue' "defaultDatasetDefaults.animations is Nothing" (isNothing defaultDatasetDefaults.animations)
  assertTrue' "defaultDatasetDefaults.transitions is Nothing" (isNothing defaultDatasetDefaults.transitions)

-- | Covers roadmap item #19 — `ScaleConfig.min` / `max` / `suggestedMin` /
-- | `suggestedMax` widened from `Maybe Number` to `Maybe ScaleMinMax`
-- | (a 2-constructor ADT: `SMNumber Number | SMString String`). String
-- | values are required for category scales (matching a label) and time
-- | scales (an ISO date or any string the time adapter parses). Chart.js's
-- | `CoreScaleOptions` types these as `unknown`; `CategoryScaleOptions`
-- | and `TimeScaleOptions` narrow them to `string | number`.
-- |
-- | Verifies: (a) both ADT branches serialize correctly, (b) all four
-- | fields accept both forms, (c) a single scale can mix forms across
-- | the four fields (e.g. numeric min, string max), (d) defaults are
-- | Nothing.
testScaleMinMax :: Effect Unit
testScaleMinMax = do
  -- (a) SMNumber branch — numeric form for linear/log scales
  let cfgNumeric = defaultConfig
        { options = defaultOptions
            { scales = Just $ Object.fromFoldable
                [ Tuple "y" (defaultScaleConfig
                    { min = Just (SMNumber 0.0)
                    , max = Just (SMNumber 100.0)
                    , suggestedMin = Just (SMNumber (-10.0))
                    , suggestedMax = Just (SMNumber 110.0)
                    })
                ]
            }
        }
  case Json.toObject (toChartJsConfig cfgNumeric) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject
       >>= Object.lookup "y" >>= Json.toObject of
    Nothing -> assertTrue' "numeric scale present" false
    Just s -> do
      assertEqual { actual: Object.lookup "min" s >>= Json.toNumber, expected: Just 0.0 }
      assertEqual { actual: Object.lookup "max" s >>= Json.toNumber, expected: Just 100.0 }
      assertEqual { actual: Object.lookup "suggestedMin" s >>= Json.toNumber, expected: Just (-10.0) }
      assertEqual { actual: Object.lookup "suggestedMax" s >>= Json.toNumber, expected: Just 110.0 }

  -- (b) SMString branch — string form for category and time scales
  let cfgString = defaultConfig
        { options = defaultOptions
            { scales = Just $ Object.fromFoldable
                [ Tuple "x" (defaultScaleConfig
                    { min = Just (SMString "Jan")
                    , max = Just (SMString "Dec")
                    , suggestedMin = Just (SMString "Feb")
                    , suggestedMax = Just (SMString "Nov")
                    })
                ]
            }
        }
  case Json.toObject (toChartJsConfig cfgString) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject
       >>= Object.lookup "x" >>= Json.toObject of
    Nothing -> assertTrue' "string scale present" false
    Just s -> do
      assertEqual { actual: Object.lookup "min" s >>= Json.toString, expected: Just "Jan" }
      assertEqual { actual: Object.lookup "max" s >>= Json.toString, expected: Just "Dec" }
      assertEqual { actual: Object.lookup "suggestedMin" s >>= Json.toString, expected: Just "Feb" }
      assertEqual { actual: Object.lookup "suggestedMax" s >>= Json.toString, expected: Just "Nov" }

  -- (c) Mixed forms across the four fields on a single scale —
  -- exercises the per-field encoder independence (numeric min + string
  -- max isn't a real Chart.js use case but the encoder must support it
  -- because the four fields are independently typed).
  let cfgMixed = defaultConfig
        { options = defaultOptions
            { scales = Just $ Object.fromFoldable
                [ Tuple "x" (defaultScaleConfig
                    { min = Just (SMNumber 1.5)
                    , max = Just (SMString "2025-01-15")
                    , suggestedMin = Just (SMString "2024-12-01")
                    , suggestedMax = Just (SMNumber 99.9)
                    })
                ]
            }
        }
  case Json.toObject (toChartJsConfig cfgMixed) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject
       >>= Object.lookup "x" >>= Json.toObject of
    Nothing -> assertTrue' "mixed scale present" false
    Just s -> do
      assertEqual { actual: Object.lookup "min" s >>= Json.toNumber, expected: Just 1.5 }
      assertEqual { actual: Object.lookup "max" s >>= Json.toString, expected: Just "2025-01-15" }
      assertEqual { actual: Object.lookup "suggestedMin" s >>= Json.toString, expected: Just "2024-12-01" }
      assertEqual { actual: Object.lookup "suggestedMax" s >>= Json.toNumber, expected: Just 99.9 }

  -- (d) Time scale ISO date string — the canonical use case for the
  -- string form. Not strictly different from (b) but documents intent.
  let cfgTime = defaultConfig
        { options = defaultOptions
            { scales = Just $ Object.fromFoldable
                [ Tuple "x" (defaultScaleConfig
                    { "type" = Just TimeScale
                    , min = Just (SMString "2026-01-01T00:00:00Z")
                    , max = Just (SMString "2026-12-31T23:59:59Z")
                    })
                ]
            }
        }
  case Json.toObject (toChartJsConfig cfgTime) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject
       >>= Object.lookup "x" >>= Json.toObject of
    Nothing -> assertTrue' "time scale present" false
    Just s -> do
      assertEqual { actual: Object.lookup "type" s >>= Json.toString, expected: Just "time" }
      assertEqual { actual: Object.lookup "min" s >>= Json.toString, expected: Just "2026-01-01T00:00:00Z" }
      assertEqual { actual: Object.lookup "max" s >>= Json.toString, expected: Just "2026-12-31T23:59:59Z" }

  -- (e) Defaults: all four fields are Nothing on defaultScaleConfig.
  -- Verifies the type widening didn't accidentally pre-populate any of
  -- them.
  assertTrue' "defaultScaleConfig.min is Nothing" (isNothing defaultScaleConfig.min)
  assertTrue' "defaultScaleConfig.max is Nothing" (isNothing defaultScaleConfig.max)
  assertTrue' "defaultScaleConfig.suggestedMin is Nothing" (isNothing defaultScaleConfig.suggestedMin)
  assertTrue' "defaultScaleConfig.suggestedMax is Nothing" (isNothing defaultScaleConfig.suggestedMax)

  -- (f) Eq/Show instances on the new ADT — derived via Generic, but
  -- pin the behavior in case a future refactor changes the derivation.
  assertTrue' "SMNumber 1.0 == SMNumber 1.0" (SMNumber 1.0 == SMNumber 1.0)
  assertFalse (SMNumber 1.0 == SMNumber 2.0)
  assertTrue' "SMString \"a\" == SMString \"a\"" (SMString "a" == SMString "a")
  assertFalse (SMString "a" == SMString "b")
  assertFalse (SMNumber 1.0 == SMString "1")  -- cross-constructor

-- | Covers the `createChartAuto` / `updateChartAuto` convenience helpers
-- | in `Chartjs`. These wrap the raw FFI variants and route based on
-- | `hasOverlays` — the point of the test is to pin the routing decision
-- | (which is the load-bearing piece) and the helper signatures. The
-- | actual FFI calls aren't runnable here since there's no DOM; the
-- | integration test suite exercises `createChartWithCallbacks` separately
-- | and both branches of the dispatch land at already-tested wrappers.
testAutoChartHelpers :: Effect Unit
testAutoChartHelpers = do
  -- (1) Plain config + no callbacks → hasOverlays returns false, so the
  -- auto dispatch would pick the fast path (plain createChart).
  let plainCfg = defaultConfig
        { datasets =
            [ defaultDataset
                { label = "A"
                , "data" = fromNumbers [1.0, 2.0, 3.0]
                , backgroundColor = siValue (css "#4CAF50")
                }
            ]
        }
  assertFalse (hasOverlays defaultCallbacks plainCfg)

  -- (2) Config with a PSImage dataset field → hasOverlays true via
  -- extractDatasetOverlays. Auto dispatch would pick createChartWithCallbacks.
  let fakeImg = unsafeToForeign { tag: "auto-test-image" }
  let imageCfg = defaultConfig
        { datasets =
            [ defaultDataset
                { label = "B"
                , "data" = fromNumbers [1.0, 2.0]
                , pointStyle = siValue (PSImage fakeImg)
                }
            ]
        }
  assertTrue' "hasOverlays with PSImage returns true"
    (hasOverlays defaultCallbacks imageCfg)

  -- (3) Config with a GradientColor → hasOverlays true via the existing
  -- color overlay path. Auto dispatch picks createChartWithCallbacks.
  let fakeGradient = unsafeCoerce { fake: "auto-gradient" } :: CanvasGradient
  let gradientCfg = defaultConfig
        { datasets =
            [ defaultDataset
                { label = "C"
                , "data" = fromNumbers [1.0, 2.0]
                , backgroundColor = siValue (GradientColor fakeGradient)
                }
            ]
        }
  assertTrue' "hasOverlays with GradientColor returns true"
    (hasOverlays defaultCallbacks gradientCfg)

  -- (4) Plain config + a callback → hasOverlays true via hasCallbacks.
  -- Auto dispatch picks createChartWithCallbacks even though the config
  -- itself has no non-JSON values.
  let fakeOnClick = unsafeCoerce unit
  let cbWithClick = defaultCallbacks { onClick = Just fakeOnClick }
  assertTrue' "hasOverlays with onClick returns true"
    (hasOverlays cbWithClick plainCfg)

  -- (4b) Plain config + inline plugins (#24) → hasOverlays true via
  -- the new cfg.plugins branch. Auto dispatch picks
  -- createChartWithCallbacks so the plugin objects survive the
  -- overlay merge into config.plugins at the top level.
  let fakePlugin = unsafeToForeign { id: "fake-test-plugin" }
  let pluginCfg = plainCfg { plugins = Just [fakePlugin] }
  assertTrue' "hasOverlays with inline plugins returns true"
    (hasOverlays defaultCallbacks pluginCfg)

  -- (5) Type annotations pin the helper signatures. Any rename / retype
  -- breaks compilation of this test file — same pattern as the FFI
  -- smoke test for roadmap #15.
  let _createSig = createChartAuto
        :: HTMLElement -> ChartConfig -> Callbacks -> Effect ChartInstance
  let _updateSig = updateChartAuto
        :: ChartInstance -> ChartConfig -> Callbacks -> Maybe String -> Effect Unit
  pure unit

-- | Compile-time smoke test for the secondary FFI methods (#15). Runtime
-- | behavior needs a DOM + real Chart.js instance, which this test suite
-- | does not set up; instead we force the type checker to verify that
-- | every new FFI wrapper is exported with the expected signature. Any
-- | rename / removal / retyping breaks compilation of this file.
testFFISecondaryMethods :: Effect Unit
testFFISecondaryMethods = do
  let _render = renderChart :: ChartInstance -> Effect Unit
  let _reset = resetChart :: ChartInstance -> Effect Unit
  let _resize = resizeChart :: ChartInstance -> Maybe Number -> Maybe Number -> Effect Unit
  let _clear = clearChart :: ChartInstance -> Effect ChartInstance
  let _meta = getDatasetMeta :: ChartInstance -> Int -> Effect Foreign
  let _elts = getElementsAtEventForMode
        :: ChartInstance
        -> Event
        -> InteractionMode
        -> InteractionOptions
        -> Boolean
        -> Effect (Array InteractionItem)
  -- Roadmap #29: secondary FFI methods (compile-time signatures only)
  let _toggle = toggleDataVisibility :: ChartInstance -> Int -> Effect Unit
  let _getVis = getDataVisibility :: ChartInstance -> Int -> Effect Boolean
  let _getActive = getActiveElements :: ChartInstance -> Effect (Array Foreign)
  let _setActive = setActiveElements
        :: ChartInstance -> Array { datasetIndex :: Int, index :: Int } -> Effect Unit
  let _isPlugin = isPluginEnabled :: ChartInstance -> String -> Effect Boolean
  let _sortedMetas = getSortedVisibleDatasetMetas
        :: ChartInstance -> Effect (Array Foreign)
  -- Roadmap #25: registration / lookup statics
  let _register = chartRegister :: Array Foreign -> Effect Unit
  let _unregister = chartUnregister :: Array Foreign -> Effect Unit
  let _byElement = getChartByElement :: HTMLElement -> Effect (Maybe ChartInstance)
  let _byId = getChartByCanvasId :: String -> Effect (Maybe ChartInstance)
  let _registry = chartRegistry :: Effect Foreign
  -- Roadmap #39: remaining instance methods
  let _isPointInArea = isPointInArea
        :: ChartInstance -> { x :: Number, y :: Number } -> Effect Boolean
  let _getContext = getChartContext :: ChartInstance -> Effect Foreign
  let _notifyPlugins = notifyPlugins
        :: ChartInstance -> String -> Foreign -> Effect Boolean
  -- Default options record exists and has the expected field shape (record
  -- pattern match would fail to compile if any field was renamed).
  case defaultInteractionOptions of
    { axis, intersect, includeInvisible } -> do
      assertTrue' "defaultInteractionOptions.axis" (isNothing axis)
      assertTrue' "defaultInteractionOptions.intersect" (isNothing intersect)
      assertTrue' "defaultInteractionOptions.includeInvisible" (isNothing includeInvisible)
  -- InteractionItem shape (record pattern match) — the three documented
  -- fields must be present. We don't actually construct one (can't fake a
  -- Chart.js Element), so use a function that takes one and destructures.
  let _inspect = \(item :: InteractionItem) ->
        let _ = item.element :: Foreign
            _ = item.datasetIndex :: Int
            _ = item.index :: Int
        in unit
  pure unit

-- | Covers roadmap item #16 — six Chart.js fields across five test groups.
-- | Five of the six were in the original spec (`Font.weight` and
-- | `Font.lineHeight` widenings, `Dataset.angle` for PolarArea arcs,
-- | `ArcElementConfig.selfJoin`, `PluginsConfig.colors`); the sixth
-- | (`ChartOptions.startAngle` for chart-level PolarArea starting angle)
-- | was a roadmap miss surfaced during implementation.
-- |
-- | Test groups:
-- |   (1) Both Font ADTs together — `FontWeight` (all 5 constructors) and
-- |       `LineHeight` (both constructors) via a shared `mkFontCfg` helper.
-- |   (2) `Dataset.angle` at both the instance level and via
-- |       `DatasetsDefaults.polarArea` (shared encoder invariant).
-- |   (3) `ArcElementConfig.selfJoin`.
-- |   (4) `PluginsConfig.colors` + `ColorsPluginOptions`, including the
-- |       empty-object case that enables the plugin with Chart.js defaults.
-- |   (5) `ChartOptions.startAngle`.
testMiscMissingFields :: Effect Unit
testMiscMissingFields = do
  -- (1) Font ADTs — `FontWeight` (5 constructors) and `LineHeight`
  -- (2 constructors) exercised together via a shared helper since both
  -- live on the same Font record and share the same `options.font` path.
  let mkFontCfg w lh = defaultConfig
        { options = defaultOptions
            { font = Just (defaultFont { weight = Just w, lineHeight = Just lh }) }
        }
  let lookupFont cfg = Json.toObject (toChartJsConfig cfg)
        >>= Object.lookup "options" >>= Json.toObject
        >>= Object.lookup "font" >>= Json.toObject

  case lookupFont (mkFontCfg FWNormal (LHNumber 1.2)) of
    Nothing -> assertTrue' "font cfg 1" false
    Just f -> do
      assertEqual { actual: Object.lookup "weight" f >>= Json.toString, expected: Just "normal" }
      assertEqual { actual: Object.lookup "lineHeight" f >>= Json.toNumber, expected: Just 1.2 }

  case lookupFont (mkFontCfg FWBold (LHString "1.5em")) of
    Nothing -> assertTrue' "font cfg 2" false
    Just f -> do
      assertEqual { actual: Object.lookup "weight" f >>= Json.toString, expected: Just "bold" }
      assertEqual { actual: Object.lookup "lineHeight" f >>= Json.toString, expected: Just "1.5em" }

  case lookupFont (mkFontCfg FWLighter (LHString "150%")) of
    Nothing -> assertTrue' "font cfg 3" false
    Just f -> do
      assertEqual { actual: Object.lookup "weight" f >>= Json.toString, expected: Just "lighter" }
      assertEqual { actual: Object.lookup "lineHeight" f >>= Json.toString, expected: Just "150%" }

  case lookupFont (mkFontCfg FWBolder (LHNumber 2.0)) of
    Nothing -> assertTrue' "font cfg 4" false
    Just f ->
      assertEqual { actual: Object.lookup "weight" f >>= Json.toString, expected: Just "bolder" }

  case lookupFont (mkFontCfg (FWNumeric 700.0) (LHNumber 1.0)) of
    Nothing -> assertTrue' "font cfg 5" false
    Just f ->
      assertEqual { actual: Object.lookup "weight" f >>= Json.toNumber, expected: Just 700.0 }

  -- defaultFont has both new fields as Nothing (no encoding)
  assertTrue' "defaultFont.weight is Nothing" (isNothing defaultFont.weight)
  assertTrue' "defaultFont.lineHeight is Nothing" (isNothing defaultFont.lineHeight)

  -- Nothing → absent key (not `null`) for the Font ADT encoders.
  -- `opt "weight" fontWeightToJson f.weight` uses catMaybes, so Nothing is
  -- dropped entirely. Pin the invariant here so a future change to
  -- fontToJson that accidentally emits `null` breaks a test.
  let cfgBareFont = defaultConfig
        { options = defaultOptions
            { font = Just (defaultFont { family = Just "serif" }) }
        }
  case lookupFont cfgBareFont of
    Nothing -> assertTrue' "bare font present" false
    Just f -> do
      assertTrue' "weight absent when Nothing" (isNothing (Object.lookup "weight" f))
      assertTrue' "lineHeight absent when Nothing" (isNothing (Object.lookup "lineHeight" f))
      -- Sanity: the other fields that *are* Just still land
      assertEqual { actual: Object.lookup "family" f >>= Json.toString, expected: Just "serif" }

  -- (2) Dataset.angle for PolarArea — serialized at both the instance level
  -- and through DatasetsDefaults.polarArea via the shared encoder.
  let ds = defaultDataset
        { "data" = fromNumbers [10.0, 20.0, 30.0]
        , angle = Just 72.0
        }
  case getFirstDatasetField "angle" (toChartJsConfig (defaultConfig { datasets = [ds] })) of
    Nothing -> assertTrue' "dataset angle present" false
    Just v -> assertEqual { actual: Json.toNumber v, expected: Just 72.0 }

  -- Same field through DatasetsDefaults.polarArea (shared encoder)
  let cfgDefaults = defaultConfig
        { options = defaultOptions
            { datasets = Just (defaultDatasetsDefaults
                { polarArea = Just (defaultDatasetDefaults { angle = Just 45.0 }) })
            }
        }
  case Json.toObject (toChartJsConfig cfgDefaults) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "datasets" >>= Json.toObject >>= Object.lookup "polarArea" >>= Json.toObject of
    Nothing -> assertTrue' "polarArea defaults object" false
    Just pa ->
      assertEqual { actual: Object.lookup "angle" pa >>= Json.toNumber, expected: Just 45.0 }

  -- (3) ArcElementConfig.selfJoin (#37: now ScriptableIndexable)
  let cfgArc = defaultConfig
        { options = defaultOptions
            { elements = Just (defaultElementsConfig
                { arc = Just (defaultArcElementConfig { selfJoin = siValue false }) })
            }
        }
  case Json.toObject (toChartJsConfig cfgArc) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "arc" >>= Json.toObject of
    Nothing -> assertTrue' "arc element config" false
    Just a ->
      assertEqual { actual: Object.lookup "selfJoin" a >>= Json.toBoolean, expected: Just false }

  assertTrue' "defaultArcElementConfig.selfJoin is Nothing"
    (isNothing defaultArcElementConfig.selfJoin)

  -- selfJoin = Just true also encodes correctly (symmetry check — Chart.js
  -- default is true so explicit setting is rare, but the field must encode
  -- both values faithfully).
  let cfgArcOn = defaultConfig
        { options = defaultOptions
            { elements = Just (defaultElementsConfig
                { arc = Just (defaultArcElementConfig { selfJoin = siValue true }) })
            }
        }
  case Json.toObject (toChartJsConfig cfgArcOn) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "arc" >>= Json.toObject of
    Nothing -> assertTrue' "arc element config (true)" false
    Just a ->
      assertEqual { actual: Object.lookup "selfJoin" a >>= Json.toBoolean, expected: Just true }

  -- (4) ColorsPluginOptions under PluginsConfig.colors
  let cfgColors = defaultConfig
        { options = defaultOptions
            { plugins = Just (defaultPluginsConfig
                { colors = Just (defaultColorsPluginOptions
                    { enabled = Just true, forceOverride = Just true }) })
            }
        }
  case Json.toObject (toChartJsConfig cfgColors) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "plugins" >>= Json.toObject
       >>= Object.lookup "colors" >>= Json.toObject of
    Nothing -> assertTrue' "plugins.colors object" false
    Just c -> do
      assertEqual { actual: Object.lookup "enabled" c >>= Json.toBoolean, expected: Just true }
      assertEqual { actual: Object.lookup "forceOverride" c >>= Json.toBoolean, expected: Just true }

  -- All-Nothing colors plugin should still serialize as an empty object when
  -- set (so consumers can enable the plugin via `Just defaultColorsPluginOptions`
  -- and rely on Chart.js defaults for every field).
  let cfgColorsEmpty = defaultConfig
        { options = defaultOptions
            { plugins = Just (defaultPluginsConfig { colors = Just defaultColorsPluginOptions }) }
        }
  case Json.toObject (toChartJsConfig cfgColorsEmpty) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "plugins" >>= Json.toObject
       >>= Object.lookup "colors" >>= Json.toObject of
    Nothing -> assertTrue' "plugins.colors empty object" false
    Just c -> assertEqual { actual: Object.size c, expected: 0 }

  -- Partial: only `forceOverride` set — `enabled` must be absent, not null.
  -- Verifies the per-field optB doesn't accidentally coalesce Nothings.
  let cfgColorsPartial = defaultConfig
        { options = defaultOptions
            { plugins = Just (defaultPluginsConfig
                { colors = Just (defaultColorsPluginOptions { forceOverride = Just true }) })
            }
        }
  case Json.toObject (toChartJsConfig cfgColorsPartial) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "plugins" >>= Json.toObject
       >>= Object.lookup "colors" >>= Json.toObject of
    Nothing -> assertTrue' "plugins.colors partial object" false
    Just c -> do
      assertEqual { actual: Object.size c, expected: 1 }
      assertTrue' "enabled absent when Nothing" (isNothing (Object.lookup "enabled" c))
      assertEqual { actual: Object.lookup "forceOverride" c >>= Json.toBoolean, expected: Just true }

  assertTrue' "defaultColorsPluginOptions.enabled is Nothing"
    (isNothing defaultColorsPluginOptions.enabled)
  assertTrue' "defaultColorsPluginOptions.forceOverride is Nothing"
    (isNothing defaultColorsPluginOptions.forceOverride)

  -- (5) ChartOptions.startAngle for PolarArea at the chart level
  let cfgStart = defaultConfig
        { options = defaultOptions { startAngle = Just 90.0 } }
  case Json.toObject (toChartJsConfig cfgStart) >>= Object.lookup "options" >>= Json.toObject of
    Nothing -> assertTrue' "options object" false
    Just o ->
      assertEqual { actual: Object.lookup "startAngle" o >>= Json.toNumber, expected: Just 90.0 }

  assertTrue' "defaultOptions.startAngle is Nothing" (isNothing defaultOptions.startAngle)

  -- defaultPluginsConfig.colors is Nothing
  assertTrue' "defaultPluginsConfig.colors is Nothing" (isNothing defaultPluginsConfig.colors)

-- | Runtime coverage for `interactionOptionsToForeign` — verifies the
-- | marshaled output has the expected JS object shape (correct keys, unset
-- | fields dropped, values preserved). This is the one piece of non-trivial
-- | logic in the FFI wrapper layer, and the only thing the compile-time
-- | smoke test can't verify.
testInteractionOptionsMarshaling :: Effect Unit
testInteractionOptionsMarshaling = do
  -- All-Nothing options produce an empty JS object (no keys at all).
  let emptyOut = unsafeCoerce (interactionOptionsToForeign defaultInteractionOptions) :: Object.Object Foreign
  assertEqual { actual: Object.size emptyOut, expected: 0 }

  -- Only `intersect = Just true` set → one-key object with just that field.
  let onlyIntersect = unsafeCoerce
        (interactionOptionsToForeign (defaultInteractionOptions { intersect = Just true }))
        :: Object.Object Foreign
  assertEqual { actual: Object.size onlyIntersect, expected: 1 }
  assertTrue' "only intersect: key present" (isJust (Object.lookup "intersect" onlyIntersect))
  assertTrue' "only intersect: axis absent" (isNothing (Object.lookup "axis" onlyIntersect))
  assertTrue' "only intersect: includeInvisible absent" (isNothing (Object.lookup "includeInvisible" onlyIntersect))
  case Object.lookup "intersect" onlyIntersect of
    Nothing -> assertTrue' "unreachable" false
    Just v -> assertEqual { actual: (unsafeCoerce v :: Boolean), expected: true }

  -- Only `axis = Just "xy"` set.
  let onlyAxis = unsafeCoerce
        (interactionOptionsToForeign (defaultInteractionOptions { axis = Just "xy" }))
        :: Object.Object Foreign
  assertEqual { actual: Object.size onlyAxis, expected: 1 }
  case Object.lookup "axis" onlyAxis of
    Nothing -> assertTrue' "only axis: key present" false
    Just v -> assertEqual { actual: (unsafeCoerce v :: String), expected: "xy" }

  -- Only `includeInvisible = Just false` set → Just false must NOT be dropped
  -- (the helper drops Nothing, not falsy values).
  let onlyInvisFalse = unsafeCoerce
        (interactionOptionsToForeign (defaultInteractionOptions { includeInvisible = Just false }))
        :: Object.Object Foreign
  assertEqual { actual: Object.size onlyInvisFalse, expected: 1 }
  assertTrue' "Just false not dropped" (isJust (Object.lookup "includeInvisible" onlyInvisFalse))
  case Object.lookup "includeInvisible" onlyInvisFalse of
    Nothing -> assertTrue' "unreachable" false
    Just v -> assertEqual { actual: (unsafeCoerce v :: Boolean), expected: false }

  -- All three fields set → three keys, values preserved.
  let full = unsafeCoerce
        (interactionOptionsToForeign
          { axis: Just "r", intersect: Just false, includeInvisible: Just true })
        :: Object.Object Foreign
  assertEqual { actual: Object.size full, expected: 3 }
  case Object.lookup "axis" full of
    Nothing -> assertTrue' "full: axis present" false
    Just v -> assertEqual { actual: (unsafeCoerce v :: String), expected: "r" }
  case Object.lookup "intersect" full of
    Nothing -> assertTrue' "full: intersect present" false
    Just v -> assertEqual { actual: (unsafeCoerce v :: Boolean), expected: false }
  case Object.lookup "includeInvisible" full of
    Nothing -> assertTrue' "full: includeInvisible present" false
    Just v -> assertEqual { actual: (unsafeCoerce v :: Boolean), expected: true }

  -- No extra keys leak in (verifies the helper only emits the three known fields).
  let withAll = unsafeCoerce
        (interactionOptionsToForeign
          { axis: Just "x", intersect: Just true, includeInvisible: Just true })
        :: Object.Object Foreign
  assertEqual
    { actual: Array.sort (Object.keys withAll)
    , expected: ["axis", "includeInvisible", "intersect"]
    }

-- ============================================================================
-- #20 Scriptable options — core infrastructure (preview)
-- ============================================================================

-- | Exercises `scriptableToForeign` / `scriptableIndexableToForeign` directly
-- | without routing through a real dataset field (since no fields consume
-- | `Scriptable` yet — #21 and #22 will). Verifies:
-- |
-- |   * `SVal` / `SIVal` pass through the inner encoder unchanged
-- |   * `SIArray` maps the encoder element-wise
-- |   * `SFn` / `SIFn` produce a JS callable that applies the encoder to
-- |     the PS function's return value at call time
-- |   * `hasScriptable` / `hasScriptableIndexable` correctly discriminate
-- |     the function form (the bit consulted by the overlay router)
testScriptableInfrastructure :: Effect Unit
testScriptableInfrastructure = do
  let
    enc :: String -> Foreign
    enc = unsafeToForeign

    dummyCtx :: ScriptableContext
    dummyCtx =
      { active: false
      , chart: unsafeToForeign {}
      , dataIndex: 0
      , dataset: unsafeToForeign {}
      , datasetIndex: 0
      , mode: "default"
      , parsed: unsafeToForeign {}
      , raw: unsafeToForeign {}
      , "type": "line"
      }

  -- SVal: encoder applied directly
  let staticF = scriptableToForeign enc (SVal "red")
  assertEqual { actual: (unsafeCoerce staticF :: String), expected: "red" }

  -- SFn: wrapped JS function applies the encoder to its result
  let fnF = scriptableToForeign enc (SFn (\_ -> "blue"))
  let staticFn = unsafeCoerce fnF :: ScriptableContext -> Foreign
  assertEqual
    { actual: (unsafeCoerce (staticFn dummyCtx) :: String), expected: "blue" }

  -- Context values can influence the result (smoke: function reads `dataIndex`)
  let idxF = scriptableToForeign enc
        (SFn (\ctx -> if ctx.dataIndex == 0 then "first" else "other"))
  let idxFn = unsafeCoerce idxF :: ScriptableContext -> Foreign
  assertEqual
    { actual: (unsafeCoerce (idxFn dummyCtx) :: String), expected: "first" }
  assertEqual
    { actual: (unsafeCoerce (idxFn (dummyCtx { dataIndex = 3 })) :: String)
    , expected: "other"
    }

  -- hasScriptable discriminates
  assertFalse (hasScriptable (SVal "x"))
  assertTrue' "SFn is scriptable" (hasScriptable (SFn (\_ -> "x")))

  -- SIVal: encoder passes through
  let sival = scriptableIndexableToForeign enc (SIVal "one")
  assertEqual { actual: (unsafeCoerce sival :: String), expected: "one" }

  -- SIArray: encoder mapped over every element
  let siarr = scriptableIndexableToForeign enc (SIArray ["a", "b", "c"])
  assertEqual
    { actual: (unsafeCoerce siarr :: Array String), expected: ["a", "b", "c"] }

  -- SIFn: same closure-wrapping treatment as SFn
  let sifnF = scriptableIndexableToForeign enc (SIFn (\_ -> "green"))
  let sifn = unsafeCoerce sifnF :: ScriptableContext -> Foreign
  assertEqual
    { actual: (unsafeCoerce (sifn dummyCtx) :: String), expected: "green" }

  -- hasScriptableIndexable discriminates — only SIFn flips the overlay bit
  assertFalse (hasScriptableIndexable (SIVal "x"))
  assertFalse (hasScriptableIndexable (SIArray ["x"]))
  assertTrue' "SIFn is scriptable" (hasScriptableIndexable (SIFn (\_ -> "x")))

  -- Eq / Show smoke: SVal/SIVal derive structurally, SFn/SIFn are opaque.
  assertTrue' "SVal Eq" ((SVal "a" :: Scriptable String) == SVal "a")
  assertEqual { actual: show (SVal "a" :: Scriptable String), expected: "(SVal \"a\")" }
  assertEqual { actual: show (SFn (\_ -> "a") :: Scriptable String), expected: "(SFn <function>)" }
  -- SFn compares not-equal to itself (opaque)
  let sfnA = SFn (\_ -> "a") :: Scriptable String
  assertFalse (sfnA == sfnA)

  -- SIArray Eq is structural; SIFn opaque
  assertTrue' "SIArray Eq"
    ((SIArray ["a", "b"] :: ScriptableIndexable String) == SIArray ["a", "b"])
  assertEqual
    { actual: show (SIArray ["a"] :: ScriptableIndexable String)
    , expected: "(SIArray [\"a\"])"
    }
  assertEqual
    { actual: show (SIFn (\_ -> "a") :: ScriptableIndexable String)
    , expected: "(SIFn <function>)"
    }

  -- Smart constructors wrap in `Just` like `single` / `perItem` — verify
  -- they return `Just` and the inner value matches the raw constructor.
  assertEqual
    { actual: (scriptableValue "red" :: Maybe (Scriptable String))
    , expected: Just (SVal "red")
    }
  assertEqual
    { actual: (siValue "red" :: Maybe (ScriptableIndexable String))
    , expected: Just (SIVal "red")
    }
  assertEqual
    { actual: (siArray ["a", "b"] :: Maybe (ScriptableIndexable String))
    , expected: Just (SIArray ["a", "b"])
    }
  -- scriptableFn / siFn wrap opaque functions, so we only assert the
  -- outer `Just` is present.
  assertTrue' "scriptableFn returns Just"
    (isJust (scriptableFn (\_ -> "x") :: Maybe (Scriptable String)))
  assertTrue' "siFn returns Just"
    (isJust (siFn (\_ -> "x") :: Maybe (ScriptableIndexable String)))

  -- Transforming encoder: prove the encoder actually runs, and runs in
  -- the right place. An identity encoder (like `unsafeToForeign :: String
  -- -> Foreign`) can't distinguish between `enc(fn(ctx))` and `fn(ctx)`,
  -- so we use an encoder that prepends a marker to the input.
  let
    markerEnc :: String -> Foreign
    markerEnc s = unsafeToForeign ("ENC:" <> s)

  -- SVal: encoder runs eagerly
  assertEqual
    { actual: (unsafeCoerce (scriptableToForeign markerEnc (SVal "red")) :: String)
    , expected: "ENC:red"
    }

  -- SFn: encoder runs inside the wrapped closure at call time
  let markedFnF = scriptableToForeign markerEnc (SFn (\_ -> "blue"))
  let markedFn = unsafeCoerce markedFnF :: ScriptableContext -> Foreign
  assertEqual
    { actual: (unsafeCoerce (markedFn dummyCtx) :: String), expected: "ENC:blue" }

  -- SIVal: encoder runs eagerly (not just unsafeToForeign passthrough)
  assertEqual
    { actual: (unsafeCoerce (scriptableIndexableToForeign markerEnc (SIVal "one")) :: String)
    , expected: "ENC:one"
    }

  -- SIArray: encoder runs on EVERY element (not just the wrapper)
  assertEqual
    { actual: (unsafeCoerce (scriptableIndexableToForeign markerEnc (SIArray ["a", "b", "c"])) :: Array String)
    , expected: ["ENC:a", "ENC:b", "ENC:c"]
    }

  -- SIFn: encoder runs inside the wrapped closure at call time
  let markedSiFnF = scriptableIndexableToForeign markerEnc (SIFn (\_ -> "green"))
  let markedSiFn = unsafeCoerce markedSiFnF :: ScriptableContext -> Foreign
  assertEqual
    { actual: (unsafeCoerce (markedSiFn dummyCtx) :: String), expected: "ENC:green" }

  -- SIFn opacity: two SIFn values never compare equal (mirrors SFn behaviour)
  let siFnA = SIFn (\_ -> "a") :: ScriptableIndexable String
  assertFalse (siFnA == siFnA)

  -- Cross-constructor inequality — the catch-all `eq _ _ = false` branch
  -- must not accidentally claim different constructors are equal.
  assertFalse ((SVal "a" :: Scriptable String) == SFn (\_ -> "a"))
  assertFalse ((SIVal "a" :: ScriptableIndexable String) == SIArray ["a"])
  assertFalse ((SIVal "a" :: ScriptableIndexable String) == SIFn (\_ -> "a"))
  assertFalse ((SIArray ["a"] :: ScriptableIndexable String) == SIFn (\_ -> "a"))

-- ============================================================================
-- #21 Scriptable dataset colors — end-to-end through the encoder / overlay path
-- ============================================================================

-- | Exercises the full #21 pipeline for the 8 migrated dataset color fields:
-- | JSON encoder behaviour (`SIVal` / `SIArray` / `SIFn`), overlay extraction
-- | (plain CSS stays on the JSON path; non-CSS colors and `SIFn` get routed
-- | through overlays), and that `SIFn` closures produced by the Scriptable
-- | module correctly apply `colorToForeign` when called with a real context.
testScriptableDatasetColors :: Effect Unit
testScriptableDatasetColors = do
  -- (1) SIVal CSS: plain string in JSON, no overlay
  let dsStatic = defaultDataset
        { "data" = fromNumbers [1.0]
        , backgroundColor = siValue (css "#ff0000")
        , borderColor = siValue (css "#00ff00")
        }
  let jsonStatic = toChartJsConfig (defaultConfig { datasets = [dsStatic] })
  case getFirstDataset jsonStatic of
    Nothing -> assertTrue' "dataset should be present" false
    Just obj -> do
      case Object.lookup "backgroundColor" obj of
        Just v | Just s <- Json.toString v -> assertEqual { actual: s, expected: "#ff0000" }
        _ -> assertTrue' "backgroundColor string" false
      case Object.lookup "borderColor" obj of
        Just v | Just s <- Json.toString v -> assertEqual { actual: s, expected: "#00ff00" }
        _ -> assertTrue' "borderColor string" false
  assertTrue' "static CSS yields no overlay" (isNothing (extractDatasetOverlays [dsStatic]))

  -- (2) SIArray CSS: JSON array, still no overlay
  let dsArray = defaultDataset
        { "data" = fromNumbers [1.0, 2.0, 3.0]
        , backgroundColor = siArray [css "red", css "green", css "blue"]
        }
  let jsonArray = toChartJsConfig (defaultConfig { datasets = [dsArray] })
  case getFirstDatasetField "backgroundColor" jsonArray of
    Just v | Just arr <- Json.toArray v ->
      assertEqual { actual: Array.length arr, expected: 3 }
    _ -> assertTrue' "backgroundColor array" false
  assertTrue' "CSS array yields no overlay" (isNothing (extractDatasetOverlays [dsArray]))

  -- (3) SIArray with a mixed gradient routes through the overlay path
  -- (any non-CSS element in the array flips needsColorOverlay)
  let fakeGradient = unsafeCoerce { fake: "g" } :: CanvasGradient
  let dsMixed = defaultDataset
        { "data" = fromNumbers [1.0, 2.0]
        , backgroundColor = siArray [css "red", GradientColor fakeGradient]
        }
  case extractDatasetOverlays [dsMixed] of
    Nothing -> assertTrue' "mixed CSS/gradient should overlay" false
    Just overlays -> do
      let o = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      assertTrue' "overlay has backgroundColor" (isJust (Object.lookup "backgroundColor" o))

  -- (4) SIFn: the JSON encoder emits `null` so the JS config object has
  -- a slot Chart.js won't choke on; the overlay merge replaces it with
  -- the real JS closure.
  let dsFn = defaultDataset
        { "data" = fromNumbers [1.0, 2.0]
        , backgroundColor = Just (SIFn (\ctx -> if ctx.dataIndex == 0 then css "red" else css "blue"))
        }
  let jsonFn = toChartJsConfig (defaultConfig { datasets = [dsFn] })
  case getFirstDatasetField "backgroundColor" jsonFn of
    Just v -> assertTrue' "SIFn serialises as JSON null" (Json.isNull v)
    Nothing -> assertTrue' "backgroundColor key present even for SIFn" false

  -- (5) SIFn flips the overlay bit — the config needs routing through the
  -- overlay-enabled FFI path.
  case extractDatasetOverlays [dsFn] of
    Nothing -> assertTrue' "SIFn should trigger overlay" false
    Just overlays -> do
      let o = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      case Object.lookup "backgroundColor" o of
        Nothing -> assertTrue' "overlay has backgroundColor" false
        Just bgForeign -> do
          -- The overlay value is a JS function (ctx) => color-string.
          -- Invoke it with a dummy context and verify colorToForeign ran.
          let bgFn = unsafeCoerce bgForeign :: ScriptableContext -> Foreign
          let dummyCtx :: ScriptableContext
              dummyCtx =
                { active: false
                , chart: unsafeToForeign {}
                , dataIndex: 0
                , dataset: unsafeToForeign {}
                , datasetIndex: 0
                , mode: "default"
                , parsed: unsafeToForeign {}
                , raw: unsafeToForeign {}
                , "type": "bar"
                }
          assertEqual
            { actual: (unsafeCoerce (bgFn dummyCtx) :: String), expected: "red" }
          assertEqual
            { actual: (unsafeCoerce (bgFn (dummyCtx { dataIndex = 1 })) :: String)
            , expected: "blue"
            }
          -- The function also works when it returns a gradient — the
          -- encoder passes the gradient reference through unchanged.
          let gradFn = SIFn (\_ -> GradientColor fakeGradient) :: ScriptableIndexable Color
          let gradF = scriptableIndexableColorToForeign gradFn
          let gradRes = (unsafeCoerce gradF :: ScriptableContext -> Foreign) dummyCtx
          let gradTag = (unsafeCoerce gradRes :: { fake :: String }).fake
          assertEqual { actual: gradTag, expected: "g" }

  -- (6) hasOverlays picks up the SIFn via extractDatasetOverlays, so
  -- createChartAuto dispatches to the overlay-aware FFI helper.
  let cfgFn = defaultConfig { datasets = [dsFn] }
  assertTrue' "hasOverlays sees SIFn" (hasOverlays defaultCallbacks cfgFn)

  -- (7) Each of the 8 migrated color fields individually triggers the
  -- overlay path when given an SIFn value. Guards against bugs where
  -- only a subset of fields were wired into extractDatasetOverlay.
  let scriptedRed = SIFn (\_ -> css "red") :: ScriptableIndexable Color
  let dsAllFn = defaultDataset
        { "data" = fromNumbers [1.0]
        , backgroundColor = Just scriptedRed
        , borderColor = Just scriptedRed
        , hoverBackgroundColor = Just scriptedRed
        , hoverBorderColor = Just scriptedRed
        , pointBackgroundColor = Just scriptedRed
        , pointBorderColor = Just scriptedRed
        , pointHoverBackgroundColor = Just scriptedRed
        , pointHoverBorderColor = Just scriptedRed
        }
  case extractDatasetOverlays [dsAllFn] of
    Nothing -> assertTrue' "all-SIFn dataset should overlay" false
    Just overlays -> do
      let o = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      assertEqual
        { actual: Array.sort (Object.keys o)
        , expected:
            [ "backgroundColor"
            , "borderColor"
            , "hoverBackgroundColor"
            , "hoverBorderColor"
            , "pointBackgroundColor"
            , "pointBorderColor"
            , "pointHoverBackgroundColor"
            , "pointHoverBorderColor"
            ]
        }

-- ============================================================================
-- DatasetDefaults overlays — same overlay categories (gradient/pattern
-- colors, SIFn, image point styles) must work on the per-chart-
-- type defaults under `options.datasets.{line,bar,...}`, not just on
-- dataset instances. Regression pin against a silent-drop bug that
-- existed before the row-polymorphic extractor.
-- ============================================================================

testDatasetsDefaultsOverlays :: Effect Unit
testDatasetsDefaultsOverlays = do
  -- Nothing → Nothing (all chart-type slots are empty)
  assertTrue' "empty defaults yield no overlay"
    (isNothing (extractDatasetsDefaultsOverlay defaultDatasetsDefaults))

  -- All-CSS defaults → Nothing (JSON path handles them)
  let allCssLine = defaultDatasetDefaults
        { backgroundColor = siValue (css "#aaa")
        , borderColor = siArray [css "red", css "blue"]
        }
  let ddsCss = defaultDatasetsDefaults { line = Just allCssLine }
  assertTrue' "all-CSS defaults yield no overlay"
    (isNothing (extractDatasetsDefaultsOverlay ddsCss))

  -- SIFn on the `line` slot → overlay emitted, keyed under "line"
  let scriptedLine = defaultDatasetDefaults
        { backgroundColor = Just (SIFn (\_ -> css "#fn-line"))
        }
  let ddsFn = defaultDatasetsDefaults { line = Just scriptedLine }
  case extractDatasetsDefaultsOverlay ddsFn of
    Nothing -> assertTrue' "SIFn defaults should overlay" false
    Just f -> do
      let o = unsafeCoerce f :: Object.Object Foreign
      assertEqual { actual: Object.keys o, expected: ["line"] }
      case Object.lookup "line" o of
        Nothing -> assertTrue' "overlay has line entry" false
        Just lineF -> do
          let lineObj = unsafeCoerce lineF :: Object.Object Foreign
          assertTrue' "line entry has backgroundColor"
            (isJust (Object.lookup "backgroundColor" lineObj))

  -- Mixed: line has SIFn, bar has a gradient, doughnut is all-CSS (skipped)
  let fakeGradient = unsafeCoerce { fake: "g" } :: CanvasGradient
  let barWithGrad = defaultDatasetDefaults
        { borderColor = siValue (GradientColor fakeGradient)
        }
  let doughnutCss = defaultDatasetDefaults
        { backgroundColor = siValue (css "#bbb")
        }
  let ddsMixed = defaultDatasetsDefaults
        { line = Just scriptedLine
        , bar = Just barWithGrad
        , doughnut = Just doughnutCss
        }
  case extractDatasetsDefaultsOverlay ddsMixed of
    Nothing -> assertTrue' "mixed defaults should overlay" false
    Just f -> do
      let o = unsafeCoerce f :: Object.Object Foreign
      -- Only `line` and `bar` have non-JSON content. `doughnut` is
      -- all-CSS and must NOT appear in the overlay.
      assertEqual
        { actual: Array.sort (Object.keys o), expected: ["bar", "line"] }

  -- Image pointStyle on defaults is also routed via extractDatasetOverlay
  -- since the row-polymorphic extractor handles pointStyle too.
  let fakeImg = unsafeToForeign { tag: "fake-image-ref" }
  let scatterWithImage = defaultDatasetDefaults
        { pointStyle = siValue (PSImage fakeImg)
        }
  let ddsScatter = defaultDatasetsDefaults { scatter = Just scatterWithImage }
  case extractDatasetsDefaultsOverlay ddsScatter of
    Nothing -> assertTrue' "image pointStyle defaults should overlay" false
    Just f -> do
      let o = unsafeCoerce f :: Object.Object Foreign
      assertEqual { actual: Object.keys o, expected: ["scatter"] }

  -- hasOverlays picks up a SIFn on defaults even when cfg.datasets is
  -- empty and there are no callbacks. This is the critical regression
  -- pin — before the fix, this would return false and createChartAuto
  -- would dispatch to the plain createChart, silently dropping the fn.
  let cfgDefaultsOnly = defaultConfig
        { options = defaultOptions { datasets = Just ddsFn }
        }
  assertTrue' "hasOverlays sees SIFn on defaults"
    (hasOverlays defaultCallbacks cfgDefaultsOnly)

  -- buildOverlays surfaces the new `datasetsDefaultsOverlay` key.
  let built = buildOverlays defaultCallbacks cfgDefaultsOnly
  let builtObj = unsafeCoerce built :: Object.Object Foreign
  assertTrue' "buildOverlays has datasetsDefaultsOverlay"
    (isJust (Object.lookup "datasetsDefaultsOverlay" builtObj))

  -- Non-color SIFn on DatasetsDefaults (#22 combined with the defaults
  -- overlay path). The row-polymorphic extractDatasetOverlay handles
  -- these fields on DatasetDefaults the same way it does on Dataset
  -- instances, but without a regression pin a future refactor could
  -- break the generalization.
  let barWithSIFn = defaultDatasetDefaults
        { borderWidth = Just (SIFn (\_ -> BarBorderWidthUniform 5.0))
        , borderRadius = Just (SIFn (\_ -> BarBorderRadiusUniform 3.0))
        }
  let ddsNonColor = defaultDatasetsDefaults { bar = Just barWithSIFn }
  case extractDatasetsDefaultsOverlay ddsNonColor of
    Nothing -> assertTrue' "non-color SIFn on defaults should overlay" false
    Just f -> do
      let o = unsafeCoerce f :: Object.Object Foreign
      assertEqual { actual: Object.keys o, expected: ["bar"] }
      case Object.lookup "bar" o of
        Nothing -> assertTrue' "bar entry present" false
        Just barF -> do
          let barObj = unsafeCoerce barF :: Object.Object Foreign
          assertEqual
            { actual: Array.sort (Object.keys barObj)
            , expected: ["borderRadius", "borderWidth"]
            }

-- ============================================================================
-- #22 Scriptable remaining dataset properties — JSON + overlay coverage
-- ============================================================================

-- | Exercises #22 beyond the color fields that #21 already covered. Verifies:
-- |
-- |   * `ScriptableIndexable` JSON encoding for compound field types
-- |     (`BarBorderWidth`, `BarBorderRadius`, `BorderSkipped`, `BorderAlign`,
-- |     `Number`, `Boolean`)
-- |   * `ScriptableIndexable PointStyle` preserving the existing `PSImage`
-- |     overlay routing and adding the new `SIFn` trigger
-- |   * `Scriptable Fill` — the only non-indexable `Scriptable a` field.
-- |     `SVal` serializes through the JSON path, `SFn` emits null and
-- |     routes through the overlay path
-- |   * overlay extraction firing for all the newly-migrated fields when
-- |     any of them carries an `SIFn` / `SFn`, individually verified so a
-- |     future change dropping one field from `extractDatasetOverlay`
-- |     gets caught
testScriptableRemainingProperties :: Effect Unit
testScriptableRemainingProperties = do
  -- (1) Static JSON encoding for scriptable-indexable compound types.
  let dsBar = defaultDataset
        { "data" = fromNumbers [1.0, 2.0]
        , borderWidth = siValue (BarBorderWidthUniform 3.0)
        , borderRadius = siValue (BarBorderRadiusUniform 4.0)
        , borderSkipped = siValue BSBottom
        , borderAlign = siValue BACenter
        , circular = siValue true
        , inflateAmount = siValue (IANumber 2.0)
        , base = siValue 0.0
        , pointRadius = siValue 5.0
        , offset = siValue 10.0
        }
  case getFirstDataset (toChartJsConfig (defaultConfig { datasets = [dsBar] })) of
    Nothing -> assertTrue' "dsBar dataset present" false
    Just obj -> do
      assertEqual
        { actual: Object.lookup "borderWidth" obj >>= Json.toNumber
        , expected: Just 3.0
        }
      assertEqual
        { actual: Object.lookup "borderRadius" obj >>= Json.toNumber
        , expected: Just 4.0
        }
      assertEqual
        { actual: Object.lookup "borderSkipped" obj >>= Json.toString
        , expected: Just "bottom"
        }
      assertEqual
        { actual: Object.lookup "borderAlign" obj >>= Json.toString
        , expected: Just "center"
        }
      assertEqual
        { actual: Object.lookup "circular" obj >>= Json.toBoolean
        , expected: Just true
        }
      assertEqual
        { actual: Object.lookup "pointRadius" obj >>= Json.toNumber
        , expected: Just 5.0
        }
  assertTrue' "dsBar has no overlay" (isNothing (extractDatasetOverlays [dsBar]))

  -- (1b) inflateAmount IAAuto on dataset (#38)
  let dsAuto = defaultDataset
        { "data" = fromNumbers [1.0]
        , inflateAmount = siValue IAAuto
        }
  case getFirstDatasetField "inflateAmount" (toChartJsConfig (defaultConfig { datasets = [dsAuto] })) of
    Nothing -> assertTrue' "inflateAmount auto key present" false
    Just v -> assertEqual { actual: Json.toString v, expected: Just "auto" }

  -- (2) SIArray encoding for compound types.
  let dsArray = defaultDataset
        { "data" = fromNumbers [1.0, 2.0, 3.0]
        , borderWidth = siArray
            [ BarBorderWidthUniform 1.0
            , BarBorderWidthUniform 2.0
            , BarBorderWidthUniform 3.0
            ]
        , pointRadius = siArray [4.0, 6.0, 8.0]
        }
  case getFirstDatasetField "borderWidth" (toChartJsConfig (defaultConfig { datasets = [dsArray] })) >>= Json.toArray of
    Just arr -> assertEqual { actual: Array.length arr, expected: 3 }
    Nothing -> assertTrue' "borderWidth array" false
  assertTrue' "dsArray static has no overlay" (isNothing (extractDatasetOverlays [dsArray]))

  -- (3) `SIFn` on a numeric field emits null and routes to overlay.
  let dsFnBw = defaultDataset
        { "data" = fromNumbers [1.0, 2.0]
        , borderWidth = Just (SIFn (\ctx -> BarBorderWidthUniform (toNumber ctx.dataIndex + 1.0)))
        }
  case getFirstDatasetField "borderWidth" (toChartJsConfig (defaultConfig { datasets = [dsFnBw] })) of
    Just v -> assertTrue' "SIFn borderWidth serialises null" (Json.isNull v)
    Nothing -> assertTrue' "borderWidth key present" false
  case extractDatasetOverlays [dsFnBw] of
    Nothing -> assertTrue' "SIFn borderWidth triggers overlay" false
    Just overlays -> do
      let o = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      assertTrue' "overlay has borderWidth" (isJust (Object.lookup "borderWidth" o))
      case Object.lookup "borderWidth" o of
        Nothing -> assertTrue' "have key" false
        Just bwF -> do
          let bwFn = unsafeCoerce bwF :: ScriptableContext -> Foreign
          let dummyCtx :: ScriptableContext
              dummyCtx =
                { active: false
                , chart: unsafeToForeign {}
                , dataIndex: 2
                , dataset: unsafeToForeign {}
                , datasetIndex: 0
                , mode: "default"
                , parsed: unsafeToForeign {}
                , raw: unsafeToForeign {}
                , "type": "bar"
                }
          -- BarBorderWidthUniform serializes as a plain Number; ctx.dataIndex=2
          -- plus 1.0 → 3.0.
          assertEqual
            { actual: (unsafeCoerce (bwFn dummyCtx) :: Number), expected: 3.0 }

  -- (3b) SIFn returning BarBorderWidthPerSide — the Foreign encoder must
  -- unwrap `Maybe Number` fields into a plain JS object (not pass PS
  -- `Just`/`Nothing` wrappers through). This is the edge case that
  -- the review caught as a bug.
  let dsFnBwSide = defaultDataset
        { "data" = fromNumbers [1.0]
        , borderWidth = Just (SIFn (\_ -> BarBorderWidthPerSide
            { top: Just 1.0, right: Nothing, bottom: Just 2.0, left: Nothing }))
        }
  case extractDatasetOverlays [dsFnBwSide] of
    Nothing -> assertTrue' "PerSide SIFn triggers overlay" false
    Just overlays -> do
      let o = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      case Object.lookup "borderWidth" o of
        Nothing -> assertTrue' "overlay has borderWidth" false
        Just bwPsF -> do
          let dummyCtx2 :: ScriptableContext
              dummyCtx2 =
                { active: false
                , chart: unsafeToForeign {}
                , dataIndex: 0
                , dataset: unsafeToForeign {}
                , datasetIndex: 0
                , mode: "default"
                , parsed: unsafeToForeign {}
                , raw: unsafeToForeign {}
                , "type": "bar"
                }
          let bwPsFn = unsafeCoerce bwPsF :: ScriptableContext -> Foreign
          let result = unsafeCoerce (bwPsFn dummyCtx2) :: Object.Object Foreign
          -- Only `top` and `bottom` were set (Just); `right`/`left` were
          -- Nothing and must NOT appear in the output.
          assertEqual
            { actual: Array.sort (Object.keys result)
            , expected: ["bottom", "top"]
            }
          case Object.lookup "top" result of
            Just topV -> assertEqual { actual: (unsafeCoerce topV :: Number), expected: 1.0 }
            Nothing -> assertTrue' "top value present" false
          case Object.lookup "bottom" result of
            Just botV -> assertEqual { actual: (unsafeCoerce botV :: Number), expected: 2.0 }
            Nothing -> assertTrue' "bottom value present" false

  -- (3c) SIFn returning BSFalse — must serialize as boolean `false`,
  -- not as a string.
  let dsBsF = defaultDataset
        { "data" = fromNumbers [1.0]
        , borderSkipped = Just (SIFn (\_ -> BSFalse))
        }
  case extractDatasetOverlays [dsBsF] of
    Nothing -> assertTrue' "BSFalse SIFn triggers overlay" false
    Just overlays -> do
      let o = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      case Object.lookup "borderSkipped" o of
        Nothing -> assertTrue' "overlay has borderSkipped" false
        Just bsF -> do
          let dummyCtx3 :: ScriptableContext
              dummyCtx3 =
                { active: false
                , chart: unsafeToForeign {}
                , dataIndex: 0
                , dataset: unsafeToForeign {}
                , datasetIndex: 0
                , mode: "default"
                , parsed: unsafeToForeign {}
                , raw: unsafeToForeign {}
                , "type": "bar"
                }
          let bsFn = unsafeCoerce bsF :: ScriptableContext -> Foreign
          assertEqual
            { actual: (unsafeCoerce (bsFn dummyCtx3) :: Boolean), expected: false }

  -- (4) `Scriptable Fill` — static `SVal` serializes through JSON,
  -- `SFn` emits null + routes to overlay.
  let dsFillStatic = defaultDataset
        { "data" = fromNumbers [1.0]
        , fill = Just (SVal (FillRelative "+1"))
        }
  case getFirstDatasetField "fill" (toChartJsConfig (defaultConfig { datasets = [dsFillStatic] })) of
    Just v -> assertEqual { actual: Json.toString v, expected: Just "+1" }
    Nothing -> assertTrue' "fill key present" false
  assertTrue' "SVal fill → no overlay" (isNothing (extractDatasetOverlays [dsFillStatic]))

  let dsFillFn = defaultDataset
        { "data" = fromNumbers [1.0]
        , fill = Just (SFn (\_ -> FillOrigin))
        }
  case getFirstDatasetField "fill" (toChartJsConfig (defaultConfig { datasets = [dsFillFn] })) of
    Just v -> assertTrue' "SFn fill → null" (Json.isNull v)
    Nothing -> assertTrue' "fill key present" false
  case extractDatasetOverlays [dsFillFn] of
    Nothing -> assertTrue' "SFn fill triggers overlay" false
    Just overlays -> do
      let o = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      case Object.lookup "fill" o of
        Nothing -> assertTrue' "overlay has fill" false
        Just fillF -> do
          let fillFn = unsafeCoerce fillF :: ScriptableContext -> Foreign
          let dummyCtx :: ScriptableContext
              dummyCtx =
                { active: false
                , chart: unsafeToForeign {}
                , dataIndex: 0
                , dataset: unsafeToForeign {}
                , datasetIndex: 0
                , mode: "default"
                , parsed: unsafeToForeign {}
                , raw: unsafeToForeign {}
                , "type": "line"
                }
          -- FillOrigin encodes to the string "origin" via fillToForeign
          assertEqual
            { actual: (unsafeCoerce (fillFn dummyCtx) :: String), expected: "origin" }

  -- (4b) FillDisabled serializes as boolean false, FillAbsolute as number.
  let dsFillDisabled = defaultDataset
        { "data" = fromNumbers [1.0]
        , fill = Just (SFn (\_ -> FillDisabled))
        }
  case extractDatasetOverlays [dsFillDisabled] of
    Nothing -> assertTrue' "SFn FillDisabled triggers overlay" false
    Just overlays -> do
      let o = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      case Object.lookup "fill" o of
        Nothing -> assertTrue' "overlay has fill" false
        Just fdf -> do
          let dummyCtx4 :: ScriptableContext
              dummyCtx4 =
                { active: false
                , chart: unsafeToForeign {}
                , dataIndex: 0
                , dataset: unsafeToForeign {}
                , datasetIndex: 0
                , mode: "default"
                , parsed: unsafeToForeign {}
                , raw: unsafeToForeign {}
                , "type": "line"
                }
          let fdFn = unsafeCoerce fdf :: ScriptableContext -> Foreign
          assertEqual
            { actual: (unsafeCoerce (fdFn dummyCtx4) :: Boolean), expected: false }

  let dsFillAbs = defaultDataset
        { "data" = fromNumbers [1.0]
        , fill = Just (SFn (\_ -> FillAbsolute 3))
        }
  case extractDatasetOverlays [dsFillAbs] of
    Nothing -> assertTrue' "SFn FillAbsolute triggers overlay" false
    Just overlays -> do
      let o = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      case Object.lookup "fill" o of
        Nothing -> assertTrue' "overlay has fill" false
        Just faf -> do
          let dummyCtx5 :: ScriptableContext
              dummyCtx5 =
                { active: false
                , chart: unsafeToForeign {}
                , dataIndex: 0
                , dataset: unsafeToForeign {}
                , datasetIndex: 0
                , mode: "default"
                , parsed: unsafeToForeign {}
                , raw: unsafeToForeign {}
                , "type": "line"
                }
          let faFn = unsafeCoerce faf :: ScriptableContext -> Foreign
          assertEqual
            { actual: (unsafeCoerce (faFn dummyCtx5) :: Number), expected: 3.0 }

  -- (5) `ScriptableIndexable PointStyle` — PSImage overlay routing still
  -- works AND the new SIFn path also triggers overlay extraction.
  let fakeImg = unsafeToForeign { tag: "fake-image-ref" }
  let dsImage = defaultDataset
        { "data" = fromNumbers [1.0]
        , pointStyle = siValue (PSImage fakeImg)
        }
  case extractDatasetOverlays [dsImage] of
    Nothing -> assertTrue' "PSImage still routes to overlay" false
    Just overlays -> do
      let o = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      assertTrue' "overlay has pointStyle" (isJust (Object.lookup "pointStyle" o))

  let dsPsFn = defaultDataset
        { "data" = fromNumbers [1.0, 2.0]
        , pointStyle = Just (SIFn (\ctx -> if ctx.dataIndex == 0 then PSCircle else PSRect))
        }
  case extractDatasetOverlays [dsPsFn] of
    Nothing -> assertTrue' "SIFn pointStyle should overlay" false
    Just overlays -> do
      let o = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      assertTrue' "overlay has pointStyle" (isJust (Object.lookup "pointStyle" o))
      -- Invoke the wrapped closure to verify pointStyleToForeign runs
      -- inside it — the function should return the string-encoded
      -- point style, not a PS ADT value.
      case Object.lookup "pointStyle" o of
        Nothing -> assertTrue' "pointStyle key" false
        Just psF -> do
          let psFn = unsafeCoerce psF :: ScriptableContext -> Foreign
          let dummyCtx6 :: ScriptableContext
              dummyCtx6 =
                { active: false
                , chart: unsafeToForeign {}
                , dataIndex: 0
                , dataset: unsafeToForeign {}
                , datasetIndex: 0
                , mode: "default"
                , parsed: unsafeToForeign {}
                , raw: unsafeToForeign {}
                , "type": "line"
                }
          assertEqual
            { actual: (unsafeCoerce (psFn dummyCtx6) :: String), expected: "circle" }
          assertEqual
            { actual: (unsafeCoerce (psFn (dummyCtx6 { dataIndex = 1 })) :: String)
            , expected: "rect"
            }
  -- A pure-enum pointStyle (no PSImage, no SIFn) should NOT appear in overlay.
  let dsPsStatic = defaultDataset
        { "data" = fromNumbers [1.0, 2.0]
        , pointStyle = siArray [PSCircle, PSRect]
        }
  assertTrue' "all-static pointStyle → no overlay"
    (isNothing (extractDatasetOverlays [dsPsStatic]))

  -- (6) Per-field SIFn overlay coverage. Each migrated field is individually
  -- placed on its own dataset and the overlay is inspected. Guards against
  -- a bug that drops one field from extractDatasetOverlay.
  let sfNum = SIFn (\_ -> 7.0) :: ScriptableIndexable Number
  let sfBool = SIFn (\_ -> true) :: ScriptableIndexable Boolean

  let checkField ds key = case extractDatasetOverlays [ds] of
        Nothing -> assertTrue' ("overlay for " <> key) false
        Just overlays -> do
          let o = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
          assertTrue' ("overlay has " <> key) (isJust (Object.lookup key o))

  checkField (defaultDataset { hoverBorderWidth = Just sfNum }) "hoverBorderWidth"
  checkField (defaultDataset { inflateAmount = Just (SIFn (\_ -> IANumber 7.0)) }) "inflateAmount"
  checkField (defaultDataset { base = Just sfNum }) "base"
  checkField (defaultDataset { pointRadius = Just sfNum }) "pointRadius"
  checkField (defaultDataset { pointBorderWidth = Just sfNum }) "pointBorderWidth"
  checkField (defaultDataset { pointHitRadius = Just sfNum }) "pointHitRadius"
  checkField (defaultDataset { pointRotation = Just sfNum }) "pointRotation"
  checkField (defaultDataset { pointHoverRadius = Just sfNum }) "pointHoverRadius"
  checkField (defaultDataset { pointHoverBorderWidth = Just sfNum }) "pointHoverBorderWidth"
  checkField (defaultDataset { radius = Just sfNum }) "radius"
  checkField (defaultDataset { hitRadius = Just sfNum }) "hitRadius"
  checkField (defaultDataset { hoverRadius = Just sfNum }) "hoverRadius"
  checkField (defaultDataset { offset = Just sfNum }) "offset"
  checkField (defaultDataset { hoverOffset = Just sfNum }) "hoverOffset"
  checkField (defaultDataset { rotation = Just sfNum }) "rotation"
  checkField (defaultDataset { drawActiveElementsOnTop = Just sfBool }) "drawActiveElementsOnTop"
  checkField
    (defaultDataset { borderSkipped = Just (SIFn (\_ -> BSTop)) })
    "borderSkipped"
  checkField
    (defaultDataset { borderRadius = Just (SIFn (\_ -> BarBorderRadiusUniform 4.0)) })
    "borderRadius"
  checkField
    (defaultDataset { hoverBorderRadius = Just (SIFn (\_ -> BarBorderRadiusUniform 8.0)) })
    "hoverBorderRadius"
  checkField
    (defaultDataset { borderAlign = Just (SIFn (\_ -> BAInner)) })
    "borderAlign"
  checkField
    (defaultDataset { circular = Just (SIFn (\_ -> true)) })
    "circular"

  -- (7) #31 per-field overlay coverage for the 9 deferred line-styling fields.
  -- Scriptable (non-indexable) fields — SFn triggers overlay:
  checkField
    (defaultDataset { borderCapStyle = Just (SFn (\_ -> CapRound)) })
    "borderCapStyle"
  checkField
    (defaultDataset { borderDash = Just (SFn (\_ -> [4.0, 2.0])) })
    "borderDash"
  checkField
    (defaultDataset { borderDashOffset = Just (SFn (\_ -> 3.0)) })
    "borderDashOffset"
  checkField
    (defaultDataset { cubicInterpolationMode = Just (SFn (\_ -> Monotone)) })
    "cubicInterpolationMode"
  checkField
    (defaultDataset { hoverBorderCapStyle = Just (SFn (\_ -> CapSquare)) })
    "hoverBorderCapStyle"
  checkField
    (defaultDataset { hoverBorderDash = Just (SFn (\_ -> [6.0, 3.0])) })
    "hoverBorderDash"
  checkField
    (defaultDataset { hoverBorderDashOffset = Just (SFn (\_ -> 1.0)) })
    "hoverBorderDashOffset"
  -- ScriptableIndexable fields — SIFn triggers overlay:
  checkField
    (defaultDataset { borderJoinStyle = Just (SIFn (\_ -> JoinRound)) })
    "borderJoinStyle"
  checkField
    (defaultDataset { hoverBorderJoinStyle = Just (SIFn (\_ -> JoinBevel)) })
    "hoverBorderJoinStyle"

  -- (8) SFn closure invocation: borderCapStyle encodes to string via
  -- capStyleToForeign, borderDash encodes to a JS array.
  let dsFnCap = defaultDataset
        { "data" = fromNumbers [1.0]
        , borderCapStyle = Just (SFn (\_ -> CapRound))
        }
  case extractDatasetOverlays [dsFnCap] of
    Nothing -> assertTrue' "SFn borderCapStyle overlay" false
    Just overlays -> do
      let o = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      case Object.lookup "borderCapStyle" o of
        Nothing -> assertTrue' "borderCapStyle key" false
        Just capF -> do
          let capFn = unsafeCoerce capF :: ScriptableContext -> Foreign
          let dummyCtx :: ScriptableContext
              dummyCtx =
                { active: false
                , chart: unsafeToForeign {}
                , dataIndex: 0
                , dataset: unsafeToForeign {}
                , datasetIndex: 0
                , mode: "default"
                , parsed: unsafeToForeign {}
                , raw: unsafeToForeign {}
                , "type": "line"
                }
          assertEqual
            { actual: (unsafeCoerce (capFn dummyCtx) :: String), expected: "round" }

  let dsFnDash = defaultDataset
        { "data" = fromNumbers [1.0]
        , borderDash = Just (SFn (\_ -> [5.0, 10.0]))
        }
  case extractDatasetOverlays [dsFnDash] of
    Nothing -> assertTrue' "SFn borderDash overlay" false
    Just overlays -> do
      let o = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      case Object.lookup "borderDash" o of
        Nothing -> assertTrue' "borderDash key" false
        Just dashF -> do
          let dashFn = unsafeCoerce dashF :: ScriptableContext -> Foreign
          let dummyCtx :: ScriptableContext
              dummyCtx =
                { active: false
                , chart: unsafeToForeign {}
                , dataIndex: 0
                , dataset: unsafeToForeign {}
                , datasetIndex: 0
                , mode: "default"
                , parsed: unsafeToForeign {}
                , raw: unsafeToForeign {}
                , "type": "line"
                }
          assertEqual
            { actual: (unsafeCoerce (dashFn dummyCtx) :: Array Number), expected: [5.0, 10.0] }

  -- (9) Static SVal for Scriptable fields serializes through JSON, no overlay.
  let dsStaticLine = defaultDataset
        { "data" = fromNumbers [1.0]
        , borderCapStyle = Just (SVal CapButt)
        , borderDash = Just (SVal [2.0, 4.0])
        , borderDashOffset = Just (SVal 1.0)
        , cubicInterpolationMode = Just (SVal Monotone)
        }
  let jsonStatic = toChartJsConfig (defaultConfig { datasets = [dsStaticLine] })
  case getFirstDataset jsonStatic of
    Nothing -> assertTrue' "static line dataset" false
    Just obj -> do
      assertEqual
        { actual: Object.lookup "borderCapStyle" obj >>= Json.toString
        , expected: Just "butt"
        }
      case Object.lookup "borderDash" obj >>= Json.toArray of
        Just arr -> assertEqual { actual: Array.length arr, expected: 2 }
        Nothing -> assertTrue' "borderDash array" false
      assertEqual
        { actual: Object.lookup "borderDashOffset" obj >>= Json.toNumber
        , expected: Just 1.0
        }
      assertEqual
        { actual: Object.lookup "cubicInterpolationMode" obj >>= Json.toString
        , expected: Just "monotone"
        }
  assertTrue' "static SVal line fields → no overlay"
    (isNothing (extractDatasetOverlays [dsStaticLine]))

-- ============================================================================
-- #28 chartjs-plugin-datalabels — Foreign-typed field on both PluginsConfig
-- and DatasetCommonRow. Since the config object is passed directly to
-- Chart.js (no JSON.stringify), function-typed fields survive as-is.
-- ============================================================================

testDatalabelsPlugin :: Effect Unit
testDatalabelsPlugin = do
  -- (1) Default fields are Nothing.
  assertTrue' "defaultPluginsConfig.datalabels Nothing"
    (isNothing (defaultPluginsConfig.datalabels))
  assertTrue' "defaultDataset.datalabels Nothing"
    (isNothing defaultDataset.datalabels)
  assertTrue' "defaultDatasetDefaults.datalabels Nothing"
    (isNothing defaultDatasetDefaults.datalabels)

  -- (2) Chart-level datalabels config appears at options.plugins.datalabels
  -- in the JSON output. The Foreign value passes through unsafeCoerce → Json.
  let dlConfig = unsafeToForeign { color: "red", display: true }
  let cfg = defaultConfig
        { options = defaultOptions
            { plugins = Just (defaultPluginsConfig { datalabels = Just dlConfig })
            }
        }
  let json = toChartJsConfig cfg
  case Json.toObject json >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "plugins" >>= Json.toObject
       >>= Object.lookup "datalabels" >>= Json.toObject of
    Nothing -> assertTrue' "datalabels in plugins" false
    Just dl -> do
      assertEqual
        { actual: Object.lookup "color" dl >>= Json.toString
        , expected: Just "red"
        }
      assertEqual
        { actual: Object.lookup "display" dl >>= Json.toBoolean
        , expected: Just true
        }

  -- (3) Per-dataset datalabels config appears at data.datasets[0].datalabels.
  let dsDl = defaultDataset
        { "data" = fromNumbers [1.0]
        , datalabels = Just (unsafeToForeign { color: "blue" })
        }
  let jsonDs = toChartJsConfig (defaultConfig { datasets = [dsDl] })
  case getFirstDataset jsonDs of
    Nothing -> assertTrue' "dataset present" false
    Just obj -> do
      case Object.lookup "datalabels" obj >>= Json.toObject of
        Nothing -> assertTrue' "datalabels on dataset" false
        Just dl -> assertEqual
          { actual: Object.lookup "color" dl >>= Json.toString
          , expected: Just "blue"
          }

  -- (4) Function-typed properties (formatter, listeners) survive the
  -- unsafeCoerce to Json because no JSON.stringify happens — the config
  -- object is passed directly to `new Chart()`. We verify the function
  -- reference is still callable after round-tripping through the encoder.
  let myFormatter = unsafeToForeign (\v _ -> "val:" <> show (unsafeCoerce v :: Number))
  let dlWithFn = unsafeToForeign { formatter: myFormatter, color: "#fff" }
  let cfgFn = defaultConfig
        { options = defaultOptions
            { plugins = Just (defaultPluginsConfig { datalabels = Just dlWithFn })
            }
        }
  let jsonFn = toChartJsConfig cfgFn
  case Json.toObject jsonFn >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "plugins" >>= Json.toObject
       >>= Object.lookup "datalabels" >>= Json.toObject of
    Nothing -> assertTrue' "datalabels with fn" false
    Just dl -> do
      case Object.lookup "formatter" dl of
        Nothing -> assertTrue' "formatter key present" false
        Just fmtF -> do
          let fmt = unsafeCoerce fmtF :: Number -> Foreign -> String
          assertEqual
            { actual: fmt 42.0 (unsafeToForeign {})
            , expected: "val:42.0"
            }

  -- (5) Datalabels coexists with overlay-requiring fields on the same
  -- dataset. The datalabels config rides the JSON path (unsafeCoerce)
  -- while the SIFn color rides the overlay path. Object.assign in
  -- mergeOverlays must NOT clobber the JSON-encoded datalabels key.
  let dsCoexist = defaultDataset
        { "data" = fromNumbers [1.0, 2.0]
        , datalabels = Just (unsafeToForeign { color: "white" })
        , backgroundColor = Just (SIFn (\_ -> css "red"))
        }
  -- JSON path emits datalabels; overlay path picks up backgroundColor.
  let jsonCo = toChartJsConfig (defaultConfig { datasets = [dsCoexist] })
  case getFirstDataset jsonCo of
    Nothing -> assertTrue' "coexist dataset present" false
    Just obj -> do
      -- datalabels survived JSON encoding
      case Object.lookup "datalabels" obj >>= Json.toObject of
        Nothing -> assertTrue' "datalabels key in JSON" false
        Just dl -> assertEqual
          { actual: Object.lookup "color" dl >>= Json.toString
          , expected: Just "white"
          }
      -- backgroundColor is null (SIFn placeholder for overlay)
      case Object.lookup "backgroundColor" obj of
        Just v -> assertTrue' "SIFn bg is null" (Json.isNull v)
        Nothing -> assertTrue' "bg key present" false
  -- The overlay has backgroundColor but NOT datalabels.
  case extractDatasetOverlays [dsCoexist] of
    Nothing -> assertTrue' "SIFn bg triggers overlay" false
    Just overlays -> do
      let o = unsafeCoerce (unsafePartial (Array.unsafeIndex overlays 0)) :: Object.Object Foreign
      assertTrue' "overlay has bg" (isJust (Object.lookup "backgroundColor" o))
      assertTrue' "overlay does NOT have datalabels"
        (isNothing (Object.lookup "datalabels" o))

-- ============================================================================
-- #30 Mixed charts — per-dataset type override
-- ============================================================================

testMixedCharts :: Effect Unit
testMixedCharts = do
  -- (1) Default: chartType is Nothing, no "type" key in JSON.
  assertTrue' "defaultDataset.chartType Nothing"
    (isNothing defaultDataset.chartType)
  assertTrue' "defaultDatasetDefaults.chartType Nothing"
    (isNothing defaultDatasetDefaults.chartType)
  let dsDefault = defaultDataset { "data" = fromNumbers [1.0] }
  case getFirstDataset (toChartJsConfig (defaultConfig { datasets = [dsDefault] })) of
    Nothing -> assertTrue' "dataset present" false
    Just obj -> assertTrue' "no type key when Nothing"
      (isNothing (Object.lookup "type" obj))

  -- (2) Setting chartType emits "type" (the Chart.js key) in the dataset.
  let dsBar = defaultDataset
        { "data" = fromNumbers [1.0, 2.0]
        , chartType = Just Bar
        }
  let dsLine = defaultDataset
        { "data" = fromNumbers [3.0, 4.0]
        , chartType = Just Line
        }
  let cfg = defaultConfig
        { chartType = Bar
        , datasets = [dsBar, dsLine]
        }
  let json = toChartJsConfig cfg
  case Json.toObject json >>= Object.lookup "data" >>= Json.toObject
       >>= Object.lookup "datasets" >>= Json.toArray of
    Nothing -> assertTrue' "datasets array" false
    Just arr -> do
      case Array.index arr 0 >>= Json.toObject of
        Nothing -> assertTrue' "ds0 present" false
        Just ds0 -> assertEqual
          { actual: Object.lookup "type" ds0 >>= Json.toString
          , expected: Just "bar"
          }
      case Array.index arr 1 >>= Json.toObject of
        Nothing -> assertTrue' "ds1 present" false
        Just ds1 -> assertEqual
          { actual: Object.lookup "type" ds1 >>= Json.toString
          , expected: Just "line"
          }

  -- (3) CustomType passthrough: chartType = Just (CustomType "financial")
  let dsCustom = defaultDataset
        { "data" = fromNumbers [1.0]
        , chartType = Just (CustomType "financial")
        }
  case getFirstDataset (toChartJsConfig (defaultConfig { datasets = [dsCustom] })) of
    Nothing -> assertTrue' "custom dataset present" false
    Just obj -> assertEqual
      { actual: Object.lookup "type" obj >>= Json.toString
      , expected: Just "financial"
      }

-- ============================================================================
-- #34 ChartOptions scriptable colors + layout.padding
-- ============================================================================

testChartOptionsScriptableColors :: Effect Unit
testChartOptionsScriptableColors = do
  -- (1) Static CSS colors round-trip through JSON.
  let cfg = defaultConfig
        { options = defaultOptions
            { color = Just (SVal (css "#333"))
            , backgroundColor = siValue (css "rgba(0,0,0,0.1)")
            , borderColor = siValue (css "blue")
            , hoverBackgroundColor = siValue (css "green")
            , hoverBorderColor = siValue (css "red")
            }
        }
  let json = toChartJsConfig cfg
  case Json.toObject json >>= Object.lookup "options" >>= Json.toObject of
    Nothing -> assertTrue' "options present" false
    Just o -> do
      assertEqual { actual: Object.lookup "color" o >>= Json.toString, expected: Just "#333" }
      assertEqual { actual: Object.lookup "backgroundColor" o >>= Json.toString, expected: Just "rgba(0,0,0,0.1)" }
      assertEqual { actual: Object.lookup "borderColor" o >>= Json.toString, expected: Just "blue" }
      assertEqual { actual: Object.lookup "hoverBackgroundColor" o >>= Json.toString, expected: Just "green" }
      assertEqual { actual: Object.lookup "hoverBorderColor" o >>= Json.toString, expected: Just "red" }

  -- (2) SFn on chart-level color emits null in JSON (overlay/unsafeCoerce
  -- path would handle the function at runtime, same as dataset fields).
  let cfgFn = defaultConfig
        { options = defaultOptions
            { color = Just (SFn (\_ -> css "dynamic"))
            , backgroundColor = Just (SIFn (\_ -> css "dyn-bg"))
            }
        }
  let jsonFn = toChartJsConfig cfgFn
  case Json.toObject jsonFn >>= Object.lookup "options" >>= Json.toObject of
    Nothing -> assertTrue' "options present" false
    Just o -> do
      case Object.lookup "color" o of
        Just v -> assertTrue' "SFn color is null" (Json.isNull v)
        Nothing -> assertTrue' "color key present" false
      case Object.lookup "backgroundColor" o of
        Just v -> assertTrue' "SIFn bg is null" (Json.isNull v)
        Nothing -> assertTrue' "bg key present" false

  -- (3) Scriptable layout.padding — SVal serializes, SFn emits null.
  let cfgPad = defaultConfig
        { options = defaultOptions
            { layout = Just { autoPadding: Nothing, padding: Just (SVal (UniformPadding 20.0)) }
            }
        }
  let jsonPad = toChartJsConfig cfgPad
  case Json.toObject jsonPad >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "layout" >>= Json.toObject of
    Nothing -> assertTrue' "layout present" false
    Just l -> assertEqual { actual: Object.lookup "padding" l >>= Json.toNumber, expected: Just 20.0 }

  let cfgPadFn = defaultConfig
        { options = defaultOptions
            { layout = Just { autoPadding: Nothing, padding: Just (SFn (\_ -> UniformPadding 10.0)) }
            }
        }
  let jsonPadFn = toChartJsConfig cfgPadFn
  case Json.toObject jsonPadFn >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "layout" >>= Json.toObject of
    Nothing -> assertTrue' "layout present" false
    Just l -> case Object.lookup "padding" l of
      Just v -> assertTrue' "SFn padding is null" (Json.isNull v)
      Nothing -> assertTrue' "padding key present" false

-- ============================================================================
-- #35 TooltipConfig scriptable fields
-- ============================================================================

testTooltipScriptableFields :: Effect Unit
testTooltipScriptableFields = do
  -- (1) Static tooltip config round-trips through JSON. Color fields now
  -- accept Color (not String), and all fields wrap in Scriptable.
  let cfg = defaultConfig
        { options = defaultOptions
            { plugins = Just (defaultPluginsConfig
                { tooltip = Just (defaultTooltipConfig
                    { enabled = Just (SVal true)
                    , position = Just (SVal "nearest")
                    , backgroundColor = Just (SVal (css "rgba(0,0,0,0.8)"))
                    , borderColor = Just (SVal (css "#fff"))
                    , borderWidth = Just (SVal 1.0)
                    , titleColor = Just (SVal (css "#aaa"))
                    , titleAlign = Just (SVal AlignCenter)
                    , titleSpacing = Just (SVal 3.0)
                    , bodyColor = Just (SVal (css "#bbb"))
                    , footerColor = Just (SVal (css "#ccc"))
                    , displayColors = Just (SVal false)
                    , multiKeyBackground = Just (SVal (css "#ddd"))
                    , boxWidth = Just (SVal 10.0)
                    , cornerRadius = Just (SVal 4.0)
                    , padding = Just (SVal (UniformPadding 8.0))
                    , rtl = Just (SVal true)
                    , xAlign = Just (SVal "center")
                    , yAlign = Just (SVal "top")
                    })
                })
            }
        }
  let json = toChartJsConfig cfg
  case Json.toObject json >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "plugins" >>= Json.toObject
       >>= Object.lookup "tooltip" >>= Json.toObject of
    Nothing -> assertTrue' "tooltip config present" false
    Just tt -> do
      assertEqual { actual: Object.lookup "enabled" tt >>= Json.toBoolean, expected: Just true }
      assertEqual { actual: Object.lookup "position" tt >>= Json.toString, expected: Just "nearest" }
      assertEqual { actual: Object.lookup "backgroundColor" tt >>= Json.toString, expected: Just "rgba(0,0,0,0.8)" }
      assertEqual { actual: Object.lookup "borderColor" tt >>= Json.toString, expected: Just "#fff" }
      assertEqual { actual: Object.lookup "borderWidth" tt >>= Json.toNumber, expected: Just 1.0 }
      assertEqual { actual: Object.lookup "titleColor" tt >>= Json.toString, expected: Just "#aaa" }
      assertEqual { actual: Object.lookup "titleAlign" tt >>= Json.toString, expected: Just "center" }
      assertEqual { actual: Object.lookup "titleSpacing" tt >>= Json.toNumber, expected: Just 3.0 }
      assertEqual { actual: Object.lookup "bodyColor" tt >>= Json.toString, expected: Just "#bbb" }
      assertEqual { actual: Object.lookup "footerColor" tt >>= Json.toString, expected: Just "#ccc" }
      assertEqual { actual: Object.lookup "displayColors" tt >>= Json.toBoolean, expected: Just false }
      assertEqual { actual: Object.lookup "multiKeyBackground" tt >>= Json.toString, expected: Just "#ddd" }
      assertEqual { actual: Object.lookup "boxWidth" tt >>= Json.toNumber, expected: Just 10.0 }
      assertEqual { actual: Object.lookup "cornerRadius" tt >>= Json.toNumber, expected: Just 4.0 }
      assertEqual { actual: Object.lookup "padding" tt >>= Json.toNumber, expected: Just 8.0 }
      assertEqual { actual: Object.lookup "rtl" tt >>= Json.toBoolean, expected: Just true }
      assertEqual { actual: Object.lookup "xAlign" tt >>= Json.toString, expected: Just "center" }
      assertEqual { actual: Object.lookup "yAlign" tt >>= Json.toString, expected: Just "top" }

  -- (2) SFn values emit null — function would survive at runtime via
  -- unsafeCoerce since no JSON.stringify happens.
  let cfgFn = defaultConfig
        { options = defaultOptions
            { plugins = Just (defaultPluginsConfig
                { tooltip = Just (defaultTooltipConfig
                    { backgroundColor = Just (SFn (\_ -> css "dynamic"))
                    , borderWidth = Just (SFn (\_ -> 5.0))
                    , enabled = Just (SFn (\_ -> true))
                    , titleFont = Just (SFn (\_ -> defaultFont { size = Just 16.0 }))
                    })
                })
            }
        }
  let jsonFn = toChartJsConfig cfgFn
  case Json.toObject jsonFn >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "plugins" >>= Json.toObject
       >>= Object.lookup "tooltip" >>= Json.toObject of
    Nothing -> assertTrue' "tooltip fn config" false
    Just tt -> do
      case Object.lookup "backgroundColor" tt of
        Just v -> assertTrue' "SFn bg null" (Json.isNull v)
        Nothing -> assertTrue' "bg key" false
      case Object.lookup "borderWidth" tt of
        Just v -> assertTrue' "SFn bw null" (Json.isNull v)
        Nothing -> assertTrue' "bw key" false
      case Object.lookup "enabled" tt of
        Just v -> assertTrue' "SFn enabled null" (Json.isNull v)
        Nothing -> assertTrue' "enabled key" false
      case Object.lookup "titleFont" tt of
        Just v -> assertTrue' "SFn font null" (Json.isNull v)
        Nothing -> assertTrue' "font key" false

  -- (3) Non-scriptable fields still work: mode, intersect, boxPadding.
  let cfgPlain = defaultConfig
        { options = defaultOptions
            { plugins = Just (defaultPluginsConfig
                { tooltip = Just (defaultTooltipConfig
                    { mode = Just IMNearest
                    , intersect = Just false
                    , boxPadding = Just 2.0
                    })
                })
            }
        }
  let jsonPlain = toChartJsConfig cfgPlain
  case Json.toObject jsonPlain >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "plugins" >>= Json.toObject
       >>= Object.lookup "tooltip" >>= Json.toObject of
    Nothing -> assertTrue' "tooltip plain config" false
    Just tt -> do
      assertEqual { actual: Object.lookup "mode" tt >>= Json.toString, expected: Just "nearest" }
      assertEqual { actual: Object.lookup "intersect" tt >>= Json.toBoolean, expected: Just false }
      assertEqual { actual: Object.lookup "boxPadding" tt >>= Json.toNumber, expected: Just 2.0 }

-- ============================================================================
-- #36: Scale / tick / grid scriptable fields
-- ============================================================================

testScaleScriptableFields :: Effect Unit
testScaleScriptableFields = do
  -- (1) TicksConfig: static SVal round-trip for scriptable fields
  let ticks1 = defaultTicksConfig
        { color = siValue (css "rgba(0,0,0,0.5)")
        , showLabelBackdrop = Just (SVal true)
        , backdropColor = Just (SVal (css "#eee"))
        , textStrokeColor = Just (SVal (css "blue"))
        , textStrokeWidth = Just (SVal 2.0)
        -- non-scriptable field to confirm it still works
        , padding = Just 10.0
        }
  let s1 = defaultScaleConfig { ticks = Just ticks1 }
  let cfg1 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "y" s1] } }
  case Json.toObject (toChartJsConfig cfg1) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "y" >>= Json.toObject
       >>= Object.lookup "ticks" >>= Json.toObject of
    Nothing -> assertTrue' "ticks SVal config present" false
    Just t -> do
      assertEqual { actual: Object.lookup "color" t >>= Json.toString, expected: Just "rgba(0,0,0,0.5)" }
      assertEqual { actual: Object.lookup "showLabelBackdrop" t >>= Json.toBoolean, expected: Just true }
      assertEqual { actual: Object.lookup "backdropColor" t >>= Json.toString, expected: Just "#eee" }
      assertEqual { actual: Object.lookup "textStrokeColor" t >>= Json.toString, expected: Just "blue" }
      assertEqual { actual: Object.lookup "textStrokeWidth" t >>= Json.toNumber, expected: Just 2.0 }
      assertEqual { actual: Object.lookup "padding" t >>= Json.toNumber, expected: Just 10.0 }

  -- (2) TicksConfig: SFn values emit null
  let ticks2 = defaultTicksConfig
        { color = siFn (\_ -> css "dynamic")
        , showLabelBackdrop = Just (SFn (\_ -> false))
        , backdropColor = Just (SFn (\_ -> css "dynamic"))
        , textStrokeColor = Just (SFn (\_ -> css "dynamic"))
        , textStrokeWidth = Just (SFn (\_ -> 3.0))
        }
  let s2 = defaultScaleConfig { ticks = Just ticks2 }
  let cfg2 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "y" s2] } }
  case Json.toObject (toChartJsConfig cfg2) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "y" >>= Json.toObject
       >>= Object.lookup "ticks" >>= Json.toObject of
    Nothing -> assertTrue' "ticks SFn config present" false
    Just t -> do
      case Object.lookup "color" t of
        Just v -> assertTrue' "SFn ticks color null" (Json.isNull v)
        Nothing -> assertTrue' "ticks color key" false
      case Object.lookup "showLabelBackdrop" t of
        Just v -> assertTrue' "SFn showLabelBackdrop null" (Json.isNull v)
        Nothing -> assertTrue' "showLabelBackdrop key" false
      case Object.lookup "backdropColor" t of
        Just v -> assertTrue' "SFn backdropColor null" (Json.isNull v)
        Nothing -> assertTrue' "backdropColor key" false
      case Object.lookup "textStrokeColor" t of
        Just v -> assertTrue' "SFn textStrokeColor null" (Json.isNull v)
        Nothing -> assertTrue' "textStrokeColor key" false
      case Object.lookup "textStrokeWidth" t of
        Just v -> assertTrue' "SFn textStrokeWidth null" (Json.isNull v)
        Nothing -> assertTrue' "textStrokeWidth key" false

  -- (3) GridConfig: static SVal round-trip
  let grid1 = defaultGridConfig
        { color = siValue (css "#ccc")
        , lineWidth = siValue 1.5
        , tickColor = siValue (css "#999")
        , tickBorderDash = Just (SVal [3.0, 3.0])
        , tickBorderDashOffset = Just (SVal 0.5)
        -- non-scriptable fields
        , display = Just true
        , tickWidth = Just 1.0
        }
  let s3 = defaultScaleConfig { grid = Just grid1 }
  let cfg3 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s3] } }
  case Json.toObject (toChartJsConfig cfg3) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "x" >>= Json.toObject
       >>= Object.lookup "grid" >>= Json.toObject of
    Nothing -> assertTrue' "grid SVal config present" false
    Just g -> do
      assertEqual { actual: Object.lookup "color" g >>= Json.toString, expected: Just "#ccc" }
      assertEqual { actual: Object.lookup "lineWidth" g >>= Json.toNumber, expected: Just 1.5 }
      assertEqual { actual: Object.lookup "tickColor" g >>= Json.toString, expected: Just "#999" }
      case Object.lookup "tickBorderDash" g >>= Json.toArray of
        Nothing -> assertTrue' "should have tickBorderDash" false
        Just a -> assertEqual { actual: map Json.toNumber a, expected: [Just 3.0, Just 3.0] }
      assertEqual { actual: Object.lookup "tickBorderDashOffset" g >>= Json.toNumber, expected: Just 0.5 }
      assertEqual { actual: Object.lookup "display" g >>= Json.toBoolean, expected: Just true }
      assertEqual { actual: Object.lookup "tickWidth" g >>= Json.toNumber, expected: Just 1.0 }

  -- (4) GridConfig: SFn / SIFn emit null
  let grid2 = defaultGridConfig
        { color = siFn (\_ -> css "dynamic")
        , lineWidth = siFn (\_ -> 2.0)
        , tickColor = siFn (\_ -> css "dynamic")
        , tickBorderDash = Just (SFn (\_ -> [1.0, 1.0]))
        , tickBorderDashOffset = Just (SFn (\_ -> 0.0))
        }
  let s4 = defaultScaleConfig { grid = Just grid2 }
  let cfg4 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s4] } }
  case Json.toObject (toChartJsConfig cfg4) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "x" >>= Json.toObject
       >>= Object.lookup "grid" >>= Json.toObject of
    Nothing -> assertTrue' "grid SFn config present" false
    Just g -> do
      case Object.lookup "color" g of
        Just v -> assertTrue' "SIFn grid color null" (Json.isNull v)
        Nothing -> assertTrue' "grid color key" false
      case Object.lookup "lineWidth" g of
        Just v -> assertTrue' "SIFn grid lineWidth null" (Json.isNull v)
        Nothing -> assertTrue' "grid lineWidth key" false
      case Object.lookup "tickColor" g of
        Just v -> assertTrue' "SIFn grid tickColor null" (Json.isNull v)
        Nothing -> assertTrue' "grid tickColor key" false
      case Object.lookup "tickBorderDash" g of
        Just v -> assertTrue' "SFn grid tickBorderDash null" (Json.isNull v)
        Nothing -> assertTrue' "grid tickBorderDash key" false
      case Object.lookup "tickBorderDashOffset" g of
        Just v -> assertTrue' "SFn grid tickBorderDashOffset null" (Json.isNull v)
        Nothing -> assertTrue' "grid tickBorderDashOffset key" false

  -- (5) ScaleBorderConfig: static SVal round-trip
  let border1 = defaultScaleBorderConfig
        { dash = Just (SVal [5.0, 10.0])
        , dashOffset = Just (SVal 2.0)
        -- non-scriptable fields
        , color = Just (css "#000")
        , width = Just 1.0
        }
  let s5 = defaultScaleConfig { border = Just border1 }
  let cfg5 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s5] } }
  case Json.toObject (toChartJsConfig cfg5) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "x" >>= Json.toObject
       >>= Object.lookup "border" >>= Json.toObject of
    Nothing -> assertTrue' "border SVal config present" false
    Just b -> do
      case Object.lookup "dash" b >>= Json.toArray of
        Nothing -> assertTrue' "should have dash" false
        Just a -> assertEqual { actual: map Json.toNumber a, expected: [Just 5.0, Just 10.0] }
      assertEqual { actual: Object.lookup "dashOffset" b >>= Json.toNumber, expected: Just 2.0 }
      assertEqual { actual: Object.lookup "color" b >>= Json.toString, expected: Just "#000" }
      assertEqual { actual: Object.lookup "width" b >>= Json.toNumber, expected: Just 1.0 }

  -- (6) ScaleBorderConfig: SFn values emit null
  let border2 = defaultScaleBorderConfig
        { dash = Just (SFn (\_ -> [2.0, 2.0]))
        , dashOffset = Just (SFn (\_ -> 1.0))
        }
  let s6 = defaultScaleConfig { border = Just border2 }
  let cfg6 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s6] } }
  case Json.toObject (toChartJsConfig cfg6) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "x" >>= Json.toObject
       >>= Object.lookup "border" >>= Json.toObject of
    Nothing -> assertTrue' "border SFn config present" false
    Just b -> do
      case Object.lookup "dash" b of
        Just v -> assertTrue' "SFn border dash null" (Json.isNull v)
        Nothing -> assertTrue' "border dash key" false
      case Object.lookup "dashOffset" b of
        Just v -> assertTrue' "SFn border dashOffset null" (Json.isNull v)
        Nothing -> assertTrue' "border dashOffset key" false

  -- (7) GridConfig: ScriptableIndexable SIArray round-trip (all 3 SI fields)
  let grid3 = defaultGridConfig
        { color = siArray (map css ["#aaa", "#bbb", "#ccc"])
        , lineWidth = siArray [1.0, 2.0, 3.0]
        , tickColor = siArray (map css ["#111", "#222"])
        }
  let s7 = defaultScaleConfig { grid = Just grid3 }
  let cfg7 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s7] } }
  case Json.toObject (toChartJsConfig cfg7) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "x" >>= Json.toObject
       >>= Object.lookup "grid" >>= Json.toObject of
    Nothing -> assertTrue' "grid SIArray config present" false
    Just g -> do
      case Object.lookup "color" g >>= Json.toArray of
        Nothing -> assertTrue' "should have color array" false
        Just a -> assertEqual { actual: map Json.toString a, expected: [Just "#aaa", Just "#bbb", Just "#ccc"] }
      case Object.lookup "lineWidth" g >>= Json.toArray of
        Nothing -> assertTrue' "should have lineWidth array" false
        Just a -> assertEqual { actual: map Json.toNumber a, expected: [Just 1.0, Just 2.0, Just 3.0] }
      case Object.lookup "tickColor" g >>= Json.toArray of
        Nothing -> assertTrue' "should have tickColor array" false
        Just a -> assertEqual { actual: map Json.toString a, expected: [Just "#111", Just "#222"] }

  -- (8) TicksConfig: SIArray round-trip for ticks.color
  let ticks3 = defaultTicksConfig
        { color = siArray (map css ["red", "green", "blue"])
        }
  let s8 = defaultScaleConfig { ticks = Just ticks3 }
  let cfg8 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "y" s8] } }
  case Json.toObject (toChartJsConfig cfg8) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "y" >>= Json.toObject
       >>= Object.lookup "ticks" >>= Json.toObject of
    Nothing -> assertTrue' "ticks SIArray config present" false
    Just t ->
      case Object.lookup "color" t >>= Json.toArray of
        Nothing -> assertTrue' "should have ticks color array" false
        Just a -> assertEqual { actual: map Json.toString a, expected: [Just "red", Just "green", Just "blue"] }

  -- (9) Nothing fields must be absent from JSON (not emitted as null)
  let ticksEmpty = defaultTicksConfig
        { padding = Just 5.0 }  -- one non-scriptable field set, rest Nothing
  let gridEmpty = defaultGridConfig
        { display = Just true }
  let borderEmpty = defaultScaleBorderConfig
        { width = Just 2.0 }
  let s9 = defaultScaleConfig { ticks = Just ticksEmpty, grid = Just gridEmpty, border = Just borderEmpty }
  let cfg9 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s9] } }
  case Json.toObject (toChartJsConfig cfg9) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "x" >>= Json.toObject of
    Nothing -> assertTrue' "scale present for Nothing test" false
    Just sc -> do
      -- ticks: scriptable fields should be absent
      case Object.lookup "ticks" sc >>= Json.toObject of
        Nothing -> assertTrue' "ticks object present" false
        Just t -> do
          assertTrue' "ticks.padding present" (isJust (Object.lookup "padding" t))
          assertFalse (isJust (Object.lookup "color" t))
          assertFalse (isJust (Object.lookup "showLabelBackdrop" t))
          assertFalse (isJust (Object.lookup "backdropColor" t))
          assertFalse (isJust (Object.lookup "textStrokeColor" t))
          assertFalse (isJust (Object.lookup "textStrokeWidth" t))
      -- grid: scriptable fields should be absent
      case Object.lookup "grid" sc >>= Json.toObject of
        Nothing -> assertTrue' "grid object present" false
        Just g -> do
          assertTrue' "grid.display present" (isJust (Object.lookup "display" g))
          assertFalse (isJust (Object.lookup "color" g))
          assertFalse (isJust (Object.lookup "lineWidth" g))
          assertFalse (isJust (Object.lookup "tickColor" g))
          assertFalse (isJust (Object.lookup "tickBorderDash" g))
          assertFalse (isJust (Object.lookup "tickBorderDashOffset" g))
      -- border: scriptable fields should be absent
      case Object.lookup "border" sc >>= Json.toObject of
        Nothing -> assertTrue' "border object present" false
        Just b -> do
          assertTrue' "border.width present" (isJust (Object.lookup "width" b))
          assertFalse (isJust (Object.lookup "dash" b))
          assertFalse (isJust (Object.lookup "dashOffset" b))

  -- (10) Defaults: all 12 changed fields are Nothing
  -- TicksConfig (5)
  assertTrue' "defaultTicksConfig.color" (isNothing defaultTicksConfig.color)
  assertTrue' "defaultTicksConfig.showLabelBackdrop" (isNothing defaultTicksConfig.showLabelBackdrop)
  assertTrue' "defaultTicksConfig.backdropColor" (isNothing defaultTicksConfig.backdropColor)
  assertTrue' "defaultTicksConfig.textStrokeColor" (isNothing defaultTicksConfig.textStrokeColor)
  assertTrue' "defaultTicksConfig.textStrokeWidth" (isNothing defaultTicksConfig.textStrokeWidth)
  -- GridConfig (5)
  assertTrue' "defaultGridConfig.color" (isNothing defaultGridConfig.color)
  assertTrue' "defaultGridConfig.lineWidth" (isNothing defaultGridConfig.lineWidth)
  assertTrue' "defaultGridConfig.tickColor" (isNothing defaultGridConfig.tickColor)
  assertTrue' "defaultGridConfig.tickBorderDash" (isNothing defaultGridConfig.tickBorderDash)
  assertTrue' "defaultGridConfig.tickBorderDashOffset" (isNothing defaultGridConfig.tickBorderDashOffset)
  -- ScaleBorderConfig (2)
  assertTrue' "defaultScaleBorderConfig.dash" (isNothing defaultScaleBorderConfig.dash)
  assertTrue' "defaultScaleBorderConfig.dashOffset" (isNothing defaultScaleBorderConfig.dashOffset)

-- ============================================================================
-- #37: Element defaults scriptable fields
-- ============================================================================

testElementScriptableFields :: Effect Unit
testElementScriptableFields = do
  -- (1) PointElementConfig: SVal round-trip
  let pt1 = defaultPointElementConfig
        { radius = siValue 5.0
        , pointStyle = siValue PSCircle
        , rotation = siValue 45.0
        , backgroundColor = siValue (css "#aaa")
        , borderWidth = siValue 2.0
        , borderColor = siValue (css "#bbb")
        , hitRadius = siValue 10.0
        , hoverRadius = siValue 6.0
        , hoverBorderWidth = siValue 3.0
        }
  let cfg1 = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { point = Just pt1 }) } }
  case Json.toObject (toChartJsConfig cfg1) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "point" >>= Json.toObject of
    Nothing -> assertTrue' "point SVal config" false
    Just p -> do
      assertEqual { actual: Object.lookup "radius" p >>= Json.toNumber, expected: Just 5.0 }
      assertEqual { actual: Object.lookup "pointStyle" p >>= Json.toString, expected: Just "circle" }
      assertEqual { actual: Object.lookup "rotation" p >>= Json.toNumber, expected: Just 45.0 }
      assertEqual { actual: Object.lookup "backgroundColor" p >>= Json.toString, expected: Just "#aaa" }
      assertEqual { actual: Object.lookup "borderWidth" p >>= Json.toNumber, expected: Just 2.0 }
      assertEqual { actual: Object.lookup "borderColor" p >>= Json.toString, expected: Just "#bbb" }
      assertEqual { actual: Object.lookup "hitRadius" p >>= Json.toNumber, expected: Just 10.0 }
      assertEqual { actual: Object.lookup "hoverRadius" p >>= Json.toNumber, expected: Just 6.0 }
      assertEqual { actual: Object.lookup "hoverBorderWidth" p >>= Json.toNumber, expected: Just 3.0 }

  -- (2) PointElementConfig: SIFn → null
  let pt2 = defaultPointElementConfig
        { radius = siFn (\_ -> 1.0)
        , backgroundColor = siFn (\_ -> css "x")
        , borderColor = siFn (\_ -> css "x")
        }
  let cfg2 = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { point = Just pt2 }) } }
  case Json.toObject (toChartJsConfig cfg2) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "point" >>= Json.toObject of
    Nothing -> assertTrue' "point SIFn config" false
    Just p -> do
      case Object.lookup "radius" p of
        Just v -> assertTrue' "SIFn point radius null" (Json.isNull v)
        Nothing -> assertTrue' "point radius key" false
      case Object.lookup "backgroundColor" p of
        Just v -> assertTrue' "SIFn point bg null" (Json.isNull v)
        Nothing -> assertTrue' "point bg key" false

  -- (3) LineElementConfig: SVal round-trip (representative fields)
  let ln1 = defaultLineElementConfig
        { tension = siValue 0.4
        , backgroundColor = siValue (css "#111")
        , borderColor = siValue (css "#222")
        , borderWidth = siValue 2.0
        , borderCapStyle = siValue CapRound
        , borderDash = siValue [5.0, 5.0]
        , borderDashOffset = siValue 1.0
        , borderJoinStyle = siValue JoinBevel
        , capBezierPoints = siValue false
        , cubicInterpolationMode = siValue Monotone
        , fill = siValue FillOrigin
        , stepped = siValue (SteppedBefore)
        }
  let cfg3 = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { line = Just ln1 }) } }
  case Json.toObject (toChartJsConfig cfg3) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "line" >>= Json.toObject of
    Nothing -> assertTrue' "line SVal config" false
    Just l -> do
      assertEqual { actual: Object.lookup "tension" l >>= Json.toNumber, expected: Just 0.4 }
      assertEqual { actual: Object.lookup "backgroundColor" l >>= Json.toString, expected: Just "#111" }
      assertEqual { actual: Object.lookup "borderColor" l >>= Json.toString, expected: Just "#222" }
      assertEqual { actual: Object.lookup "borderWidth" l >>= Json.toNumber, expected: Just 2.0 }
      assertEqual { actual: Object.lookup "borderCapStyle" l >>= Json.toString, expected: Just "round" }
      case Object.lookup "borderDash" l >>= Json.toArray of
        Nothing -> assertTrue' "should have borderDash" false
        Just a -> assertEqual { actual: map Json.toNumber a, expected: [Just 5.0, Just 5.0] }
      assertEqual { actual: Object.lookup "borderDashOffset" l >>= Json.toNumber, expected: Just 1.0 }
      assertEqual { actual: Object.lookup "borderJoinStyle" l >>= Json.toString, expected: Just "bevel" }
      assertEqual { actual: Object.lookup "capBezierPoints" l >>= Json.toBoolean, expected: Just false }
      assertEqual { actual: Object.lookup "cubicInterpolationMode" l >>= Json.toString, expected: Just "monotone" }
      assertEqual { actual: Object.lookup "fill" l >>= Json.toString, expected: Just "origin" }
      assertEqual { actual: Object.lookup "stepped" l >>= Json.toString, expected: Just "before" }

  -- (4) BarElementConfig: SVal with compound types
  let br1 = defaultBarElementConfig
        { backgroundColor = siValue (css "#333")
        , borderWidth = siValue (BarBorderWidthUniform 2.0)
        , borderColor = siValue (css "#444")
        , borderSkipped = siValue BSBottom
        , borderRadius = siValue (BarBorderRadiusUniform 4.0)
        , inflateAmount = siValue (IANumber 1.0)
        , pointStyle = siValue PSRect
        }
  let cfg4 = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { bar = Just br1 }) } }
  case Json.toObject (toChartJsConfig cfg4) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "bar" >>= Json.toObject of
    Nothing -> assertTrue' "bar SVal config" false
    Just b -> do
      assertEqual { actual: Object.lookup "backgroundColor" b >>= Json.toString, expected: Just "#333" }
      assertEqual { actual: Object.lookup "borderWidth" b >>= Json.toNumber, expected: Just 2.0 }
      assertEqual { actual: Object.lookup "borderColor" b >>= Json.toString, expected: Just "#444" }
      assertEqual { actual: Object.lookup "borderSkipped" b >>= Json.toString, expected: Just "bottom" }
      assertEqual { actual: Object.lookup "borderRadius" b >>= Json.toNumber, expected: Just 4.0 }
      assertEqual { actual: Object.lookup "inflateAmount" b >>= Json.toNumber, expected: Just 1.0 }
      assertEqual { actual: Object.lookup "pointStyle" b >>= Json.toString, expected: Just "rect" }

  -- (4b) BarElementConfig: inflateAmount IAAuto variant (#38)
  let brAuto = defaultBarElementConfig { inflateAmount = siValue IAAuto }
  let cfg4b = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { bar = Just brAuto }) } }
  case Json.toObject (toChartJsConfig cfg4b) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "bar" >>= Json.toObject of
    Nothing -> assertTrue' "bar IAAuto config" false
    Just b -> assertEqual { actual: Object.lookup "inflateAmount" b >>= Json.toString, expected: Just "auto" }

  -- (5) ArcElementConfig: SVal with compound borderRadius
  let arc1 = defaultArcElementConfig
        { backgroundColor = siValue (css "#555")
        , borderColor = siValue (css "#666")
        , borderWidth = siValue 1.0
        , borderAlign = siValue BAInner
        , borderDash = siValue [2.0, 2.0]
        , borderDashOffset = siValue 0.5
        , borderJoinStyle = siValue JoinRound
        , borderRadius = siValue (ArcBorderRadiusUniform 3.0)
        , circular = siValue true
        , angle = siValue 90.0
        , spacing = siValue 2.0
        , offset = siValue 5.0
        , selfJoin = siValue false
        }
  let cfg5 = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { arc = Just arc1 }) } }
  case Json.toObject (toChartJsConfig cfg5) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "arc" >>= Json.toObject of
    Nothing -> assertTrue' "arc SVal config" false
    Just a -> do
      assertEqual { actual: Object.lookup "backgroundColor" a >>= Json.toString, expected: Just "#555" }
      assertEqual { actual: Object.lookup "borderColor" a >>= Json.toString, expected: Just "#666" }
      assertEqual { actual: Object.lookup "borderWidth" a >>= Json.toNumber, expected: Just 1.0 }
      assertEqual { actual: Object.lookup "borderAlign" a >>= Json.toString, expected: Just "inner" }
      case Object.lookup "borderDash" a >>= Json.toArray of
        Nothing -> assertTrue' "should have arc borderDash" false
        Just da -> assertEqual { actual: map Json.toNumber da, expected: [Just 2.0, Just 2.0] }
      assertEqual { actual: Object.lookup "borderDashOffset" a >>= Json.toNumber, expected: Just 0.5 }
      assertEqual { actual: Object.lookup "borderJoinStyle" a >>= Json.toString, expected: Just "round" }
      assertEqual { actual: Object.lookup "borderRadius" a >>= Json.toNumber, expected: Just 3.0 }
      assertEqual { actual: Object.lookup "circular" a >>= Json.toBoolean, expected: Just true }
      assertEqual { actual: Object.lookup "angle" a >>= Json.toNumber, expected: Just 90.0 }
      assertEqual { actual: Object.lookup "spacing" a >>= Json.toNumber, expected: Just 2.0 }
      assertEqual { actual: Object.lookup "offset" a >>= Json.toNumber, expected: Just 5.0 }
      assertEqual { actual: Object.lookup "selfJoin" a >>= Json.toBoolean, expected: Just false }

  -- (6) SIFn across all four configs emit null
  let ptFn = defaultPointElementConfig { backgroundColor = siFn (\_ -> css "x") }
  let lnFn = defaultLineElementConfig { borderWidth = siFn (\_ -> 1.0) }
  let brFn = defaultBarElementConfig { borderRadius = siFn (\_ -> BarBorderRadiusUniform 0.0) }
  let arcFn = defaultArcElementConfig { offset = siFn (\_ -> 0.0) }
  let cfg6 = defaultConfig { options = defaultOptions { elements = Just
        { point: Just ptFn, line: Just lnFn, bar: Just brFn, arc: Just arcFn } } }
  case Json.toObject (toChartJsConfig cfg6) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject of
    Nothing -> assertTrue' "elements SIFn config" false
    Just e -> do
      case Object.lookup "point" e >>= Json.toObject >>= Object.lookup "backgroundColor" of
        Just v -> assertTrue' "SIFn point bg null" (Json.isNull v)
        Nothing -> assertTrue' "point bg key" false
      case Object.lookup "line" e >>= Json.toObject >>= Object.lookup "borderWidth" of
        Just v -> assertTrue' "SIFn line bw null" (Json.isNull v)
        Nothing -> assertTrue' "line bw key" false
      case Object.lookup "bar" e >>= Json.toObject >>= Object.lookup "borderRadius" of
        Just v -> assertTrue' "SIFn bar br null" (Json.isNull v)
        Nothing -> assertTrue' "bar br key" false
      case Object.lookup "arc" e >>= Json.toObject >>= Object.lookup "offset" of
        Just v -> assertTrue' "SIFn arc offset null" (Json.isNull v)
        Nothing -> assertTrue' "arc offset key" false

  -- (7) Nothing fields omitted from JSON
  let ptEmpty = defaultPointElementConfig { radius = siValue 3.0 }
  let cfg7 = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { point = Just ptEmpty }) } }
  case Json.toObject (toChartJsConfig cfg7) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "point" >>= Json.toObject of
    Nothing -> assertTrue' "point empty config" false
    Just p -> do
      assertTrue' "radius present" (isJust (Object.lookup "radius" p))
      assertFalse (isJust (Object.lookup "backgroundColor" p))
      assertFalse (isJust (Object.lookup "borderColor" p))
      assertFalse (isJust (Object.lookup "pointStyle" p))

  -- (8) Compound type: BarBorderWidth per-side on element config
  let brPerSide = defaultBarElementConfig
        { borderWidth = siValue (BarBorderWidthPerSide { top: Just 1.0, right: Just 2.0, bottom: Just 3.0, left: Just 4.0 }) }
  let cfg8 = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { bar = Just brPerSide }) } }
  case Json.toObject (toChartJsConfig cfg8) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "bar" >>= Json.toObject
       >>= Object.lookup "borderWidth" >>= Json.toObject of
    Nothing -> assertTrue' "bar borderWidth per-side" false
    Just bw -> do
      assertEqual { actual: Object.lookup "top" bw >>= Json.toNumber, expected: Just 1.0 }
      assertEqual { actual: Object.lookup "right" bw >>= Json.toNumber, expected: Just 2.0 }
      assertEqual { actual: Object.lookup "bottom" bw >>= Json.toNumber, expected: Just 3.0 }
      assertEqual { actual: Object.lookup "left" bw >>= Json.toNumber, expected: Just 4.0 }

  -- (9) Compound type: ArcBorderRadius per-corner on element config
  let arcPerCorner = defaultArcElementConfig
        { borderRadius = siValue (ArcBorderRadiusPerCorner { outerStart: 1.0, outerEnd: 2.0, innerStart: 3.0, innerEnd: 4.0 }) }
  let cfg9 = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { arc = Just arcPerCorner }) } }
  case Json.toObject (toChartJsConfig cfg9) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "arc" >>= Json.toObject
       >>= Object.lookup "borderRadius" >>= Json.toObject of
    Nothing -> assertTrue' "arc borderRadius per-corner" false
    Just br -> do
      assertEqual { actual: Object.lookup "outerStart" br >>= Json.toNumber, expected: Just 1.0 }
      assertEqual { actual: Object.lookup "outerEnd" br >>= Json.toNumber, expected: Just 2.0 }
      assertEqual { actual: Object.lookup "innerStart" br >>= Json.toNumber, expected: Just 3.0 }
      assertEqual { actual: Object.lookup "innerEnd" br >>= Json.toNumber, expected: Just 4.0 }

  -- (10) SIArray round-trip (one representative per config)
  let ptArr = defaultPointElementConfig
        { radius = siArray [3.0, 4.0, 5.0]
        , backgroundColor = siArray (map css ["#a", "#b", "#c"])
        }
  let cfg10 = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { point = Just ptArr }) } }
  case Json.toObject (toChartJsConfig cfg10) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "point" >>= Json.toObject of
    Nothing -> assertTrue' "point SIArray config" false
    Just p -> do
      case Object.lookup "radius" p >>= Json.toArray of
        Nothing -> assertTrue' "should have radius array" false
        Just a -> assertEqual { actual: map Json.toNumber a, expected: [Just 3.0, Just 4.0, Just 5.0] }
      case Object.lookup "backgroundColor" p >>= Json.toArray of
        Nothing -> assertTrue' "should have bg array" false
        Just a -> assertEqual { actual: map Json.toString a, expected: [Just "#a", Just "#b", Just "#c"] }

  let lnArr = defaultLineElementConfig
        { borderDash = siArray [[1.0, 1.0], [5.0, 5.0]]
        , borderWidth = siArray [1.0, 2.0]
        }
  let cfg10b = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { line = Just lnArr }) } }
  case Json.toObject (toChartJsConfig cfg10b) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "line" >>= Json.toObject of
    Nothing -> assertTrue' "line SIArray config" false
    Just l ->
      case Object.lookup "borderWidth" l >>= Json.toArray of
        Nothing -> assertTrue' "should have borderWidth array" false
        Just a -> assertEqual { actual: map Json.toNumber a, expected: [Just 1.0, Just 2.0] }

  let arcArr = defaultArcElementConfig
        { offset = siArray [5.0, 10.0, 15.0]
        , borderColor = siArray (map css ["#x", "#y"])
        }
  let cfg10c = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { arc = Just arcArr }) } }
  case Json.toObject (toChartJsConfig cfg10c) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "arc" >>= Json.toObject of
    Nothing -> assertTrue' "arc SIArray config" false
    Just a -> do
      case Object.lookup "offset" a >>= Json.toArray of
        Nothing -> assertTrue' "should have offset array" false
        Just arr -> assertEqual { actual: map Json.toNumber arr, expected: [Just 5.0, Just 10.0, Just 15.0] }
      case Object.lookup "borderColor" a >>= Json.toArray of
        Nothing -> assertTrue' "should have borderColor array" false
        Just arr -> assertEqual { actual: map Json.toString arr, expected: [Just "#x", Just "#y"] }

  -- (11) Defaults: all 41 fields Nothing
  -- PointElementConfig (9)
  assertTrue' "pt.radius" (isNothing defaultPointElementConfig.radius)
  assertTrue' "pt.pointStyle" (isNothing defaultPointElementConfig.pointStyle)
  assertTrue' "pt.rotation" (isNothing defaultPointElementConfig.rotation)
  assertTrue' "pt.backgroundColor" (isNothing defaultPointElementConfig.backgroundColor)
  assertTrue' "pt.borderWidth" (isNothing defaultPointElementConfig.borderWidth)
  assertTrue' "pt.borderColor" (isNothing defaultPointElementConfig.borderColor)
  assertTrue' "pt.hitRadius" (isNothing defaultPointElementConfig.hitRadius)
  assertTrue' "pt.hoverRadius" (isNothing defaultPointElementConfig.hoverRadius)
  assertTrue' "pt.hoverBorderWidth" (isNothing defaultPointElementConfig.hoverBorderWidth)
  -- LineElementConfig (12)
  assertTrue' "ln.tension" (isNothing defaultLineElementConfig.tension)
  assertTrue' "ln.backgroundColor" (isNothing defaultLineElementConfig.backgroundColor)
  assertTrue' "ln.borderWidth" (isNothing defaultLineElementConfig.borderWidth)
  assertTrue' "ln.borderColor" (isNothing defaultLineElementConfig.borderColor)
  assertTrue' "ln.borderCapStyle" (isNothing defaultLineElementConfig.borderCapStyle)
  assertTrue' "ln.borderDash" (isNothing defaultLineElementConfig.borderDash)
  assertTrue' "ln.borderDashOffset" (isNothing defaultLineElementConfig.borderDashOffset)
  assertTrue' "ln.borderJoinStyle" (isNothing defaultLineElementConfig.borderJoinStyle)
  assertTrue' "ln.capBezierPoints" (isNothing defaultLineElementConfig.capBezierPoints)
  assertTrue' "ln.cubicInterpolationMode" (isNothing defaultLineElementConfig.cubicInterpolationMode)
  assertTrue' "ln.fill" (isNothing defaultLineElementConfig.fill)
  assertTrue' "ln.stepped" (isNothing defaultLineElementConfig.stepped)
  -- BarElementConfig (7)
  assertTrue' "br.backgroundColor" (isNothing defaultBarElementConfig.backgroundColor)
  assertTrue' "br.borderWidth" (isNothing defaultBarElementConfig.borderWidth)
  assertTrue' "br.borderColor" (isNothing defaultBarElementConfig.borderColor)
  assertTrue' "br.borderSkipped" (isNothing defaultBarElementConfig.borderSkipped)
  assertTrue' "br.borderRadius" (isNothing defaultBarElementConfig.borderRadius)
  assertTrue' "br.inflateAmount" (isNothing defaultBarElementConfig.inflateAmount)
  assertTrue' "br.pointStyle" (isNothing defaultBarElementConfig.pointStyle)
  -- ArcElementConfig (13)
  assertTrue' "arc.backgroundColor" (isNothing defaultArcElementConfig.backgroundColor)
  assertTrue' "arc.borderColor" (isNothing defaultArcElementConfig.borderColor)
  assertTrue' "arc.borderWidth" (isNothing defaultArcElementConfig.borderWidth)
  assertTrue' "arc.borderAlign" (isNothing defaultArcElementConfig.borderAlign)
  assertTrue' "arc.borderDash" (isNothing defaultArcElementConfig.borderDash)
  assertTrue' "arc.borderDashOffset" (isNothing defaultArcElementConfig.borderDashOffset)
  assertTrue' "arc.borderJoinStyle" (isNothing defaultArcElementConfig.borderJoinStyle)
  assertTrue' "arc.borderRadius" (isNothing defaultArcElementConfig.borderRadius)
  assertTrue' "arc.circular" (isNothing defaultArcElementConfig.circular)
  assertTrue' "arc.angle" (isNothing defaultArcElementConfig.angle)
  assertTrue' "arc.spacing" (isNothing defaultArcElementConfig.spacing)
  assertTrue' "arc.offset" (isNothing defaultArcElementConfig.offset)
  assertTrue' "arc.selfJoin" (isNothing defaultArcElementConfig.selfJoin)

-- ============================================================================
-- #40-#45: Phase 8 remaining parity gaps
-- ============================================================================

testPhase8Gaps :: Effect Unit
testPhase8Gaps = do
  -- #40: AngleLinesConfig scriptable fields
  let al1 = defaultAngleLinesConfig
        { color = Just (SVal (css "#aaa"))
        , lineWidth = Just (SVal 2.0)
        , borderDash = Just (SVal [5.0, 5.0])
        , borderDashOffset = Just (SVal 1.0)
        }
  let s1 = defaultScaleConfig { angleLines = Just al1 }
  let cfg1 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "r" s1] } }
  case Json.toObject (toChartJsConfig cfg1) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "r" >>= Json.toObject
       >>= Object.lookup "angleLines" >>= Json.toObject of
    Nothing -> assertTrue' "angleLines SVal config" false
    Just a -> do
      assertEqual { actual: Object.lookup "color" a >>= Json.toString, expected: Just "#aaa" }
      assertEqual { actual: Object.lookup "lineWidth" a >>= Json.toNumber, expected: Just 2.0 }
      case Object.lookup "borderDash" a >>= Json.toArray of
        Nothing -> assertTrue' "should have angleLines borderDash" false
        Just arr -> assertEqual { actual: map Json.toNumber arr, expected: [Just 5.0, Just 5.0] }
      assertEqual { actual: Object.lookup "borderDashOffset" a >>= Json.toNumber, expected: Just 1.0 }

  -- #40: SFn → null
  let al2 = defaultAngleLinesConfig { color = Just (SFn (\_ -> css "x")) }
  let s2 = defaultScaleConfig { angleLines = Just al2 }
  let cfg2 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "r" s2] } }
  case Json.toObject (toChartJsConfig cfg2) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "r" >>= Json.toObject
       >>= Object.lookup "angleLines" >>= Json.toObject of
    Nothing -> assertTrue' "angleLines SFn config" false
    Just a ->
      case Object.lookup "color" a of
        Just v -> assertTrue' "SFn angleLines color null" (Json.isNull v)
        Nothing -> assertTrue' "angleLines color key" false

  -- #41: PointLabelsConfig scriptable fields + #45 display auto
  let pl1 = defaultPointLabelsConfig
        { display = Just (PLDBool true)
        , color = Just (SVal (css "#111"))
        , backdropColor = Just (SVal (css "#222"))
        , borderRadius = Just (SVal 4.0)
        , font = Just (SVal (defaultFont { size = Just 14.0 }))
        }
  let s3 = defaultScaleConfig { pointLabels = Just pl1 }
  let cfg3 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "r" s3] } }
  case Json.toObject (toChartJsConfig cfg3) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "r" >>= Json.toObject
       >>= Object.lookup "pointLabels" >>= Json.toObject of
    Nothing -> assertTrue' "pointLabels SVal config" false
    Just p -> do
      assertEqual { actual: Object.lookup "display" p >>= Json.toBoolean, expected: Just true }
      assertEqual { actual: Object.lookup "color" p >>= Json.toString, expected: Just "#111" }
      assertEqual { actual: Object.lookup "backdropColor" p >>= Json.toString, expected: Just "#222" }
      assertEqual { actual: Object.lookup "borderRadius" p >>= Json.toNumber, expected: Just 4.0 }
      assertTrue' "font present" (isJust (Object.lookup "font" p))

  -- #45: PLDAuto
  let pl2 = defaultPointLabelsConfig { display = Just PLDAuto }
  let s4 = defaultScaleConfig { pointLabels = Just pl2 }
  let cfg4 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "r" s4] } }
  case Json.toObject (toChartJsConfig cfg4) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "r" >>= Json.toObject
       >>= Object.lookup "pointLabels" >>= Json.toObject of
    Nothing -> assertTrue' "pointLabels auto config" false
    Just p -> assertEqual { actual: Object.lookup "display" p >>= Json.toString, expected: Just "auto" }

  -- #42: Color corrections on TitleConfig, LegendLabelsConfig, LegendTitleConfig
  let cfg5 = defaultConfig
        { options = defaultOptions
            { plugins = Just (defaultPluginsConfig
                { title = Just (defaultTitleConfig { color = Just (css "#t1") })
                , legend = Just (defaultLegendConfig
                    { labels = Just (defaultLegendLabelsConfig { color = Just (css "#l1") })
                    , title = Just (defaultLegendTitleConfig { color = Just (css "#lt1") })
                    })
                })
            }
        }
  case Json.toObject (toChartJsConfig cfg5) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "plugins" >>= Json.toObject of
    Nothing -> assertTrue' "plugins present" false
    Just plugins -> do
      case Object.lookup "title" plugins >>= Json.toObject of
        Nothing -> assertTrue' "title present" false
        Just t -> assertEqual { actual: Object.lookup "color" t >>= Json.toString, expected: Just "#t1" }
      case Object.lookup "legend" plugins >>= Json.toObject of
        Nothing -> assertTrue' "legend present" false
        Just l -> do
          case Object.lookup "labels" l >>= Json.toObject of
            Nothing -> assertTrue' "legend.labels present" false
            Just ll -> assertEqual { actual: Object.lookup "color" ll >>= Json.toString, expected: Just "#l1" }
          case Object.lookup "title" l >>= Json.toObject of
            Nothing -> assertTrue' "legend.title present" false
            Just lt -> assertEqual { actual: Object.lookup "color" lt >>= Json.toString, expected: Just "#lt1" }

  -- #42: ScaleTitleConfig color
  let st1 = defaultScaleTitleConfig { color = Just (css "#st1") }
  let s5 = defaultScaleConfig { title = Just st1 }
  let cfg6 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s5] } }
  case Json.toObject (toChartJsConfig cfg6) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "x" >>= Json.toObject
       >>= Object.lookup "title" >>= Json.toObject of
    Nothing -> assertTrue' "scaleTitle present" false
    Just st -> assertEqual { actual: Object.lookup "color" st >>= Json.toString, expected: Just "#st1" }

  -- ScaleBorderConfig.color and ScaleConfig.backgroundColor (String → Color)
  let s5b = defaultScaleConfig
        { border = Just (defaultScaleBorderConfig { color = Just (css "#bc1") })
        , backgroundColor = Just (css "#sbg")
        }
  let cfg6b = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s5b] } }
  case Json.toObject (toChartJsConfig cfg6b) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "x" >>= Json.toObject of
    Nothing -> assertTrue' "scale color config" false
    Just sc -> do
      case Object.lookup "border" sc >>= Json.toObject of
        Nothing -> assertTrue' "border present" false
        Just b -> assertEqual { actual: Object.lookup "color" b >>= Json.toString, expected: Just "#bc1" }
      assertEqual { actual: Object.lookup "backgroundColor" sc >>= Json.toString, expected: Just "#sbg" }

  -- #44: Scriptable font on ticks (SFn → null)
  let ticks1 = defaultTicksConfig { font = Just (SFn (\_ -> defaultFont { size = Just 16.0 })) }
  let s6 = defaultScaleConfig { ticks = Just ticks1 }
  let cfg7 = defaultConfig { options = defaultOptions { scales = Just $ Object.fromFoldable [Tuple "x" s6] } }
  case Json.toObject (toChartJsConfig cfg7) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "scales" >>= Json.toObject >>= Object.lookup "x" >>= Json.toObject
       >>= Object.lookup "ticks" >>= Json.toObject of
    Nothing -> assertTrue' "ticks font config" false
    Just t ->
      case Object.lookup "font" t of
        Just v -> assertTrue' "SFn ticks font null" (Json.isNull v)
        Nothing -> assertTrue' "ticks font key" false

  -- #44: Scriptable font on title (SVal round-trip)
  let cfg8 = defaultConfig
        { options = defaultOptions
            { plugins = Just (defaultPluginsConfig
                { title = Just (defaultTitleConfig
                    { font = Just (SVal (defaultFont { size = Just 20.0 })) })
                })
            }
        }
  case Json.toObject (toChartJsConfig cfg8) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "plugins" >>= Json.toObject
       >>= Object.lookup "title" >>= Json.toObject
       >>= Object.lookup "font" >>= Json.toObject of
    Nothing -> assertTrue' "title font SVal" false
    Just f -> assertEqual { actual: Object.lookup "size" f >>= Json.toNumber, expected: Just 20.0 }

  -- #43: New element hover fields (spot-check)
  let ptHover = defaultPointElementConfig
        { hoverBackgroundColor = siValue (css "#h1")
        , hoverBorderColor = siValue (css "#h2")
        , drawActiveElementsOnTop = siValue false
        }
  let cfg9 = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { point = Just ptHover }) } }
  case Json.toObject (toChartJsConfig cfg9) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "point" >>= Json.toObject of
    Nothing -> assertTrue' "point hover config" false
    Just p -> do
      assertEqual { actual: Object.lookup "hoverBackgroundColor" p >>= Json.toString, expected: Just "#h1" }
      assertEqual { actual: Object.lookup "hoverBorderColor" p >>= Json.toString, expected: Just "#h2" }
      assertEqual { actual: Object.lookup "drawActiveElementsOnTop" p >>= Json.toBoolean, expected: Just false }

  let barHover = defaultBarElementConfig
        { base = siValue 10.0
        , hoverBackgroundColor = siValue (css "#bh")
        , hoverBorderRadius = siValue (BarBorderRadiusUniform 2.0)
        }
  let cfg10 = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { bar = Just barHover }) } }
  case Json.toObject (toChartJsConfig cfg10) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "bar" >>= Json.toObject of
    Nothing -> assertTrue' "bar hover config" false
    Just b -> do
      assertEqual { actual: Object.lookup "base" b >>= Json.toNumber, expected: Just 10.0 }
      assertEqual { actual: Object.lookup "hoverBackgroundColor" b >>= Json.toString, expected: Just "#bh" }
      assertEqual { actual: Object.lookup "hoverBorderRadius" b >>= Json.toNumber, expected: Just 2.0 }

  let arcHover = defaultArcElementConfig
        { hoverOffset = siValue 5.0
        , hoverBorderDash = siValue [3.0, 3.0]
        , spacingMode = siValue "angular"
        }
  let cfg11 = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { arc = Just arcHover }) } }
  case Json.toObject (toChartJsConfig cfg11) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "arc" >>= Json.toObject of
    Nothing -> assertTrue' "arc hover config" false
    Just a -> do
      assertEqual { actual: Object.lookup "hoverOffset" a >>= Json.toNumber, expected: Just 5.0 }
      case Object.lookup "hoverBorderDash" a >>= Json.toArray of
        Nothing -> assertTrue' "should have hoverBorderDash" false
        Just arr -> assertEqual { actual: map Json.toNumber arr, expected: [Just 3.0, Just 3.0] }
      assertEqual { actual: Object.lookup "spacingMode" a >>= Json.toString, expected: Just "angular" }

  -- #43: Line element hover fields spot-check
  let lnHover = defaultLineElementConfig
        { hoverBackgroundColor = siValue (css "#lh1")
        , hoverBorderWidth = siValue 3.0
        , hoverBorderCapStyle = siValue CapSquare
        , hoverBorderJoinStyle = siValue JoinMiter
        , spanGaps = siValue SpanGapsEnabled
        }
  let cfg12 = defaultConfig { options = defaultOptions { elements = Just (defaultElementsConfig { line = Just lnHover }) } }
  case Json.toObject (toChartJsConfig cfg12) >>= Object.lookup "options" >>= Json.toObject
       >>= Object.lookup "elements" >>= Json.toObject
       >>= Object.lookup "line" >>= Json.toObject of
    Nothing -> assertTrue' "line hover config" false
    Just l -> do
      assertEqual { actual: Object.lookup "hoverBackgroundColor" l >>= Json.toString, expected: Just "#lh1" }
      assertEqual { actual: Object.lookup "hoverBorderWidth" l >>= Json.toNumber, expected: Just 3.0 }
      assertEqual { actual: Object.lookup "hoverBorderCapStyle" l >>= Json.toString, expected: Just "square" }
      assertEqual { actual: Object.lookup "hoverBorderJoinStyle" l >>= Json.toString, expected: Just "miter" }
      assertEqual { actual: Object.lookup "spanGaps" l >>= Json.toBoolean, expected: Just true }

  -- Defaults: #40 AngleLinesConfig
  assertTrue' "al.color" (isNothing defaultAngleLinesConfig.color)
  assertTrue' "al.lineWidth" (isNothing defaultAngleLinesConfig.lineWidth)
  assertTrue' "al.borderDash" (isNothing defaultAngleLinesConfig.borderDash)
  assertTrue' "al.borderDashOffset" (isNothing defaultAngleLinesConfig.borderDashOffset)
  -- Defaults: #41/#45 PointLabelsConfig
  assertTrue' "pl.display" (isNothing defaultPointLabelsConfig.display)
  assertTrue' "pl.color" (isNothing defaultPointLabelsConfig.color)
  assertTrue' "pl.font" (isNothing defaultPointLabelsConfig.font)
  -- Defaults: #42 color fields
  assertTrue' "st.color" (isNothing defaultScaleTitleConfig.color)
  assertTrue' "t.color" (isNothing defaultTitleConfig.color)
  assertTrue' "ll.color" (isNothing defaultLegendLabelsConfig.color)
  assertTrue' "lt.color" (isNothing defaultLegendTitleConfig.color)
  -- Defaults: #44 font fields
  assertTrue' "st.font" (isNothing defaultScaleTitleConfig.font)
  assertTrue' "t.font" (isNothing defaultTitleConfig.font)
  assertTrue' "ll.font" (isNothing defaultLegendLabelsConfig.font)
  assertTrue' "lt.font" (isNothing defaultLegendTitleConfig.font)
  assertTrue' "ticks.font" (isNothing defaultTicksConfig.font)
  -- Defaults: #43 new element hover fields (representative)
  assertTrue' "pt.hoverBgColor" (isNothing defaultPointElementConfig.hoverBackgroundColor)
  assertTrue' "pt.drawActive" (isNothing defaultPointElementConfig.drawActiveElementsOnTop)
  assertTrue' "ln.hoverBgColor" (isNothing defaultLineElementConfig.hoverBackgroundColor)
  assertTrue' "ln.spanGaps" (isNothing defaultLineElementConfig.spanGaps)
  assertTrue' "ln.segment" (isNothing defaultLineElementConfig.segment)
  assertTrue' "br.base" (isNothing defaultBarElementConfig.base)
  assertTrue' "br.hoverBorderRadius" (isNothing defaultBarElementConfig.hoverBorderRadius)
  assertTrue' "arc.hoverOffset" (isNothing defaultArcElementConfig.hoverOffset)
  assertTrue' "arc.spacingMode" (isNothing defaultArcElementConfig.spacingMode)

-- ============================================================================
-- Test Helpers
-- ============================================================================

getFirstDatasetData :: Json -> Maybe (Array Json)
getFirstDatasetData json = do
  obj <- Json.toObject json
  dataObj <- Object.lookup "data" obj >>= Json.toObject
  datasets <- Object.lookup "datasets" dataObj >>= Json.toArray
  case datasets of
    [ds] -> Json.toObject ds >>= Object.lookup "data" >>= Json.toArray
    _ -> Nothing

getFirstDatasetField :: String -> Json -> Maybe Json
getFirstDatasetField field json = do
  obj <- Json.toObject json
  dataObj <- Object.lookup "data" obj >>= Json.toObject
  datasets <- Object.lookup "datasets" dataObj >>= Json.toArray
  case datasets of
    [ds] -> Json.toObject ds >>= Object.lookup field
    _ -> Nothing

getFirstDataset :: Json -> Maybe (Object.Object Json)
getFirstDataset json = do
  obj <- Json.toObject json
  dataObj <- Object.lookup "data" obj >>= Json.toObject
  datasets <- Object.lookup "datasets" dataObj >>= Json.toArray
  case datasets of
    [ds] -> Json.toObject ds
    _ -> Nothing

unsafeIndex :: Array Json -> Int -> Json
unsafeIndex arr i = case Array.index arr i of
  Just v -> v
  Nothing -> Json.jsonNull
