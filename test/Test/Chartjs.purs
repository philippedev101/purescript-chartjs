module Test.Chartjs where

import Prelude (Unit, bind, discard, map, negate, pure, show, unit, ($), (==), (>>=))

import Chartjs.Callbacks (defaultCallbacks, defaultTooltipCallbacks, defaultScaleLifecycleCallbacks, hasCallbacks, hasOverlays, simpleInput, callbacksToForeign)
import Chartjs.Colors (extractDatasetColorOverlays)
import Chartjs.Config (toChartJsConfig)
import Chartjs.FFI (ChartInstance, clearChart, getDatasetMeta, getElementsAtEventForMode, interactionOptionsToForeign, renderChart, resetChart, resizeChart)
import Chartjs.Types (AnimationPropertySetting(..), AnimationSetting(..), AnimationType(..), AnimationValue(..), ArcBorderRadius(..), Axis(..), BarBorderRadius(..), BarBorderWidth(..), BarThickness(..), BorderSkipped(..), ChartType(..), Clip(..), Cutout(..), DataPoint(..), Easing(..), Fill(..), InteractionItem, InteractionMode(..), InteractionOptions, IsoWeekday(..), Label(..), Position(..), SpanGaps(..), Stacked(..), Stepped(..), TitleText(..), chartTypeToString, css, defaultAnimationConfig, defaultAnimationPropertyConfig, defaultConfig, defaultDataset, defaultDatasetDefaults, defaultDatasetsDefaults, defaultFont, defaultGridConfig, defaultInteractionConfig, defaultInteractionOptions, defaultLegendConfig, defaultOptions, defaultParsingConfig, defaultPluginsConfig, defaultPointLabelsConfig, defaultScaleConfig, defaultScaleTitleConfig, defaultTicksConfig, defaultTimeConfig, defaultTitleConfig, defaultTransitionConfig, fromBubble, fromFloatingBar, fromNumbers, fromXY, fromXYString, perItem, single)
import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Array as Array
import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign (Foreign, unsafeToForeign)
import Web.Event.Event (Event)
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
  assertEqual { actual: defaultOptions.plugins, expected: Nothing }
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
        , backgroundColor = single (css "#ff0000")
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
  let ds1 = defaultDataset { backgroundColor = single (css "#ff0000") }
  let json1 = toChartJsConfig (defaultConfig { datasets = [ds1] })
  case getFirstDatasetField "backgroundColor" json1 of
    Nothing -> assertTrue' "should have backgroundColor" false
    Just bg -> assertTrue' "single color should be string" (isJust (Json.toString bg))

  -- PerItem colors → JSON array
  let ds2 = defaultDataset { backgroundColor = perItem [css "#ff0000", css "#00ff00"] }
  let json2 = toChartJsConfig (defaultConfig { datasets = [ds2] })
  case getFirstDatasetField "backgroundColor" json2 of
    Nothing -> assertTrue' "should have backgroundColor" false
    Just bg -> assertTrue' "perItem colors should be array" (isJust (Json.toArray bg))

testFillStepped :: Effect Unit
testFillStepped = do
  -- Fill disabled → false
  let ds1 = defaultDataset { fill = Just FillDisabled }
  case getFirstDatasetField "fill" (toChartJsConfig (defaultConfig { datasets = [ds1] })) of
    Nothing -> assertTrue' "should have fill" false
    Just f -> assertTrue' "FillDisabled should be false" (Json.toBoolean f == Just false)

  -- Fill origin → "origin"
  let ds2 = defaultDataset { fill = Just FillOrigin }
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
        , backgroundColor = perItem [css "#4CAF50", css "#2196F3", css "#FF9800"]
        , borderWidth = single (BarBorderWidthUniform 2.0)
        , barPercentage = Just 0.9
        , borderRadius = single (BarBorderRadiusUniform 4.0)
        , borderSkipped = single BSBottom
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
  let ds1 = defaultDataset { backgroundColor = single (css "#ff0000") }
  case getFirstDatasetField "backgroundColor" (toChartJsConfig (defaultConfig { datasets = [ds1] })) of
    Nothing -> assertTrue' "should have backgroundColor" false
    Just bg -> assertEqual { actual: Json.toString bg, expected: Just "#ff0000" }

  -- CSSColor via borderColor
  let ds2 = defaultDataset { borderColor = single (css "rgba(0,0,0,0.5)") }
  case getFirstDatasetField "borderColor" (toChartJsConfig (defaultConfig { datasets = [ds2] })) of
    Nothing -> assertTrue' "should have borderColor" false
    Just bc -> assertEqual { actual: Json.toString bc, expected: Just "rgba(0,0,0,0.5)" }

testColorIndexable :: Effect Unit
testColorIndexable = do
  -- Single CSS color → scalar JSON string
  let ds1 = defaultDataset { backgroundColor = single (css "#abc") }
  case getFirstDatasetField "backgroundColor" (toChartJsConfig (defaultConfig { datasets = [ds1] })) of
    Nothing -> assertTrue' "should have backgroundColor" false
    Just bg -> do
      assertTrue' "single CSSColor should be string" (isJust (Json.toString bg))
      assertEqual { actual: Json.toString bg, expected: Just "#abc" }

  -- PerItem CSS colors → JSON array of strings
  let ds2 = defaultDataset { backgroundColor = perItem [css "red", css "green", css "blue"] }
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
        { backgroundColor = single (css "#bg")
        , borderColor = single (css "#border")
        , hoverBackgroundColor = single (css "#hoverBg")
        , pointBackgroundColor = perItem [css "#p1", css "#p2"]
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
  assertEqual { actual: single (css "red"), expected: single (css "red") }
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
        { datasets = [ defaultDataset { backgroundColor = single (css "#fff") } ] }
  assertFalse (hasOverlays defaultCallbacks cfgCss)

  -- Has callbacks → has overlays
  let fakeCallback = unsafeCoerce (\_ _ _ -> pure unit :: Effect Unit)
  let cbWithClick = defaultCallbacks { onClick = Just fakeCallback }
  assertTrue' "callbacks should trigger hasOverlays" (hasOverlays cbWithClick defaultConfig)

testColorOverlayExtraction :: Effect Unit
testColorOverlayExtraction = do
  -- All CSS colors → Nothing (no overlay needed)
  let ds1 = defaultDataset
        { backgroundColor = single (css "#fff")
        , borderColor = perItem [css "red", css "blue"]
        }
  assertTrue' "all CSS should yield no overlay" (isNothing (extractDatasetColorOverlays [ds1]))

  -- Empty dataset → Nothing
  assertTrue' "empty datasets should yield no overlay" (isNothing (extractDatasetColorOverlays []))

  -- No color fields → Nothing
  assertTrue' "no color fields should yield no overlay" (isNothing (extractDatasetColorOverlays [defaultDataset]))

  -- Multiple all-CSS datasets → Nothing
  let ds2 = defaultDataset { backgroundColor = single (css "green") }
  let ds3 = defaultDataset { borderColor = perItem [css "a", css "b"] }
  assertTrue' "multiple all-CSS datasets should yield no overlay" (isNothing (extractDatasetColorOverlays [ds2, ds3]))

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
            { color = Just "#333"
            , font = Just (defaultFont { size = Just 14.0, family = Just "Arial" })
            , backgroundColor = Just "rgba(0,0,0,0.1)"
            , borderColor = Just "rgba(0,0,0,0.2)"
            , hoverBackgroundColor = Just "blue"
            , hoverBorderColor = Just "red"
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

  -- Tier 3: TransitionsConfig (per-mode overrides)
  let activeTransition = defaultTransitionConfig
        { animation = Just (defaultAnimationConfig { duration = Just 400.0 }) }
  let resizeTransition = defaultTransitionConfig
        { animation = Just (defaultAnimationConfig { duration = Just 0.0 }) }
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
  let ds6a = defaultDataset { borderWidth = single (BarBorderWidthUniform 3.0) }
  case getFirstDatasetField "borderWidth" (toChartJsConfig (defaultConfig { datasets = [ds6a] })) of
    Nothing -> assertTrue' "should have borderWidth uniform" false
    Just v -> assertEqual { actual: Json.toNumber v, expected: Just 3.0 }

  let ds6b = defaultDataset { borderWidth = single (BarBorderWidthPerSide { top: Just 1.0, right: Nothing, bottom: Just 2.0, left: Nothing }) }
  case getFirstDatasetField "borderWidth" (toChartJsConfig (defaultConfig { datasets = [ds6b] })) >>= Json.toObject of
    Nothing -> assertTrue' "should have borderWidth per-side" false
    Just obj -> do
      assertEqual { actual: Object.lookup "top" obj >>= Json.toNumber, expected: Just 1.0 }
      assertEqual { actual: Object.lookup "bottom" obj >>= Json.toNumber, expected: Just 2.0 }
      assertTrue' "right omitted" (isNothing (Object.lookup "right" obj))

  -- BarBorderRadius: uniform and per-corner
  let ds7a = defaultDataset { borderRadius = single (BarBorderRadiusUniform 8.0) }
  case getFirstDatasetField "borderRadius" (toChartJsConfig (defaultConfig { datasets = [ds7a] })) of
    Nothing -> assertTrue' "should have borderRadius uniform" false
    Just v -> assertEqual { actual: Json.toNumber v, expected: Just 8.0 }

  let ds7b = defaultDataset { borderRadius = single (BarBorderRadiusPerCorner { topLeft: 4.0, topRight: 4.0, bottomLeft: 0.0, bottomRight: 0.0 }) }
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
  let grid1 = defaultGridConfig
        { tickColor = Just "red"
        , tickWidth = Just 2.0
        , tickBorderDash = Just [5.0, 5.0]
        , tickBorderDashOffset = Just 1.0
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
        { backdropColor = Just "rgba(255,255,255,0.75)"
        , backdropPadding = Just 4.0
        , borderRadius = Just 3.0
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

  -- Defaults: new fields are Nothing
  assertEqual { actual: defaultGridConfig.tickColor, expected: Nothing }
  assertEqual { actual: defaultGridConfig.tickWidth, expected: Nothing }
  assertEqual { actual: defaultGridConfig.tickBorderDash, expected: Nothing }
  assertEqual { actual: defaultGridConfig.tickBorderDashOffset, expected: Nothing }
  assertEqual { actual: defaultTicksConfig.source, expected: Nothing }
  assertEqual { actual: defaultTicksConfig.major, expected: Nothing }
  assertTrue' "defaultTicksConfig.format is Nothing" (isNothing defaultTicksConfig.format)
  assertEqual { actual: defaultTimeConfig.displayFormats, expected: Nothing }
  assertEqual { actual: defaultTimeConfig.offsetAfterAutoskip, expected: Nothing }
  assertEqual { actual: defaultPointLabelsConfig.backdropColor, expected: Nothing }
  assertEqual { actual: defaultPointLabelsConfig.backdropPadding, expected: Nothing }
  assertEqual { actual: defaultPointLabelsConfig.borderRadius, expected: Nothing }
  assertEqual { actual: defaultScaleConfig.clip, expected: Nothing }
  assertEqual { actual: defaultScaleConfig.stack, expected: Nothing }
  assertEqual { actual: defaultScaleConfig.stackWeight, expected: Nothing }
  assertEqual { actual: defaultScaleConfig.axis, expected: Nothing }
  assertTrue' "defaultScaleConfig.adapters is Nothing" (isNothing defaultScaleConfig.adapters)

testScaleLifecycleCallbacks :: Effect Unit
testScaleLifecycleCallbacks = do
  -- defaultScaleLifecycleCallbacks has all fields as Nothing
  let slc = defaultScaleLifecycleCallbacks
  assertTrue' "afterBuildTicks" (isNothing slc.afterBuildTicks)
  assertTrue' "beforeFit" (isNothing slc.beforeFit)
  assertTrue' "afterFit" (isNothing slc.afterFit)
  assertTrue' "afterDataLimits" (isNothing slc.afterDataLimits)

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
        { borderWidth = single (BarBorderWidthUniform 2.0)
        , tension = Just 0.4
        , showLine = Just true
        }
  let barDefaults = defaultDatasetDefaults
        { backgroundColor = single (css "#ff0000")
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
  let ddBubble    = defaultDatasetDefaults { radius = single 3.0 }
  let ddDoughnut  = defaultDatasetDefaults { circumference = Just 180.0 }
  let ddPie       = defaultDatasetDefaults { rotation = single 90.0 }
  let ddPolarArea = defaultDatasetDefaults { circular = single true }
  let ddRadar     = defaultDatasetDefaults { spanGaps = Just SpanGapsEnabled }
  let ddScatter   = defaultDatasetDefaults { pointRadius = single 4.0 }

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
        , backgroundColor = single (css "#112233")
        , borderColor = single (css "#445566")
        , borderWidth = single (BarBorderWidthUniform 1.5)
        , hidden = Just false
        , order = Just 3
        , stack = Just "stack-a"
        , clip = Just ClipDisabled
        , indexAxis = Just YAxis
        , fill = Just FillOrigin
        , tension = Just 0.25
        , stepped = Just SteppedMiddle
        , spanGaps = Just (SpanGapsMax 7.5)
        , showLine = Just true
        , borderDash = Just [2.0, 4.0]
        , borderDashOffset = Just 0.5
        , pointRadius = single 6.0
        , pointBackgroundColor = single (css "#778899")
        , barPercentage = Just 0.7
        , categoryPercentage = Just 0.9
        , barThickness = Just BarThicknessFlex
        , maxBarThickness = Just 40.0
        , grouped = Just true
        , circumference = Just 270.0
        , rotation = single 45.0
        , offset = single 12.0
        , spacing = Just 8.0
        , weight = Just 2.0
        , radius = single 5.0
        , hitRadius = single 10.0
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
      assertEqual { actual: Object.lookup "radius" l >>= Json.toNumber, expected: Just 5.0 }
      assertEqual { actual: Object.lookup "hitRadius" l >>= Json.toNumber, expected: Just 10.0 }
      assertEqual { actual: Object.lookup "xAxisID" l >>= Json.toString, expected: Just "xAxis0" }
      assertEqual { actual: Object.lookup "yAxisID" l >>= Json.toString, expected: Just "yAxis0" }

testChartOptionsStructuralCoexistence :: Effect Unit
testChartOptionsStructuralCoexistence = do
  -- options.datasets.line defaults coexist with the actual data.datasets array —
  -- they live in different parts of the emitted config and must not conflict.
  let ds = defaultDataset
        { label = "Series A"
        , "data" = fromNumbers [1.0, 2.0, 3.0]
        , backgroundColor = single (css "#ff0000")
        }
  let cfg = defaultConfig
        { chartType = Line
        , labels = [SingleLine "a", SingleLine "b", SingleLine "c"]
        , datasets = [ds]
        , options = defaultOptions
            { datasets = Just (defaultDatasetsDefaults
                { line = Just (defaultDatasetDefaults
                    { tension = Just 0.5
                    , borderColor = single (css "#0000ff")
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
