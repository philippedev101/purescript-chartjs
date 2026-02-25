module Test.Chartjs where

import Prelude

import Chartjs.Callbacks (defaultCallbacks, hasCallbacks, hasOverlays, simpleInput)
import Chartjs.Colors (extractDatasetColorOverlays)
import Chartjs.Config (toChartJsConfig)
import Chartjs.Types
import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.Tuple (Tuple(..))
import Effect (Effect)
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
  assertEqual { actual: defaultOptions.scales, expected: Nothing }
  assertEqual { actual: defaultOptions.animation, expected: Nothing }

testToChartJsConfigBasic :: Effect Unit
testToChartJsConfigBasic = do
  let cfg = defaultConfig
        { chartType = Line
        , labels = ["Jan", "Feb"]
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
                    , text = Just "My Chart"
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
                    { stacked = Just true
                    , title = Just defaultScaleTitleConfig
                        { display = Just true
                        , text = Just "Month"
                        }
                    }
                , Tuple "y" $ defaultScaleConfig
                    { beginAtZero = Just true
                    , title = Just defaultScaleTitleConfig
                        { display = Just true
                        , text = Just "Amount"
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
        , borderWidth = single 2.0
        , barPercentage = Just 0.9
        , borderRadius = single 4.0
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
        , parsing = Just { xAxisKey: Nothing, yAxisKey: Nothing }
        }
  case getFirstDatasetField "parsing" (toChartJsConfig (defaultConfig { datasets = [ds1] })) of
    Nothing -> assertTrue' "should have parsing field" false
    Just p -> assertTrue' "empty parsing should be false" (Json.toBoolean p == Just false)

  -- Parsing with keys
  let ds2 = defaultDataset
        { "data" = fromNumbers [1.0]
        , parsing = Just { xAxisKey: Just "date", yAxisKey: Just "value" }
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
        , parsing = Just { xAxisKey: Just "ts", yAxisKey: Nothing }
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
  assertTrue' "tooltipCallbacks should be Nothing" (isNothing defaultCallbacks.tooltipCallbacks)
  assertTrue' "legendOnClick should be Nothing" (isNothing defaultCallbacks.legendOnClick)
  assertTrue' "legendOnHover should be Nothing" (isNothing defaultCallbacks.legendOnHover)
  assertTrue' "legendOnLeave should be Nothing" (isNothing defaultCallbacks.legendOnLeave)
  assertTrue' "tickCallbacks should be Nothing" (isNothing defaultCallbacks.tickCallbacks)

  -- Setting one field makes hasCallbacks true
  let fakeCallback = unsafeCoerce (\_ _ _ -> pure unit :: Effect Unit)
  assertTrue' "hasCallbacks with onClick" (hasCallbacks (defaultCallbacks { onClick = Just fakeCallback }))

testSimpleInput :: Effect Unit
testSimpleInput = do
  let input = simpleInput defaultConfig
  assertEqual { actual: input.config.chartType, expected: Bar }
  assertEqual { actual: input.config.labels, expected: [] }
  assertFalse (hasCallbacks input.callbacks)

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

testDefaultParsingConfig :: Effect Unit
testDefaultParsingConfig = do
  assertEqual { actual: defaultParsingConfig.xAxisKey, expected: Nothing }
  assertEqual { actual: defaultParsingConfig.yAxisKey, expected: Nothing }
  -- defaultDataset.parsing is Nothing
  assertEqual { actual: defaultDataset.parsing, expected: Nothing }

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
unsafeIndex arr i = case arr of
  [a] -> if i == 0 then a else Json.jsonNull
  [a, b] -> case i of
    0 -> a
    1 -> b
    _ -> Json.jsonNull
  [a, b, c] -> case i of
    0 -> a
    1 -> b
    2 -> c
    _ -> Json.jsonNull
  _ -> Json.jsonNull
