module Test.Chartjs where

import Prelude

import Chartjs.Config (toChartJsConfig)
import Chartjs.Types
import Data.Argonaut.Core (Json)
import Data.Argonaut.Core as Json
import Data.Maybe (Maybe(..), isJust)
import Data.Tuple (Tuple(..))
import Effect (Effect)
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
        , backgroundColor = single "#ff0000"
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
  let ds1 = defaultDataset { backgroundColor = single "#ff0000" }
  let json1 = toChartJsConfig (defaultConfig { datasets = [ds1] })
  case getFirstDatasetField "backgroundColor" json1 of
    Nothing -> assertTrue' "should have backgroundColor" false
    Just bg -> assertTrue' "single color should be string" (isJust (Json.toString bg))

  -- PerItem colors → JSON array
  let ds2 = defaultDataset { backgroundColor = perItem ["#ff0000", "#00ff00"] }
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
        , backgroundColor = perItem ["#4CAF50", "#2196F3", "#FF9800"]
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
