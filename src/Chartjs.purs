module Chartjs
  ( component
  , module Chartjs.Types
  , module Chartjs.Config
  , module Chartjs.FFI
  ) where

import Prelude

import Chartjs.Config (toChartJsConfig)
import Chartjs.FFI (ChartInstance, createChart, updateChart, destroyChart)
import Chartjs.Types (ChartConfig, ChartOptions, ChartType(..), Dataset, chartTypeToString, defaultConfig, defaultDataset, defaultOptions)
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP

type State =
  { config :: ChartConfig
  , chart :: Maybe ChartInstance
  }

data Action
  = Initialize
  | Receive ChartConfig
  | Finalize

canvasRef :: H.RefLabel
canvasRef = H.RefLabel "chartjs-canvas"

component :: forall query output m. MonadAff m => H.Component query ChartConfig output m
component =
  H.mkComponent
    { initialState: \cfg -> { config: cfg, chart: Nothing }
    , render
    , eval: H.mkEval H.defaultEval
        { handleAction = handleAction
        , receive = Just <<< Receive
        , initialize = Just Initialize
        , finalize = Just Finalize
        }
    }

render :: forall m. State -> H.ComponentHTML Action () m
render _ =
  HH.canvas [ HP.ref canvasRef ]

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action () output m Unit
handleAction = case _ of
  Initialize -> do
    cfg <- H.gets _.config
    mEl <- H.getHTMLElementRef canvasRef
    case mEl of
      Nothing -> pure unit
      Just el -> do
        let json = toChartJsConfig cfg
        inst <- liftEffect $ createChart el json
        H.modify_ _ { chart = Just inst }

  Receive newConfig -> do
    H.modify_ _ { config = newConfig }
    mInst <- H.gets _.chart
    case mInst of
      Nothing -> pure unit
      Just inst -> do
        let json = toChartJsConfig newConfig
        liftEffect $ updateChart inst json

  Finalize -> do
    mInst <- H.gets _.chart
    case mInst of
      Nothing -> pure unit
      Just inst -> liftEffect $ destroyChart inst
