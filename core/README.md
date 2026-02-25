# chartjs

Framework-agnostic PureScript bindings for [Chart.js](https://www.chartjs.org/). Provides type-safe config generation, FFI bindings, callback support, and color utilities (gradients, patterns).

This is the core package of [purescript-chartjs](../README.md). For the Halogen wrapper, see [`chartjs-halogen`](../halogen/).

## Installation

Add to your `spago.yaml` `extraPackages`:

```yaml
extraPackages:
  chartjs:
    git: https://your-gitea-instance/you/purescript-chartjs.git
    ref: main
    subdir: core
```

Then add the dependency:

```yaml
dependencies:
  - chartjs
```

Install the JS dependency:

```
bun add chart.js
```

## Usage

```purescript
import Chartjs.Config (toChartJsConfig)
import Chartjs.FFI (createChart, updateChart, destroyChart)
import Chartjs.Types (defaultConfig, defaultDataset, fromNumbers, ChartType(..))

-- Build a JSON config:
let json = toChartJsConfig $ defaultConfig
      { chartType = Bar
      , labels = ["Jan", "Feb", "Mar"]
      , datasets = [ defaultDataset
          { label = "Revenue"
          , "data" = fromNumbers [100.0, 200.0, 150.0]
          }
        ]
      }

-- Create a chart on a canvas element:
inst <- createChart canvasElement json

-- Update with new config:
updateChart inst (toChartJsConfig newConfig)

-- Clean up:
destroyChart inst
```

For charts with callbacks or gradient/pattern colors, use `createChartWithCallbacks` / `updateChartWithCallbacks` with overlays built via `buildOverlays` from `Chartjs.Callbacks`.

## Modules

| Module | Description |
|--------|-------------|
| `Chartjs` | Re-exports all submodules |
| `Chartjs.Types` | All types, enums, defaults, smart constructors |
| `Chartjs.Config` | `toChartJsConfig :: ChartConfig -> Json` |
| `Chartjs.FFI` | `createChart`, `updateChart`, `destroyChart` and callback variants |
| `Chartjs.Callbacks` | Callback types, `ComponentInput`, `buildOverlays` |
| `Chartjs.Colors` | Gradient/pattern constructors, color overlay extraction |

## License

Apache-2.0
