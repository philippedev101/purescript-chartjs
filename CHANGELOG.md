# Changelog

## 0.2.0

Full Chart.js 4.x type parity. This is a large breaking release that
migrates the entire type surface to match Chart.js 4.5.1 TypeScript
definitions.

### Breaking changes

**Scriptable fields** — Most config fields now accept functions (via
`Scriptable a` or `ScriptableIndexable a`) in addition to static values.
Fields that were `Maybe T` are now `Maybe (Scriptable T)` or
`Maybe (ScriptableIndexable T)`. Use `SVal`/`SFn` or smart constructors
`siValue`/`siArray`/`siFn` to wrap values:

```purescript
-- Before:
backgroundColor = Just "red"
borderWidth = Just 2.0

-- After:
backgroundColor = siValue (css "red")
borderWidth = siValue 2.0
```

**Color type widening** — Color fields that were `Maybe String` are now
`Maybe Color`, `Maybe (Scriptable Color)`, or
`Maybe (ScriptableIndexable Color)`. Use `css "..."` to construct CSS
colors:

```purescript
-- Before:
color = Just "#fff"

-- After:
color = Just (css "#fff")
```

**Compound type corrections** — Some numeric fields now use proper union
types matching Chart.js:

- `BarElementConfig.borderWidth`: `Number` -> `BarBorderWidth`
- `BarElementConfig.borderRadius`: `Number` -> `BarBorderRadius`
- `ArcElementConfig.borderRadius`: `Number` -> `ArcBorderRadius`
- `inflateAmount`: `Number` -> `InflateAmount` (supports `IAAuto`)

**ADT additions** — New union types for fields that accept multiple
value shapes:

- `InflateAmount = IANumber Number | IAAuto`
- `PointLabelDisplay = PLDBool Boolean | PLDAuto`

**Affected config types** (fields changed):

- `Dataset` / `DatasetDefaults` — all color, numeric, boolean, and enum
  fields now scriptable
- `ChartOptions` — `color`, `backgroundColor`, `borderColor`,
  `hoverBackgroundColor`, `hoverBorderColor`, `layout.padding`
- `TooltipConfig` — 32 fields
- `TicksConfig` — `color`, `backdropColor`, `textStrokeColor`,
  `textStrokeWidth`, `showLabelBackdrop`, `font`
- `GridConfig` — `color`, `lineWidth`, `tickColor`, `tickBorderDash`,
  `tickBorderDashOffset`
- `ScaleBorderConfig` — `dash`, `dashOffset`, `color`
- `ScaleTitleConfig` — `color`, `font`
- `TitleConfig` — `color`, `font`
- `LegendLabelsConfig` — `color`, `font`
- `LegendTitleConfig` — `color`, `font`
- `AngleLinesConfig` — `color`, `lineWidth`, `borderDash`,
  `borderDashOffset`
- `PointLabelsConfig` — `display`, `color`, `backdropColor`,
  `borderRadius`, `font`
- `PointElementConfig`, `LineElementConfig`, `BarElementConfig`,
  `ArcElementConfig` — all fields

### New features

- **Scriptable options**: `Scriptable a` and `ScriptableIndexable a` ADTs
  for Chart.js scriptable option support. Functions receive context at
  draw time.
- **Context types**: `ScriptableContext`, `ScriptableTooltipContext`,
  `ScriptableScaleContext`, `ScriptableScalePointLabelContext` for
  different Chart.js option scopes.
- **Element hover fields**: `hoverBackgroundColor`, `hoverBorderColor`,
  `hoverBorderWidth`, `drawActiveElementsOnTop`, `spanGaps`, `segment`,
  `base`, `hoverOffset`, `spacingMode`, and more on element configs.
- **FFI methods**: `isPointInArea`, `getChartContext`, `notifyPlugins`,
  `getVisibleDatasetCount`, `chartRegister`, `chartUnregister`,
  `getChartByElement`, `getChartByCanvasId`, `chartRegistry`,
  `toggleDataVisibility`, `getDataVisibility`, `getActiveElements`,
  `setActiveElements`, `isPluginEnabled`,
  `getSortedVisibleDatasetMetas`, `renderChart`, `resetChart`,
  `resizeChart`, `clearChart`, `stopChart`, `toBase64Image`.
- **createChartAuto / updateChartAuto**: High-level helpers that
  auto-detect whether overlay merging is needed.
- **Inline plugins**: `ChartConfig.plugins` for passing plugin objects
  directly to the Chart.js constructor.
- **Per-segment line styling**: `Dataset.segment` (Foreign-typed).
- **Plugin support**: `chartjs-plugin-datalabels` via `Dataset.datalabels`
  (Foreign-typed).
- **Mixed charts**: Per-dataset `chartType` override.
- **Scale lifecycle callbacks**: All 14 scale hooks (beforeUpdate through
  afterCalculateLabelRotation).
- **Complete animation system**: 3-tier animation config (animation,
  animations, transitions) at chart and dataset level.
- **JSDOM integration test suite** for FFI verification.

## 0.1.1

- Flatten to single-package repo for registry publishing.

## 0.1.0

- Initial release with basic Chart.js wrapper.
