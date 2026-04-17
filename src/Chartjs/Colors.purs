-- | Gradient, pattern, color, and image-point-style utilities for
-- | Chart.js datasets — everything that can't go through the plain JSON
-- | serialization path and needs the overlay merge.
module Chartjs.Colors
  ( ColorStop
  , createLinearGradient
  , createRadialGradient
  , createPattern
  , colorToForeign
  , scriptableIndexableColorToForeign
  , pointStyleToForeign
  , indexablePointStyleToForeign
  , scriptableIndexablePointStyleToForeign
  , extractDatasetOverlay
  , extractDatasetOverlays
  , extractDatasetsDefaultsOverlay
  ) where

import Prelude

import Chartjs.Scriptable (hasScriptable, hasScriptableIndexable, scriptableIndexableToForeign, scriptableToForeign)
import Chartjs.Types (BarBorderRadius(..), BarBorderWidth(..), BorderAlign, BorderSkipped(..), CanvasGradient, CanvasPattern, CapStyle, Color(..), CubicInterpolationMode, DatasetCommonRow, DatasetsDefaults, Fill(..), InflateAmount(..), Indexable(..), JoinStyle, PointStyle(..), Scriptable, ScriptableIndexable(..), borderAlignToString, borderSkippedToString, capStyleToString, cubicInterpolationModeToString, joinStyleToString, pointStyleToString)
import Data.Int (toNumber)
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Uncurried (EffectFn3, runEffectFn3)
import Foreign (Foreign, unsafeToForeign)
import Foreign.Object as Object
import Web.HTML.HTMLCanvasElement (HTMLCanvasElement)

-- ============================================================================
-- Color Stop
-- ============================================================================

-- | A gradient color stop with an offset (0–1) and CSS color string.
type ColorStop = { offset :: Number, color :: String }

-- ============================================================================
-- Gradient / Pattern Constructors
-- ============================================================================

foreign import createLinearGradientImpl :: EffectFn3 HTMLCanvasElement { x0 :: Number, y0 :: Number, x1 :: Number, y1 :: Number } (Array ColorStop) CanvasGradient
foreign import createRadialGradientImpl :: EffectFn3 HTMLCanvasElement { x0 :: Number, y0 :: Number, r0 :: Number, x1 :: Number, y1 :: Number, r1 :: Number } (Array ColorStop) CanvasGradient
foreign import createPatternImpl :: EffectFn3 HTMLCanvasElement Foreign String CanvasPattern

-- | Create a linear gradient on a canvas.
createLinearGradient
  :: HTMLCanvasElement
  -> { x0 :: Number, y0 :: Number, x1 :: Number, y1 :: Number }
  -> Array ColorStop
  -> Effect CanvasGradient
createLinearGradient = runEffectFn3 createLinearGradientImpl

-- | Create a radial gradient on a canvas.
createRadialGradient
  :: HTMLCanvasElement
  -> { x0 :: Number, y0 :: Number, r0 :: Number, x1 :: Number, y1 :: Number, r1 :: Number }
  -> Array ColorStop
  -> Effect CanvasGradient
createRadialGradient = runEffectFn3 createRadialGradientImpl

-- | Create a pattern on a canvas from an image element.
-- The image parameter accepts any CanvasImageSource (HTMLImageElement, etc.)
-- cast to Foreign via `unsafeToForeign`.
createPattern :: HTMLCanvasElement -> Foreign -> String -> Effect CanvasPattern
createPattern = runEffectFn3 createPatternImpl

-- ============================================================================
-- Color Conversion for FFI Overlays
-- ============================================================================

-- | Convert a Color to a Foreign value for direct JS use.
-- CSS colors become strings, gradients/patterns stay as their native objects.
colorToForeign :: Color -> Foreign
colorToForeign = case _ of
  CSSColor s -> unsafeToForeign s
  GradientColor g -> unsafeToForeign g
  PatternColor p -> unsafeToForeign p

-- | Convert a `ScriptableIndexable Color` to Foreign. `SIVal` / `SIArray`
-- | pass through `colorToForeign` directly; `SIFn` is wrapped as a JS
-- | closure via `Chartjs.Scriptable.scriptableIndexableToForeign` so the
-- | color returned by the PS function is `colorToForeign`-encoded before
-- | Chart.js sees it.
scriptableIndexableColorToForeign :: ScriptableIndexable Color -> Foreign
scriptableIndexableColorToForeign = scriptableIndexableToForeign colorToForeign

-- | Convert a PointStyle to a Foreign value for direct JS use. String
-- | variants become strings, `PSFalse` becomes the JS boolean `false`, and
-- | `PSImage` passes through the wrapped `HTMLImageElement` /
-- | `HTMLCanvasElement` reference unchanged.
pointStyleToForeign :: PointStyle -> Foreign
pointStyleToForeign = case _ of
  PSFalse -> unsafeToForeign false
  PSImage f -> f
  ps -> unsafeToForeign (pointStyleToString ps)

-- | Convert an `Indexable PointStyle` to Foreign. Retained for backwards
-- | compatibility — new code should use `scriptableIndexablePointStyleToForeign`
-- | since all PointStyle dataset fields are now `ScriptableIndexable` after
-- | #22.
indexablePointStyleToForeign :: Indexable PointStyle -> Foreign
indexablePointStyleToForeign = case _ of
  Single ps -> pointStyleToForeign ps
  PerItem pss -> unsafeToForeign (map pointStyleToForeign pss)

-- | Convert a `ScriptableIndexable PointStyle` to Foreign. `SIFn` functions
-- | are wrapped as JS closures whose return value is passed through
-- | `pointStyleToForeign` so the live Chart.js call site sees an already-
-- | encoded point style (string or image reference).
scriptableIndexablePointStyleToForeign :: ScriptableIndexable PointStyle -> Foreign
scriptableIndexablePointStyleToForeign = scriptableIndexableToForeign pointStyleToForeign

-- ============================================================================
-- Foreign Encoders for Compound Value Types (#22)
-- ============================================================================
-- | These mirror the JSON encoders in `Chartjs.Config` but emit `Foreign`
-- | values suitable for the overlay merge. They're only invoked at the
-- | overlay-extraction boundary, never during JSON serialization.

barBorderWidthToForeign :: BarBorderWidth -> Foreign
barBorderWidthToForeign = case _ of
  BarBorderWidthUniform n -> unsafeToForeign n
  BarBorderWidthPerSide s ->
    let pairs = Array.catMaybes
          [ s.top <#> \v -> Tuple "top" (unsafeToForeign v)
          , s.right <#> \v -> Tuple "right" (unsafeToForeign v)
          , s.bottom <#> \v -> Tuple "bottom" (unsafeToForeign v)
          , s.left <#> \v -> Tuple "left" (unsafeToForeign v)
          ]
    in unsafeToForeign (Object.fromFoldable pairs)

barBorderRadiusToForeign :: BarBorderRadius -> Foreign
barBorderRadiusToForeign = case _ of
  BarBorderRadiusUniform n -> unsafeToForeign n
  BarBorderRadiusPerCorner c -> unsafeToForeign c

borderSkippedToForeign :: BorderSkipped -> Foreign
borderSkippedToForeign = case _ of
  BSFalse -> unsafeToForeign false
  bs -> unsafeToForeign (borderSkippedToString bs)

borderAlignToForeign :: BorderAlign -> Foreign
borderAlignToForeign = unsafeToForeign <<< borderAlignToString

fillToForeign :: Fill -> Foreign
fillToForeign = case _ of
  FillDisabled -> unsafeToForeign false
  FillOrigin -> unsafeToForeign "origin"
  FillStart -> unsafeToForeign "start"
  FillEnd -> unsafeToForeign "end"
  FillStack -> unsafeToForeign "stack"
  FillShape -> unsafeToForeign "shape"
  FillAbsolute n -> unsafeToForeign (toNumber n)
  FillRelative s -> unsafeToForeign s

capStyleToForeign :: CapStyle -> Foreign
capStyleToForeign = unsafeToForeign <<< capStyleToString

joinStyleToForeign :: JoinStyle -> Foreign
joinStyleToForeign = unsafeToForeign <<< joinStyleToString

cubicInterpolationModeToForeign :: CubicInterpolationMode -> Foreign
cubicInterpolationModeToForeign = unsafeToForeign <<< cubicInterpolationModeToString

numArrayToForeign :: Array Number -> Foreign
numArrayToForeign = unsafeToForeign

numberToForeign :: Number -> Foreign
numberToForeign = unsafeToForeign

booleanToForeign :: Boolean -> Foreign
booleanToForeign = unsafeToForeign

inflateAmountToForeign :: InflateAmount -> Foreign
inflateAmountToForeign = case _ of
  IANumber n -> unsafeToForeign n
  IAAuto -> unsafeToForeign "auto"

-- ============================================================================
-- Dataset Overlay Extraction (colors, image point styles, scriptable fields)
-- ============================================================================

-- | Check if a `ScriptableIndexable Color` needs the overlay path.
-- | Returns `true` for any non-CSS color (gradient or pattern) OR any
-- | `SIFn` — both forms contain JS values that can't go through the JSON
-- | serializer. Pure CSS static / array forms return `false` and flow
-- | through the plain JSON encoder.
needsColorOverlay :: ScriptableIndexable Color -> Boolean
needsColorOverlay = case _ of
  SIVal (CSSColor _) -> false
  SIVal _ -> true
  SIArray cs -> Array.any (not <<< isCss) cs
  SIFn _ -> true

isCss :: Color -> Boolean
isCss (CSSColor _) = true
isCss _ = false

-- | Check if a `ScriptableIndexable PointStyle` needs the overlay path.
-- | Triggers on ANY `PSImage` anywhere (the live image reference can't
-- | JSON-serialize) OR on `SIFn`. Pure enum-only static forms pass
-- | through the JSON encoder.
needsPointStyleOverlay :: ScriptableIndexable PointStyle -> Boolean
needsPointStyleOverlay = case _ of
  SIVal (PSImage _) -> true
  SIVal _ -> false
  SIArray pss -> Array.any isImage pss
  SIFn _ -> true
  where
  isImage (PSImage _) = true
  isImage _ = false

-- | Extract non-JSON fields from a dataset (or dataset-defaults record)
-- | as a Foreign object. Covers:
-- |
-- |   * gradient/pattern colors and scriptable color functions (#21)
-- |   * image point styles (#17) and scriptable pointStyle functions (#22)
-- |   * per-segment line styling (#23, moved to JSON path in #32)
-- |   * scriptable numeric / boolean / enum / compound fields (#22)
-- |     — `SIFn` / `SFn` forms of borderWidth, borderRadius, border-
-- |     Skipped, inflateAmount, base, pointRadius, radius, offset,
-- |     rotation, borderAlign, circular, fill, etc.
-- |
-- | Returns `Nothing` when every one of these fields contains only
-- | JSON-compatible values.
-- |
-- | Row-polymorphic in `r` so the same extractor works on both `Dataset`
-- | (which adds `label` + `data` on top of `DatasetCommonRow ()`) and
-- | `DatasetDefaults` (which closes the row with `()`). This is what
-- | lets `extractDatasetsDefaultsOverlay` reuse the dataset logic without
-- | duplication.
extractDatasetOverlay :: forall r. { | DatasetCommonRow r } -> Maybe Foreign
extractDatasetOverlay ds =
  let
    colorPairs = Array.catMaybes
      [ extractColorField "backgroundColor" ds.backgroundColor
      , extractColorField "borderColor" ds.borderColor
      , extractColorField "hoverBackgroundColor" ds.hoverBackgroundColor
      , extractColorField "hoverBorderColor" ds.hoverBorderColor
      , extractColorField "pointBackgroundColor" ds.pointBackgroundColor
      , extractColorField "pointBorderColor" ds.pointBorderColor
      , extractColorField "pointHoverBackgroundColor" ds.pointHoverBackgroundColor
      , extractColorField "pointHoverBorderColor" ds.pointHoverBorderColor
      ]
    psPair = Array.catMaybes
      [ extractPointStyleField "pointStyle" ds.pointStyle
      ]
    -- Scriptable-indexable fields with SIFn-only overlay routing (#22).
    -- Each is extracted iff the field contains a function form.
    siPairs = Array.catMaybes
      [ extractSIField "borderWidth" barBorderWidthToForeign ds.borderWidth
      , extractSIField "hoverBorderWidth" numberToForeign ds.hoverBorderWidth
      , extractSIField "borderSkipped" borderSkippedToForeign ds.borderSkipped
      -- #31 line-styling ScriptableIndexable fields (borderJoinStyle
      -- was already Indexable, now ScriptableIndexable)
      , extractSIField "borderJoinStyle" joinStyleToForeign ds.borderJoinStyle
      , extractSIField "hoverBorderJoinStyle" joinStyleToForeign ds.hoverBorderJoinStyle
      , extractSIField "borderRadius" barBorderRadiusToForeign ds.borderRadius
      , extractSIField "hoverBorderRadius" barBorderRadiusToForeign ds.hoverBorderRadius
      , extractSIField "inflateAmount" inflateAmountToForeign ds.inflateAmount
      , extractSIField "base" numberToForeign ds.base
      , extractSIField "pointRadius" numberToForeign ds.pointRadius
      , extractSIField "pointBorderWidth" numberToForeign ds.pointBorderWidth
      , extractSIField "pointHitRadius" numberToForeign ds.pointHitRadius
      , extractSIField "pointRotation" numberToForeign ds.pointRotation
      , extractSIField "pointHoverRadius" numberToForeign ds.pointHoverRadius
      , extractSIField "pointHoverBorderWidth" numberToForeign ds.pointHoverBorderWidth
      , extractSIField "radius" numberToForeign ds.radius
      , extractSIField "hitRadius" numberToForeign ds.hitRadius
      , extractSIField "hoverRadius" numberToForeign ds.hoverRadius
      , extractSIField "offset" numberToForeign ds.offset
      , extractSIField "hoverOffset" numberToForeign ds.hoverOffset
      , extractSIField "rotation" numberToForeign ds.rotation
      , extractSIField "borderAlign" borderAlignToForeign ds.borderAlign
      , extractSIField "circular" booleanToForeign ds.circular
      , extractSIField "drawActiveElementsOnTop" booleanToForeign ds.drawActiveElementsOnTop
      ]
    -- Scriptable (non-indexable) fields (#22 fill, #31 line-styling).
    scPairs = Array.catMaybes
      [ extractScField "fill" fillToForeign ds.fill
      , extractScField "cubicInterpolationMode" cubicInterpolationModeToForeign ds.cubicInterpolationMode
      , extractScField "borderCapStyle" capStyleToForeign ds.borderCapStyle
      , extractScField "borderDash" numArrayToForeign ds.borderDash
      , extractScField "borderDashOffset" numberToForeign ds.borderDashOffset
      , extractScField "hoverBorderCapStyle" capStyleToForeign ds.hoverBorderCapStyle
      , extractScField "hoverBorderDash" numArrayToForeign ds.hoverBorderDash
      , extractScField "hoverBorderDashOffset" numberToForeign ds.hoverBorderDashOffset
      ]
    pairs = colorPairs <> psPair <> siPairs <> scPairs
  in
    if Array.null pairs then Nothing
    else Just (unsafeToForeign (Object.fromFoldable pairs))
  where
  extractColorField :: String -> Maybe (ScriptableIndexable Color) -> Maybe (Tuple String Foreign)
  extractColorField _ Nothing = Nothing
  extractColorField key (Just sic)
    | needsColorOverlay sic = Just (Tuple key (scriptableIndexableColorToForeign sic))
    | otherwise = Nothing

  extractPointStyleField :: String -> Maybe (ScriptableIndexable PointStyle) -> Maybe (Tuple String Foreign)
  extractPointStyleField _ Nothing = Nothing
  extractPointStyleField key (Just sips)
    | needsPointStyleOverlay sips = Just (Tuple key (scriptableIndexablePointStyleToForeign sips))
    | otherwise = Nothing

  -- Generic extractor for `ScriptableIndexable a` fields whose only
  -- overlay trigger is `SIFn` — i.e. every non-color, non-pointStyle
  -- scriptable field. Takes an `(a -> Foreign)` inner encoder so the
  -- PS function's return value reaches Chart.js in the right shape.
  extractSIField
    :: forall a
     . String
    -> (a -> Foreign)
    -> Maybe (ScriptableIndexable a)
    -> Maybe (Tuple String Foreign)
  extractSIField _ _ Nothing = Nothing
  extractSIField key enc (Just si)
    | hasScriptableIndexable si = Just (Tuple key (scriptableIndexableToForeign enc si))
    | otherwise = Nothing

  -- Generic extractor for `Scriptable a` fields (non-indexable). Only
  -- `SFn` triggers overlay routing; `SVal` passes through JSON.
  extractScField
    :: forall a
     . String
    -> (a -> Foreign)
    -> Maybe (Scriptable a)
    -> Maybe (Tuple String Foreign)
  extractScField _ _ Nothing = Nothing
  extractScField key enc (Just s)
    | hasScriptable s = Just (Tuple key (scriptableToForeign enc s))
    | otherwise = Nothing

-- | Extract dataset overlays for every dataset in the config. Covers the
-- | same categories as `extractDatasetOverlay`: gradient/pattern colors,
-- | scriptable color functions, and image point styles.
-- | Returns `Nothing` if no dataset has any non-JSON values, signalling
-- | the overlay merge can be skipped entirely.
extractDatasetOverlays
  :: forall r
   . Array { | DatasetCommonRow r }
  -> Maybe (Array Foreign)
extractDatasetOverlays datasets =
  let overlays = map extractDatasetOverlay datasets
  in
    if Array.all isNothing overlays then Nothing
    else Just (map toOverlayOrEmpty overlays)
  where
  isNothing Nothing = true
  isNothing _ = false

  toOverlayOrEmpty Nothing = unsafeToForeign (Object.empty :: Object.Object Foreign)
  toOverlayOrEmpty (Just f) = f

-- | Extract overlays from per-chart-type `DatasetsDefaults` entries
-- | (`options.datasets.{line,bar,bubble,...}`). Returns `Nothing` when
-- | every chart-type slot is either `Nothing` or contains only JSON-
-- | compatible values. Otherwise returns a `Foreign` object keyed by
-- | chart type string whose values are the per-type dataset overlays
-- | from `extractDatasetOverlay` — the same shape `mergeOverlays` in
-- | `FFI.js` already understands for regular dataset overlays, just
-- | namespaced into a different merge target.
-- |
-- | Without this helper, a consumer writing `SIFn`, a gradient, an
-- | image point style on `DatasetDefaults` would
-- | silently lose the value: the JSON encoder emits `null` for the
-- | non-serializable form, and if nothing routes the real value onto
-- | `config.options.datasets[type]`, Chart.js falls back to its built-
-- | in palette.
extractDatasetsDefaultsOverlay :: DatasetsDefaults -> Maybe Foreign
extractDatasetsDefaultsOverlay dds =
  let
    pairs = Array.catMaybes
      [ extractTyped "line"      dds.line
      , extractTyped "bar"       dds.bar
      , extractTyped "bubble"    dds.bubble
      , extractTyped "doughnut"  dds.doughnut
      , extractTyped "pie"       dds.pie
      , extractTyped "polarArea" dds.polarArea
      , extractTyped "radar"     dds.radar
      , extractTyped "scatter"   dds.scatter
      ]
  in
    if Array.null pairs then Nothing
    else Just (unsafeToForeign (Object.fromFoldable pairs))
  where
  extractTyped key = case _ of
    Nothing -> Nothing
    Just defaults -> Tuple key <$> extractDatasetOverlay defaults
