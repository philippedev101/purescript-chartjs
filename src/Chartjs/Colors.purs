-- | Gradient, pattern, color, and image-point-style utilities for
-- | Chart.js datasets — everything that can't go through the plain JSON
-- | serialization path and needs the overlay merge.
module Chartjs.Colors
  ( ColorStop
  , createLinearGradient
  , createRadialGradient
  , createPattern
  , colorToForeign
  , indexableColorToForeign
  , pointStyleToForeign
  , indexablePointStyleToForeign
  , extractDatasetOverlays
  ) where

import Prelude

import Chartjs.Types (CanvasGradient, CanvasPattern, Color(..), Dataset, Indexable(..), PointStyle(..), pointStyleToString)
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

-- | Convert an Indexable Color to Foreign.
indexableColorToForeign :: Indexable Color -> Foreign
indexableColorToForeign = case _ of
  Single c -> colorToForeign c
  PerItem cs -> unsafeToForeign (map colorToForeign cs)

-- | Convert a PointStyle to a Foreign value for direct JS use. String
-- | variants become strings, `PSFalse` becomes the JS boolean `false`, and
-- | `PSImage` passes through the wrapped `HTMLImageElement` /
-- | `HTMLCanvasElement` reference unchanged.
pointStyleToForeign :: PointStyle -> Foreign
pointStyleToForeign = case _ of
  PSFalse -> unsafeToForeign false
  PSImage f -> f
  ps -> unsafeToForeign (pointStyleToString ps)

-- | Convert an `Indexable PointStyle` to Foreign. Single-value and per-item
-- | forms both round-trip via `pointStyleToForeign`, so a mixed array like
-- | `[PSCircle, PSImage img, PSRect]` becomes `["circle", <live ref>, "rect"]`.
indexablePointStyleToForeign :: Indexable PointStyle -> Foreign
indexablePointStyleToForeign = case _ of
  Single ps -> pointStyleToForeign ps
  PerItem pss -> unsafeToForeign (map pointStyleToForeign pss)

-- ============================================================================
-- Dataset Overlay Extraction (colors + image point styles)
-- ============================================================================

-- | Check if any color in an Indexable is non-CSS (gradient or pattern).
hasNonCssColor :: Indexable Color -> Boolean
hasNonCssColor = case _ of
  Single (CSSColor _) -> false
  Single _ -> true
  PerItem cs -> Array.any (not <<< isCss) cs

isCss :: Color -> Boolean
isCss (CSSColor _) = true
isCss _ = false

-- | Check if any entry in an Indexable PointStyle is `PSImage`.
hasImagePointStyle :: Indexable PointStyle -> Boolean
hasImagePointStyle = case _ of
  Single (PSImage _) -> true
  Single _ -> false
  PerItem pss -> Array.any isImage pss
  where
  isImage (PSImage _) = true
  isImage _ = false

-- | Extract non-JSON fields from a dataset as a Foreign object. Covers
-- | gradient/pattern colors AND image point styles. Returns `Nothing` when
-- | every one of these fields contains only JSON-compatible values.
extractDatasetOverlay :: Dataset -> Maybe Foreign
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
    psPairs = Array.catMaybes
      [ extractPointStyleField "pointStyle" ds.pointStyle
      ]
    pairs = colorPairs <> psPairs
  in
    if Array.null pairs then Nothing
    else Just (unsafeToForeign (Object.fromFoldable pairs))
  where
  extractColorField :: String -> Maybe (Indexable Color) -> Maybe (Tuple String Foreign)
  extractColorField _ Nothing = Nothing
  extractColorField key (Just ic)
    | hasNonCssColor ic = Just (Tuple key (indexableColorToForeign ic))
    | otherwise = Nothing

  extractPointStyleField :: String -> Maybe (Indexable PointStyle) -> Maybe (Tuple String Foreign)
  extractPointStyleField _ Nothing = Nothing
  extractPointStyleField key (Just ips)
    | hasImagePointStyle ips = Just (Tuple key (indexablePointStyleToForeign ips))
    | otherwise = Nothing

-- | Extract dataset overlays (colors + image point styles) for every
-- | dataset in the config. Returns `Nothing` if no dataset has any non-JSON
-- | values, signalling the overlay merge can be skipped entirely.
extractDatasetOverlays :: Array Dataset -> Maybe (Array Foreign)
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
