-- | Gradient, pattern, and color utilities for Chart.js datasets.
module Chartjs.Colors
  ( ColorStop
  , createLinearGradient
  , createRadialGradient
  , createPattern
  , colorToForeign
  , indexableColorToForeign
  , extractDatasetColorOverlays
  ) where

import Prelude

import Chartjs.Types (CanvasGradient, CanvasPattern, Color(..), Dataset, Indexable(..))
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

-- ============================================================================
-- Dataset Color Overlay Extraction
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

-- | Extract non-JSON color fields from a dataset as a Foreign object.
-- Only includes fields that contain gradient/pattern colors.
-- Returns Nothing if all color fields are pure CSS (handled by JSON).
extractDatasetColorOverlay :: Dataset -> Maybe Foreign
extractDatasetColorOverlay ds =
  let
    pairs = Array.catMaybes
      [ extractField "backgroundColor" ds.backgroundColor
      , extractField "borderColor" ds.borderColor
      , extractField "hoverBackgroundColor" ds.hoverBackgroundColor
      , extractField "hoverBorderColor" ds.hoverBorderColor
      , extractField "pointBackgroundColor" ds.pointBackgroundColor
      , extractField "pointBorderColor" ds.pointBorderColor
      , extractField "pointHoverBackgroundColor" ds.pointHoverBackgroundColor
      , extractField "pointHoverBorderColor" ds.pointHoverBorderColor
      ]
  in
    if Array.null pairs then Nothing
    else Just (unsafeToForeign (Object.fromFoldable pairs))
  where
  extractField :: String -> Maybe (Indexable Color) -> Maybe (Tuple String Foreign)
  extractField _ Nothing = Nothing
  extractField key (Just ic)
    | hasNonCssColor ic = Just (Tuple key (indexableColorToForeign ic))
    | otherwise = Nothing

-- | Extract color overlays for all datasets. Returns Nothing if no dataset
-- has non-CSS colors (everything handled by JSON).
extractDatasetColorOverlays :: Array Dataset -> Maybe (Array Foreign)
extractDatasetColorOverlays datasets =
  let overlays = map extractDatasetColorOverlay datasets
  in
    if Array.all isNothing overlays then Nothing
    else Just (map toOverlayOrEmpty overlays)
  where
  isNothing Nothing = true
  isNothing _ = false

  toOverlayOrEmpty Nothing = unsafeToForeign (Object.empty :: Object.Object Foreign)
  toOverlayOrEmpty (Just f) = f
