-- | Encoder machinery for Chart.js scriptable options (#20).
-- |
-- | Mirrors `Chartjs.Colors` in spirit: takes `Scriptable` / `ScriptableIndexable`
-- | values from `Chartjs.Types` and produces `Foreign` suitable for the overlay
-- | merge in `Chartjs.FFI`. `SVal` / `SIVal` / `SIArray` round-trip through the
-- | caller-supplied inner encoder (`a -> Foreign`); `SFn` / `SIFn` are wrapped
-- | as JS closures that apply the inner encoder to the scriptable function's
-- | return value at Chart.js's option-resolution time.
-- |
-- | Consumed by `Chartjs.Colors` for dataset field overlay extraction
-- | (#21 colors, #22 remaining properties).
module Chartjs.Scriptable
  ( scriptableToForeign
  , scriptableIndexableToForeign
  , hasScriptable
  , hasScriptableIndexable
  ) where

import Prelude

import Chartjs.Types (Scriptable(..), ScriptableContext, ScriptableIndexable(..))
import Foreign (Foreign, unsafeToForeign)

-- Wrap a pure `(ScriptableContext -> a)` plus an `(a -> Foreign)` encoder as a
-- `Foreign` JS closure. Chart.js calls scriptable options as `(ctx) => value`
-- at draw time; we produce exactly that shape by emitting a PS lambda (which
-- compiles to a one-arg JS function) and casting with `unsafeToForeign`. The
-- encoder runs inside the closure so the value Chart.js receives is the
-- already-encoded form — e.g. a color string, not a PS `CSSColor` constructor.
wrapScriptableFn
  :: forall a
   . (a -> Foreign)
  -> (ScriptableContext -> a)
  -> Foreign
wrapScriptableFn enc fn = unsafeToForeign (\ctx -> enc (fn ctx))

-- | Encode a `Scriptable a` to `Foreign`. Static `SVal` values pass through
-- | the supplied encoder; `SFn` functions become JS closures that apply the
-- | encoder to their return value at call time — which is what Chart.js
-- | expects when it resolves scriptable options at draw time.
scriptableToForeign
  :: forall a
   . (a -> Foreign)
  -> Scriptable a
  -> Foreign
scriptableToForeign enc = case _ of
  SVal a -> enc a
  SFn f -> wrapScriptableFn enc f

-- | Encode a `ScriptableIndexable a` to `Foreign`. `SIVal` / `SIArray` pass
-- | through the inner encoder directly (arrays are mapped element-wise);
-- | `SIFn` follows the same closure-wrapping treatment as `SFn`.
scriptableIndexableToForeign
  :: forall a
   . (a -> Foreign)
  -> ScriptableIndexable a
  -> Foreign
scriptableIndexableToForeign enc = case _ of
  SIVal a -> enc a
  SIArray xs -> unsafeToForeign (map enc xs)
  SIFn f -> wrapScriptableFn enc f

-- | `true` when the value needs the overlay path because it holds a function.
hasScriptable :: forall a. Scriptable a -> Boolean
hasScriptable = case _ of
  SVal _ -> false
  SFn _ -> true

-- | `true` when the value needs the overlay path because it holds a function.
hasScriptableIndexable :: forall a. ScriptableIndexable a -> Boolean
hasScriptableIndexable = case _ of
  SIVal _ -> false
  SIArray _ -> false
  SIFn _ -> true
