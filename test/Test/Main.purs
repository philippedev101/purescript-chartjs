module Test.Main where

import Prelude

import Effect (Effect)
import Effect.Console (log)
import Test.Chartjs as Chartjs

main :: Effect Unit
main = do
  log "Running tests..."
  Chartjs.runTests
  log "All tests passed!"
