module Main where

import Prelude

import Effect.Console (log)
import Lib as Lib

via :: forall via. via -> via
via x = x

record :: { via :: Int }
record = { via: 1 }

main = do
  let viaLabel = record.via
  log (via (if Lib.via + viaLabel == 2 then "Done" else "Failed"))
