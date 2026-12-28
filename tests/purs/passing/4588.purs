module Main where

import Prelude

import A (T) as A
import B (T(..)) as B
import C (T(..)) as C
import Effect (Effect)
import Effect.Console (log)
import Safe.Coerce (coerce)
import Test.Assert (assertEqual)

-- The constructor of `A.T` is in scope only through its re-export from `C`.
unwrapA :: A.T -> String
unwrapA = coerce

unwrapB :: B.T -> Int
unwrapB = coerce

main :: Effect Unit
main = do
  assertEqual { expected: "a", actual: unwrapA (C.T "a") }
  assertEqual { expected: 1, actual: unwrapB (B.T 1) }
  log "Done"
