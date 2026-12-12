-- @shouldFailWith FloatingViaTypeVariables
module Main where

import Prelude

newtype Items = Items (Array Int)
  derive (Eq) via (Array a)
