-- @shouldFailWith InvalidNewtypeInstance
module Main where

import Prelude

data Celsius = Celsius Int
  derive newtype (Eq)
