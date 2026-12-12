-- @shouldFailWith CycleInDeclaration
-- @shouldFailWith CycleInDeclaration
module Main where

import Prelude

newtype Celsius = Celsius Int

newtype Kelvin = Kelvin Int

derive via Kelvin instance Show Celsius
derive via Celsius instance Show Kelvin
