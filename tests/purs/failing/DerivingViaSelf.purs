-- @shouldFailWith CycleInDeclaration
module Main where

import Prelude

newtype Flag = Flag Boolean

derive via Flag instance Show Flag
