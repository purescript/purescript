-- @shouldFailWith CannotDeriveVia
module Main where

import Data.Generic.Rep (class Generic)

newtype Celsius = Celsius Int

derive via Int instance Generic Celsius _
