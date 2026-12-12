-- @shouldFailWith CannotDeriveVia
module Main where

import Data.Newtype (class Newtype)

newtype Celsius = Celsius Int

derive via Int instance Newtype Celsius _
