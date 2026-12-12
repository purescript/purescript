-- @shouldFailWith ErrorParsingModule
module Main where

import Prelude

newtype Celsius = Celsius Int
  derive (Eq) via _
