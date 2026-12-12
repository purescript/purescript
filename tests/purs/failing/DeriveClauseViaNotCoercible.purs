-- @shouldFailWith NoInstanceFound
module Main where

import Prelude

newtype Celsius = Celsius Int
  derive (Ord) via String
