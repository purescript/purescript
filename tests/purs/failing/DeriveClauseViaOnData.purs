-- @shouldFailWith NoInstanceFound
module Main where

import Prelude

data Celsius = Celsius Int
  derive (Eq) via Int
