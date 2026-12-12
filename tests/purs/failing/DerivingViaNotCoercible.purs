-- @shouldFailWith NoInstanceFound
module Main where

import Prelude

data Celsius = Celsius Int

derive via Int instance Eq Celsius
