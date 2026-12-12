-- @shouldFailWith InvalidViaType
module Main where

import Prelude

newtype Flag = Flag Boolean

derive via (Eq Boolean => Boolean) instance Eq Flag
