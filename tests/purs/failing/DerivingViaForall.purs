-- @shouldFailWith InvalidViaType
module Main where

import Prelude

newtype Flag = Flag Boolean

derive via (forall a. Array a) instance Eq Flag
