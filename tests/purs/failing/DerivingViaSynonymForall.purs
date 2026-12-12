-- @shouldFailWith InvalidViaType
module Main where

import Prelude

type Anything = forall a. Array a

newtype Flag = Flag Boolean

derive via Anything instance Eq Flag
