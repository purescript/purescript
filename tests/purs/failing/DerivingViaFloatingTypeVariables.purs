-- @shouldFailWith FloatingViaTypeVariables
module Main where

import Prelude

import Data.Maybe (Maybe)

newtype Flag = Flag Boolean

derive via (Maybe a) instance Eq Flag
