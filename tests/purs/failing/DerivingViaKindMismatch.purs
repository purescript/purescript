-- @shouldFailWith KindsDoNotUnify
module Main where

import Prelude

newtype Flag = Flag Boolean

derive via Array instance Eq Flag
