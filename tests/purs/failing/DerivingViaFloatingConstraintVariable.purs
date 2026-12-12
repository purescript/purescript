-- @shouldFailWith FloatingViaTypeVariables
module Main where

import Prelude

class Small :: Type -> Constraint
class Small a

instance Small Int

newtype Flags = Flags (Array Int)

derive via (Array a) instance Small a => Eq Flags
