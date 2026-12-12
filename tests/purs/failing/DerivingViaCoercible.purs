-- @shouldFailWith CannotDeriveVia
module Main where

import Prim.Coerce (class Coercible)

newtype Age = Age Int

derive via Int instance Coercible Int Age
