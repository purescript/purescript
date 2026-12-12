-- @shouldFailWith NoInstanceFound
module Main where

import Prelude

import Data.Monoid.Additive (Additive)

class Sized a where
  size :: forall b. Show a => b -> Int

instance Sized (Additive Int) where
  size _ = 1

newtype Total = Total Int

derive via (Additive Int) instance Sized Total
