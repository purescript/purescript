-- @shouldFailWith NoInstanceFound
module Main where

import Prelude

import Data.Monoid.Additive (Additive(..))

newtype Total a = Total a

derive via (Additive a) instance Semigroup (Total a)
