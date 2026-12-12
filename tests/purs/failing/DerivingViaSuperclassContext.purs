-- @shouldFailWith NoInstanceFound
module Main where

import Prelude

import Data.Ord.Down (Down(..))

newtype Wrapped a = Wrapped a

derive newtype instance (Eq a, Show a) => Eq (Wrapped a)
derive via (Down a) instance Ord a => Ord (Wrapped a)
