-- @shouldFailWith NoInstanceFound
module Main where

import Prelude

import Data.Ord.Down (Down)

newtype Rank = Rank Int

derive instance Eq Rank
derive via (Down Int) instance Ord Rank
