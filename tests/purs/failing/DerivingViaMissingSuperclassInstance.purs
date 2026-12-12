-- @shouldFailWith MissingViaSuperclassInstance
module Main where

import Prelude

import Data.Ord.Down (Down(..))

newtype Rank = Rank Int

derive via (Down Int) instance Ord Rank
