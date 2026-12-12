-- @shouldWarnWith MissingNewtypeSuperclassInstance
module Main where

import Prelude

newtype Rank = Rank Int
  derive newtype (Ord)
