-- @shouldFailWith NoInstanceFound
module Main where

import Prelude

data NotShown = NotShown

fieldWithConstraint :: { shown :: forall a. Show a => a -> String } -> String
fieldWithConstraint { shown } = shown $ NotShown
