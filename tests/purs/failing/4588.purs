-- @shouldFailWith NoInstanceFound
module Main where

import A (T) as A
import B (T(..)) as B
import Safe.Coerce (coerce)

unwrapA :: A.T -> String
unwrapA = coerce

unwrapB :: B.T -> String
unwrapB = coerce
