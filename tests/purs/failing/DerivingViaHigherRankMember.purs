-- @shouldFailWith NoInstanceFound
module Main where

import Prelude

class Rewrite f where
  rewrite :: f Int -> (forall a. a -> a) -> f Int

instance Rewrite Array where
  rewrite xs f = map f xs

newtype Ints a = Ints (Array a)

derive via Array instance Rewrite Ints
