-- @shouldFailWith NoInstanceFound
module Main where

import Prelude

import Data.Const (Const(..))
import Data.Foldable (class Foldable)
import Data.Traversable (class Traversable)

newtype Ignored :: Type -> Type
newtype Ignored a = Ignored Int

derive via (Const Int) instance Functor Ignored
derive via (Const Int) instance Foldable Ignored
derive via (Const Int) instance Traversable Ignored
