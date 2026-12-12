-- @shouldFailWith CannotDeriveVia
module Main where

class Nullary

data Unit = Unit

derive via Unit instance Nullary
