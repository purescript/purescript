-- @shouldFailWith NoInstanceFound
module Main where

import Prim.Int (class Add, class Compare)
import Prim.Ordering (GT)

data Proxy :: forall k. k -> Type
data Proxy n = Proxy

greaterThanOne :: forall i lower. Add 1 0 lower => Compare i lower GT => Proxy i -> Proxy i
greaterThanOne p = p

greaterThanZero :: forall i lower. Add 1 (-1) lower => Compare i lower GT => Proxy i -> Proxy i
greaterThanZero p = greaterThanOne p
