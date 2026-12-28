-- @shouldFailWith NoInstanceFound
module Main where

import Type.Proxy (Proxy(..))

newtype N a = N a

class C a b | a -> b
instance C (N a) (N a)
else instance C a (N a)

c :: forall a. C a (N a) => Proxy a -> Proxy a
c p = p

-- The first argument alone selects the instance, and `t` can be `N Int`
example :: forall t. Proxy t -> Proxy t
example p = c p
