-- @shouldFailWith NoInstanceFound
module Main where

import Type.Proxy (Proxy(..))

newtype N a = N a

class C a b
instance C (N a) (N b)
else instance C a (N b)

c :: forall a. C a (N a) => Proxy a -> Proxy a
c p = p

-- The first instance still matches if `t` is `N Int`
example :: forall t. Proxy t -> Proxy t
example p = c p
