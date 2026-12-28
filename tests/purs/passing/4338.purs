module Main where

import Prelude

import Effect (Effect)
import Effect.Console (log)
import Test.Assert (assertEqual)
import Type.Proxy (Proxy(..))

newtype N a = N a

wrap :: forall a. Proxy a -> Proxy (N a)
wrap _ = Proxy

class C a b where
  c :: Proxy a -> Proxy b -> String

instance C (N a) (N a) where
  c _ _ = "first"
else instance C a (N a) where
  c _ _ = "second"

-- `C a (N a)` can only match the first instance if `a` is `N a`

viaConstraint :: forall a. C a (N a) => Unit -> String
viaConstraint _ = c (Proxy :: Proxy a) (Proxy :: Proxy (N a))

unknown :: String
unknown = viaConstraint unit

skolem :: forall a. Proxy a -> String
skolem p = c p (wrap p)

class D a b where
  d :: Proxy a -> Proxy b -> String

instance D a (N a) where
  d _ _ = "first"
else instance D a b where
  d _ _ = "second"

sameSkolem :: forall a. Proxy a -> String
sameSkolem p = d p p

class E a b c where
  e :: Proxy a -> Proxy b -> Proxy c -> String

instance E a a (N Int) where
  e _ _ _ = "first"
else instance E a b c where
  e _ _ _ = "second"

-- Only the first two arguments show that the first instance cannot match
repeated :: forall a b. Proxy a -> Proxy b -> String
repeated p q = e p (wrap p) q

main :: Effect Unit
main = do
  assertEqual { expected: "second", actual: unknown }
  assertEqual { expected: "second", actual: skolem (Proxy :: Proxy Int) }
  assertEqual { expected: "second", actual: sameSkolem (Proxy :: Proxy Int) }
  assertEqual { expected: "second", actual: repeated (Proxy :: Proxy Int) (Proxy :: Proxy (N Int)) }
  assertEqual { expected: "first", actual: c (Proxy :: Proxy (N Int)) (Proxy :: Proxy (N Int)) }
  log "Done"
