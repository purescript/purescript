module Main where

import Prelude

import Data.Const (Const(..))
import Data.Foldable (class Foldable, fold, foldr)
import Data.Maybe (Maybe)
import Data.Monoid.Additive (Additive(..))
import Data.Monoid.Multiplicative (Multiplicative(..))
import Data.Ord.Down (Down(..))
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested (type (/\))
import Effect (Effect)
import Effect.Console (log)
import Test.Assert (assert)
import Type.Proxy (Proxy(..))

newtype Score = Score Int
  derive (Semigroup, Monoid) via (Additive Int)
  derive newtype (Eq, Show)

newtype Rank = Rank Int
  derive (Eq)
  derive (Ord) via Down Int

newtype Priority = Priority Int

derive instance Eq Priority
derive via (Down Int) instance Ord Priority

type Inverted = Down Int

newtype Height = Height Int

derive instance Eq Height
derive via Inverted instance Ord Height

newtype Items a = Items (Array a)
  derive newtype (Functor)

derive via Array instance Foldable Items

newtype Pair a = Pair (Tuple a a)

derive via (a /\ a) instance Eq a => Eq (Pair a)

newtype Product = Product Int
  derive newtype (Eq)
  derive (Semigroup) via (Multiplicative Int)
  derive (Monoid) via (Additive Int)

appendThroughMonoid :: forall m. Monoid m => m -> m -> m
appendThroughMonoid = append

class Named name a | a -> name where
  named :: a -> name

instance Named String Int where
  named = show

newtype Code = Code Int

derive via Int instance Named String Code

class Describe :: forall k. k -> Constraint
class Describe a where
  describe :: Proxy a -> String

instance Describe Int where
  describe _ = "Int"

instance Describe Maybe where
  describe _ = "Maybe"

newtype Count = Count Int

derive via Int instance Describe Count

newtype Option a = Option (Maybe a)

derive via Maybe instance Describe Option

newtype Tagged a = Tagged Int

derive via (Const Int a) instance Show (Tagged a)

newtype Ignored :: Type -> Type
newtype Ignored a = Ignored Int

derive via (Const Int) instance Functor Ignored

newtype Label :: forall k. k -> Type
newtype Label a = Label (Proxy a)

derive via (Proxy a) instance Eq (Label a)
derive via Proxy instance Describe Label

instance Describe Proxy where
  describe _ = "Proxy"

main :: Effect Unit
main = do
  assert $ Score 1 <> Score 2 == Score 3
  assert $ mempty == Score 0
  assert $ show (Score 4) == "4"
  assert $ Rank 2 < Rank 1
  assert $ Priority 9 < Priority 5
  assert $ Height 9 < Height 5
  assert $ (Items [1, 2, 3] <#> (_ * 2) # foldr (+) 0) == 12
  assert $ Pair (Tuple 1 2) == Pair (Tuple 1 2)
  assert $ Pair (Tuple 1 2) /= Pair (Tuple 2 1)
  assert $ Product 2 <> Product 3 == Product 6
  assert $ appendThroughMonoid (Product 2) (Product 3) == Product 6
  assert $ fold [Product 2, Product 3] == Product 0
  assert $ named (Code 4) == "4"
  assert $ describe (Proxy :: Proxy Count) == "Int"
  assert $ describe (Proxy :: Proxy Option) == "Maybe"
  assert $ show (Tagged 1 :: Tagged String) == "(Const 1)"
  assert $ case map (_ + 1) (Ignored 1 :: Ignored Int) of
    Ignored n -> n == 1
  assert $ Label (Proxy :: Proxy Int) == Label Proxy
  assert $ describe (Proxy :: Proxy Label) == "Proxy"
  log "Done"
