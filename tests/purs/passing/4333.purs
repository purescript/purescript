module Main where

import Prelude

import Data.Reflectable (class Reflectable, reflectType)
import Effect.Console (log)
import Prim.Int (class Add, class Compare, class Mul, class ToString)
import Prim.Ordering (GT, LT)
import Prim.Symbol (class Append)
import Type.Proxy (Proxy(..))

-- | Valid bounds are between 1 and 5
newtype N = N Int

type MinN :: Int
type MinN = 1

type MaxN :: Int
type MaxN = 5

mkN
  :: forall i lower upper
   . Reflectable i Int
  => Add MinN (-1) lower
  => Compare i lower GT
  => Add MaxN 1 upper
  => Compare i upper LT
  => Proxy i
  -> N
mkN p = N $ reflectType p

data Something = Something N Int

mkSomething
  :: forall i lower upper
   . Reflectable i Int
  => Add MinN (-1) lower
  => Compare i lower GT
  => Add MaxN 1 upper
  => Compare i upper LT
  => Proxy i
  -> Int
  -> Something
mkSomething p i = Something (mkN p) i

something :: Something
something = mkSomething (Proxy :: Proxy 3) 1

-- `two` is only known after `one`, and `one` comes last
chain :: forall i one two. Compare i two GT => Mul one 2 two => Add 0 1 one => Proxy i -> Unit
chain _ = unit

chain' :: forall i one two. Compare i two GT => Mul one 2 two => Add 0 1 one => Proxy i -> Unit
chain' p = chain p

-- Not only `Compare` and not only integers
class Foo :: Symbol -> Constraint
class Foo s

foo :: forall n s t. Add 1 2 n => ToString n s => Append "a" s t => Foo t => Unit
foo = unit

foo' :: forall n s t. Add 1 2 n => ToString n s => Append "a" s t => Foo t => Unit
foo' = foo

-- The wanted constraint contains the variable that the given determines
add :: forall i n. Add 1 2 n => Compare i n GT => Proxy i -> Proxy n -> Unit
add _ _ = unit

add' :: forall i n. Add 1 2 n => Compare i n GT => Proxy i -> Proxy n -> Unit
add' i n = add i n

-- Only one of the two signatures computes the bound
literal :: forall i. Compare i 3 GT => Proxy i -> Unit
literal _ = unit

literal' :: forall i n. Add 1 2 n => Compare i n GT => Proxy i -> Unit
literal' i = literal i

-- The given for `n` must not hide its value from other constraints
lesser :: forall n. Add 1 2 n => Compare 2 n LT => Proxy n -> Unit
lesser _ = unit

lesser' :: forall n. Add 1 2 n => Proxy n -> Unit
lesser' _ = lesser (Proxy :: Proxy 3)

main = log "Done"
