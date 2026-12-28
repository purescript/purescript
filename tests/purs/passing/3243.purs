module Main where

import Prelude

import Data.Symbol (class IsSymbol, reflectSymbol)
import Effect.Console (log)
import Prim.Row (class Cons, class Lacks)
import Record.Unsafe (unsafeGet, unsafeSet)
import Type.Proxy (Proxy(..))

insert
  :: forall l a r1 r2
   . IsSymbol l
  => Lacks l r1
  => Cons l a r1 r2
  => Proxy l
  -> a
  -> Record r1
  -> Record r2
insert l = unsafeSet (reflectSymbol l)

get :: forall l a r1 r2. IsSymbol l => Cons l a r1 r2 => Proxy l -> Record r2 -> a
get l = unsafeGet (reflectSymbol l)

addField
  :: forall r1 r2
   . Lacks "field" r1
  => Cons "field" Boolean r1 r2
  => Record r1
  -> Record r2
addField = insert (Proxy :: _ "field") true

getInner
  :: forall r1 r2 r3
   . Cons "a" Int r1 r2
  => Cons "b" String r2 r3
  => Record r3
  -> Int
getInner = get (Proxy :: _ "a")

class IsSymbol sym <= Rel t sym where
  rel
    :: forall r
     . Cons sym t () r
    => Lacks sym (() :: Row Type)
    => Proxy sym
    -> t
    -> Record r

instance Rel Int "test" where
  rel sym p = insert sym p {}

main = do
  let
    r = addField { a: 1 }
    s = rel (Proxy :: _ "test") 2
  when (r.field && r.a == 1 && s.test == 2 && getInner { a: 3, b: "" } == 3) $ log "Done"
