* Add `derive newtype` clauses and deriving via (#4609 by @i-am-the-slime, based on #3824 by @kl0tl)

  Attached `derive` clauses now accept the `newtype` strategy, and both
  attached clauses and standalone declarations can derive an instance via a
  representationally equal type, reusing that type's instance:

  ```purescript
  newtype Score = Score Int
    derive newtype (Eq, Ord, Show)
    derive (Semigroup, Monoid) via (Additive Int)

  newtype Priority = Priority Int

  derive instance Eq Priority
  derive via (Down Int) instance Ord Priority
  ```

  As with `derive newtype`, the via type stands in for the last argument of
  the class. The class members are taken from the via type's instance and must
  be `Coercible` to the members of the derived instance, so the constructors
  of any newtypes involved must be in scope. Superclass instances are the
  instance type's own: a `Monoid` derived via `Additive Int` uses the type's
  own `Semigroup` instance. `via` is not a reserved word.
