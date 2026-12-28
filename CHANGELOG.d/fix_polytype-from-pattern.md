* Instantiate the polytype of a variable from a pattern

  A variable from a pattern can have a polymorphic type, for example when it is
  a field of a record. The compiler did not instantiate that type when the
  variable was checked against another type, so this program failed:

  ```purs
  example :: { foo :: forall a. a -> a } -> Int
  example { foo } = foo $ 1
  ```
