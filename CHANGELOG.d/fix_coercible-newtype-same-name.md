* Check the module of a newtype when solving `Coercible` constraints

  Importing the constructor of a newtype no longer allows coercing a newtype with the same name from another module, and no longer causes a false `UnusedDctorImport` warning when both are coerced.

  ```purs
  import A (T) as A
  import B (T(..)) as B
  import Safe.Coerce (coerce)

  -- This now fails, because the constructor of `A.T` is not imported.
  fromAT :: A.T -> String
  fromAT = coerce
  ```
