* Use what compiler-solved constraints in a signature say about type variables

  A constraint such as `Add 1 (-1) lower` in a signature determines `lower`,
  but the compiler did not use this when it solved the constraints in the body.
  So this function was rejected, although its constraints are the same as those
  of `mkN`:

  ```purs
  mkN :: forall i lower. Add 1 (-1) lower => Compare i lower GT => Proxy i -> N

  mkN' :: forall i lower. Add 1 (-1) lower => Compare i lower GT => Proxy i -> N
  mkN' p = mkN p
  ```

  The same holds for the other classes that the compiler solves, for example
  `Prim.Symbol.Append` and `Prim.Row.Cons`.
