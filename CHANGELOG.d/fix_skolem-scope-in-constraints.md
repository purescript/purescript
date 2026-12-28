* Fix the internal error "unspecified skolem scope" when a type class constraint contains a `forall`

  The compiler crashed when the `forall` came from the type inside a newtype,
  from a superclass or from an instance context. For example, this code now
  compiles:

  ```purescript
  type Handler m = forall a. a -> m a

  newtype App m a = App (ReaderT (Handler m) m a)

  derive newtype instance Functor m => Functor (App m)
  ```
