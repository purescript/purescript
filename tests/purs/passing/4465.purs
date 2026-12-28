module Main where

import Prelude

import Data.Tuple (Tuple(..), fst)
import Effect.Console (log)
import Test.Assert (assertEqual)

newtype ReaderT :: Type -> (Type -> Type) -> Type -> Type
newtype ReaderT r m a = ReaderT (r -> m a)

instance Functor m => Functor (ReaderT r m) where
  map f (ReaderT g) = ReaderT \r -> map f (g r)

newtype Box a = Box a

instance Functor Box where
  map f (Box a) = Box (f a)

-- A quantified type inside a newtype

type ExternalStateContext s m = forall a. (s -> Tuple a s) -> m a

newtype ExternalStateT s m a = ExternalStateT (ReaderT (ExternalStateContext s m) m a)

derive newtype instance Functor m => Functor (ExternalStateT s m)

state :: forall s m a. (s -> Tuple a s) -> ExternalStateT s m a
state f = ExternalStateT (ReaderT \(mkState :: ExternalStateContext s m) -> mkState f)

runWith :: forall s a. s -> ExternalStateT s Box a -> a
runWith s (ExternalStateT (ReaderT g)) = unbox (g \f -> Box (fst (f s)))
  where
  unbox (Box a) = a

newtype Inline m a = Inline (ReaderT (forall b. b -> m b) m a)

derive newtype instance Functor m => Functor (Inline m)

-- A quantified type in a superclass

type Id = forall a. a -> a

class Functor (ReaderT Id m) <= Superclass m where
  superclass :: m Int -> Int

instance Superclass Box where
  superclass (Box a) = a

-- A quantified type in the context of an instance

class Context a where
  context :: a -> Int

newtype Wrap :: (Type -> Type) -> Type
newtype Wrap m = Wrap Int

instance Functor (ReaderT Id m) => Context (Wrap m) where
  context (Wrap a) = a

main = do
  assertEqual { actual: runWith 1 (map (_ + 1) (state \s -> Tuple s s)), expected: 2 }
  assertEqual { actual: superclass (Box 3), expected: 3 }
  assertEqual { actual: context (Wrap 4 :: Wrap Box), expected: 4 }
  log "Done"
