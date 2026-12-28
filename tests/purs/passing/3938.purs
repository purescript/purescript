module Main where

import Prelude

import Effect (Effect)
import Effect.Console (log)
import Test.Assert (assertEqual)

data Box a = Box a

unBox :: forall a. Box a -> a
unBox (Box a) = a

type Id = forall a. a -> a
type Shown = forall a. Show a => a -> String

rank2 :: (forall a. a -> a) -> Int
rank2 f = f 1

fieldAsRank2Argument :: { id :: Id } -> Int
fieldAsRank2Argument { id } = rank2 id

fieldWithSignature :: { id :: Id } -> Int
fieldWithSignature { id } = id' 1
  where
  id' = id :: forall a. a -> a

fieldAsArgument :: { foo :: Id, bar :: Id } -> Int
fieldAsArgument { foo, bar } = bar $ foo 1

fieldWithConstraint :: { shown :: Shown } -> String
fieldWithConstraint { shown } = shown $ 1

constructorArgument :: Box Shown -> String
constructorArgument (Box shown) = shown $ 1

resultOfApplication :: Box Shown -> String
resultOfApplication box = unBox box $ 1

-- These functions use a polytype at two types. This works because a variable
-- without a signature keeps the polytype that comes from the pattern.
accessorAtTwoTypes :: Box { shown :: Shown } -> String
accessorAtTwoTypes (Box api) =
  let shown = api.shown
  in shown 1 <> shown true

fieldAtTwoTypes :: { shown :: Shown } -> String
fieldAtTwoTypes { shown } =
  let api = { shown }
  in api.shown 1 <> api.shown true

boxedShow :: Box Shown
boxedShow = (Box :: Shown -> Box Shown) show

boxedApi :: Box { shown :: Shown }
boxedApi = (Box :: { shown :: Shown } -> Box { shown :: Shown }) { shown: show }

main :: Effect Unit
main = do
  assertEqual { expected: 1, actual: fieldAsRank2Argument { id: \a -> a } }
  assertEqual { expected: 1, actual: fieldWithSignature { id: \a -> a } }
  assertEqual { expected: 1, actual: fieldAsArgument { foo: \a -> a, bar: \a -> a } }
  assertEqual { expected: "1", actual: fieldWithConstraint { shown: show } }
  assertEqual { expected: "1", actual: constructorArgument boxedShow }
  assertEqual { expected: "1", actual: resultOfApplication boxedShow }
  assertEqual { expected: "1true", actual: accessorAtTwoTypes boxedApi }
  assertEqual { expected: "1true", actual: fieldAtTwoTypes { shown: show } }
  log "Done"
