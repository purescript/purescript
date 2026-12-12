-- @shouldFailWith TypesDoNotUnify
module Main where

import Prelude

data Tag a = Tag

type role Tag nominal

class Tagged a where
  tag :: Tag a

instance Tagged Int where
  tag = Tag

newtype Age = Age Int

derive via Int instance Tagged Age
