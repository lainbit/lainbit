module Lainbit.Stage
  ( open
  , travel
  , repaint
  , fold
  , Throw(..)
  , deal
  , petalsFrom
  , shower
  ) where

import Prelude

import Effect (Effect)

data Throw = Back | Away

foreign import open :: Effect Unit
foreign import travel :: Effect Unit -> Effect Unit
foreign import repaint :: Effect Unit -> Effect Unit
foreign import fold :: Effect Unit -> Effect Unit
foreign import dealImpl :: String -> Effect Unit -> Effect Unit
foreign import petalsFrom :: Effect Unit
foreign import shower :: Effect Unit

deal :: Throw -> Effect Unit -> Effect Unit
deal throw = dealImpl case throw of
  Back -> "is-back"
  Away -> "is-away"
