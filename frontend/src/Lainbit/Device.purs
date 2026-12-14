module Lainbit.Device
  ( active
  , request
  , backup
  , bringBack
  ) where

import Prelude

import Control.Promise (Promise)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Effect.Uncurried (EffectFn3)
import Lainbit.Memory as Memory
import Lainbit.Types (Memory, gradeNamed)

type Reviewer = String -> Int -> Nullable Memory -> Memory.Outcome

foreign import active :: Boolean
foreign import requestWith :: Reviewer -> EffectFn3 String String (Nullable String) (Promise String)
foreign import backup :: Effect String
foreign import bringBack :: String -> Effect Unit

request :: EffectFn3 String String (Nullable String) (Promise String)
request = requestWith \grade elapsed memory -> Memory.review (gradeNamed grade) elapsed (toMaybe memory)
