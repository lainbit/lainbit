module Lainbit.View.Select.Typing
  ( remember
  , pendingText
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (traverse_)
import Data.Maybe (Maybe(..))
import Data.String (toCodePointArray)
import Data.String.CodeUnits (take)
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Timer (TimeoutId, clearTimeout, setTimeout)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Search (fold)

typed :: Ref String
typed = unsafePerformEffect (Ref.new "")

forgetting :: Ref (Maybe TimeoutId)
forgetting = unsafePerformEffect (Ref.new Nothing)

pendingText :: Effect String
pendingText = Ref.read typed

remember :: String -> Effect { text :: String, advances :: Boolean }
remember letter = do
  Ref.read forgetting >>= traverse_ clearTimeout
  setTimeout 700 (Ref.write "" typed) >>= \timer -> Ref.write (Just timer) forgetting
  text <- Ref.modify (_ <> fold letter) typed
  let isRepeated = Array.length (Array.nub (toCodePointArray text)) == 1
  pure { text: if isRepeated then take 1 text else text, advances: isRepeated }
