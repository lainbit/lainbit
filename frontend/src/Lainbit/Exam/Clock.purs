module Lainbit.Exam.Clock
  ( Clock
  , current
  , start
  , toggle
  , stop
  , listen
  , face
  ) where

import Prelude

import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe)
import Data.String (length)
import Effect (Effect)

type Clock = { label :: String, href :: String, left :: Int, total :: Int, running :: Boolean }

foreign import currentImpl :: Effect (Nullable Clock)
foreign import start :: String -> String -> Int -> Effect Unit
foreign import toggle :: Effect Unit
foreign import stop :: Effect Unit
foreign import listen :: Effect Unit -> Effect (Effect Unit)

current :: Effect (Maybe Clock)
current = toMaybe <$> currentImpl

face :: Int -> String
face seconds = show (seconds / 60) <> ":" <> padded (seconds `mod` 60)
  where
  padded number = if length (show number) == 1 then "0" <> show number else show number
