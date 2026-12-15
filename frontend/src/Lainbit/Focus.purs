module Lainbit.Focus (Focus(..), decode, encode, settingKey, studies, toggle) where

import Prelude

import Data.Maybe (Maybe(..))
import Lainbit.Types (Course(..))

data Focus = Only Course | Both

derive instance Eq Focus

settingKey :: String
settingKey = "focus"

encode :: Focus -> String
encode = case _ of
  Only Enem -> "exam"
  Only Computing -> "computing"
  Both -> "both"

decode :: String -> Maybe Focus
decode = case _ of
  "exam" -> Just (Only Enem)
  "computing" -> Just (Only Computing)
  "both" -> Just Both
  _ -> Nothing

studies :: Focus -> Course -> Boolean
studies focus course = focus == Both || focus == Only course

toggle :: Course -> Focus -> Focus
toggle course = case _ of
  Both -> Only (other course)
  Only kept
    | kept == course -> Only kept
    | otherwise -> Both
  where
  other Enem = Computing
  other Computing = Enem
