module Lainbit.Focus (Focus, only, courses, decode, encode, settingKey, studies, toggle) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), joinWith, split)
import Data.Traversable (traverse)
import Lainbit.Types (Course(..))

newtype Focus = Focus (Array Course)

derive instance Eq Focus

settingKey :: String
settingKey = "focus"

order :: Array Course
order = [ Enem, Computing, CivilService ]

only :: Course -> Focus
only course = Focus [ course ]

courses :: Focus -> Array Course
courses (Focus chosen) = chosen

encode :: Focus -> String
encode (Focus chosen)
  | chosen == [ Enem, Computing ] = "both"
  | otherwise = joinWith "," (map name chosen)
      where
      name = case _ of
        Enem -> "exam"
        Computing -> "computing"
        CivilService -> "civil-service"

decode :: String -> Maybe Focus
decode = case _ of
  "both" -> Just (Focus [ Enem, Computing ])
  text -> traverse course (split (Pattern ",") text) >>= \chosen ->
    if Array.null chosen then Nothing else Just (arranged chosen)
  where
  course = case _ of
    "exam" -> Just Enem
    "computing" -> Just Computing
    "civil-service" -> Just CivilService
    _ -> Nothing

arranged :: Array Course -> Focus
arranged chosen = Focus (Array.filter (\c -> Array.elem c chosen) order)

studies :: Focus -> Course -> Boolean
studies (Focus chosen) course = Array.elem course chosen

toggle :: Course -> Focus -> Focus
toggle course (Focus chosen)
  | chosen == [ course ] = Focus chosen
  | Array.elem course chosen = Focus (Array.delete course chosen)
  | otherwise = arranged (Array.snoc chosen course)
