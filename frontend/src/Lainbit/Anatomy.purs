module Lainbit.Anatomy (Viewer, Part, mount, hide, isolate, map, mark, face, name, parts, hints, judge, show, select, travel, dispose) where

import Prelude

import Control.Promise (Promise, toAffE)
import Effect (Effect)
import Effect.Aff (Aff)
import Lainbit.Anatomy.Micro (Micro, micro)
import Web.DOM (Element)

foreign import data Viewer :: Type

type Part = { id :: String, kind :: String, name :: String, quiz :: Boolean, system :: String }

foreign import mapImpl :: Viewer -> Boolean -> String -> Effect Unit

foreign import markImpl :: Viewer -> Array String -> Effect Unit

foreign import faceImpl :: Viewer -> Boolean -> Effect Unit

foreign import hideImpl :: Viewer -> Array String -> Effect Unit

foreign import isolateImpl :: Viewer -> Array String -> Effect Unit

foreign import nameImpl :: Viewer -> String -> String -> Effect Unit

foreign import partsImpl :: Viewer -> Array Part

foreign import hintsImpl :: Viewer -> Boolean -> Effect Unit

foreign import judgeImpl :: Viewer -> Array String -> Array String -> Effect Unit

foreign import mountImpl :: Element -> (String -> Effect Unit) -> Micro -> Effect (Promise Viewer)

foreign import showImpl :: Viewer -> Array String -> Effect Unit

foreign import selectImpl :: Viewer -> String -> Effect Unit

foreign import travelImpl :: Viewer -> Int -> Effect Unit

foreign import disposeImpl :: Viewer -> Effect Unit

mount :: Element -> (String -> Effect Unit) -> Aff Viewer
mount element pick = toAffE (mountImpl element pick micro)

show :: Viewer -> Array String -> Effect Unit
show = showImpl

select :: Viewer -> String -> Effect Unit
select = selectImpl

travel :: Viewer -> Int -> Effect Unit
travel = travelImpl

map :: Viewer -> Boolean -> String -> Effect Unit
map = mapImpl

mark :: Viewer -> Array String -> Effect Unit
mark = markImpl

face :: Viewer -> Boolean -> Effect Unit
face = faceImpl

hide :: Viewer -> Array String -> Effect Unit
hide = hideImpl

isolate :: Viewer -> Array String -> Effect Unit
isolate = isolateImpl

name :: Viewer -> String -> String -> Effect Unit
name = nameImpl

parts :: Viewer -> Array Part
parts = partsImpl

hints :: Viewer -> Boolean -> Effect Unit
hints = hintsImpl

judge :: Viewer -> Array String -> Array String -> Effect Unit
judge = judgeImpl

dispose :: Viewer -> Effect Unit
dispose = disposeImpl
