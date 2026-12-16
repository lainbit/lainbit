module Lainbit.Dom.Field (Field, fieldOf, select, isBackward, insert, deleteSelected) where

import Prelude

import Control.Alt ((<|>))
import Data.Foldable (for_)
import Data.Maybe (Maybe, maybe)
import Data.Traversable (for)
import Effect (Effect)
import Lainbit.Browser (get, page, run, thing)
import Web.DOM (Element)
import Web.HTML.HTMLInputElement as Input
import Web.HTML.HTMLTextAreaElement as Area

type Field = { value :: String, start :: Int, end :: Int }

type Access = { value :: Effect String, start :: Effect Int, end :: Effect Int, direction :: Effect String, select :: Int -> Int -> Effect Unit }

accessOf :: Element -> Maybe Access
accessOf element = area <|> input
  where
  area = Area.fromElement element <#> \found ->
    { value: Area.value found, start: Area.selectionStart found, end: Area.selectionEnd found, direction: Area.selectionDirection found, select: \from to -> Area.setSelectionRange from to "none" found }
  input = Input.fromElement element <#> \found ->
    { value: Input.value found, start: Input.selectionStart found, end: Input.selectionEnd found, direction: Input.selectionDirection found, select: \from to -> Input.setSelectionRange from to "none" found }

fieldOf :: Element -> Effect (Maybe Field)
fieldOf element = for (accessOf element) \access -> { value: _, start: _, end: _ } <$> access.value <*> access.start <*> access.end

select :: Int -> Int -> Element -> Effect Unit
select start end element = for_ (accessOf element) \access -> access.select start end

isBackward :: Element -> Effect Boolean
isBackward element = maybe (pure false) (map (eq "backward") <<< _.direction) (accessOf element)

insert :: String -> Effect Unit
insert text = get "document" page >>= run "execCommand" [ thing "insertText", thing false, thing text ]

deleteSelected :: Effect Unit
deleteSelected = get "document" page >>= run "execCommand" [ thing "delete" ]
