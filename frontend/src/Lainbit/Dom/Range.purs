module Lainbit.Dom.Range
  ( Range
  , Spot
  , Chosen
  , new
  , around
  , aroundContents
  , endAt
  , box
  , isBefore
  , spotAt
  , chosen
  , clear
  ) where

import Prelude

import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Nullable (Nullable, toMaybe)
import Data.Traversable (for, traverse)
import Effect (Effect)
import Lainbit.Browser (Thing, call, find, get, page, run, thing)
import Web.DOM (Node)
import Web.DOM.Element as Element

newtype Range = Range Thing

type Spot = { node :: Node, offset :: Int }

type Chosen = { isCollapsed :: Boolean, anchor :: Maybe Spot, focus :: Maybe Spot }

new :: Effect Range
new = Range <$> (get "document" page >>= call "createRange" [])

around :: Node -> Int -> Int -> Range -> Effect Unit
around node start end (Range range) = do
  run "setStart" [ thing node, thing start ] range
  run "setEnd" [ thing node, thing end ] range

aroundContents :: Node -> Range -> Effect Unit
aroundContents node (Range range) = run "selectNodeContents" [ thing node ] range

endAt :: Spot -> Range -> Effect Unit
endAt { node, offset } (Range range) = run "setEnd" [ thing node, thing offset ] range

box :: Range -> Effect Element.DOMRect
box (Range range) = do
  boxes <- call "getClientRects" [] range
  found <- find "0" boxes
  maybe (call "getBoundingClientRect" [] range) pure found

isBefore :: Node -> Range -> Effect Boolean
isBefore node (Range range) = do
  side :: Int <- call "comparePoint" [ thing node, thing 0 ] range
  pure (side == 0)

spotAt :: { x :: Number, y :: Number } -> Effect (Maybe Spot)
spotAt { x, y } = do
  document <- get "document" page
  hasPosition <- isJust <$> (find "caretPositionFromPoint" document :: Effect (Maybe Thing))
  hasRange <- isJust <$> (find "caretRangeFromPoint" document :: Effect (Maybe Thing))
  if hasPosition then call "caretPositionFromPoint" [ thing x, thing y ] document >>= spotFrom "offsetNode" "offset"
  else if hasRange then call "caretRangeFromPoint" [ thing x, thing y ] document >>= spotFrom "startContainer" "startOffset"
  else pure Nothing

spotFrom :: String -> String -> Nullable Thing -> Effect (Maybe Spot)
spotFrom node offset found = for (toMaybe found) \spot -> { node: _, offset: _ } <$> get node spot <*> get offset spot

chosen :: Effect Chosen
chosen = do
  selection <- call "getSelection" [] page
  isCollapsed <- get "isCollapsed" selection
  anchor <- spotOf "anchorNode" "anchorOffset" selection
  focus <- spotOf "focusNode" "focusOffset" selection
  pure { isCollapsed, anchor, focus }
  where
  spotOf node offset selection = find node selection >>= traverse \found -> { node: found, offset: _ } <$> get offset selection

clear :: Effect Unit
clear = call "getSelection" [] page >>= run "removeAllRanges" []
