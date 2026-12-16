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

import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Web.DOM (Node)
import Web.DOM.Element as Element

foreign import data Range :: Type

type Spot = { node :: Node, offset :: Int }

type Chosen = { isCollapsed :: Boolean, anchor :: Maybe Spot, focus :: Maybe Spot }

foreign import create :: Effect Range

foreign import setStart :: Node -> Int -> Range -> Effect Unit

foreign import setEnd :: Node -> Int -> Range -> Effect Unit

foreign import aroundContents :: Node -> Range -> Effect Unit

foreign import box :: Range -> Effect Element.DOMRect

foreign import isBefore :: Node -> Range -> Effect Boolean

foreign import spotAtImpl :: Number -> Number -> Effect (Nullable Spot)

foreign import chosenImpl :: Effect { isCollapsed :: Boolean, anchorNode :: Nullable Node, anchorOffset :: Int, focusNode :: Nullable Node, focusOffset :: Int }

foreign import clear :: Effect Unit

new :: Effect Range
new = create

around :: Node -> Int -> Int -> Range -> Effect Unit
around node start end range = do
  setStart node start range
  setEnd node end range

endAt :: Spot -> Range -> Effect Unit
endAt { node, offset } = setEnd node offset

spotAt :: { x :: Number, y :: Number } -> Effect (Maybe Spot)
spotAt { x, y } = toMaybe <$> spotAtImpl x y

chosen :: Effect Chosen
chosen = do
  selection <- chosenImpl
  pure
    { isCollapsed: selection.isCollapsed
    , anchor: toMaybe selection.anchorNode <#> \node -> { node, offset: selection.anchorOffset }
    , focus: toMaybe selection.focusNode <#> \node -> { node, offset: selection.focusOffset }
    }
