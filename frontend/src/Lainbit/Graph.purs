module Lainbit.Graph
  ( Node
  , Placed
  , Edge
  , Picture
  , picture
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), maybe)
import Data.String (toLower)
import Data.String.CodeUnits (length)
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Dom.Element (body, first)
import Web.DOM.Element as Element
import Web.HTML (window)
import Web.HTML.Window as Window
import Lainbit.Types (PageInfo)

type Node = { name :: String, width :: Number }

type Placed = { name :: String, width :: Number, x :: Number, y :: Number }

type Edge = { source :: Int, target :: Int }

type Picture = { nodes :: Array Placed, edges :: Array Edge, width :: Number, height :: Number }

foreign import simulate :: Number -> Array Node -> Array Edge -> Effect (Array Placed)

picture :: (String -> String) -> Array PageInfo -> Picture
picture title pages = unsafePerformEffect (place nodes edges)
  where
  links = do
    page <- pages
    link <- page.links
    case Array.findIndex (\p -> sameName p.name link) pages, Array.findIndex (\p -> p.name == page.name) pages of
      Just target, Just source | source /= target -> [ { source, target } ]
      _, _ -> []

  linked index = Array.any (\edge -> edge.source == index || edge.target == index) links

  shown = Array.filter (\entry -> not entry.page.journal || linked entry.index)
    (Array.mapWithIndex (\index page -> { index, page }) pages)

  nodes = map (\entry -> { name: entry.page.name, width: toNumber (length (title entry.page.name)) * 9.2 + 40.0 }) shown

  edges = Array.mapMaybe renumber links

  renumber edge = { source: _, target: _ } <$> position edge.source <*> position edge.target
  position index = Array.findIndex (\entry -> entry.index == index) shown

  sameName a b = toLower a == toLower b

place :: Array Node -> Array Edge -> Effect Picture
place nodes edges = do
  main <- body >>= maybe (pure Nothing) (first "main" <<< Element.toParentNode)
  space <- maybe (toNumber <$> (window >>= Window.innerWidth)) Element.clientWidth main
  let room = max 290.0 (space - 2.0 * padding)
  framed edges <$> simulate room nodes edges

framed :: Array Edge -> Array Placed -> Picture
framed edges placed =
  { nodes: map (\{ name, width, x, y } -> { name, width, x: x - left, y: y - top }) placed
  , edges
  , width: right - left
  , height: bottom - top
  }
  where
  left = foldl min 0.0 (map (\node -> node.x - node.width / 2.0) placed) - padding
  right = foldl max 0.0 (map (\node -> node.x + node.width / 2.0) placed) + padding
  top = foldl min 0.0 (map (\node -> node.y - nodeHeight / 2.0) placed) - padding
  bottom = foldl max 0.0 (map (\node -> node.y + nodeHeight / 2.0) placed) + padding

padding :: Number
padding = 20.0

nodeHeight :: Number
nodeHeight = 48.0
