module Lainbit.Graph
  ( Node
  , Placed
  , Edge
  , Picture
  , picture
  ) where

import Prelude

import Data.Array as Array
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.String (toLower)
import Data.String.CodeUnits (length)
import Lainbit.Types (PageInfo)

type Node = { name :: String, width :: Number }

type Placed = { name :: String, width :: Number, x :: Number, y :: Number }

type Edge = { source :: Int, target :: Int }

type Picture = { nodes :: Array Placed, edges :: Array Edge, width :: Number, height :: Number }

foreign import place :: Array Node -> Array Edge -> Picture

picture :: (String -> String) -> Array PageInfo -> Picture
picture title pages = place nodes edges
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
