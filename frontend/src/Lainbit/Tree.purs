module Lainbit.Tree
  ( parentOf
  , inside
  , roots
  , childrenOf
  , ancestors
  , canMove
  , untitled
  , fresh
  , Target(..)
  , Placement
  , place
  , Steps
  , steps
  ) where

import Prelude

import Data.Array as Array
import Data.Int (fromString)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), stripPrefix, stripSuffix, toLower)
import Lainbit.Properties as Properties
import Lainbit.Search (simplify)
import Lainbit.Types (PageInfo)
import Lainbit.Words.Syntax (words)

inside :: String -> String
inside parent = "[[" <> parent <> "]]"

parentOf :: Array PageInfo -> PageInfo -> Maybe PageInfo
parentOf pages page = do
  value <- Properties.lookup Properties.Parent page.properties
  name <- stripPrefix (Pattern "[[") value >>= stripSuffix (Pattern "]]")
  Array.find (\p -> toLower p.name == toLower name && p.name /= page.name) pages

ancestors :: Array PageInfo -> String -> Array PageInfo
ancestors pages name = go [] (Array.find (\p -> p.name == name) pages)
  where
  go found page = case page >>= parentOf pages of
    Just parent | parent.name /= name && not (Array.any (\p -> p.name == parent.name) found) ->
      go (Array.cons parent found) (Just parent)
    _ -> found

roots :: Array PageInfo -> Array PageInfo
roots pages = sorted (Array.filter isRoot pages)
  where
  isRoot page = not page.journal && maybe true (\parent -> parent.journal || loops page) (parentOf pages page)
  loops page = Array.any (\p -> map _.name (parentOf pages p) == Just page.name) (ancestors pages page.name)

childrenOf :: Array PageInfo -> String -> Array PageInfo
childrenOf pages name = sorted (Array.filter (\p -> map _.name (parentOf pages p) == Just name) pages)

sorted :: Array PageInfo -> Array PageInfo
sorted = Array.sortWith order <<< Array.sortWith (simplify <<< _.name)
  where
  order page = fromMaybe top (Properties.lookup Properties.Order page.properties >>= fromString)

data Target = End | Above String | Within String | Below String

derive instance Eq Target

type Placement = { page :: String, parent :: Maybe String, siblings :: Array String }

place :: Array PageInfo -> String -> Target -> Maybe Placement
place pages page = case _ of
  End -> put Nothing (\others -> Array.snoc others page)
  Within name -> put (Just name) (\others -> Array.snoc others page)
  Above name -> beside name [ page, name ]
  Below name -> beside name [ name, page ]
  where
  beside name pair
    | name == page = Nothing
    | otherwise = put (_.name <$> (Array.find (\p -> p.name == name) pages >>= parentOf pages))
        (Array.concatMap \other -> if other == name then pair else [ other ])

  put parent arrangeAmong
    | maybe true (canMove pages page) parent =
        Just { page, parent, siblings: arrangeAmong (Array.delete page (map _.name (maybe (roots pages) (childrenOf pages) parent))) }
    | otherwise = Nothing

type Steps = { up :: Maybe Target, down :: Maybe Target, inward :: Maybe Target, outward :: Maybe Target }

steps :: Array PageInfo -> PageInfo -> Steps
steps pages page = { up: Above <$> previous, down: Below <$> next, inward: Within <$> previous, outward: Below <<< _.name <$> parent }
  where
  parent = parentOf pages page
  siblings = map _.name (maybe (roots pages) (childrenOf pages <<< _.name) parent)
  position = Array.elemIndex page.name siblings
  previous = position >>= \index -> Array.index siblings (index - 1)
  next = position >>= \index -> Array.index siblings (index + 1)

canMove :: Array PageInfo -> String -> String -> Boolean
canMove pages name target = name /= target && not (Array.any (\p -> p.name == name) (ancestors pages target))

untitled :: Array PageInfo -> String
untitled = fresh words.untitled

fresh :: String -> Array PageInfo -> String
fresh base pages = fromMaybe base (Array.find (\name -> not (Array.any (\p -> simplify p.name == simplify name) pages)) names)
  where
  names = Array.cons base (map (\n -> base <> " " <> show n) (Array.range 2 (Array.length pages + 2)))
