module Lainbit.Tree
  ( inside
  , parentOf
  , ancestors
  , roots
  , childrenOf
  , Family (..)
  , family
  , canMove
  , untitled
  , isUntitled
  , fresh
  , Target (..)
  , Placement (..)
  , place
  , Steps (..)
  , steps
  ) where

import Data.List (delete, elemIndex, find, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Notes (PageInfo (..), PageName, sameName)
import Lainbit.Search (simplify)
import Text.Read (readMaybe)

inside :: PageName -> Text
inside parent = "[[" <> parent <> "]]"

parentOf :: [PageInfo] -> PageInfo -> Maybe PageInfo
parentOf pages page = do
  value <- Map.lookup "dentro" page.properties
  name <- T.stripPrefix "[[" value >>= T.stripSuffix "]]"
  find (\p -> sameName p.name name && p.name /= page.name) pages

ancestors :: [PageInfo] -> PageName -> [PageInfo]
ancestors pages name = climb [] (named pages name)
  where
    climb found page = case page >>= parentOf pages of
      Just parent
        | parent.name /= name && parent.name `notElem` map (.name) found ->
            climb (parent : found) (Just parent)
      _ -> found

roots :: [PageInfo] -> [PageInfo]
roots pages = sorted (filter isRoot pages)
  where
    isRoot :: PageInfo -> Bool
    isRoot page = not page.journal && maybe True (\parent -> parent.journal || loops page) (parentOf pages page)

    loops :: PageInfo -> Bool
    loops page = any (\p -> parentName pages p == Just page.name) (ancestors pages page.name)

childrenOf :: [PageInfo] -> PageName -> [PageInfo]
childrenOf pages name = sorted (filter (\p -> parentName pages p == Just name) pages)

data Family = Family
  { top :: [PageInfo]
  , within :: Map PageName [PageInfo]
  }
  deriving stock (Show, Eq)

family :: [PageInfo] -> Family
family pages =
  Family
    { top = roots pages
    , within =
        sorted
          <$> Map.fromListWith (<>) [(name, [page]) | page <- pages, Just name <- [parentName pages page]]
    }

parentName :: [PageInfo] -> PageInfo -> Maybe PageName
parentName pages page = (.name) <$> parentOf pages page

named :: [PageInfo] -> PageName -> Maybe PageInfo
named pages name = find ((== name) . (.name)) pages

sorted :: [PageInfo] -> [PageInfo]
sorted = sortOn (\page -> (orderOf page, simplify page.name))

orderOf :: PageInfo -> Int
orderOf page = fromMaybe maxBound (Map.lookup "ordem" page.properties >>= readMaybe . T.unpack)

data Target = End | Above PageName | Within PageName | Below PageName
  deriving stock (Show, Eq)

data Placement = Placement
  { page :: PageName
  , parent :: Maybe PageName
  , siblings :: [PageName]
  }
  deriving stock (Show, Eq)

place :: [PageInfo] -> PageName -> Target -> Maybe Placement
place pages moved = \case
  End -> put Nothing (<> [moved])
  Within name -> put (Just name) (<> [moved])
  Above name -> beside name [moved, name]
  Below name -> beside name [name, moved]
  where
    beside name pair
      | name == moved = Nothing
      | otherwise =
          put
            (named pages name >>= parentName pages)
            (concatMap (\other -> if other == name then pair else [other]))

    put parent arranged
      | maybe True (canMove pages moved) parent =
          Just
            Placement
              { page = moved
              , parent = parent
              , siblings = arranged (delete moved (map (.name) (maybe (roots pages) (childrenOf pages) parent)))
              }
      | otherwise = Nothing

data Steps = Steps
  { up :: Maybe Target
  , down :: Maybe Target
  , inward :: Maybe Target
  , outward :: Maybe Target
  }
  deriving stock (Show, Eq)

steps :: [PageInfo] -> PageInfo -> Steps
steps pages page =
  Steps
    { up = Above <$> previous
    , down = Below <$> next
    , inward = Within <$> previous
    , outward = Below <$> parent
    }
  where
    parent = parentName pages page
    siblings = map (.name) (maybe (roots pages) (childrenOf pages) parent)
    position = elemIndex page.name siblings
    previous = position >>= \index -> if index == 0 then Nothing else listToMaybe (drop (index - 1) siblings)
    next = position >>= \index -> listToMaybe (drop (index + 1) siblings)

canMove :: [PageInfo] -> PageName -> PageName -> Bool
canMove pages name target = name /= target && name `notElem` map (.name) (ancestors pages target)

untitled :: [PageInfo] -> PageName
untitled = fresh blankName

isUntitled :: PageName -> Bool
isUntitled = T.isPrefixOf blankName

blankName :: Text
blankName = "Sem título"

fresh :: Text -> [PageInfo] -> PageName
fresh base pages = fromMaybe base (find isFree candidates)
  where
    isFree name = simplify name `notElem` map (simplify . (.name)) pages
    candidates = base : [base <> " " <> T.pack (show n) | n <- [2 .. length pages + 2]]
