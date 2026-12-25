module Lainbit.Mobile.Notebook
  ( Notebook (..)
  , empty
  , gather
  , sheet
  , tell
  , typing
  , picked
  , rest
  , knowing
  ) where

import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Document (Row (..))
import Lainbit.Editor (Effect, Field (..), Msg (..), Range (..))
import Lainbit.Editor qualified as Editor
import Lainbit.Format qualified as Format
import Lainbit.Notes (Page (..), PageName)
import Lainbit.Outline (Block)

data Notebook = Notebook
  { today :: PageName
  , sheets :: Map PageName Editor.Model
  , front :: Maybe PageName
  , range :: Range
  }

empty :: PageName -> Notebook
empty today = gather today []

gather :: PageName -> [Page] -> Notebook
gather today pages =
  Notebook
    { today
    , sheets = Map.fromList [(page.name, opened today names page.blocks) | page <- pages]
    , front = Nothing
    , range = Range 0 0
    }
  where
    names = map (.name) pages

opened :: PageName -> [PageName] -> [Block] -> Editor.Model
opened today names blocks = (Editor.open today names blocks) {Editor.captures = True, Editor.grids = True}

sheet :: PageName -> Notebook -> Editor.Model
sheet name book = fromMaybe (opened book.today [] []) (Map.lookup name book.sheets)

tell :: PageName -> [Msg] -> Notebook -> (Notebook, [Effect])
tell name msgs book = (written {range = maybe book.range (atCaret . snd) (Editor.activeField after)}, effects)
  where
    (after, effects) = foldl' step (sheet name book, []) msgs
    step (model, done) msg = (<>) done <$> Editor.update msg model
    written
      | Editor.engaged after =
          book {sheets = Map.insert name after (Map.map Editor.quiet book.sheets), front = Just name}
      | otherwise = book {sheets = Map.insert name after book.sheets}
    atCaret field = Range field.cursor field.cursor

typing :: Editor.Model -> Text -> Int -> [Msg]
typing model content at = case T.splitOn "\n" content of
  pieces@(first : second : others)
    | inGrid, not (null others) -> let flat = T.unwords pieces in [Type flat (T.length flat)]
    | not inCode ->
        if null others
          then
            [ Type (first <> second) (T.length first)
            , Break (Range (T.length first) (T.length first))
            ]
          else [Type first (T.length first), Paste (T.intercalate "\n" (second : others))]
  _ -> [Type content at]
  where
    inGrid = isJust (Editor.focusedGrid model)
    inCode = maybe False (Format.isCode . (.text)) (Editor.focusedRow model)

picked :: Int -> Int -> Notebook -> Notebook
picked start end book = book {range = Range start end}

rest :: Notebook -> Notebook
rest book = book {sheets = Map.map Editor.quiet book.sheets, front = Nothing}

knowing :: [Page] -> Notebook -> Notebook
knowing pages book = book {sheets = Map.union (Map.map (fst . Editor.update (SetPages names)) book.sheets) added}
  where
    names = map (.name) pages
    added = (gather book.today pages).sheets
