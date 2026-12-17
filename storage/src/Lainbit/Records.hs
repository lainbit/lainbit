module Lainbit.Records
  ( saveNote
  , renameNote
  , reviseProgress
  ) where

import Control.Monad (void, when)
import Data.Foldable (for_)
import Data.List (find)
import Data.Time.Calendar (Day)
import Lainbit.Notes (Page (..), PageName, cardPrefix, isJournal, relink, sameName)
import Lainbit.Outline (Block, normalize)
import Lainbit.Progress (Progress)
import Lainbit.Progress qualified as Progress
import Lainbit.Store (Store, loadPages, loadProgress, renamePage, savePage, saveProgress)

saveNote :: Store -> Day -> PageName -> [Block] -> IO (Page, Progress)
saveNote store today requested blocks = do
  name <- savePage store requested saved
  progress <- reviseProgress store (Progress.recordNote today)
  pure (Page {name = name, blocks = saved}, progress)
  where
    saved = normalize blocks

renameNote :: Store -> PageName -> PageName -> IO (Maybe Progress)
renameNote store old new = do
  pages <- loadPages store
  let others = filter (not . sameName old . (.name)) pages
      isTaken = any (sameName new . (.name)) others
  case find (sameName old . (.name)) pages of
    Just current | not isTaken && not (isJournal new) && not (isJournal current.name) -> do
      let follow = relink current.name new
      renamePage store current.name new
      for_ others $ \page -> do
        let followed = follow page
        when (followed /= page) (void (savePage store followed.name followed.blocks))
      _ <- savePage store new (follow current).blocks
      Just <$> reviseProgress store (Progress.renameCards (cardPrefix current.name) (cardPrefix new))
    _ -> pure Nothing

reviseProgress :: Store -> (Progress -> Progress) -> IO Progress
reviseProgress store change = do
  previous <- loadProgress store
  let revised = change previous
  when (revised /= previous) (saveProgress store revised)
  pure revised
