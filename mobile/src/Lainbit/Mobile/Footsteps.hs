module Lainbit.Mobile.Footsteps
  ( load
  , freshen
  , moment
  , remember
  , keepStudy
  , keepSettings
  , replanning
  ) where

import Control.Exception (IOException, try)
import Control.Monad (void, when)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time.Calendar (Day)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..), getZonedTime, zonedTimeToLocalTime)
import Lainbit.Calendar (nameOf)
import Lainbit.Exam qualified as Exam
import Lainbit.Mobile.Model
import Lainbit.Mobile.Notebook qualified as Notebook
import Lainbit.Mobile.Session
import Lainbit.Mobile.Settings (Settings (..), Start (..), standard)
import Lainbit.Notes (PageName)
import Lainbit.Store (exclusively, loadExam, loadPages, loadProgress, openStore, saveExam)
import Lainbit.Study qualified as Study
import Native.Runtime (Device (..))
import Text.Read (readMaybe)

data Saved = Saved Int [(Text, Text)] [(Text, Watch)]
  deriving stock (Show, Read)

data Footsteps = Footsteps [PageName] [PageName] Bool
  deriving stock (Show, Read)

load :: Device -> IO Model
load device = do
  store <- openStore folder
  progress <- loadProgress store
  exam <- loadExam store
  Saved pace teachers watches <- recalled fresh (saved folder)
  Footsteps recent opened folded <- recalled (Footsteps [] [] False) (footsteps folder)
  settings <- recalled standard (preferences folder)
  (today, _) <- moment
  freshen
    (open device.window (Just store) today progress)
      { recent
      , exam
      , opened = Set.fromList opened
      , folded
      , settings
      , screens = [beginning settings.start]
      , folder
      , pace
      , teachers = Map.fromList teachers
      , watches = Map.fromList watches
      }
  where
    folder = device.folder

beginning :: Start -> Screen
beginning = \case
  OnJournal -> Journal
  OnPages -> Library
  OnCourse -> Course

recalled :: Read a => a -> FilePath -> IO a
recalled usual path = do
  found <- try (TIO.readFile path) :: IO (Either IOException Text)
  pure (either (const usual) (fromMaybe usual . readMaybe . T.unpack) found)

stored :: Show a => FilePath -> a -> IO ()
stored path content = void (try (TIO.writeFile path (T.pack (show content))) :: IO (Either IOException ()))

moment :: IO (Day, Int)
moment = do
  now <- zonedTimeToLocalTime <$> getZonedTime
  pure (localDay now, todHour (localTimeOfDay now))

freshen :: Model -> IO Model
freshen model = do
  (today, hour) <- moment
  pages <- maybe (pure model.pages) (\store -> exclusively store (loadPages store)) model.store
  replanning
    (Exam.wake today model.progress)
    model
      { today
      , hour
      , pages
      , notebook = Notebook.gather (nameOf today) pages
      , session = begin (Study.planFor today model.progress pages).queue
      }

fresh :: Saved
fresh = Saved 5 [] []

saved, footsteps, preferences :: FilePath -> FilePath
saved folder = folder <> "/mobile.txt"
footsteps folder = folder <> "/pages.txt"
preferences folder = folder <> "/settings.txt"

remember :: Model -> IO Model
remember model = do
  when (isJust model.store) $
    stored (footsteps model.folder) (Footsteps model.recent (Set.toList model.opened) model.folded)
  pure model

keepStudy :: Model -> IO Model
keepStudy model = do
  stored
    (saved model.folder)
    (Saved model.pace (Map.toList model.teachers) (Map.toList model.watches))
  pure model

replanning :: (Exam.Plan -> Exam.Plan) -> Model -> IO Model
replanning change model = do
  let exam = change model.exam
  when (exam /= model.exam) (mapM_ (\store -> exclusively store (saveExam store exam)) model.store)
  pure model {exam}

keepSettings :: Model -> IO Model
keepSettings model = do
  when (isJust model.store) (stored (preferences model.folder) model.settings)
  pure model
