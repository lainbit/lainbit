module Lainbit.Mobile.Footsteps
  ( load
  , freshen
  , moment
  , remember
  , keepStudy
  , keepSettings
  , replanning
  , bundled
  , practising
  , drilled
  , keepDrilling
  , keepReckoning
  , keepAnswers
  , keepPractice
  , keepClock
  , keepTip
  , keepStudies
  , keepPlaces
  , keepSounds
  , keepCopying
  , keepExploring
  , embodied
  ) where

import Control.Exception (IOException, try)
import Control.Monad (unless, void, when)
import Data.Aeson (FromJSON, decodeStrict)
import Data.List (unfoldr)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time.Calendar (Day)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..), getZonedTime, zonedTimeToLocalTime)
import Lainbit.Calendar (nameOf)
import Lainbit.Dissection (Dissection (manifest))
import Lainbit.Drills (Booklet (file), originOf)
import Lainbit.Exam qualified as Exam
import Lainbit.Mobile.Album (gathered)
import Lainbit.Mobile.Clock (Clock)
import Lainbit.Mobile.Copying (keptOf, recalling, uncopied)
import Lainbit.Mobile.Drilling (Drilling (..))
import Lainbit.Mobile.Drilling qualified as Drilling
import Lainbit.Mobile.Exploring (Exploring (..), unexplored)
import Lainbit.Mobile.Model
import Lainbit.Mobile.Notebook qualified as Notebook
import Lainbit.Mobile.Practice
import Lainbit.Mobile.Reckoning (Reckoning (..))
import Lainbit.Mobile.Reckoning qualified as Reckoning
import Lainbit.Mobile.Session
import Lainbit.Mobile.Settings (Settings (..), Start (..), standard)
import Lainbit.Mobile.Studies (Studies, former)
import Lainbit.Mobile.Syllabus (Syllabus (hasTip), untouched)
import Lainbit.Mobile.Tape (Sound (..), Tape (sounds), silent)
import Lainbit.Mobile.Welcome (welcome)
import Lainbit.Notes (Page (..), PageName)
import Lainbit.Progress (Progress, emptyProgress)
import Lainbit.Questions (Answers, Question (origin), Shelf (file))
import Lainbit.Roadmap (Course (CivilService), Topic (..), trackCourse)
import Lainbit.Store
  ( Media (..)
  , Store
  , exclusively
  , loadAnswers
  , loadExam
  , loadPages
  , loadProgress
  , openStore
  , saveAnswers
  , saveExam
  , savePage
  )
import Lainbit.Study (topicAt)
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
  answers <- loadAnswers store
  album <- gathered Pictures store
  recordings <- gathered Sounds store
  lengths <- recalled Map.empty (recordingTimes folder)
  shelves <- fromMaybe [] <$> bundled device "questions/index.json"
  clock <- recalled Nothing (ticking folder)
  language <- recalled idle.language (tongue folder)
  (board, subject) <- recalled (idle.board, idle.subject) (desk folder)
  Saved pace teachers watches <- recalled fresh (saved folder)
  Footsteps recent opened folded <- recalled (Footsteps [] [] False) (footsteps folder)
  settings <- recalled standard (preferences folder)
  places <- recalled Map.empty (whereabouts folder)
  (filters, career) <- recalled (Drilling.unopened.filters, Drilling.unopened.career) (counter folder)
  (progress', operation, rows, days) <-
    recalled
      (Reckoning.unpracticed.progress, Reckoning.unpracticed.operation, Map.empty, Set.empty)
      (sums folder)
  hasTip <- recalled True (hint folder)
  studies <- greeted store folder progress
  (onlyEssential, book) <- recalled (True, Map.empty) (hunts folder)
  (today, _) <- moment
  copies <- recalling <$> recalled (keptOf (uncopied today)) (copyNotes folder)
  stored (copyNotes folder) (keptOf copies)
  freshen
    (open device.window (Just store) today progress)
      { recent
      , exam
      , album
      , tape = silent (Map.intersectionWith Sound recordings lengths)
      , practice = idle {shelves, answers, language, board, subject}
      , drilling = Drilling.unopened {Drilling.filters = filters, Drilling.career = career}
      , reckoning = Reckoning.unpracticed {Reckoning.progress = progress', operation, rows, days}
      , clock
      , opened = Set.fromList opened
      , folded
      , settings
      , syllabus = untouched {hasTip}
      , screens = [if isJust studies then beginning settings.start else Welcome]
      , studies
      , copies
      , exploring = unexplored {onlyEssential, book}
      , folder
      , pace
      , teachers = Map.fromList teachers
      , watches = Map.fromList watches
      , places
      }
  where
    folder = device.folder

beginning :: Start -> Screen
beginning = \case
  OnJournal -> Journal
  OnPages -> Library
  OnCourse -> Course
  OnExam -> Vestibular Today

greeted :: Store -> FilePath -> Progress -> IO (Maybe Studies)
greeted store folder progress = do
  wasGreeted <- recalled False (greeting folder)
  unless wasGreeted $ do
    pages <- loadPages store
    when (null pages) (void (savePage store welcome.name welcome.blocks))
    unless (null pages && progress == emptyProgress) (stored (enrolment folder) (Just former))
    stored (greeting folder) True
  recalled Nothing (enrolment folder)

bundled :: FromJSON a => Device -> Text -> IO (Maybe a)
bundled device path = decodeStrict <$> device.asset path

practising :: Device -> Model -> IO Model
practising device model
  | isJust model.practice.ongoing = pure model
  | otherwise = do
      (today, _) <- moment
      let plan = model.exam
          (first, others) = splitAt 1 (missing plan model.practice)
          gathering practice batches
            | isReady today plan practice = pure practice
            | otherwise = case batches of
                [] -> pure practice
                batch : later -> do
                  found <- traverse opened batch
                  gathering (stocked found practice) later
      practice <- gathering model.practice (first : batchesOf 4 others)
      pure model {practice = dealt today plan practice}
  where
    opened shelf = (shelf.file,) . fromMaybe [] <$> bundled device ("questions/" <> shelf.file)

drilled :: Device -> Model -> IO Model
drilled device model = case model.screens of
  Drills deal : _ -> browsed >>= maybe pure streamed deal
  Careers _ : _ -> browsed
  Discipline slug : _ | fmap (trackCourse . (.track)) (topicAt slug) == Just CivilService -> browsed
  _ -> pure model
  where
    browsed
      | null model.drilling.booklets = do
          booklets <- fromMaybe [] <$> bundled device "questions/concurso.json"
          pure model {drilling = Drilling.catalogued booklets model.drilling}
      | otherwise = pure model
    streamed deal now = do
      (today, _) <- moment
      drilling <-
        Drilling.dealt (fmap concat . traverse opened) today deal now.practice.answers now.drilling
      pure now {drilling}
    opened booklet =
      maybe [] (map (stamped (originOf booklet))) <$> bundled device ("questions/" <> booklet.file)
    stamped origin question = question {origin = Just origin}

keepDrilling :: Model -> IO Model
keepDrilling model = do
  when (isJust model.store) $
    stored (counter model.folder) (model.drilling.filters, model.drilling.career)
  pure model

keepReckoning :: Model -> IO Model
keepReckoning model = do
  when (isJust model.store) $
    stored (sums model.folder) (kept.progress, kept.operation, kept.rows, kept.days)
  pure model
  where
    kept = model.reckoning

batchesOf :: Int -> [a] -> [[a]]
batchesOf amount = takeWhile (not . null) . unfoldr (Just . splitAt amount)

keepAnswers :: (Answers -> Answers) -> Model -> IO Model
keepAnswers change model = do
  mapM_ (\store -> exclusively store (saveAnswers store answers)) model.store
  pure model {practice = model.practice {answers}}
  where
    answers = change model.practice.answers

keepClock :: Maybe (Clock Destination) -> Model -> IO Model
keepClock clock model = do
  when (isJust model.store) (stored (ticking model.folder) clock)
  pure model {clock}

keepPractice :: Model -> IO Model
keepPractice model = do
  when (isJust model.store) $ do
    stored (tongue model.folder) practice.language
    stored (desk model.folder) (practice.board, practice.subject)
  pure model
  where
    practice = model.practice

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
  woken <-
    replanning
      (Exam.wake today model.progress)
      model {today, hour, pages, notebook = Notebook.gather (nameOf today) pages}
  pure woken {session = awaiting today woken.progress woken.exam woken.exploring.book pages}

fresh :: Saved
fresh = Saved 5 [] []

saved
  , footsteps
  , preferences
  , tongue
  , desk
  , ticking
  , hint
  , greeting
  , enrolment
  , whereabouts
  , recordingTimes
  , counter
  , sums
  , copyNotes
  , hunts
    :: FilePath -> FilePath
saved folder = folder <> "/mobile.txt"
footsteps folder = folder <> "/pages.txt"
preferences folder = folder <> "/settings.txt"
tongue folder = folder <> "/language.txt"
desk folder = folder <> "/practice.txt"
ticking folder = folder <> "/clock.txt"
hint folder = folder <> "/tip.txt"
greeting folder = folder <> "/greeted.txt"
enrolment folder = folder <> "/studies.txt"
whereabouts folder = folder <> "/lectures.txt"
recordingTimes folder = folder <> "/sounds.txt"
counter folder = folder <> "/careers.txt"
sums folder = folder <> "/facts.txt"
copyNotes folder = folder <> "/copy.txt"
hunts folder = folder <> "/body.txt"

remember :: Model -> IO Model
remember model = do
  when (isJust model.store) $
    stored (footsteps model.folder) (Footsteps model.recent (Set.toList model.opened) model.folded)
  pure model

keepStudy :: Model -> IO Model
keepStudy model = do
  when (isJust model.store) $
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

keepTip :: Model -> IO Model
keepTip model = do
  when (isJust model.store) (stored (hint model.folder) model.syllabus.hasTip)
  pure model

keepStudies :: Model -> IO Model
keepStudies model = do
  when (isJust model.store) (stored (enrolment model.folder) model.studies)
  pure model

keepSounds :: Model -> IO Model
keepSounds model = do
  when (isJust model.store) $
    stored (recordingTimes model.folder) (Map.map (.seconds) model.tape.sounds)
  pure model

keepExploring :: Model -> IO Model
keepExploring model = do
  when (isJust model.store) $
    stored (hunts model.folder) (model.exploring.onlyEssential, model.exploring.book)
  pure model

embodied :: Device -> Model -> IO Model
embodied device model
  | isJust model.exploring.shapes = pure model
  | otherwise = do
      shapes <- bundled device "body/shapes.json"
      manifest <- fromMaybe Map.empty <$> bundled device "anatomy/manifest.json"
      let dissection = model.exploring.dissection {manifest}
      pure model {exploring = model.exploring {shapes, dissection}}

keepCopying :: Model -> IO Model
keepCopying model = do
  when (isJust model.store) (stored (copyNotes model.folder) (keptOf model.copies))
  pure model

keepPlaces :: Model -> IO Model
keepPlaces model = do
  when (isJust model.store) (stored (whereabouts model.folder) model.places)
  pure model
