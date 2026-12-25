module Lainbit.Mobile.Model
  ( Model (..)
  , Msg (..)
  , Screen (..)
  , Watch (..)
  , Choice (..)
  , Section (..)
  , Corner (..)
  , Destination (..)
  , ExamChoice (..)
  , Aspect (..)
  , CareerChoice (..)
  , open
  , propertiesOf
  , within
  ) where

import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Lainbit.Calendar (nameOf)
import Lainbit.Dates (Row)
import Lainbit.Drills (Deal)
import Lainbit.Editor qualified as Editor
import Lainbit.Essay (Skill, Theme)
import Lainbit.Exam qualified as Exam
import Lainbit.Mobile.Admission (Admission, unlisted)
import Lainbit.Mobile.Admission qualified as Admission
import Lainbit.Mobile.Album (Album, Shot)
import Lainbit.Mobile.Atlas (Chart, chart)
import Lainbit.Mobile.Clock (Clock)
import Lainbit.Mobile.Copying (Copying, uncopied)
import Lainbit.Mobile.Copying qualified as Copying
import Lainbit.Mobile.Drafting (Drafting, Edit, undrafted)
import Lainbit.Mobile.Drilling (Drilling)
import Lainbit.Mobile.Drilling qualified as Drilling
import Lainbit.Mobile.Exploring (Exploring, unexplored)
import Lainbit.Mobile.Exploring qualified as Exploring
import Lainbit.Mobile.Milestones (Milestones, unopened)
import Lainbit.Mobile.Milestones qualified as Milestones
import Lainbit.Mobile.Notebook (Notebook (..))
import Lainbit.Mobile.Notebook qualified as Notebook
import Lainbit.Mobile.Planning (Planning, unplanned)
import Lainbit.Mobile.Planning qualified as Planning
import Lainbit.Mobile.Practice (Practice, Training, idle)
import Lainbit.Mobile.Reckoning (Reckoning)
import Lainbit.Mobile.Reckoning qualified as Reckoning
import Lainbit.Mobile.Rehearsal (Rehearsal, Step, unrehearsed)
import Lainbit.Mobile.Session
import Lainbit.Mobile.Settings (Settings (..), standard)
import Lainbit.Mobile.Studies (Studies, former)
import Lainbit.Mobile.Syllabus (Syllabus, untouched)
import Lainbit.Mobile.Syllabus qualified as Syllabus
import Lainbit.Mobile.Tape (Tape, silent)
import Lainbit.Mobile.Tape qualified as Tape
import Lainbit.Mobile.Theater (Theater, seated)
import Lainbit.Mobile.Theater qualified as Theater
import Lainbit.Notes (Page (..), PageInfo (..), PageName, pageInfo, sameName)
import Lainbit.Picture (Picture)
import Lainbit.Progress (Mark (..), Progress (..))
import Lainbit.Properties qualified as Properties
import Lainbit.Roadmap (Course, Slug, Topic (..), Track (..))
import Lainbit.Srs (Grade)
import Lainbit.Store (Store)
import Lainbit.Training (Focus)
import Lainbit.Tree qualified as Tree
import Native.Runtime (Window (..))
import Native.View (Contact)

data Screen
  = Journal
  | Welcome
  | Library
  | Atlas
  | Note PageName
  | Course
  | Areas (Maybe Track)
  | Discipline Slug
  | Room Slug Text
  | Projects
  | Review
  | Overview
  | Facts
  | Careers Track
  | Drills (Maybe Deal)
  | Vestibular Corner
  deriving stock (Show, Read, Eq)

data Destination = ToScreen Screen | ToPractice Focus
  deriving stock (Show, Read, Eq)

data Corner
  = Today
  | Week
  | Subjects
  | Essays
  | Composing Int
  | Mocks
  | Taking
  | Result Int
  | Questions
  | Sisu
  | Dates
  | Anatomy
  | Setup
  deriving stock (Show, Read, Eq)

data Watch = Watched | Skipped | Unhelpful
  deriving stock (Show, Read, Eq, Enum, Bounded)

data Choice
  = PaceChoice
  | TeacherChoice Track
  | Customizing
  | Removing
  | Menu
  | StudiesChoice
  | PageOptions PageName Contact
  | PageRemoval PageName Contact
  | Searching
  | Customization Section
  | DeckChoice Contact
  | HourChoice Contact
  | ExamMenu ExamChoice Contact
  | CareerMenu CareerChoice Contact
  | Enlarged Picture
  deriving stock (Show, Eq)

data ExamChoice
  = Hours Int
  | Importance Track
  | AboutTopic
  | AboutPaper Aspect
  | Grading Int Skill
  | Warned Row
  deriving stock (Show, Eq)

data CareerChoice = ByTeacher Track | ByBanca | BySince | ByExam
  deriving stock (Show, Eq)

data Aspect = ByBoard | ByYear | ByLanguage
  deriving stock (Show, Eq)

data Section = Colors | Lettering | Paging | Diary | Own
  deriving stock (Show, Eq, Enum, Bounded)

data Model = Model
  { store :: Maybe Store
  , folder :: FilePath
  , progress :: Progress
  , screens :: [Screen]
  , pace :: Int
  , choosing :: Maybe Choice
  , unfolded :: Maybe Slug
  , later :: Bool
  , teachers :: Map Text Text
  , watches :: Map Text Watch
  , places :: Map Text Int
  , theater :: Theater
  , today :: Day
  , pages :: [Page]
  , session :: Session
  , concluded :: Maybe Topic
  , hour :: Int
  , notebook :: Notebook
  , album :: Album
  , shot :: Maybe Shot
  , tape :: Tape
  , monthsBack :: Int
  , earlier :: Int
  , gusts :: Int
  , naming :: Maybe (PageName, Text)
  , query :: Text
  , recent :: [PageName]
  , opened :: Set PageName
  , folded :: Bool
  , settings :: Settings
  , notice :: Maybe Text
  , window :: Window
  , charted :: Chart
  , exam :: Exam.Plan
  , practice :: Practice
  , drilling :: Drilling
  , reckoning :: Reckoning
  , drafting :: Drafting
  , rehearsal :: Rehearsal
  , admission :: Admission
  , milestones :: Milestones
  , planning :: Planning
  , syllabus :: Syllabus
  , studies :: Maybe Studies
  , copies :: Copying
  , exploring :: Exploring
  , clock :: Maybe (Clock Destination)
  }

data Msg
  = Go Screen
  | Tab Screen
  | ShowAnswer
  | Pick Int
  | Answer Grade
  | Undo
  | LearnMore
  | Focus (Maybe Subject)
  | Replan Exam.Change
  | Know Topic
  | Settle Topic (Maybe Grade)
  | Dismiss
  | Train Training
  | Practise Focus
  | Drill Drilling.Step
  | Reckon Reckoning.Step
  | Copy Copying.Step
  | Explore Exploring.Step
  | Locating Text
  | Landed FilePath Bool
  | Propose Text
  | BeginEssay Theme
  | Edit Int Edit
  | TurnTo Int
  | CopyEssay Int
  | AskRemoval
  | DiscardEssay Int
  | Mocking Step
  | Applying Admission.Step
  | Dating Milestones.Step
  | Arranging Planning.Step
  | Browsing Syllabus.Step
  | Jot Topic Text
  | Pursue Course
  | Embark Screen
  | StartClock Text Destination Int
  | Tackle Text Destination Int
  | ToggleClock
  | StopClock
  | Beat
  | Back
  | Toggle Topic Text
  | MarkAs Mark Topic
  | Restart Topic
  | Visit Text
  | Choose Choice
  | Unfold Slug
  | ToggleLater
  | Close
  | Pace Int
  | Prefer Track (Maybe Text)
  | Watch Topic Text Watch
  | Screening Theater.Step
  | Write PageName [Editor.Msg]
  | Typing PageName Text Int
  | Snap PageName (Maybe PageName)
  | Pictured FilePath
  | Dictate PageName (Maybe PageName) Text
  | Taping Tape.Step
  | Picked Int Int
  | Rest
  | TurnMonth Int
  | ShowEarlier
  | Resize Window
  | Shake
  | Open PageName
  | NewPage (Maybe PageName)
  | Naming PageName Text
  | CreateNamed Text
  | Search Text
  | Fold PageName
  | FoldCourses
  | Adjust Settings
  | Pin PageName
  | Duplicate PageName
  | Move PageName Tree.Target
  | Remove PageName

open :: Window -> Maybe Store -> Day -> Progress -> Model
open window store today progress =
  Model
    { store
    , folder = "."
    , progress
    , screens = [Journal]
    , pace = 5
    , choosing = Nothing
    , unfolded = Nothing
    , later = False
    , teachers = Map.empty
    , watches = Map.empty
    , places = Map.empty
    , theater = seated 0
    , today
    , pages = []
    , session = begin []
    , concluded = Nothing
    , hour = 12
    , notebook = Notebook.empty (nameOf today)
    , album = Map.empty
    , shot = Nothing
    , tape = silent Map.empty
    , monthsBack = 0
    , earlier = 5
    , gusts = 0
    , naming = Nothing
    , query = ""
    , recent = []
    , opened = Set.empty
    , folded = False
    , settings = standard
    , notice = Nothing
    , window
    , charted = chart 0 []
    , exam = Exam.blank
    , practice = idle
    , drilling = Drilling.unopened
    , reckoning = Reckoning.unpracticed
    , drafting = undrafted
    , rehearsal = unrehearsed
    , admission = unlisted
    , milestones = unopened today
    , planning = unplanned today
    , syllabus = untouched
    , studies = Just former
    , copies = uncopied today
    , exploring = unexplored
    , clock = Nothing
    }

propertiesOf :: Model -> PageName -> Properties.Properties
propertiesOf model name = maybe Map.empty (.properties) (find (sameName name . (.name)) (map pageInfo model.pages))

within :: Double -> Model -> Model
within inset model = model {window = Window {across = model.window.across - inset, down = model.window.down}}
