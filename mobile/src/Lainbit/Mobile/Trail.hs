module Lainbit.Mobile.Trail
  ( trail
  ) where

import Data.List (find)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Text qualified as T
import Lainbit.Mobile.Clock (isRunning)
import Lainbit.Mobile.Copying (due)
import Lainbit.Mobile.Dress (dress, isLight)
import Lainbit.Mobile.Drilling (Drilling (..))
import Lainbit.Mobile.Footsteps (load)
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Notebook (Notebook (..))
import Lainbit.Mobile.Notebook qualified as Notebook
import Lainbit.Mobile.Petals (shower)
import Lainbit.Mobile.Pieces (covering, tally)
import Lainbit.Mobile.Reckoning (Reckoning (..), Stage (..))
import Lainbit.Mobile.Screen.Areas (areas)
import Lainbit.Mobile.Screen.Careers (careersOf, teacherMenu)
import Lainbit.Mobile.Screen.Copies (copyReminder, hourMenu)
import Lainbit.Mobile.Screen.Course (course)
import Lainbit.Mobile.Screen.Customize (customize)
import Lainbit.Mobile.Screen.Discipline (discipline)
import Lainbit.Mobile.Screen.Drawer (drawer, pageOptions)
import Lainbit.Mobile.Screen.Drills (drillMenu, drills)
import Lainbit.Mobile.Screen.Exam (exam, shownAt)
import Lainbit.Mobile.Screen.Exam.Dates (warningMenu)
import Lainbit.Mobile.Screen.Exam.Desk (examMenu)
import Lainbit.Mobile.Screen.Exam.Essay (gradeMenu)
import Lainbit.Mobile.Screen.Exam.Mocks (paperMenu)
import Lainbit.Mobile.Screen.Exam.Questions (topicMenu)
import Lainbit.Mobile.Screen.Facts (facts)
import Lainbit.Mobile.Screen.Finder (finder)
import Lainbit.Mobile.Screen.Finish (finish)
import Lainbit.Mobile.Screen.Journal (journal)
import Lainbit.Mobile.Screen.Library (atlas, library)
import Lainbit.Mobile.Screen.Note (customizer, note)
import Lainbit.Mobile.Screen.Overview (overview)
import Lainbit.Mobile.Screen.Projects (projects)
import Lainbit.Mobile.Screen.Review (review)
import Lainbit.Mobile.Screen.Review.Deck (deckOptions)
import Lainbit.Mobile.Screen.Room (room, theaterOf)
import Lainbit.Mobile.Screen.Start (start)
import Lainbit.Mobile.Session (Session (..))
import Lainbit.Mobile.Settings (Settings (..))
import Lainbit.Mobile.Tape (Step (Allowed, Hush), isRolling)
import Lainbit.Mobile.Tokens
import Lainbit.Mobile.Update (retreating, update)
import Lainbit.Mobile.Writing.Figure (enlarged)
import Lainbit.Mobile.Writing.Toolbar (suggestions, toolbar)
import Lainbit.Roadmap (Course (CivilService, Computing, Enem))
import Lainbit.Round (Round (..), combo)
import Lainbit.Study qualified as Study
import Native.Runtime (App (..), Device, Window (..))
import Native.View

trail :: Device -> App Model Msg
trail device =
  App
    { initial = load device
    , update = update device
    , view
    , back = retreating
    , resized = Resize
    , beat = beating
    , pictured = Pictured
    , carried = Landed
    , allowed = Taping . Allowed
    , vanished = Taping Hush
    }

beating :: Model -> Maybe (Double, Msg)
beating model
  | isRolling model.tape = Just (0.25, Beat)
  | Answering round' <- model.reckoning.stage, not round'.fixing = Just (0.1, Beat)
  | otherwise = (1, Beat) <$ find isRunning model.clock

view :: Model -> View Msg
view model =
  dress model.settings $
    stack
      ([keyed "app", fill bg] <> [daylight | isLight model.settings.theme])
      ( column
          [keyed "shell", wide, tall]
          ( [topBar (current /= Welcome) | not cramped]
              <> [shown | Just (topic, lesson) <- [lecture], shown <- theaterOf model topic lesson cramped]
              <> [ stack
                     [keyed "body", grow]
                     ( scroll
                         [ keyed (screenKey current)
                         , wide
                         , tall
                         , margin 0 0 kept 0
                         ]
                         (screenView current)
                         : over
                     )
                 ]
          )
          : [ stack
                [ keyed layer
                , wide
                , tall
                , margin (-covering) 0 (-covering) 0
                ]
                shown
            | (layer, shown) <- layers
            ]
      )
  where
    cramped = model.window.down < shortWindow && not (null writing)
    layers = case model.choosing of
      Just Menu -> [("menu", drawer model)]
      Just StudiesChoice -> [("menu", drawer model)]
      Just (PageOptions name at) ->
        [ ("menu", drawer model)
        , ("page-options", pageOptions model name at False)
        ]
      Just (PageRemoval name at) ->
        [ ("menu", drawer model)
        , ("page-options", pageOptions model name at True)
        ]
      Just (Customization shown) -> [("customization", customize model shown)]
      Just (DeckChoice at) -> [("deck", deckOptions model at)]
      Just (HourChoice at) -> [("hours", hourMenu model at)]
      Just (CareerMenu (ByTeacher track) at) -> [("career-menu", teacherMenu model track at)]
      Just (CareerMenu choice at) -> [("career-menu", drillMenu model choice at)]
      Just (ExamMenu AboutTopic at) -> [("topics", topicMenu model at)]
      Just (ExamMenu (AboutPaper aspect) at) -> [("papers", paperMenu model aspect at)]
      Just (ExamMenu (Grading essay skill) at) -> [("grades", gradeMenu model essay skill at)]
      Just (ExamMenu (Warned one) at) -> [("warnings", warningMenu model one at)]
      Just (ExamMenu choice at) -> [("exam-menu", examMenu model choice at)]
      Just Searching -> [("search", finder model)]
      Just (Enlarged picture) -> [("picture", enlarged model picture)]
      _ -> []
    kept
      | Vestibular Essays <- current = 82
      | Vestibular (Composing _) <- current = 82
      | Vestibular Mocks <- current = 82
      | Vestibular Sisu <- current = 82
      | null writing = 0
      | otherwise = 70
    current = fromMaybe Journal (listToMaybe model.screens)
    lecture = case current of
      Room slug address -> lessonAt slug address
      _ -> Nothing
    over
      | Note name <- current
      , model.choosing
          `elem` [ Just Customizing
                 , Just Removing
                 ] =
          customizer model name
      | not (null writing) = writing
      | isJust model.naming || current == Welcome = []
      | Answering round' <- model.reckoning.stage =
          let run = combo round'.results in [shower (number run) | run > 0, run `mod` 5 == 0]
      | otherwise =
          tabs model current
            : [finish model topic | Just topic <- [model.concluded]]
              <> [ copyReminder wanted
                 | isNothing model.concluded
                 , current `elem` [Journal, Library]
                 , Just wanted <- [due model.today model.copies]
                 ]
              <> [shower "done" | Finished _ _ <- [model.reckoning.stage]]
    writing = case model.notebook.front of
      Nothing -> []
      Just name -> toolbar model.notebook name : suggestions (Notebook.sheet name model.notebook) name
    screenView = \case
      Journal -> journal model
      Welcome -> start model
      Library -> library model
      Atlas -> atlas model
      Note name -> note model name
      Course -> course model
      Areas track -> areas model track
      Discipline slug -> maybe (course model) (discipline model) (Study.topicAt slug)
      Room _ _ -> maybe (course model) (uncurry (room model)) lecture
      Projects -> projects model
      Review -> review model
      Overview -> overview model
      Facts -> facts model
      Careers track -> careersOf model track
      Drills deal -> drills model deal
      Vestibular corner' -> exam model corner'
    screenKey = \case
      Journal -> "journal"
      Welcome -> "start"
      Library -> "library"
      Atlas -> "atlas"
      Note name -> "note-" <> name
      Course -> "course"
      Areas track -> "areas" <> maybe "" trackKey track
      Discipline slug -> "topic-" <> slug
      Room _ address -> "room-" <> address
      Projects -> "projects"
      Review -> "review"
      Overview -> "overview"
      Facts -> "facts"
      Careers track -> "careers-" <> trackKey track
      Drills deal -> "drills-" <> T.pack (show deal)
      Vestibular corner' -> "exam-" <> T.pack (show (shownAt model corner'))

shortWindow :: Double
shortWindow = 480

topBar :: Bool -> View Msg
topBar hasMenu =
  row
    [keyed "top", height 56, padding 0 10 0 10, gap 4]
    ( [image [keyed "logo", width 40, height 40, contain, onTap (Tab Journal)] "logo.png"]
        <> [ stack
               [ keyed "toggle"
               , width 41
               , height 41
               , corner radius.control
               , margin 0 0 0 6
               , onTap (Choose Menu)
               ]
               [icon "panel" 23 muted [place Middle Middle]]
           | hasMenu
           ]
        <> [ column [keyed "space", grow] []
           , stack
               [ keyed "search"
               , width 38
               , height 38
               , onTap (Choose Searching)
               ]
               [icon "search" 20 muted [place Middle Middle]]
           , stack
               [ keyed "sliders"
               , width 38
               , height 38
               , onTap (Choose (Customization Colors))
               ]
               [icon "sliders" 20 muted [place Middle Middle]]
           ]
    )

tabs :: Model -> Screen -> View Msg
tabs model current =
  row
    [ keyed "tabs"
    , place Middle End
    , wide
    , margin 0 12 12 12
    , pad 6
    , corner 22
    , fill raised
    , gap (if narrow then 2 else 4)
    ]
    ( [ tab "Diário" (current == Journal) 0 (Tab Journal)
      , tab "Páginas" (onPages current) 0 (Tab Library)
      , tab "Revisar" (current == Review) (length model.session.queue) (Tab Review)
      ]
        <> [tab "Prova" (course' == Just Enem) 0 (Tab (Vestibular Today)) | isStudying model Enem]
        <> [tab "Computação" (course' == Just Computing) 0 (Tab Course) | isStudying model Computing]
        <> [ tab "Concursos" (course' == Just CivilService) 0 (Tab (Careers model.drilling.career))
           | isStudying model CivilService
           ]
    )
  where
    narrow = model.window.across < 400
    crowded = all (isStudying model) [Enem, Computing, CivilService]
    side = if narrow || crowded then 2 else 3
    lettering
      | narrow && crowded = body 600 10.6
      | crowded = body 600 12.2
      | narrow = body 600 12.8
      | otherwise = captionText
    course' = courseOf current
    onPages = \case
      Library -> True
      Atlas -> True
      Note _ -> True
      _ -> False
    tab name active count msg =
      stack
        ([keyed name, grow, hug, corner radius.card, onTap msg] <> [fill accent | active])
        [ row
            [keyed "inside", place Middle Middle, padding 10 side 10 side, gap (side + 2)]
            ( label
                ( [ keyed "name"
                  , single
                  , ink (if active then darkInk else muted)
                  ]
                    <> lettering
                )
                name
                : [tally count | count > 0]
            )
        ]
