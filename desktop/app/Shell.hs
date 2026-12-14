module Shell (shell) where

import App (App (..))
import App qualified
import Control.Monad (forM, unless, when)
import Data.Foldable (for_)
import Data.IORef (modifyIORef', readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Goals (space)
import GrowthView (growthView)
import JournalView (journalView)
import Keyboard (keyboard)
import Lainbit.Calendar (skyAt, titleOf)
import Lainbit.Completion (Item (..))
import Lainbit.Document (Doc (..))
import Lainbit.Editor (Msg (Choose, WriteAtEnd), Screen (..))
import Lainbit.Editor qualified as Editor
import Lainbit.Notes (Card (..), PageName)
import Lainbit.Preferences (Preferences (..))
import Lainbit.Properties (Properties)
import Lainbit.Roadmap (Topic (..), courseName)
import Lainbit.Study qualified as Study
import LibraryView (libraryView)
import Look (Look (..), Shades (..), SkyLook (..), Tone (..))
import Look qualified
import Menus (menus)
import NanoUI
  ( AlignX (AlignStart)
  , AlignY (AlignMiddle)
  , Color
  , Composition
  , FontWeight (..)
  , NanoUI
  , Rect (Rect)
  , ScrollBehavior (ScrollInstant)
  , Size (Size)
  , V2 (V2)
  , WidgetId
  , canvas
  , drawRect
  , drawRoundedRect
  , drawTextWith
  , ellipsisEnd
  , fillW
  , fixedH
  , fixedWH
  , fontColor
  , fontMuted
  , fontSize
  , gap
  , labelWith
  , layersWith
  , padAll
  , panelWith
  , pinAt
  , respClicked
  , respId
  , respRect
  , scrollBy
  , scrollWith'
  , selectableRowWith
  , setWindowTitle
  , singleLine
  , styled
  , wakeAfter
  , windowSize
  , withKey
  )
import NanoUI.Monad (liftIO, requestFrame)
import PageView (pageView)
import Parts (Skin (..), bare, button, filled, place)
import Prose (Ink (..))
import Prose qualified
import ReviewView (reviewView)
import Room (Room (..), roomFor)
import Route (Route (..))
import Session (Exam (..), Sheet (..), State (..))
import Session qualified
import Sidebar (sidebar)
import Toolbar (toolbar)
import TopBar (topBar)
import TopicView (topicView)
import TrailView (trailView)

shell :: App -> NanoUI ()
shell app = do
  Size width height <- windowSize
  earlier <- liftIO (Session.current app.session)
  let shades = Look.shadesOf (moodOf earlier)
  styled (const (Look.themeWith shades)) . layersWith (fixedWH width height . bare) $ do
    preedit <- keyboard app
    state <- liftIO (Session.current app.session)
    let room = roomFor width height state.preferences.sidebarHidden
        tinted = Look.shadesOf (moodOf state)
    setWindowTitle (windowTitle state <> " · lainbit")
    _ <- canvas (place 0 0 width height) (`drawRect` tinted.background)
    withKey ("main" :: Text, T.pack (show state.route)) $ do
      (_, area) <- scrollWith' (fixedWH width height . bare) $ do
        content app state room tinted preedit
        below app state width
      chase app state (respId area) (respRect area)
    when (room.side > 0) $ withKey ("sidebar" :: Text) (sidebar app state room tinted)
    withKey ("top" :: Text) (topBar app state room tinted)
    withKey ("toolbar" :: Text) (toolbar app state room tinted)
    withKey ("suggestions" :: Text) (suggestions app state width height)
    withKey ("menus" :: Text) (menus app state room tinted)
    for_ state.problem $ \problem -> withKey ("problem" :: Text) (errorBar app room problem)
  liftIO (Session.autosave app.session) >>= mapM_ wakeAfter

content :: App -> State -> Room -> Shades -> Maybe Composition -> NanoUI ()
content app state room shades preedit = case state.route of
  Today -> journalView app state room shades (Look.skyLook (skyAt state.hour)) preedit
  Library -> libraryView app state room shades
  Trail course -> trailView app state room shades course
  Subject slug -> for_ (Study.topicAt slug) (topicView app state room shades)
  Review -> reviewView app state room shades (reviewLook state)
  Growth -> growthView app state room shades
  Open name -> pageView app state room shades (pageLook state name) (propertiesOf state name) preedit name

windowTitle :: State -> Text
windowTitle state = case state.route of
  Today -> "Diário"
  Library -> "Páginas"
  Trail course -> courseName course
  Subject slug -> maybe "Assunto" (.title) (Study.topicAt slug)
  Review -> "Revisar"
  Growth -> "Progresso"
  Open name -> titleOf name

propertiesOf :: State -> PageName -> Properties
propertiesOf state name = maybe Map.empty ((.properties) . Editor.document . (.model)) (Map.lookup name state.sheets)

pageLook :: State -> PageName -> Look
pageLook state name = Look.lookOf (Study.topicNamed name) name (propertiesOf state name)

reviewLook :: State -> Look
reviewLook state = case state.exam.queue of
  card : _ -> Look.lookOf (Study.topicNamed card.page) card.page Map.empty
  [] -> Look.Look (Look.tone "verde") Nothing

moodOf :: State -> Color
moodOf state = case state.route of
  Today -> (Look.skyLook (skyAt state.hour)).mood
  Library -> (Look.tone "roxo").mood
  Trail _ -> (Look.tone "verde").mood
  Subject slug ->
    maybe
      (Look.tone "roxo").mood
      (\topic -> (Look.trackLook topic.track).tone.mood)
      (Study.topicAt slug)
  Review -> (reviewLook state).tone.mood
  Growth -> (Look.tone "laranja").mood
  Open name -> (pageLook state name).tone.mood

below :: App -> State -> Float -> NanoUI ()
below app state width
  | isWritable = do
      resp <- canvas (fixedWH width 220) (const (pure ()))
      when (respClicked resp) (App.say app WriteAtEnd)
  | otherwise = space 120
  where
    isWritable = case state.route of
      Open _ -> True
      _ -> False

chase :: App -> State -> WidgetId -> Rect -> NanoUI ()
chase app state area (Rect _ viewTop _ viewHeight) = do
  pending <- liftIO (readIORef app.chasing)
  when (pending > 0) $ do
    Rect _ caretTop _ caretHeight <- liftIO (readIORef app.caret)
    let above = caretTop - (viewTop + 96)
        under = caretTop + caretHeight + 96 - (viewTop + viewHeight)
        delta
          | above < 0 = above
          | under > 0 = under
          | otherwise = 0
    when (isJust state.active && caretHeight > 0 && viewHeight > 0 && delta /= 0) $
      scrollBy area (V2 0 delta) ScrollInstant
    liftIO (modifyIORef' app.chasing (subtract 1))
    requestFrame

suggestions :: App -> State -> Float -> Float -> NanoUI ()
suggestions app state width height = for_ (Map.lookup state.front state.sheets) $ \sheet -> do
  let screen = Editor.screen sheet.model
  unless (null screen.suggestions) $ do
    Rect left top _ tall <- liftIO (readIORef app.caret)
    let shownAtOnce = 8
        first = max 0 (screen.suggested - shownAtOnce + 1)
        shown = take shownAtOnce (drop first (zip [0 ..] screen.suggestions))
        boxHeight = fromIntegral (length shown) * rowTall + 12
        under = top + tall + 8
        y = if under + boxHeight > height then max 8 (top - boxHeight - 8) else under
        x = max 8 (min left (width - boxWidth - 8))
    chosen <- panelWith (pinAt x y . fixedWH boxWidth boxHeight . padAll 6 . gap 0) $
      forM shown $ \(index, item) -> withKey index $ do
        clicked <- selectableRowWith (index == screen.suggested) (fixedH rowTall) $ do
          labelWith (singleLine . fontSize 16 . fontColor Look.text) item.label
          labelWith (singleLine . ellipsisEnd . fillW . fontSize 14 . fontMuted) item.hint
        pure (if clicked then Just index else Nothing)
    for_ (listToMaybe (catMaybes chosen)) $ \index -> do
      App.say app (Choose index)
      App.follow app
  where
    boxWidth = 360
    rowTall = 36

errorBar :: App -> Room -> Text -> NanoUI ()
errorBar app room problem = layersWith (place (room.width - width - 20) (room.height - 76) width 56) $ do
  let ink = Prose.face 15 WeightSemiBold Look.ink
  shown <- Prose.fitted ink (width - 130) problem
  _ <- canvas (fixedWH width 56) $ \area@(Rect x y _ h) -> do
    drawRoundedRect area 18 Look.danger
    drawTextWith ink.font (V2 (x + 20) (y + h / 2)) AlignStart AlignMiddle shown ink.color
  pressed <-
    layersWith (place (width - 92) 9 80 38) $
      button (filled Look.ink Look.deep Look.paper) {radius = 12, tall = 38, edge = 14} Nothing "Fechar"
  when (respClicked pressed) (App.act app Session.dismiss)
  where
    width = min 560 (room.width - 40)
