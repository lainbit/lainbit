module TopicView (topicView) where

import App (App (..))
import App qualified
import Control.Monad (forM_, unless, void, when)
import Cover (Banner (..), actionSkin, cover, crumbs, primarySkin, toned)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Gallery qualified
import Goals (goalList, heading, space)
import Icon (icon)
import Icon qualified
import Lainbit.Lessons (lessonsOf)
import Lainbit.Preferences (Preferences (..))
import Lainbit.Progress (Mark (..), TopicProgress)
import Lainbit.Roadmap
  ( Lesson (..)
  , Resource (..)
  , Status (..)
  , Topic (..)
  , courseName
  , trackCourse
  )
import Lainbit.Study qualified as Study
import Look (Look (..), Shades (..), Tone (..))
import Look qualified
import NanoUI
  ( AlignX (AlignStart)
  , AlignY (AlignMiddle)
  , CanvasConfig (..)
  , CustomDrawContext (..)
  , FontWeight (..)
  , NanoUI
  , PointerMode (PointerPass)
  , Rect (Rect)
  , UiCursorKind (UiCursorPointer)
  , V2 (V2)
  , canvasConfigured
  , columnWith
  , defaultCanvasConfig
  , drawContext
  , drawRect
  , drawRoundedRect
  , drawStrokeAA
  , drawTextWith
  , fitH
  , fixedW
  , fixedWH
  , gap
  , layersWith
  , lerpColor
  , padLeft
  , pointer
  , respClicked
  , rowWith
  , tight
  , withKey
  )
import NanoUI.Backend.Sdl (openUrl)
import NanoUI.Monad (liftIO)
import Parts
  ( Skin (..)
  , bare
  , button
  , contained
  , covering
  , heightOf
  , iconButton
  , linkText
  , paragraph
  , place
  , quiet
  , roundedOff
  )
import Prose (Ink (..))
import Prose qualified
import Room (Room (..))
import Route (Route (..))
import Session (State (..))
import Session qualified

topicView :: App -> State -> Room -> Shades -> Topic -> NanoUI ()
topicView app state room shades topic = do
  let wide = room.column - 100
      title = Prose.face 52 WeightExtraBold banner.front
      note = Prose.face 18 WeightNormal banner.front
  titleHeight <- heightOf wide title topic.title
  noteHeight <- heightOf wide note topic.summary
  _ <- cover
    app
    room
    shades
    banner {above = 116}
    (titleHeight + noteHeight + 68)
    (const (pure ()))
    trailCrumb
    $ do
      paragraph wide title topic.title
      space 10
      paragraph wide note topic.summary
      space 18
      rowWith (gap 8 . tight) actions
  space 22
  columnWith (padLeft room.margin . fixedW (room.margin + room.column) . fitH . bare) $ do
    heading room.column "Objetivos"
    space 8
    goalList app state room.column tone.color topic
    unless (null lessons) . withKey ("lessons" :: Text) $ do
      space 64
      heading room.column "Aulas grátis"
      space 22
      forM_ lessons $ \lesson -> withKey lesson.url (lessonRow lesson)
    space 64
    heading room.column "Projeto"
    space 8
    paragraph room.column (Prose.face 18 WeightNormal Look.text) topic.project
    unless (null topic.resources) $ do
      space 28
      heading room.column "Para ler"
      space 8
      forM_ topic.resources $ \resource -> withKey resource.url $ do
        clicked <- linkText (Prose.face 18 WeightMedium tone.color) resource.title
        when clicked (browse resource.url)
        space 6
    neighbours "Antes deste" (Study.before topic)
    neighbours "Depois deste" (Study.after topic)
  where
    look = Look.trackLook topic.track
    tone = look.tone
    banner = toned look
    trailCrumb = crumbs app room banner.front [(courseName course, Trail course)] "Assunto"
    course = trackCourse topic.track
    track = T.pack (show topic.track)
    favourite = Map.lookup track state.preferences.teachers
    lessons = Study.arranged favourite (lessonsOf topic.slug)
    browse address = liftIO (void (openUrl address))

    actions = do
      case Study.statusIn state.progress topic of
        Learned -> action actionSkin "Voltar a estudar" (Study.marked Studying topic state.progress)
        Learning -> do
          action primarySkin "Marcar como aprendido" (Study.marked Done topic state.progress)
          action actionSkin "Recomeçar" Study.restarted
        _ -> do
          action primarySkin "Começar a estudar" (Study.marked Studying topic state.progress)
          action actionSkin "Já sei isso" (Study.marked Done topic state.progress)
      notes <- button (actionSkin banner) Nothing "Abrir notas"
      when (respClicked notes) (App.visit app (Open topic.title))

    action :: (Banner -> Skin) -> Text -> TopicProgress -> NanoUI ()
    action skin label new = withKey label $ do
      pressed <- button (skin banner) Nothing label
      when (respClicked pressed) (App.act app (\session -> Session.changeTopic session topic new))

    lessonRow :: Lesson -> NanoUI ()
    lessonRow lesson = rowWith (fixedWH room.column 66 . gap 8 . tight) $ do
      let isChosen = favourite == Just lesson.teacher
          width = room.column - 52
          name = Prose.face 17 WeightSemiBold Look.text
          note = Prose.face 15 WeightNormal Look.muted
      title <- Prose.fitted name (width - 66) lesson.title
      detail <- Prose.fitted note (width - 66) (lesson.teacher <> ", " <> Study.duration lesson.minutes)
      underline <- Prose.measure name title
      pressed <- layersWith (fixedWH width 62 . bare) $ do
        resp <- canvasConfigured (pressable width 62) $ \(Rect x y _ _) -> do
          context <- drawContext
          drawRoundedRect
            (Rect x (y + 8) 46 46)
            16
            (if isChosen then tone.color else lerpColor shades.background tone.color 0.24)
          drawTextWith name.font (V2 (x + 62) (y + 21)) AlignStart AlignMiddle title name.color
          drawTextWith note.font (V2 (x + 62) (y + 43)) AlignStart AlignMiddle detail note.color
          when (cdcHovered context) $
            drawStrokeAA (V2 (x + 62) (y + 31.5)) (V2 (x + 62 + underline) (y + 31.5)) 1.5 name.color
        icon (place 13 21 20 20 . pointer PointerPass) (if isChosen then Look.ink else tone.color) Icon.play
        pure resp
      when (respClicked pressed) (browse lesson.url)
      columnWith (fixedWH 40 62 . bare) $ do
        space 12
        heart <-
          iconButton 38 (quiet (if isChosen then tone.color else Look.muted) shades.raised) Icon.heart $
            (if isChosen then "Não preferir mais " else "Preferir ") <> lesson.teacher <> " nesta matéria"
        when (respClicked heart) $
          App.act
            app
            (\session -> Session.prefer session track (if isChosen then Nothing else Just lesson.teacher))

    neighbours :: Text -> [Topic] -> NanoUI ()
    neighbours title related = unless (null related) . withKey title $ do
      space 64
      heading room.column title
      space 22
      forM_ related $ \other -> withKey other.slug $ do
        let found = Look.trackLook other.track
            name = Prose.face 17 WeightSemiBold Look.text
        thumb <- Gallery.picture app.gallery (Gallery.thumbFile found.tone.file)
        art <- maybe (pure Nothing) (Gallery.picture app.gallery . Gallery.artFile) found.art
        width <- Prose.measure name other.title
        pressed <- canvasConfigured (pressable (width + 102) 76) $ \(Rect x y _ _) -> do
          context <- drawContext
          let tile = Rect x y 84 68
          drawRect tile found.tone.air
          covering tile thumb
          contained (Rect (x + 6) (y + 6) 72 60) art
          roundedOff tile 18 shades.background
          drawTextWith name.font (V2 (x + 100) (y + 34)) AlignStart AlignMiddle other.title name.color
          when (cdcHovered context) $
            drawStrokeAA (V2 (x + 100) (y + 47)) (V2 (x + 100 + width) (y + 47)) 1.5 name.color
        when (respClicked pressed) (App.visit app (Subject other.slug))

    pressable width height =
      defaultCanvasConfig
        { canvasLayout = fixedWH width height
        , canvasCursor = Just (\_ _ _ -> UiCursorPointer)
        }
