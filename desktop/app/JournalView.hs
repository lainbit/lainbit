module JournalView (journalView) where

import App (App (..))
import App qualified
import Blocks (blocks)
import Control.Monad (forM_, unless, when)
import Cover (Banner (..), cover, skyward)
import Data.IORef (readIORef, writeIORef)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day)
import Goals (space)
import Lainbit.Calendar
  ( dateOf
  , dayOf
  , greeting
  , lastDays
  , nameOf
  , numberOf
  , shortMonthOf
  , shortWeekdayOf
  , weekdayOf
  )
import Lainbit.Notes (PageInfo (..))
import Lainbit.Preferences (Preferences (..))
import Lainbit.Progress qualified as Progress
import Lainbit.Roadmap (Status (Learning), Topic (..))
import Lainbit.Study qualified as Study
import Look (Shades (..), SkyLook (..))
import Look qualified
import NanoUI
  ( AlignX (AlignCenter, AlignEnd, AlignStart)
  , AlignY (AlignMiddle)
  , CanvasConfig (..)
  , CanvasM
  , Color
  , Composition
  , CustomDrawContext (..)
  , FontWeight (..)
  , NanoUI
  , Rect (Rect)
  , UiCursorKind (UiCursorPointer)
  , V2 (V2)
  , canvasConfigured
  , colorTransparent
  , columnWith
  , defaultCanvasConfig
  , drawCircle
  , drawContext
  , drawPath
  , drawRoundedRect
  , drawTextWith
  , fitH
  , fixedW
  , fixedWH
  , gap
  , layersWith
  , lerpColor
  , padLeft
  , respClicked
  , respRect
  , rowWith
  , tight
  , tooltip
  , uiTime
  , wakeAfter
  , withAlpha
  , withKey
  , withTransform
  )
import NanoUI.Monad (liftIO, requestFrame)
import NanoUI.Path qualified as Path
import Parts (Skin (..), bare, button, filled, linkText, paragraph, place)
import Prose (Ink (..))
import Prose qualified
import Room (Room (..))
import Route (Route (..))
import Session (State (..))
import Session qualified

journalView :: App -> State -> Room -> Shades -> SkyLook -> Maybe Composition -> NanoUI ()
journalView app state room shades sky preedit = do
  skyCover app state room shades sky
  columnWith (padLeft room.margin . fixedW (room.margin + room.column) . fitH . bare) $ do
    space 26
    layersWith (fixedWH room.column 60 . bare) $ do
      rowWith (place (-12) 0 358 60 . gap 6 . tight) $
        forM_ (lastDays 7 state.today) (weekDay app state)
      unless (null state.due) . forM_ next $ \topic -> do
        let ink = Prose.face 15 WeightSemiBold Look.muted
        label <- Prose.fitted ink (room.column - 380) (studyLabel state topic)
        width <- Prose.measure ink label
        clicked <- layersWith (place (room.column - width - 1) 18 (width + 1) 24) (linkText ink label)
        when clicked (App.visit app (Subject topic.slug))
    space 40
  blocks app state room.margin room.column Look.accent preedit today
  forM_ shownDays $ \(day, name) -> withKey name $ do
    if room.margin - room.side >= 124
      then
        layersWith (fixedWH room.width 62 . bare) . columnWith (place (room.margin - 112) 60 120 44) $
          pastHeading app day name
      else do
        space 48
        columnWith (padLeft room.margin . fixedW room.width . fitH . bare) (pastHeading app day name)
    blocks app state room.margin room.column Look.accent preedit name
  when (length written > state.earlier) $ do
    space 40
    columnWith (padLeft room.margin . fixedW room.width . fitH . bare) $ do
      more <- button (filled shades.raised shades.line Look.text) Nothing "Dias anteriores"
      when (respClicked more) (App.act app Session.showEarlier)
  where
    today = nameOf state.today
    next = nextTopic state
    written = [info.name | info <- state.infos, info.journal, info.name /= today]
    shownDays = [(day, name) | name <- take state.earlier (Session.pastDays state), Just day <- [dayOf name]]

nextTopic :: State -> Maybe Topic
nextTopic state = Study.nextTopic state.preferences.course state.progress

studyLabel :: State -> Topic -> Text
studyLabel state topic =
  (if Study.statusIn state.progress topic == Learning then "Continuar " else "Começar ")
    <> topic.title

pastHeading :: App -> Day -> Text -> NanoUI ()
pastHeading app day name = do
  pressed <- canvasConfigured pressable {canvasLayout = fixedWH 120 44} $ \(Rect x y _ _) -> do
    context <- drawContext
    let soft = Prose.face 14 WeightMedium (if cdcHovered context then Look.text else Look.muted)
        strong = Prose.face 36 WeightBold Look.text
    drawTextWith
      strong.font
      (V2 (x + 44) (y + 20))
      AlignEnd
      AlignMiddle
      (number (numberOf day))
      strong.color
    drawTextWith soft.font (V2 (x + 52) (y + 12)) AlignStart AlignMiddle (shortWeekdayOf day) soft.color
    drawTextWith soft.font (V2 (x + 52) (y + 29)) AlignStart AlignMiddle (shortMonthOf day) soft.color
  when (respClicked pressed) (App.visit app (Open name))

weekDay :: App -> State -> Day -> NanoUI ()
weekDay app state day = withKey name $ do
  pressed <- canvasConfigured pressable {canvasLayout = fixedWH 46 60} $ \area@(Rect x y w _) -> do
    context <- drawContext
    let soft = if isToday then Look.ink else Look.muted
        center height = V2 (x + w / 2) (y + height)
        ground
          | isToday = Look.accent
          | cdcHovered context = withAlpha Look.text 0.14
          | otherwise = colorTransparent
    drawRoundedRect area 14 ground
    drawTextWith
      (Prose.face 13 WeightNormal soft).font
      (center 15)
      AlignCenter
      AlignMiddle
      (shortWeekdayOf day)
      soft
    drawTextWith
      (Prose.face 18 WeightSemiBold soft).font
      (center 35)
      AlignCenter
      AlignMiddle
      (number (numberOf day))
      soft
    when isWritten (drawCircle (center 51.5) 2.5 (if isToday then Look.ink else Look.accent))
  tooltip pressed (dateOf day)
  when (respClicked pressed) (App.visit app (if isToday then Today else Open name))
  where
    name = nameOf day
    isToday = day == state.today
    isWritten = any ((== name) . (.name)) state.infos

skyCover :: App -> State -> Room -> Shades -> SkyLook -> NanoUI ()
skyCover app state room shades sky = do
  now <- uiTime
  gusted <- liftIO (readIORef app.gust)
  let since = realToFrac (now - gusted)
  resp <- cover
    app
    room
    shades
    banner
    198
    (petals room sky.petal (realToFrac (now - 3600 * fromIntegral (floor (now / 3600) :: Int))) since)
    shake
    $ do
      paragraph room.column (Prose.face 17 WeightSemiBold sky.front) (greeting state.hour)
      space 2
      paragraph room.column (Prose.face 60 WeightExtraBold sky.front) (weekdayOf state.today)
      space 6
      rowWith (fixedWH room.column 30 . gap 18 . tight) $ do
        let small = Prose.face 18 WeightSemiBold sky.front
        dated <- Prose.measure small (dateOf state.today)
        paragraph (dated + 1) small (dateOf state.today)
        when (streak > 0) $ do
          clicked <-
            linkText
              (Prose.face 18 WeightSemiBold (withAlpha sky.front 0.72))
              (if streak == 1 then "1 dia seguido" else number streak <> " dias seguidos")
          when clicked (App.visit app Growth)
      space 14
      forM_ action $ \(label, destination) -> do
        let skin =
              (filled sky.front (lerpColor sky.front sky.air 0.12) sky.air)
                { radius = 15
                , tall = 42
                , edge = 20
                , size = 16
                , weight = WeightBold
                }
        pressed <- button skin Nothing label
        when (respClicked pressed) (App.visit app destination)
  let Rect _ top _ height = respRect resp
  when (top + height > 0) (wakeAfter (1 / 30))
  where
    banner = skyward sky
    streak = Progress.currentStreak state.today state.progress
    due = length state.due
    learned = Set.size (Progress.learnedTopics state.progress)

    action
      | due == 1 = Just ("Revisar 1 cartão", Review)
      | due > 1 = Just ("Revisar " <> number due <> " cartões", Review)
      | otherwise = (\topic -> (studyLabel state topic, Subject topic.slug)) <$> nextTopic state

    shake = do
      pressed <-
        canvasConfigured
          pressable {canvasLayout = place (room.width - room.spot - 180) 70 (room.spot + 180) 110}
          (const (pure ()))
      when (respClicked pressed) $ do
        now <- uiTime
        liftIO (writeIORef app.gust now)
        requestFrame

    petals :: Room -> Color -> Float -> Float -> Rect -> CanvasM ()
    petals around color now since area = do
      forM_ [1 .. min 30 (10 + learned)] $ \index ->
        petal around color area index (fraction ((now + between index 37 20) / time index))
      when (since < 5) . forM_ [1 .. 36] $ \index ->
        let spent = since * 4.5 / time index
         in when (spent < 1) (petal around color area index spent)

    time :: Int -> Float
    time index = 11 + between index 7 9

petal :: Room -> Color -> Rect -> Int -> Float -> CanvasM ()
petal room color (Rect x y w h) index spent =
  withTransform (Path.translate left top <> Path.rotate turn) $
    drawPath (Path.ellipse (V2 0 0) (V2 (size / 2) (size / 3.4))) (withAlpha color fade)
  where
    rise = 225 + between index 41 110
    far = 240 + between index 317 760
    fall = rise - 16 - between index 29 80
    size = 10 + between index 5 9
    left = x + w - room.spot - between index 47 340 + 20 - far * spent
    top = y + h - rise + fall * spent
    turn = sin (spent * 16 + fromIntegral index) * 0.9
    fade = min 1 (min (spent * 10) ((1 - spent) * 8))

between :: Int -> Int -> Int -> Float
between index step size = fromIntegral ((index * step) `mod` size)

fraction :: Float -> Float
fraction value = value - fromIntegral (floor value :: Int)

pressable :: CanvasConfig
pressable = defaultCanvasConfig {canvasCursor = Just (\_ _ _ -> UiCursorPointer)}

number :: Int -> Text
number = T.pack . show
