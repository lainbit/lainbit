module TrailView (trailView) where

import App (App (..), Dialog (TeacherMenu))
import App qualified
import Control.Monad (forM, forM_, unless, when)
import Cover (Banner (..), choiceSkin, cover, toned)
import Data.List (zip4)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Gallery qualified
import Goals (space)
import Icon (icon)
import Icon qualified
import Lainbit.Preferences (Preferences (..))
import Lainbit.Roadmap
  ( Course (..)
  , Status (..)
  , Topic (..)
  , Track
  , courseName
  , trackCourse
  , trackName
  )
import Lainbit.Study (Tally (..))
import Lainbit.Study qualified as Study
import Lainbit.Wrap qualified as Wrap
import Look (Look (..), Shades (..), Tone (..))
import Look qualified
import NanoUI
  ( AlignX (AlignCenter)
  , AlignY (AlignMiddle)
  , CanvasConfig (..)
  , CustomDrawContext (..)
  , FontWeight (..)
  , NanoUI
  , PointerMode (PointerPass)
  , Rect (Rect)
  , UiCursorKind (UiCursorPointer)
  , V2 (V2)
  , canvas
  , canvasConfigured
  , columnWith
  , defaultCanvasConfig
  , drawCircle
  , drawContext
  , drawRect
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
  , respRect
  , rowWith
  , tight
  , tooltip
  , withKey
  )
import Parts (Skin (..), bare, button, contained, covering, paragraph, place, quiet, roundedOff)
import Prose (Ink (..))
import Prose qualified
import Room (Room (..))
import Route (Route (..))
import Session (State (..))

trailView :: App -> State -> Room -> Shades -> Course -> NanoUI ()
trailView app state room shades course = do
  _ <- cover app room shades banner 114 (const (pure ())) (pure ()) $ do
    paragraph room.column (Prose.face 52 WeightExtraBold banner.front) (courseName course)
    space 18
    rowWith (gap 8 . tight) . forM_ [minBound .. maxBound] $ \other -> withKey (courseName other) $ do
      pressed <- button (choiceSkin banner (other == course)) Nothing (courseName other)
      when (respClicked pressed) (App.visit app (Trail other))
  space 38
  columnWith (padLeft room.wideMargin . fixedW (room.wideMargin + room.wide) . fitH . gap 44 . tight) $
    forM_ [tally | tally <- Study.tallies state.progress, trackCourse tally.track == course] $ \tally ->
      withKey (trackName tally.track) (subject app state room shades tally)
  where
    banner =
      toned (Look.Look (Look.tone "verde") (Just (if course == Enem then "Geography" else "Foundations")))

subject :: App -> State -> Room -> Shades -> Tally -> NanoUI ()
subject app state room shades tally = rowWith (fixedW room.wide . fitH . gap 26 . tight) $ do
  thumb <- Gallery.picture app.gallery (Gallery.thumbFile look.tone.file)
  art <- maybe (pure Nothing) (Gallery.picture app.gallery . Gallery.artFile) look.art
  _ <- canvas (fixedWH 112 (88 + lift)) $ \(Rect x y _ _) -> do
    let tile = Rect x (y + lift) 112 88
    drawRect tile look.tone.air
    covering tile thumb
    contained (Rect (x + 8) (y + lift + 8) 96 76) art
    roundedOff tile 20 shades.background
  columnWith (fixedW 168 . fitH . bare) $ do
    when (lift > 0) (space lift)
    paragraph 168 (Prose.face 21 WeightBold Look.text) (trackName tally.track)
    paragraph
      168
      (Prose.face 15 WeightNormal Look.muted)
      (T.pack (show tally.learned) <> " de " <> T.pack (show tally.total))
    unless (null (Study.teachersOf tally.track)) $ do
      let favourite =
            fromMaybe "Qualquer professor" (Map.lookup (T.pack (show tally.track)) state.preferences.teachers)
      shown <- Prose.fitted (Prose.face 15 WeightNormal Look.muted) 160 favourite
      pressed <-
        button
          (quiet Look.muted shades.raised) {edge = 4, tall = 28, radius = 8, weight = WeightNormal}
          Nothing
          shown
      let Rect x y _ h = respRect pressed
      when (respClicked pressed) (App.present app (TeacherMenu tally.track (V2 x (y + h + 4))) "")
  stops app state look.tone shades (room.wide - 112 - 168 - 52) lift tally.track
  where
    look = Look.trackLook tally.track
    lift =
      if any ((== Learning) . Study.statusIn state.progress) (Study.topicsOf tally.track) then 40 else 0

stops :: App -> State -> Tone -> Shades -> Float -> Float -> Track -> NanoUI ()
stops app state tone shades width lift track =
  columnWith (fixedW width . fitH . gap 26 . tight) . forM_ (chunks columns steps) $ \line -> do
    texts <- forM line $ \(topic, _, _, _) -> Wrap.wrap Prose.measure (cell - 10) [(labelInk topic, topic.title)]
    let height = lift + 40 + 18 * fromIntegral (maximum (1 : map length texts))
    rowWith (fixedWH width height . gap 0 . tight) . forM_ (zip3 [0 :: Int ..] line texts) $ \(index, (topic, status, previous, hasNext), rows) ->
      withKey topic.slug (stop index (length line) topic status previous hasNext rows height)
  where
    topics = Study.topicsOf track
    statuses = map (Study.statusIn state.progress) topics
    steps = zip4 topics statuses (Nothing : map Just statuses) (map (const True) (drop 1 topics) <> [False])
    total = length topics
    columns
      | total <= 5 = max 1 total
      | total <= 8 = 4
      | total <= 10 = 5
      | otherwise = 6
    cell = width / fromIntegral columns
    dim = lerpColor shades.background tone.color 0.38

    labelInk :: Topic -> Ink
    labelInk topic
      | Study.statusIn state.progress topic == Locked = Prose.face 14 WeightNormal Look.muted
      | otherwise = Prose.face 14 WeightSemiBold Look.text

    path before = if before == Learned then tone.color else dim

    stop
      :: Int -> Int -> Topic -> Status -> Maybe Status -> Bool -> [Wrap.Row Ink] -> Float -> NanoUI ()
    stop index count topic status previous hasNext rows height = layersWith (fixedWH cell height . bare) $ do
      bit <-
        if status == Learning then Gallery.picture app.gallery (Gallery.artFile "bit") else pure Nothing
      resp <-
        canvasConfigured
          defaultCanvasConfig
            { canvasLayout = fixedWH cell height
            , canvasCursor = Just (\_ _ _ -> UiCursorPointer)
            }
          $ \(Rect x y w _) -> do
            context <- drawContext
            let middle = x + w / 2
                center = V2 middle (y + lift + 14.5)
                radius = (if status == Locked then 8.5 else 14.5) * (if cdcHovered context then 1.15 else 1)
                rim = if status == Locked then dim else tone.color
            when (index > 0) $ forM_ previous $ \before -> drawRect (Rect x (y + lift + 12) (w / 2) 5) (path before)
            when (hasNext && index + 1 < count) $ drawRect (Rect middle (y + lift + 12) (w / 2) 5) (path status)
            drawCircle center radius rim
            unless (status `elem` [Learned, Learning]) (drawCircle center (radius - 4) shades.background)
            contained (Rect (middle - 25) (y + lift - 42) 50 52) bit
            forM_ (zip [0 :: Int ..] rows) $ \(line, row) ->
              let ink = labelInk topic
               in drawTextWith
                    ink.font
                    (V2 middle (y + lift + 47 + 18 * fromIntegral line))
                    AlignCenter
                    AlignMiddle
                    (rowText row)
                    ink.color
      when (status == Learned) $
        icon (place (cell / 2 - 8) (lift + 6.5) 16 16 . pointer PointerPass) Look.ink Icon.check
      tooltip resp (statusName status)
      when (respClicked resp) (App.visit app (Subject topic.slug))

rowText :: Wrap.Row Ink -> Text
rowText row = T.strip (foldMap pieceText row.pieces)

pieceText :: Wrap.Piece Ink -> Text
pieceText piece = piece.text

statusName :: Status -> Text
statusName = \case
  Locked -> "Bloqueado"
  Available -> "Liberado"
  Learning -> "Estudando"
  Learned -> "Aprendido"

chunks :: Int -> [a] -> [[a]]
chunks size found = case splitAt size found of
  ([], _) -> []
  (line, rest) -> line : chunks size rest
