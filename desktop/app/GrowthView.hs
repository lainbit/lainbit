module GrowthView (growthView) where

import App (App)
import Control.Monad (forM_, when)
import Cover (Banner (..), cover, toned)
import Data.Text (Text)
import Data.Text qualified as T
import Goals (heading, space)
import Lainbit.Calendar (dateOf)
import Lainbit.Progress qualified as Progress
import Lainbit.Roadmap (Course, courseName, trackCourse, trackName)
import Lainbit.Study (Tally (..))
import Lainbit.Study qualified as Study
import Look (Look (..), Shades (..), Tone (..))
import Look qualified
import NanoUI
  ( AlignX (AlignStart)
  , AlignY (AlignMiddle)
  , FontWeight (..)
  , NanoUI
  , Rect (Rect)
  , V2 (V2)
  , canvas
  , columnWith
  , drawRoundedRect
  , drawTextWith
  , fitH
  , fixedW
  , fixedWH
  , lerpColor
  , padLeft
  , respRect
  , tooltip
  , uiMousePos
  , withKey
  )
import Parts (bare, isOver, paragraph)
import Prose (Ink (..))
import Prose qualified
import Room (Room (..))
import Session (State (..))

growthView :: App -> State -> Room -> Shades -> NanoUI ()
growthView app state room shades = do
  _ <- cover app room shades banner 94 (const (pure ())) (pure ()) $ do
    paragraph
      room.column
      (Prose.face 52 WeightExtraBold banner.front)
      (counted streak "dia seguido" "dias seguidos")
    space 10
    paragraph (room.column - 100) (Prose.face 18 WeightNormal banner.front) $
      "Nível "
        <> number level
        <> ". Faltam "
        <> number (Progress.levelStart (level + 1) - points)
        <> " XP para o próximo."
  space 22
  columnWith (padLeft room.margin . fixedW (room.margin + room.column) . fitH . bare) $ do
    heatmap state room.column shades
    forM_ [minBound .. maxBound] $ \course -> withKey (courseName course) (courseTracks state room.column shades course)
  where
    banner = toned (Look.Look (Look.tone "laranja") (Just "flame"))
    streak = Progress.currentStreak state.today state.progress
    points = Progress.xp state.progress
    level = Progress.levelFor points

heatmap :: State -> Float -> Shades -> NanoUI ()
heatmap state width shades = do
  resp <- canvas (fixedWH width (each * 7 + between * 6)) $ \(Rect x y _ _) ->
    forM_ (zip [0 ..] days) $ \(index, day) -> do
      let (week, weekday) = index `divMod` (7 :: Int)
          level = fromIntegral (Study.heat (Study.activityOn state.progress day)) * 0.25
      drawRoundedRect
        (Rect (x + fromIntegral week * step) (y + fromIntegral weekday * step) each each)
        (each * 0.3)
        $ lerpColor shades.raised (Look.tone "laranja").color level
  over <- isOver resp
  V2 mouseX mouseY <- uiMousePos
  let Rect x y _ _ = respRect resp
      index = floor ((mouseX - x) / step) * 7 + min 6 (floor ((mouseY - y) / step))
  when over . forM_ (take 1 (drop index days)) $ \day ->
    tooltip resp (dateOf day <> ": " <> amount (Study.activityOn state.progress day))
  where
    days = Study.heatmapDays state.today
    weeks = fromIntegral ((length days + 6) `div` 7)
    between = 5
    each = (width - between * (weeks - 1)) / weeks
    step = each + between
    amount = \case
      0 -> "sem atividade"
      count -> counted count "atividade" "atividades"

courseTracks :: State -> Float -> Shades -> Course -> NanoUI ()
courseTracks state width shades course = do
  space 56
  heading width (courseName course)
  space 10
  forM_ [tally | tally <- Study.tallies state.progress, trackCourse tally.track == course] $ \tally ->
    withKey (trackName tally.track) $ do
      let look = Look.trackLook tally.track
          ink = Prose.face 17 WeightNormal Look.text
          room = width - 216
          between = 6
          each = (room - between * fromIntegral (tally.total - 1)) / fromIntegral (max 1 tally.total)
      resp <- canvas (fixedWH width 42) $ \(Rect x y _ h) -> do
        drawTextWith ink.font (V2 x (y + h / 2)) AlignStart AlignMiddle (trackName tally.track) ink.color
        forM_ [0 .. tally.total - 1] $ \index ->
          drawRoundedRect
            (Rect (x + 216 + (each + between) * fromIntegral index) (y + h / 2 - 8) each 16)
            (min 8 (each / 2))
            $ if index < tally.learned then look.tone.color else shades.raised
      tooltip resp (number tally.learned <> " de " <> number tally.total)

counted :: Int -> Text -> Text -> Text
counted count one many = number count <> " " <> (if count == 1 then one else many)

number :: Int -> Text
number = T.pack . show
