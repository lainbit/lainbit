module Lainbit.Mobile.Screen.Exam.Charts
  ( climb
  , trend
  , hasTrend
  ) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Screen.Exam.Desk (areaTone, wrapped)
import Lainbit.Mobile.Tokens
import Lainbit.Mock
import Lainbit.Paper
import Native.View

data Point = Point
  { x :: Double
  , y :: Double
  }

climb :: Double -> Int -> Int -> [Mock] -> View msg
climb room goal total mocks =
  stack
    [keyed "climb", height climbHeight, wide]
    ( [dot index | goal > 0, index <- [0 .. floor (room / 10)]]
        <> path "path" (mix hue bg 0.7) 5 points
        <> [ label
               ([keyed "goal", ink muted, at 0 (goalLine - 28)] <> body 400 14)
               ("meta " <> number goal)
           | goal > 0
           ]
        <> concat (zipWith3 mark [0 ..] points mocks)
    )
  where
    hue = blue.tone
    final = length mocks - 1
    goalShare = 100 * fromIntegral goal / fromIntegral (max 1 total)
    shares = map percentOf mocks
    values = shares <> [goalShare | goal > 0]
    low = minimum values
    high = max (low + 10) (maximum values)
    heightOf share = climbHeight * (88 - (share - low) / (high - low) * 68) / 100
    goalLine = heightOf goalShare
    points =
      [ Point {x = room * (6 + 86 * fromIntegral index / fromIntegral final) / 100, y = heightOf share}
      | (index, share) <- zip [0 :: Int ..] shares
      ]
    dot :: Int -> View msg
    dot index =
      column
        ( [keyed ("dot-" <> number index), fill muted, at (fromIntegral index * 10) (goalLine - 1)]
            <> circle 2
        )
        []
    mark index point mock =
      mask "bear" side hue [keyed ("bear-" <> number index), at (point.x - side / 2) (point.y - side / 2)]
        : [ label
              ( [ keyed ("hits-" <> number index)
                , width 80
                , centered
                , ink foreground
                , at (point.x - 40) (point.y - side / 2 - (if isLast then 28 else 29))
                ]
                  <> (if isLast then display 700 24 <> [leading 24] else body 700 16)
              )
              (number (hitsOf mock))
          | isLast || index == 0
          ]
      where
        isLast = index == final
        side = if isLast then 40 else 30

climbHeight, trendHeight, trendIndent :: Double
climbHeight = 200
trendHeight = 210
trendIndent = 42

percentOf :: Mock -> Double
percentOf mock
  | totalOf mock == 0 = 0
  | otherwise =
      fromIntegral
        (round (100 * fromIntegral (hitsOf mock) / fromIntegral (totalOf mock) :: Double) :: Int)

hasTrend :: [Mock] -> Bool
hasTrend = (>= 2) . length . filter (not . Map.null . (.scores))

trend :: Double -> [Mock] -> View msg
trend across mocks =
  column
    [keyed "trend", gap 16]
    [ label ([keyed "heading", ink foreground] <> headingText) "Sua nota por área"
    , stack
        [keyed "plot", height trendHeight, wide]
        (concatMap ruled rules <> concatMap curveOf areas <> concatMap dotsOf areas)
    , wrapped "legend" 8 (map legend areas)
    ]
  where
    room = across - trendIndent
    scored = filter (not . Map.null . (.scores)) mocks
    values = concatMap (Map.elems . (.scores)) scored
    low = (minimum values - 30) `div` 50 * 50
    high = max (low + 150) ((maximum values + 79) `div` 50 * 50)
    rules = filter ((== 0) . (`mod` (if high - low > 300 then 100 else 50))) [low .. high]
    areas = [area | area <- [minBound .. maxBound], any (Map.member area . (.scores)) scored]
    heightOf score = trendHeight * (94 - fromIntegral (score - low) / fromIntegral (high - low) * 86) / 100
    pointsOf area =
      [ Point
          { x = trendIndent + room * (4 + 92 * fromIntegral index / fromIntegral (length scored - 1)) / 100
          , y = heightOf score
          }
      | (index, mock) <- zip [0 :: Int ..] scored
      , Just score <- [Map.lookup area mock.scores]
      ]
    ruled score =
      [ column
          [ keyed ("rule-" <> number score)
          , width room
          , height 1
          , fill line
          , at trendIndent (heightOf score)
          ]
          []
      , label
          ([keyed ("score-" <> number score), ink muted, at 0 (heightOf score - 10)] <> body 400 13)
          (number score)
      ]
    curveOf area = path (areaName area) (areaTone area).tone 4 (pointsOf area)
    dotsOf area =
      [ column
          ( [ keyed (areaName area <> "-dot-" <> number index)
            , fill (areaTone area).tone
            , stroke 3 bg
            , at (point.x - 6) (point.y - 6)
            ]
              <> circle 12
          )
          []
      | (index, point) <- zip [0 ..] (pointsOf area)
      ]
    legend area =
      row
        [keyed (areaName area), hug, gap 8, padding 0 12 0 0]
        ( column
            [keyed "swatch", width 12, height 12, corner 4, fill (areaTone area).tone]
            []
            : label ([keyed "name", ink muted] <> copyText) (areaName area)
            : [ label ([keyed "score", ink foreground] <> body 700 16) (number score)
              | score <- take 1 [found | mock <- reverse scored, Just found <- [Map.lookup area mock.scores]]
              ]
        )

at :: Double -> Double -> Attr msg
at left top = margin top 0 0 left

path :: Text -> Color -> Double -> [Point] -> [View msg]
path name color thick points = zipWith3 segment [0 ..] points (drop 1 points)
  where
    segment index from to =
      let (over, under) = (to.x - from.x, to.y - from.y)
          long = sqrt (over * over + under * under) + thick
       in column
            [ keyed (name <> "-" <> number index)
            , width long
            , height thick
            , corner (thick / 2)
            , fill color
            , turned (atan2 under over * 180 / pi)
            , at ((from.x + to.x - long) / 2) ((from.y + to.y - thick) / 2)
            ]
            []
