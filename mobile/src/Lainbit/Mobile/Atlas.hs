module Lainbit.Mobile.Atlas
  ( Chart (..)
  , Place (..)
  , Edge (..)
  , chart
  , nodeHeight
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text qualified as T
import Lainbit.Calendar (titleOf)
import Lainbit.Notes (PageInfo (..), PageName, nameKey)

data Chart = Chart {places :: [Place], edges :: [Edge], across :: Double, down :: Double}
  deriving stock (Show, Eq)

data Place = Place {name :: PageName, width :: Double, x :: Double, y :: Double}
  deriving stock (Show, Eq)

data Edge = Edge {source :: PageName, target :: PageName}
  deriving stock (Show, Eq)

data Vec = Vec !Double !Double

data Body = Body {index :: !Int, at :: !Vec, pace :: !Vec, wide :: !Double}

chart :: Double -> [PageInfo] -> Chart
chart room infos = framed edges (zipWith place shown (simulate room (map widthOf shown) pairs))
  where
    byKey = Map.fromList [(nameKey info.name, info.name) | info <- infos]
    edges =
      [ Edge info.name other
      | info <- infos
      , link <- info.links
      , Just other <- [Map.lookup (nameKey link) byKey]
      , other /= info.name
      ]
    isLinked name = any (\edge -> name `elem` [edge.source, edge.target]) edges
    shown = [info.name | info <- infos, not info.journal || isLinked info.name]
    indices = Map.fromList (zip shown [0 ..])
    pairs =
      mapMaybe (\edge -> (,) <$> Map.lookup edge.source indices <*> Map.lookup edge.target indices) edges
    place name body = let Vec x y = body.at in Place {name, width = body.wide, x, y}

widthOf :: PageName -> Double
widthOf name = fromIntegral (T.length (titleOf name)) * letter + 40
  where
    letter = 9.2

nodeHeight, margin :: Double
nodeHeight = 48
margin = 20

framed :: [Edge] -> [Place] -> Chart
framed edges places =
  Chart
    { places = [place {x = place.x - left, y = place.y - top} | place <- places]
    , edges
    , across = right - left
    , down = bottom - top
    }
  where
    left = minimum (0 : [place.x - place.width / 2 | place <- places]) - margin
    right = maximum (0 : [place.x + place.width / 2 | place <- places]) + margin
    top = minimum (0 : [place.y - nodeHeight / 2 | place <- places]) - margin
    bottom = maximum (0 : [place.y + nodeHeight / 2 | place <- places]) + margin

simulate :: Double -> [Double] -> [(Int, Int)] -> [Body]
simulate room widths pairs = foldl' (flip (tick room pairs)) (zipWith born [0 ..] widths) alphas
  where
    count = length widths
    rounds = max 40 (min 300 (effort `div` max 1 (count * count)))
    effort = 3000000
    alphas = take rounds (drop 1 (iterate (* (0.001 ** (1 / fromIntegral rounds))) 1))
    born index wide =
      let turn = fromIntegral index * goldenAngle
       in Body {index, at = Vec (nudge * cos turn) (nudge * sin turn), pace = Vec 0 0, wide}
    goldenAngle = pi * (3 - sqrt 5)
    nudge = 1e-6

tick :: Double -> [(Int, Int)] -> Double -> [Body] -> [Body]
tick room pairs alpha bodies = map (settle . parted) pulled
  where
    pulled = map (\body -> push body (foldl' add (homing body) (springs body <> repulsions body))) bodies
    repulsions body = map (repulsion body) (others body bodies)
    parted body = push body (foldl' add (Vec 0 0) (map (collision body) (others body pulled)))
    others body = filter ((/= body.index) . (.index))
    known = Map.fromList [(body.index, body) | body <- bodies]
    degrees = Map.fromListWith (+) (concat [[(a, 1 :: Double), (b, 1)] | (a, b) <- pairs])
    degreeOf body = Map.findWithDefault 1 body.index degrees
    homing body = let Vec x y = body.at in Vec (-(x * 0.06 * alpha)) (-(y * 0.12 * alpha))
    repulsion body other =
      let gap = other.at `minus` body.at
       in scaled (-(420 * alpha / max 1 (squared gap))) gap
    springs body =
      [ spring body other
      | (a, b) <- pairs
      , Just other <-
          [ if a == body.index
              then Map.lookup b known
              else if b == body.index then Map.lookup a known else Nothing
          ]
      ]
    spring body other =
      let gap = ahead other `minus` ahead body
          far = sqrt (squared gap)
          mine = degreeOf body
          theirs = degreeOf other
       in scaled ((far - 130) / far * alpha / min mine theirs * theirs / (mine + theirs)) gap
    collision body other =
      let gap = ahead body `minus` ahead other
          far = sqrt (squared gap)
          mine = radius body
          theirs = radius other
       in if far < mine + theirs
            then scaled ((mine + theirs - far) / far * theirs ^ two / (mine ^ two + theirs ^ two)) gap
            else Vec 0 0
    two = 2 :: Int
    radius body = min body.wide (room * 0.45) / 2 + 14
    settle body =
      let pace = scaled 0.6 body.pace
          Vec x y = body.at `add` pace
          reach = max 0 ((room - body.wide) / 2)
       in body {at = Vec (max (-reach) (min reach x)) y, pace}

ahead :: Body -> Vec
ahead body = body.at `add` body.pace

push :: Body -> Vec -> Body
push body force = body {pace = body.pace `add` force}

add, minus :: Vec -> Vec -> Vec
add (Vec a b) (Vec c d) = Vec (a + c) (b + d)
minus (Vec a b) (Vec c d) = Vec (a - c) (b - d)

scaled :: Double -> Vec -> Vec
scaled factor (Vec a b) = Vec (factor * a) (factor * b)

squared :: Vec -> Double
squared (Vec a b) = a * a + b * b
