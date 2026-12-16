module Lainbit.Exam.Clock
  ( Clock
  , current
  , start
  , toggle
  , stop
  , listen
  , face
  ) where

import Prelude

import Data.DateTime.Instant (fromDateTime, unInstant)
import Data.Foldable (for_, sequence_, traverse_)
import Data.Int (ceil, toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.Newtype (unwrap)
import Data.String (length)
import Effect (Effect)
import Effect.Now (nowDateTime)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Timer (IntervalId, clearInterval, setInterval)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Dom.Sound (chime)
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage

type Clock = { label :: String, href :: String, left :: Int, total :: Int, running :: Boolean }

type Saved = { label :: String, href :: String, left :: Int, total :: Int, until :: Maybe Number }

listeners :: Ref { next :: Int, effects :: Map Int (Effect Unit) }
listeners = unsafePerformEffect (Ref.new { next: 0, effects: Map.empty })

pulse :: Ref (Maybe IntervalId)
pulse = unsafePerformEffect (Ref.new Nothing)

current :: Effect (Maybe Clock)
current = do
  saved <- read
  moment <- now
  pure (view moment <$> saved)

start :: String -> String -> Int -> Effect Unit
start label href minutes = do
  moment <- now
  let total = minutes * 60
  write { label, href, total, left: total, until: Just (moment + toNumber total * 1000.0) }

toggle :: Effect Unit
toggle = do
  moment <- now
  saved <- read
  for_ saved \clock -> do
    let left = leftOf moment clock
    write case clock.until of
      Nothing -> clock { until = Just (moment + toNumber left * 1000.0) }
      Just _ -> clock { left = left, until = Nothing }

stop :: Effect Unit
stop = do
  Storage.remove storageKey
  beat
  tell

listen :: Effect Unit -> Effect (Effect Unit)
listen effect = do
  { next } <- Ref.read listeners
  Ref.modify_ (\all -> { next: next + 1, effects: Map.insert next effect all.effects }) listeners
  beat
  pure (Ref.modify_ (\all -> all { effects = Map.delete next all.effects }) listeners)

read :: Effect (Maybe Saved)
read = Storage.read storageKey

write :: Saved -> Effect Unit
write clock = do
  Storage.write storageKey clock
  beat
  tell

view :: Number -> Saved -> Clock
view moment clock = { label: clock.label, href: clock.href, left, total: clock.total, running: clock.until /= Nothing && left > 0 }
  where
  left = leftOf moment clock

leftOf :: Number -> Saved -> Int
leftOf moment clock = maybe clock.left (\until -> max 0 (ceil ((until - moment) / 1000.0))) clock.until

tell :: Effect Unit
tell = Ref.read listeners >>= _.effects >>> sequence_

beat :: Effect Unit
beat = do
  Ref.read pulse >>= traverse_ clearInterval
  Ref.write Nothing pulse
  clock <- current
  when (map _.running clock == Just true) do
    timer <- setInterval 1000 tick
    Ref.write (Just timer) pulse

tick :: Effect Unit
tick = do
  moment <- now
  saved <- read
  case saved of
    Just clock | clock.until /= Nothing && leftOf moment clock == 0 -> do
      write clock { left = 0, until = Nothing }
      chime
    _ -> tell

now :: Effect Number
now = nowDateTime <#> \at -> unwrap (unInstant (fromDateTime at))

storageKey :: Key Saved
storageKey = Storage.key "lainbit.clock"

face :: Int -> String
face seconds = show (seconds / 60) <> ":" <> padded (seconds `mod` 60)
  where
  padded number = if length (show number) == 1 then "0" <> show number else show number
