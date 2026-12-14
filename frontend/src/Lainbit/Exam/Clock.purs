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

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (hush)
import Data.Foldable (for_, sequence_, traverse_)
import Data.Int (ceil, toNumber)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.String (length)
import Effect (Effect)
import Effect.Exception (try)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Timer (IntervalId, clearInterval, setInterval, setTimeout)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Browser (Thing, call, get, make, page, run, set, thing)
import Lainbit.Dom (store, stored)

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
  get "localStorage" page >>= run "removeItem" [ thing storageKey ]
  beat
  tell

listen :: Effect Unit -> Effect (Effect Unit)
listen effect = do
  { next } <- Ref.read listeners
  Ref.modify_ (\all -> { next: next + 1, effects: Map.insert next effect all.effects }) listeners
  beat
  pure (Ref.modify_ (\all -> all { effects = Map.delete next all.effects }) listeners)

read :: Effect (Maybe Saved)
read = do
  saved <- stored storageKey
  pure (saved >>= \text -> hush (parseJson text >>= decodeJson))

write :: Saved -> Effect Unit
write clock = do
  store storageKey (stringify (encodeJson clock))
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

chime :: Effect Unit
chime = void $ try do
  sound <- make "AudioContext" []
  opening <- get "currentTime" sound
  output <- get "destination" sound
  for_ (Array.mapWithIndex (\index pitch -> { pitch, at: opening + toNumber index * 0.22 }) [ 523.25, 659.25, 783.99 ]) (ring sound output)
  void (setTimeout 2500 (run "close" [] sound))

ring :: Thing -> Thing -> { pitch :: Number, at :: Number } -> Effect Unit
ring sound output { pitch, at } = do
  note <- call "createOscillator" [] sound
  volume <- call "createGain" [] sound
  gain <- get "gain" volume
  get "frequency" note >>= set "value" pitch
  run "setValueAtTime" [ thing 0.0001, thing at ] gain
  run "exponentialRampToValueAtTime" [ thing 0.16, thing (at + 0.03) ] gain
  run "exponentialRampToValueAtTime" [ thing 0.0001, thing (at + 1.1) ] gain
  run "connect" [ volume ] note
  run "connect" [ output ] volume
  run "start" [ thing at ] note
  run "stop" [ thing (at + 1.2) ] note

now :: Effect Number
now = get "Date" page >>= call "now" []

storageKey :: String
storageKey = "lainbit.clock"

face :: Int -> String
face seconds = show (seconds / 60) <> ":" <> padded (seconds `mod` 60)
  where
  padded number = if length (show number) == 1 then "0" <> show number else show number
