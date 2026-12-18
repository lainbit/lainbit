module Lainbit.Together.Room
  ( Card
  , Clock
  , Line
  , Message(..)
  , Person
  , Pace
  , Phase(..)
  , Pick
  , Room
  , Sheet
  , Stamp
  , State
  , Told
  , adopt
  , advance
  , decode
  , encode
  , explainer
  , fresh
  , leftAt
  , meet
  , next
  , paces
  , part
  , isFilming
  , pickOf
  , restart
  , present
  , say
  , settle
  , snapshot
  , tidy
  , toggle
  , recolour
  , tones
  , wave
  , lengthOf
  , presenter
  , recorders
  , Live
  , Kind(..)
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson, parseJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (hush)
import Data.Foldable (any)
import Data.Int (ceil, toNumber)
import Data.Ord (abs)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String as String

type Stamp = { count :: Int, by :: String }

type Pick = { question :: String, letter :: String }

type Live = { voice :: Boolean, screen :: Boolean, recording :: Boolean, camera :: Maybe Boolean }

type Card = { name :: String, tone :: String, doing :: String, pick :: Maybe Pick, live :: Live }

type Person = { id :: String, card :: Card, waves :: Int, since :: Number }

type Pace = { focus :: Int, rest :: Int }

data Phase = Focusing | Resting

derive instance Eq Phase

type Clock = { stamp :: Stamp, phase :: Phase, pace :: Pace, left :: Int, until :: Maybe Number, done :: Int }

type Sheet = { stamp :: Stamp, file :: String, question :: String, shown :: Boolean }

data Kind = Spoken | Arrived | Departed

derive instance Eq Kind

type Line = { from :: String, name :: String, tone :: String, text :: String, kind :: Kind, at :: Number }

type Room =
  { self :: String
  , since :: Number
  , me :: Card
  , waves :: Int
  , others :: Array Person
  , clock :: Clock
  , sheet :: Maybe Sheet
  , talk :: Array Line
  }

type Told = { stamp :: Stamp, phase :: String, pace :: Pace, left :: Int, running :: Boolean, done :: Int }

type State = { card :: Card, here :: Number, clock :: Told, sheet :: Maybe Sheet }

data Message = Present State | Said String | Waved | Full

fresh :: { self :: String, name :: String, tone :: String, since :: Number } -> Room
fresh { self, name, tone, since } =
  { self
  , since
  , waves: 0
  , me: { name: tidy 24 name, tone, doing: "", pick: Nothing, live: silent }
  , others: []
  , clock: { stamp: { count: 0, by: "" }, phase: Focusing, pace: { focus: 25, rest: 5 }, left: 25 * 60, until: Nothing, done: 0 }
  , sheet: Nothing
  , talk: []
  }

silent :: Live
silent = { voice: false, screen: false, recording: false, camera: Nothing }

paces :: Array Pace
paces = [ { focus: 25, rest: 5 }, { focus: 50, rest: 10 } ]

tidy :: Int -> String -> String
tidy size = String.take size <<< String.trim

encode :: Message -> String
encode = stringify <<< case _ of
  Present state -> encodeJson { kind: "present", state }
  Said text -> encodeJson { kind: "said", text }
  Waved -> encodeJson { kind: "waved" }
  Full -> encodeJson { kind: "full" }

decode :: String -> Maybe Message
decode text
  | String.length text > 8000 = Nothing
  | otherwise = do
      json <- hush (parseJson text)
      { kind } :: { kind :: String } <- hush (decodeJson json)
      case kind of
        "present" -> do
          { state } :: { state :: State } <- hush (decodeJson json)
          pure (Present state)
        "said" -> do
          said :: { text :: String } <- hush (decodeJson json)
          pure (Said (tidy 500 said.text))
        "waved" -> Just Waved
        "full" -> Just Full
        _ -> Nothing

snapshot :: Number -> Room -> Message
snapshot moment room = Present
  { card: room.me
  , here: moment - room.since
  , clock:
      { stamp: room.clock.stamp
      , phase: if room.clock.phase == Focusing then "focus" else "rest"
      , pace: room.clock.pace
      , left: leftAt moment room.clock
      , running: isJust room.clock.until
      , done: room.clock.done
      }
  , sheet: room.sheet
  }

meet :: String -> Room -> Room
meet id room
  | Array.any (\person -> person.id == id) room.others = room
  | otherwise = room { others = Array.snoc room.others { id, card: { name: "", tone: "blue", doing: "", pick: Nothing, live: silent }, waves: 0, since: 0.0 } }

part :: String -> Room -> Room
part id room = room { others = Array.filter (\person -> person.id /= id) room.others }

adopt :: Number -> String -> State -> Room -> Room
adopt moment id state room = room
  { others = map (\person -> if person.id == id then person { card = card, since = moment - state.here } else person) room.others
  , clock = fromMaybe room.clock (clockFrom moment state.clock >>= newer room.clock)
  , sheet = (state.sheet >>= \sheet -> maybe (Just sheet) (\mine -> newer mine sheet) room.sheet) <|> room.sheet
  }
  where
  card = { name: tidy 24 state.card.name, tone: if Array.elem state.card.tone tones then state.card.tone else "blue", doing: tidy 80 state.card.doing, pick: state.card.pick, live: state.card.live }

newer :: forall r. { stamp :: Stamp | r } -> { stamp :: Stamp | r } -> Maybe { stamp :: Stamp | r }
newer mine theirs
  | compare theirs.stamp mine.stamp == GT = Just theirs
  | otherwise = Nothing

clockFrom :: Number -> Told -> Maybe Clock
clockFrom moment told = do
  pace <- Array.find (_ == told.pace) paces
  phase <- case told.phase of
    "focus" -> Just Focusing
    "rest" -> Just Resting
    _ -> Nothing
  let left = clamp 0 (lengthOf phase pace) told.left
  pure { stamp: told.stamp, phase, pace, left, until: if told.running then Just (moment + toNumber left * 1000.0) else Nothing, done: max 0 told.done }

lengthOf :: Phase -> Pace -> Int
lengthOf phase pace = 60 * case phase of
  Focusing -> pace.focus
  Resting -> pace.rest

leftAt :: Number -> Clock -> Int
leftAt moment clock = maybe clock.left (\until -> max 0 (ceil ((until - moment) / 1000.0))) clock.until

next :: String -> Stamp -> Stamp
next by stamp = { count: stamp.count + 1, by }

toggle :: Number -> Room -> Room
toggle moment room = room
  { clock = room.clock
      { stamp = next room.self room.clock.stamp
      , left = left
      , until = case room.clock.until of
          Nothing -> Just (moment + toNumber left * 1000.0)
          Just _ -> Nothing
      }
  }
  where
  left = leftAt moment room.clock

restart :: Phase -> Pace -> Room -> Room
restart phase pace room = room { clock = { stamp: next room.self room.clock.stamp, phase, pace, left: lengthOf phase pace, until: Nothing, done: room.clock.done } }

advance :: Number -> Clock -> Maybe Clock
advance moment clock = case clock.until of
  Just until | until <= moment -> do
    let
      phase = if clock.phase == Focusing then Resting else Focusing
      size = lengthOf phase clock.pace
      turned = { stamp: next "" clock.stamp, phase, pace: clock.pace, left: size, until: Just (until + toNumber size * 1000.0), done: clock.done + (if clock.phase == Focusing then 1 else 0) }
    advance moment turned <|> Just turned
  _ -> Nothing

tones :: Array String
tones = [ "green", "blue", "yellow", "coral", "purple", "orange" ]

recolour :: Room -> Maybe Room
recolour room =
  if any clashes (present room) then
    Array.head (Array.difference tones (map _.card.tone (present room))) <#> \tone -> room { me = room.me { tone = tone } }
  else Nothing
  where
  clashes person = person.card.tone == room.me.tone && cameFirst person
  cameFirst person = if abs (person.since - room.since) < 1500.0 then person.id < room.self else person.since < room.since

wave :: String -> Room -> Room
wave id room
  | id == room.self = room { waves = room.waves + 1 }
  | otherwise = room { others = map (\person -> if person.id == id then person { waves = person.waves + 1 } else person) room.others }

say :: Line -> Room -> Room
say line room = room { talk = Array.takeEnd 200 (Array.snoc room.talk line) }

pickOf :: Sheet -> Card -> Maybe String
pickOf sheet card = card.pick >>= \pick -> if pick.question == sheet.question then Just pick.letter else Nothing

present :: Room -> Array Person
present = Array.filter (\person -> person.card.name /= "") <<< _.others

explainer :: Room -> Maybe { id :: String, card :: Card }
explainer room
  | Array.null (present room) = Nothing
  | otherwise = Array.index everyone (room.clock.done `mod` Array.length everyone)
      where
      everyone = Array.sortWith _.id (Array.cons { id: room.self, card: room.me } (map (\person -> { id: person.id, card: person.card }) (present room)))

presenter :: Room -> Maybe { id :: String, card :: Card }
presenter room
  | room.me.live.screen = Just { id: room.self, card: room.me }
  | otherwise = Array.find _.card.live.screen (Array.sortWith _.id (map (\{ id, card } -> { id, card }) (present room)))

isFilming :: Card -> Boolean
isFilming card = card.live.camera == Just true

recorders :: Room -> Array Card
recorders room = Array.filter _.live.recording (map _.card (present room))

settle :: Room -> Room
settle room = case room.sheet of
  Just sheet | not sheet.shown && hasEveryone sheet -> room { sheet = Just sheet { stamp = next "" sheet.stamp, shown = true } }
  _ -> room
  where
  hasEveryone sheet = Array.all (isJust <<< pickOf sheet) (Array.cons room.me (map _.card (present room)))
