module Lainbit.View.Together.Scene (Mode(..), Scene, mkField, modeOf, scene, sceneId) where

import Prelude

import Data.Array as Array
import Data.Foldable (any, fold, foldMap)
import Data.Int (toNumber)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Set as Set
import Data.String (trim)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Dom (onEdit)
import Lainbit.Dom.Event (preventing)
import Lainbit.Exam.Clock (face)
import Lainbit.Route (encodeSegment)
import Lainbit.Together.Media (Stream)
import Lainbit.Together.Media as Media
import Lainbit.Together.Mesh (capacity)
import Lainbit.Together.Pass as Pass
import Lainbit.Together.Room (Card, Pace, Phase(..), Room)
import Lainbit.Together.Room as Room
import Lainbit.Together.Session as Session
import Lainbit.Together.Stage as Stage
import Lainbit.Together.Store (Session)
import Lainbit.View.Icon as Icon
import Lainbit.View.Together.Film (Film)
import Lainbit.View.Together.Gate (guestsAt)
import Lainbit.View.Together.Grove (Grove, bloomed, painted, seat)
import Lainbit.View.Together.Head (headOf, peeking)
import Lainbit.Words.Together (words)
import React.Basic (JSX, empty, keyed)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useState', (/\))
import React.Basic.Hooks as React

data Mode = Island | Faces | Screen

derive instance Eq Mode

modeOf :: Session -> Mode
modeOf { room, pictures, faces } =
  if maybe false (\{ id } -> Map.member id pictures) (Room.presenter room) then Screen
  else if isFilmed room.self room.me || any (\{ id, card } -> isFilmed id card) (Room.present room) then Faces
  else Island
  where
  isFilmed id card = Room.isFilming card && Map.member id faces

sceneId :: String
sceneId = "together-scene"

type Scene =
  { session :: Session
  , moment :: Number
  , invite :: Effect Unit
  , copied :: Boolean
  , link :: String
  , quit :: Effect Unit
  , grove :: Grove -> JSX
  , film :: Film -> JSX
  , question :: Maybe { call :: Maybe String, open :: Effect Unit }
  , doing :: JSX
  , title :: JSX
  , shown :: Maybe JSX
  }

scene :: Scene -> JSX
scene { session: session@{ code, room, door, inReach, isBlocked, speaking, isVoiceDenied, isCameraDenied, faces }, moment, invite, copied, link, quit, grove, film, question, doing, title, shown } = R.header
  { id: sceneId
  , className: "together-scene" <> if mode == Island then "" else " is-focused"
  , children:
      [ R.button { type: "button", className: "together-leave", title: words.leave, _aria: Object.singleton "label" words.leave, onClick: handler_ quit, children: [ Icon.chevron, R.text words.leave ] }
      , if mode == Island then title else empty
      , recordingNote room
      , guestsAt door
      ] <> (if mode == Island then island else focused) <>
        [ if isBlocked then R.p { className: "together-hint", role: "status", children: [ R.text words.blocked ] } else empty
        , if isVoiceDenied then R.p { className: "together-hint", role: "alert", children: [ R.text words.voiceDenied ] } else empty
        , if isCameraDenied then R.p { className: "together-hint", role: "alert", children: [ R.text words.cameraDenied ] } else empty
        , hint
        ]
  }
  where
  island =
    [ R.div
        { className: "together-stage"
        , children:
            [ tree
            , R.div
                { className: "together-moon"
                , children:
                    [ R.h1_ [ R.text heading ]
                    , painted (face left)
                    ]
                }
            , R.ul { className: "together-friends", children: [ mine ] <> Array.mapWithIndex friend others <> [ vacant ] }
            ]
        }
    , R.div
        { className: "together-controls"
        , children:
            [ if isFresh && isFocusing then maybe empty swap (Array.find (_ /= clock.pace) Room.paces)
              else R.button { type: "button", className: "together-plain", onClick: handler_ (Session.restart (if isFocusing then Resting else Focusing) clock.pace), children: [ R.text (if isFocusing then words.toRest else words.toFocus) ] }
            , play
            , R.button { type: "button", className: "together-plain", onClick: handler_ invite, children: [ R.text (if copied then words.invited else words.copy) ] }
            ]
        }
    , tools
    , if isAlone && Pass.isGuarded code then said words.guarded else empty
    , if not inReach then R.p { className: "together-hint", role: "status", children: [ R.text (if isAlone then words.looking else words.offline) ] }
      else if isAlone then R.a { className: "together-whatsapp", href: "https://wa.me/?text=" <> encodeSegment (words.inviteText link), target: "_blank", rel: "noreferrer", children: [ peeking "green", R.span_ [ Icon.whatsApp, R.text words.whatsApp ] ] }
      else empty
    ]

  focused =
    [ if mode == Faces then R.ul { className: "together-faces is-" <> show (Array.length everyone), children: map tile everyone }
      else R.div { className: "together-show", children: [ fold shown, if Array.null filmed then empty else R.ul { className: "together-side", children: map tile filmed } ] }
    , R.div
        { className: "together-bar"
        , children:
            [ R.div
                { className: "together-clock"
                , children:
                    [ R.div { className: "together-stage is-mini", children: [ tree ] }
                    , R.strong { role: "timer", children: [ R.text (face left) ] }
                    , R.div_ [ play, R.span_ [ R.text heading ] ]
                    ]
                }
            , tools
            , if mode == Faces then R.button { type: "button", className: "together-plain", onClick: handler_ invite, children: [ R.text (if copied then words.invited else words.copy) ] }
              else R.ul { className: "together-crowd", children: map member everyone }
            ]
        }
    ]

  mode = modeOf session
  everyone = Array.cons { id: room.self, name: words.you, card: room.me } (map (\{ id, card } -> { id, name: card.name, card }) others)
  filmed = Array.filter (isJust <<< filmOf) everyone

  filmOf :: { id :: String, name :: String, card :: Card } -> Maybe Stream
  filmOf { id, card } = if Room.isFilming card then Map.lookup id faces else Nothing

  tile one@{ id, name, card } = R.li
    { key: id
    , className: "together-face tone-" <> card.tone <> if Set.member id speaking then " is-speaking" else ""
    , children:
        [ case filmOf one of
            Just stream -> film { stream, isMine: id == room.self }
            Nothing -> R.span { className: "together-film", children: [ R.img { src: "friends/" <> card.tone <> "-" <> mood <> ".webp", alt: "", width: "300", height: "260", draggable: false } ] }
        , R.strong_ [ if card.live.voice then Icon.microphone else empty, R.text name ]
        ]
    }

  tree = grove { bloom: bloomed (if isFocusing then share else 1.0 - share), isFalling: not isFocusing && isRunning }

  play = R.button { type: "button", className: "together-play", title: playing, _aria: Object.singleton "label" playing, onClick: handler_ Session.toggle, children: [ if isRunning then Icon.pause else Icon.play ] }

  member { id, name, card } = R.li
    { key: id
    , title: name
    , children: [ headOf card.tone, voice id card ]
    }

  voice id card = if card.live.voice then R.span { className: "together-voice" <> if Set.member id speaking then " is-speaking" else "", children: [ Icon.microphone ] } else empty

  clock = room.clock
  others = Room.present room
  isAlone = Array.null others
  isFocusing = clock.phase == Focusing
  isRunning = isJust clock.until
  left = Room.leftAt moment clock
  whole = Room.lengthOf clock.phase clock.pace
  isFresh = not isRunning && left == whole
  share = toNumber (whole - left) / toNumber whole

  playing = if isRunning then words.pause else if isFresh then words.start else words.resume

  heading
    | isRunning || not isFocusing = if isFocusing then words.focusing else words.resting
    | isFresh = words.ready
    | otherwise = words.paused

  hint
    | not isFocusing = R.div
        { className: "together-hint together-feynman"
        , children: [ R.strong_ [ R.text words.feynman ], R.p_ [ R.text feynman ] ]
        }
    | isFresh || isRunning = if clock.done == 0 then empty else said (words.doneToday clock.done)
    | otherwise = said (words.pausedHint <> if clock.done == 0 then "" else " " <> words.doneToday clock.done)

  said text = R.p { className: "together-hint", children: [ R.text text ] }

  tools = R.div
    { className: "together-tools"
    , children:
        [ tool { isOn: live.voice, kind: "is-voice", icon: Icon.microphone, label: if live.voice then words.mute else words.speak, act: Stage.toggleVoice }
        , tool { isOn: Room.isFilming room.me, kind: "is-camera", icon: Icon.camera, label: words.camera, act: Stage.toggleCamera }
        , if not Media.canCapture || isWatching then empty
          else tool { isOn: live.screen, kind: "is-screen", icon: Icon.screen, label: if live.screen then words.hideScreen else words.showScreen, act: Stage.toggleScreen }
        , if not Media.canRecord then empty
          else tool { isOn: live.recording, kind: "is-record", icon: Icon.record, label: if live.recording then words.endRecord else words.record, act: Stage.toggleRecording }
        , foldMap (\{ call, open } -> tool { isOn: isJust call, kind: "is-question", icon: Icon.choices, label: fromMaybe words.question call, act: open }) question
        ]
    }

  live = room.me.live
  isWatching = any (\{ id } -> id /= room.self) (Room.presenter room)

  tool { isOn, kind, icon, label, act } = R.button
    { type: "button"
    , className: kind <> if isOn then " is-on" else ""
    , _aria: Object.singleton "pressed" (if isOn then "true" else "false")
    , onClick: handler_ act
    , children: [ R.span_ [ icon ], R.text label ]
    }

  feynman = case Room.explainer room of
    Nothing -> words.feynmanAlone
    Just { id, card }
      | id == room.self -> words.feynmanMine card.doing
      | otherwise -> words.feynmanTheirs card.name card.doing

  swap :: Pace -> JSX
  swap pace = R.button { type: "button", className: "together-plain", onClick: handler_ (Session.restart Focusing pace), children: [ R.text (words.swapPace pace.focus) ] }

  mood = if isFocusing && isRunning then "study" else "rest"

  mine = R.li
    { key: room.self
    , className: "together-friend is-mine " <> seat 0
    , children:
        [ R.button { type: "button", title: words.wave, onClick: handler_ Session.wave, children: [ bear room.self room.waves room.me ] }
        , R.strong_ [ R.text words.you ]
        , doing
        ]
    }

  friend index { id, card, waves } = R.li
    { key: id
    , className: "together-friend " <> seat (index + 1)
    , children:
        [ bear id waves card
        , R.strong_ [ R.text card.name ]
        , if card.doing == "" then empty else R.span { className: "together-subject", title: card.doing, children: [ R.text card.doing ] }
        ]
    }

  bear :: String -> Int -> Card -> JSX
  bear id waves card = R.span
    { className: "together-bear"
    , children:
        [ keyed (show waves) (R.img { className: if waves > 0 then "is-waving" else "", src: "friends/" <> card.tone <> "-" <> mood <> ".webp", alt: "", width: "300", height: "260", draggable: false })
        , if hasAnswered card then R.span { className: "together-check tone-" <> card.tone, title: words.answered, children: [ Icon.check ] } else empty
        , voice id card
        ]
    }

  hasAnswered card = any (\sheet -> not sheet.shown && isJust (Room.pickOf sheet card)) room.sheet

  vacant =
    if Array.length others >= capacity - 1 then empty
    else R.li
      { key: "seat"
      , className: "together-friend is-empty " <> seat (Array.length others + 1)
      , children:
          [ R.button
              { type: "button"
              , onClick: handler_ invite
              , children:
                  [ R.span { className: "together-bear", children: [ R.img { src: "friends/blue-rest.webp", alt: "", width: "300", height: "260", draggable: false } ] }
                  , R.strong_ [ R.text (if copied then words.invited else words.invite) ]
                  ]
              }
          ]
      }

recordingNote :: Room -> JSX
recordingNote room = case Room.recorders room of
  [] -> empty
  cards -> R.p { className: "together-recording", role: "status", children: [ R.text (words.recordedBy (map _.name cards)) ] }

type Field = { kind :: String, saved :: String, label :: String, hint :: String, limit :: Int, keep :: String -> Effect Unit }

mkField :: Component Field
mkField = component "TogetherField" \{ kind, saved, label, hint: placeholder, limit, keep } -> React.do
  draft /\ setDraft <- useState' saved
  let save = when (trim draft /= saved) (keep draft)
  pure $ R.form
    { className: kind
    , onSubmit: preventing save
    , children:
        [ R.input
            { type: "text"
            , value: draft
            , maxLength: limit
            , placeholder
            , _aria: Object.singleton "label" label
            , onChange: onEdit \{ value } -> setDraft value
            , onBlur: handler_ save
            }
        ]
    }
