module Lainbit.View.Together (mkTogether, mkTogetherBadge) where

import Prelude

import Data.Array as Array
import Data.Foldable (any, for_)
import Data.Int (toNumber)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.String (trim)
import Effect (Effect)
import Effect.Timer (setTimeout)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Dom (onEdit)
import Lainbit.Dom.Element (box, byId, scrollTo, withId)
import Lainbit.Dom.Event (preventing)
import Lainbit.Exam.Clock (face)
import Lainbit.Global (copyText)
import Lainbit.Language (isBrazilian)
import Lainbit.Route (Route(..), addressOf, encodeSegment, href, navigate)
import Lainbit.Together.Cipher (randomCode)
import Lainbit.Together.Media as Media
import Lainbit.Together.Mesh (capacity)
import Lainbit.Together.Room (Card, Kind(..), Pace, Phase(..), Room)
import Lainbit.Together.Room as Room
import Lainbit.Together.Session (Outcome(..), Session)
import Lainbit.Together.Session as Session
import Lainbit.Together.Wire (isSupported)
import Lainbit.Types (Topic)
import Lainbit.View.Icon as Icon
import Lainbit.View.Together.Grove (grove, painted, seat)
import Lainbit.View.Together.Question (mkQuestion, questionId)
import Lainbit.View.Together.Screen (mkScreen)
import Lainbit.View.Together.Sticker as Sticker
import Lainbit.Words.Together (words)
import React.Basic (JSX, empty, keyed)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window as Window

type Props = { code :: String, topics :: Array Topic, today :: String, touch :: Effect Unit }

type View = { outcome :: Outcome, moment :: Number, isAway :: Boolean }

sceneId :: String
sceneId = "together-scene"

look :: Effect View
look = do
  outcome <- Session.current
  moment <- Session.now
  isAway <- byId sceneId >>= maybe (pure false) (map (\{ bottom } -> bottom < 160.0) <<< box)
  pure { outcome, moment, isAway }

mkTogether :: Component Props
mkTogether = do
  question <- mkQuestion
  lobby <- mkLobby
  dock <- mkDock
  doing <- mkDoing
  screen <- mkScreen
  component "Together" \{ code, topics, today, touch } -> React.do
    view /\ setView <- useState' Nothing
    copied /\ setCopied <- useState' false
    link /\ setLink <- useState' ""

    useEffectOnce do
      look >>= setView <<< Just
      Session.listen (look >>= setView <<< Just)

    useEffect code do
      addressOf (Together code) >>= setLink
      found <- Session.current
      case found of
        Inside session | code == "" -> navigate (Together session.code)
        _ -> pure unit
      pure (pure unit)

    let
      invite = do
        copyText link
        setCopied true
        void (setTimeout 2500 (setCopied false))

      quit = do
        Session.quit
        navigate (Together "")

      inside { moment, isAway } session =
        let
          { room } = session
          hasQuestion = isBrazilian && (isJust room.sheet || not (Array.null topics))
        in
          R.div
            { className: "together"
            , children:
                [ scene
                    { session
                    , moment
                    , invite
                    , copied
                    , link
                    , quit
                    , doing: keyed room.me.doing (doing { saved: room.me.doing })
                    , shown: case Room.presenter room of
                        Just { id, card } | id /= room.self -> maybe empty (\stream -> screen { name: card.name, tone: card.tone, stream }) (Map.lookup id session.pictures)
                        _ -> empty
                    }
                , if hasQuestion then question { room, topics, today, touch } else empty
                , dock { room, moment, isAway, hasQuestion }
                ]
            }

    pure case view of
      Nothing -> empty
      Just seen -> case seen.outcome of
        Inside session | session.code == code -> inside seen session
        Inside _ | code == "" -> empty
        Inside _ -> lobby { code, full: false, elsewhere: true }
        Refused refused -> lobby { code, full: refused == code, elsewhere: false }
        Outside -> lobby { code, full: false, elsewhere: false }

type Scene =
  { session :: Session
  , moment :: Number
  , invite :: Effect Unit
  , copied :: Boolean
  , link :: String
  , quit :: Effect Unit
  , doing :: JSX
  , shown :: JSX
  }

scene :: Scene -> JSX
scene { session: { room, inReach, isVoiceDenied }, moment, invite, copied, link, quit, doing, shown } = R.header
  { id: sceneId
  , className: "together-scene"
  , children:
      [ R.button { type: "button", className: "together-leave", title: words.leave, _aria: Object.singleton "label" words.leave, onClick: handler_ quit, children: [ Icon.chevron, R.text words.leave ] }
      , recordingNote room
      , shown
      , if isWatching then tools else empty
      , R.div
          { className: "together-stage"
          , children:
              [ grove { bloom: if isFocusing then share else 1.0 - share, isFalling: not isFocusing && isRunning }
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
              , R.button { type: "button", className: "together-play", title: playing, _aria: Object.singleton "label" playing, onClick: handler_ Session.toggle, children: [ if isRunning then Icon.pause else Icon.play ] }
              , R.button { type: "button", className: "together-plain", onClick: handler_ invite, children: [ R.text (if copied then words.invited else words.copy) ] }
              ]
          }
      , if isWatching then empty else tools
      , if isVoiceDenied then R.p { className: "together-hint", role: "alert", children: [ R.text words.voiceDenied ] } else empty
      , if room.me.live.screen then R.p { className: "together-hint", role: "status", children: [ R.text words.showingMine ] } else empty
      , hint
      , if not inReach then R.p { className: "together-hint", role: "status", children: [ R.text (if isAlone then words.looking else words.offline) ] }
        else if isAlone then R.a { className: "together-whatsapp", href: "https://wa.me/?text=" <> encodeSegment (words.inviteText link), target: "_blank", rel: "noreferrer", children: [ peeking "green", R.span_ [ Icon.whatsApp, R.text words.whatsApp ] ] }
        else empty
      ]
  }
  where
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
    | isFresh && clock.done == 0 = empty
    | otherwise = R.p
        { className: "together-hint"
        , children: [ R.text ((if isRunning then words.focusHint ((left + 59) / 60) else if isFresh then "" else words.pausedHint) <> if clock.done > 0 then (if isFresh then "" else " ") <> words.doneToday clock.done else "") ]
        }

  tools = R.div
    { className: "together-tools"
    , children:
        [ tool { isOn: live.voice, kind: "is-voice", icon: Icon.mic, label: if live.voice then words.mute else words.speak, act: Session.toggleVoice }
        , if not Media.canCapture || isWatching then empty
          else tool { isOn: live.screen, kind: "is-screen", icon: Icon.screen, label: if live.screen then words.hideScreen else words.showScreen, act: Session.toggleScreen }
        , if not Media.canRecord then empty
          else tool { isOn: live.recording, kind: "is-record", icon: Icon.record, label: if live.recording then words.endRecord else words.record, act: Session.toggleRecording }
        ]
    }

  live = room.me.live
  isWatching = any (\{ id } -> id /= room.self) (Room.presenter room)

  tool { isOn, kind, icon, label, act } = R.button
    { type: "button"
    , className: kind <> if isOn then " is-on" else ""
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
        [ R.button { type: "button", title: words.wave, onClick: handler_ Session.wave, children: [ bear room.waves room.me ] }
        , R.strong_ [ R.text words.you ]
        , doing
        ]
    }

  friend index { id, card, waves } = R.li
    { key: id
    , className: "together-friend " <> seat (index + 1)
    , children:
        [ bear waves card
        , R.strong_ [ R.text card.name ]
        , if card.doing == "" then empty else R.span { className: "together-subject", title: card.doing, children: [ R.text card.doing ] }
        ]
    }

  bear :: Int -> Card -> JSX
  bear waves card = R.span
    { className: "together-bear"
    , children:
        [ keyed (show waves) (R.img { className: if waves > 0 then "is-waving" else "", src: "friends/" <> card.tone <> "-" <> mood <> ".webp", alt: "", width: "300", height: "260", draggable: false })
        , if hasAnswered card then R.span { className: "together-check tone-" <> card.tone, title: words.answered, children: [ Icon.check ] } else empty
        , if card.live.voice then R.span { className: "together-voice tone-" <> card.tone, children: [ Icon.mic ] } else empty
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

mkDoing :: Component { saved :: String }
mkDoing = component "TogetherDoing" \{ saved } -> React.do
  draft /\ setDraft <- useState' saved
  let keep = when (trim draft /= saved) (Session.setDoing draft)
  pure $ R.form
    { className: "together-doing"
    , onSubmit: preventing keep
    , children:
        [ R.input
            { type: "text"
            , value: draft
            , maxLength: 80
            , placeholder: words.doingHint
            , _aria: Object.singleton "label" words.doing
            , onChange: onEdit \{ value } -> setDraft value
            , onBlur: handler_ keep
            }
        ]
    }

mkLobby :: Component { code :: String, full :: Boolean, elsewhere :: Boolean }
mkLobby = component "TogetherLobby" \{ code, full, elsewhere } -> React.do
  name /\ setName <- useState' ""
  tone /\ setTone <- useState' "green"
  failed /\ setFailed <- useState' false

  let
    isNew = code == ""

    enter room who = do
      setFailed false
      Api.run (const (Session.quit *> setFailed true)) (Session.enter room who) pure

    go = when (trim name /= "") do
      room <- if isNew then randomCode 16 else pure code
      when isNew (navigate (Together room))
      enter room { name: trim name, tone }

  useEffect code do
    saved <- Session.loadSelf
    setName saved.name
    setTone saved.tone
    before <- Session.remembered
    when (isSupported && not isNew && not elsewhere && before == Just code && saved.name /= "") (enter code saved)
    pure (pure unit)

  let
    warning
      | not isSupported = Just words.unsupported
      | full = Just words.full
      | failed = Just words.failed
      | elsewhere = Just words.already
      | otherwise = Nothing

    choice one = R.button
      { key: one
      , type: "button"
      , role: "radio"
      , className: if one == tone then "is-chosen" else ""
      , title: words.bearNamed one
      , _aria: Object.fromHomogeneous { checked: if one == tone then "true" else "false", label: words.bearNamed one }
      , onClick: handler_ (setTone one)
      , children: [ headOf one ]
      }

    preview = R.li
      { className: "together-friend " <> seat 0
      , children:
          [ keyed tone (R.span { className: "together-bear is-new", children: [ R.img { src: "friends/" <> tone <> "-rest.webp", alt: "", width: "300", height: "260", draggable: false } ] })
          , R.strong_ [ R.text (if trim name == "" then words.you else trim name) ]
          ]
      }

  pure $ R.div
    { className: "together"
    , children:
        [ R.header
            { className: "together-scene is-lobby"
            , children:
                [ R.div
                    { className: "together-stage"
                    , children:
                        [ grove { bloom: 1.0, isFalling: true }
                        , R.div { className: "together-moon", children: [ R.h1_ [ R.text (if isNew then words.title else words.joinTitle) ] ] }
                        , R.ul { className: "together-friends", children: [ preview ] }
                        ]
                    }
                , maybe empty (\text -> R.p { className: "together-warning", role: "alert", children: [ R.text text ] }) warning
                , if not isSupported then empty else R.form
                    { className: "together-entry"
                    , onSubmit: preventing go
                    , children:
                        [ R.div { className: "together-bears", role: "radiogroup", _aria: Object.singleton "label" words.chooseBear, children: map choice Room.tones }
                        , R.div
                            { className: "together-name"
                            , children:
                                [ R.input
                                    { type: "text"
                                    , value: name
                                    , maxLength: 24
                                    , placeholder: words.namePlaceholder
                                    , autoComplete: "nickname"
                                    , _aria: Object.singleton "label" words.nameLabel
                                    , onChange: onEdit \{ value } -> setName value
                                    }
                                , R.button { type: "submit", className: "primary", disabled: trim name == "", children: [ R.text (if isNew then words.create else words.join) ] }
                                ]
                            }
                        ]
                    }
                ]
            }
        ]
    }

mkDock :: Component { room :: Room, moment :: Number, isAway :: Boolean, hasQuestion :: Boolean }
mkDock = component "TogetherDock" \{ room, moment, isAway, hasQuestion } -> React.do
  draft /\ setDraft <- useState' ""
  isOpen /\ setOpen <- useState' false

  let
    say = do
      Session.say draft
      setDraft ""

    line index { from, name, tone, text, kind } =
      let
        isSpoken = kind == Spoken
        follows = case Array.index room.talk (index - 1) of
          Just before -> isSpoken && before.kind == Spoken && before.from == from
          Nothing -> false
        who = if from == room.self then words.you else name
      in
        R.li
          { key: show index
          , className: "tone-" <> tone
              <> (if isSpoken then "" else " is-note")
              <> (if isSpoken && from == room.self then " is-mine" else "")
              <> if follows then " is-more" else ""
          , children:
              if not isSpoken then [ peeking tone, R.text (if kind == Arrived then words.arrived name else words.departed name) ]
              else
                (if follows then [] else [ peeking tone, R.strong_ [ R.text who ] ]) <>
                  [ case Sticker.read text of
                      Just sticker -> Sticker.draw tone sticker
                      Nothing -> R.p_ [ R.text text ]
                  ]
          }

    offer sticker = R.button
      { key: Sticker.write sticker
      , type: "button"
      , title: Sticker.label sticker
      , onClick: handler_ (Session.say (Sticker.write sticker))
      , children: [ Sticker.draw room.me.tone sticker ]
      }

    peek = case Array.last room.talk of
      Just last | not isOpen && last.from /= room.self && moment - last.at < 9000.0 ->
        R.ol { className: "together-talk is-peek", role: "status", children: [ line (-1) last ] }
      _ -> empty

  pure $ R.section
    { className: "together-dock tone-" <> room.me.tone
    , _aria: Object.singleton "label" words.talk
    , children:
        [ R.h2_ [ R.text words.talk ]
        , R.div
            { className: "together-history" <> if isOpen then " is-open" else ""
            , children:
                [ if any (\one -> one.kind == Spoken) room.talk then empty
                  else R.div { className: "together-quiet", children: [ R.img { src: "friends/stickers/" <> room.me.tone <> "-lost.webp", alt: "", width: "338", height: "234", draggable: false }, R.p_ [ R.text words.quiet ] ] }
                , R.ol { className: "together-talk", role: "log", children: Array.mapWithIndex line room.talk }
                ]
            }
        , peek
        , R.div { className: "together-stickers" <> if isOpen then " is-open" else "", children: map offer Sticker.every }
        , R.form
            { onSubmit: preventing say
            , children:
                [ headOf room.me.tone
                , R.input
                    { type: "text"
                    , value: draft
                    , maxLength: 500
                    , placeholder: words.talkHint
                    , autoComplete: "off"
                    , _aria: Object.singleton "label" words.talkHint
                    , onChange: onEdit \{ value } -> setDraft value
                    }
                , if trim draft == "" then empty else R.button { type: "submit", className: "primary", title: words.send, children: [ Icon.up ] }
                , R.button
                    { type: "button"
                    , className: "together-fold" <> if isOpen then " is-open" else ""
                    , title: if isOpen then words.hideTalk else words.showTalk
                    , _aria: Object.singleton "expanded" (if isOpen then "true" else "false")
                    , onClick: handler_ (setOpen (not isOpen))
                    , children: [ Icon.chevron ]
                    }
                , if isAway then R.button { type: "button", className: "together-jump is-time", title: words.toTree, onClick: handler_ (withId sceneId (scrollTo "start")), children: [ R.text (face (Room.leftAt moment room.clock)) ] }
                  else if not hasQuestion then empty
                  else R.button { type: "button", className: "together-jump", onClick: handler_ (withId questionId (scrollTo "start")), children: [ R.text "Questão" ] }
                ]
            }
        ]
    }

peeking :: String -> JSX
peeking tone = R.img { className: "together-peeking", src: "friends/" <> tone <> "-head.webp", alt: "", width: "168", height: "144", draggable: false }

headOf :: String -> JSX
headOf tone = R.img { className: "together-head tone-" <> tone, src: "friends/" <> tone <> "-head.webp", alt: "", width: "168", height: "144", draggable: false }

mkTogetherBadge :: Component { route :: Route, title :: String }
mkTogetherBadge = do
  start <- look
  component "TogetherBadge" \{ route, title } -> React.do
    { outcome, moment } /\ setView <- useState' start

    useEffectOnce do
      look >>= setView
      Session.listen (look >>= setView)

    let
      timeOf room = face (Room.leftAt moment room.clock)

      stateOf room = if room.clock.phase == Focusing then words.focusing else words.resting

      shown = case outcome of
        Inside { room } | isJust room.clock.until -> Just (timeOf room <> ", " <> stateOf room)
        _ -> Nothing

    useEffect shown do
      for_ shown \text -> window >>= Window.document >>= HTMLDocument.setTitle text
      pure (when (isJust shown) (window >>= Window.document >>= HTMLDocument.setTitle title))

    pure case outcome of
      Inside { code, room } | route /= Together code -> R.div
        { className: "exam-timer together-badge"
        , children:
            [ R.a
                { href: href (Together code)
                , children:
                    [ R.strong_ [ R.text (timeOf room) ]
                    , R.span_
                        [ R.text case Array.last room.talk of
                            _ | not (Array.null (Room.recorders room)) -> words.recordedBy (map _.name (Room.recorders room))
                            Just line | line.kind == Spoken && line.from /= room.self && moment - line.at < 15000.0 -> words.said line.name line.text
                            _ -> words.people (1 + Array.length (Room.present room))
                        ]
                    ]
                }
            ]
        }
      _ -> empty
