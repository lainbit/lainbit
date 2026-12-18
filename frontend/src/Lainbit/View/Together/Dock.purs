module Lainbit.View.Together.Dock (mkDock) where

import Prelude

import Data.Array as Array
import Data.Foldable (any, foldMap)
import Data.Maybe (Maybe(..))
import Data.String (trim)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Dom (onEdit)
import Lainbit.Dom.Element (scrollTo, withId)
import Lainbit.Dom.Event (preventing)
import Lainbit.Exam.Clock (face)
import Lainbit.Together.Room (Kind(..), Line, Room)
import Lainbit.Together.Room as Room
import Lainbit.Together.Session as Session
import Lainbit.View.Icon as Icon
import Lainbit.View.Together.Grip (mkGrip)
import Lainbit.View.Together.Head (headOf, peeking)
import Lainbit.View.Together.Scene (sceneId)
import Lainbit.View.Together.Sticker as Sticker
import Lainbit.Words.Together (words)
import React.Basic (JSX, element, empty, fragment)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, memo', reactComponent, useState', (/\))
import React.Basic.Hooks as React
import Unsafe.Reference (unsafeRefEq)

mkDock :: Component { room :: Room, moment :: Number, isAway :: Boolean, answer :: Maybe { call :: String, open :: Effect Unit } }
mkDock = do
  history <- mkHistory
  stickers <- mkStickers
  grip <- mkGrip
  component "TogetherDock" \{ room, moment, isAway, answer } -> React.do
    draft /\ setDraft <- useState' ""
    isOpen /\ setOpen <- useState' false

    let
      say = do
        Session.say draft
        setDraft ""

      peek = case Array.last room.talk of
        Just last | not isOpen && last.from /= room.self && moment - last.at < 9000.0 ->
          R.ol { className: "together-talk is-peek", role: "status", children: [ line room.self room.talk (-1) last ] }
        _ -> empty

    pure $ R.section
      { className: "together-dock tone-" <> room.me.tone
      , _aria: Object.singleton "label" words.talk
      , children:
          [ grip {}
          , R.h2_ [ R.text words.talk ]
          , R.div
              { className: "together-history" <> if isOpen then " is-open" else ""
              , children: [ history { self: room.self, tone: room.me.tone, talk: room.talk } ]
              }
          , peek
          , R.div { className: "together-stickers" <> if isOpen then " is-open" else "", children: [ stickers { tone: room.me.tone } ] }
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
                    else foldMap (\{ call, open } -> R.button { type: "button", className: "together-jump", onClick: handler_ open, children: [ R.text call ] }) answer
                  ]
              }
          ]
      }

type History = { self :: String, tone :: String, talk :: Array Line }

mkHistory :: Component History
mkHistory = element <$> memo' isSame (reactComponent "TogetherHistory" (pure <<< draw))
  where
  isSame old new = old.self == new.self && old.tone == new.tone && unsafeRefEq old.talk new.talk

  draw { self, tone, talk } = fragment
    [ if any (\one -> one.kind == Spoken) talk then empty
      else R.div { className: "together-quiet", children: [ R.img { src: "friends/stickers/" <> tone <> "-lost.webp", alt: "", width: "338", height: "234", draggable: false }, R.p_ [ R.text words.quiet ] ] }
    , R.ol { className: "together-talk", role: "log", children: Array.mapWithIndex (line self talk) talk }
    ]

mkStickers :: Component { tone :: String }
mkStickers = element <$> memo' eq (reactComponent "TogetherStickers" \{ tone } -> pure (fragment (map (offer tone) Sticker.every)))
  where
  offer tone sticker = R.button
    { key: Sticker.write sticker
    , type: "button"
    , title: Sticker.label sticker
    , onClick: handler_ (Session.say (Sticker.write sticker))
    , children: [ Sticker.draw tone sticker ]
    }

line :: String -> Array Line -> Int -> Line -> JSX
line self talk index { from, name, tone, text, kind } =
  let
    isSpoken = kind == Spoken
    follows = case Array.index talk (index - 1) of
      Just before -> isSpoken && before.kind == Spoken && before.from == from
      Nothing -> false
    who = if from == self then words.you else name
  in
    R.li
      { key: show index
      , className: "tone-" <> tone
          <> (if isSpoken then "" else " is-note")
          <> (if isSpoken && from == self then " is-mine" else "")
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
