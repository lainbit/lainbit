module Lainbit.View.Together.Lobby (mkLobby) where

import Prelude

import Data.Maybe (Maybe(..), maybe)
import Data.String (trim)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Dom (onEdit)
import Lainbit.Dom.Event (preventing)
import Lainbit.Route (Route(..), navigate)
import Lainbit.Together.Cipher (randomCode)
import Lainbit.Together.Relay as Relay
import Lainbit.Together.Room as Room
import Lainbit.Together.Session as Session
import Lainbit.Together.Wire (isSupported)
import Lainbit.View.Together.Grove (mkGrove, seat)
import Lainbit.View.Together.Head (headOf)
import Lainbit.Words.Together (words)
import React.Basic (empty, keyed)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useState', (/\))
import React.Basic.Hooks as React

mkLobby :: Component { code :: String, full :: Boolean, elsewhere :: Boolean }
mkLobby = do
  grove <- mkGrove
  component "TogetherLobby" \{ code, full, elsewhere } -> React.do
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
      Relay.warm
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
