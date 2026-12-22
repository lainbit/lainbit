module Lainbit.View.Together.Lobby (mkLobby) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Data.String (trim)
import Effect.Class (liftEffect)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Dom (onEdit)
import Lainbit.Dom.Event (preventing)
import Lainbit.Route (Route(..), navigate)
import Lainbit.Together.Pass as Pass
import Lainbit.Together.Relay as Relay
import Lainbit.Together.Room as Room
import Lainbit.Together.Rooms (Saved)
import Lainbit.Together.Rooms as Rooms
import Lainbit.Together.Session as Session
import Lainbit.Together.Wire (isSupported)
import Lainbit.View.Icon as Icon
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
    rooms /\ setRooms <- useState' ([] :: Array Saved)

    let
      isNew = code == ""

      enter room who = do
        setFailed false
        attend (Session.enter room who)

      attend request = Api.run (const (Session.quit *> setFailed true)) request pure

      go = when (trim name /= "") do
        let who = { name: trim name, tone }
        if isNew then do
          setFailed false
          attend do
            pass <- Pass.found
            liftEffect (navigate (Together pass.code))
            Session.open pass who
        else enter code who

      visit room = do
        navigate (Together room)
        when (trim name /= "") (enter room { name: trim name, tone })

      drop room = Rooms.forget room *> Rooms.load >>= setRooms

    useEffect code do
      Rooms.load >>= setRooms
      Relay.warm
      saved <- Session.loadSelf
      setName saved.name
      setTone saved.tone
      before <- Session.remembered
      when (isSupported && not isNew && not elsewhere && before == Just code && saved.name /= "") (enter code saved)
      pure (pure unit)

    let
      hasRooms = isSupported && isNew && not (Array.null rooms)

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

      saved room =
        let
          friends = room.friends
          together = words.withFriends (map _.name friends)
          given = maybe "" _.text room.title
          label = if given == "" then together else given
        in
          R.li
            { key: room.code
            , children:
                [ R.button
                    { type: "button"
                    , className: "together-visit"
                    , onClick: handler_ (visit room.code)
                    , children:
                        [ R.span { className: "together-heads", children: map (\friend -> headOf friend.tone) (Array.take 3 friends) }
                        , R.span_ [ R.strong_ [ R.text label ], if given == "" || Array.null friends then empty else R.small_ [ R.text together ] ]
                        ]
                    }
                , R.button { type: "button", className: "together-forget", title: words.forget label, _aria: Object.singleton "label" (words.forget label), onClick: handler_ (drop room.code), children: [ Icon.close ] }
                ]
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
              { className: "together-scene is-lobby" <> if hasRooms then " has-rooms" else ""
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
                  , if not isSupported then empty
                    else R.form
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
                  , if not hasRooms then empty
                    else R.section
                      { className: "together-rooms"
                      , children: [ R.h2_ [ R.text words.rooms ], R.ul_ (map saved rooms) ]
                      }
                  ]
              }
          ]
      }
