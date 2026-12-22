module Lainbit.View.Together.Badge (mkTogetherBadge) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), isJust)
import Effect (Effect)
import Lainbit.Exam.Clock (face)
import Lainbit.Route (Route(..), href)
import Lainbit.Together.Room (Kind(..), Phase(..))
import Lainbit.Together.Room as Room
import Lainbit.Together.Stage as Stage
import Lainbit.Together.Store (Outcome(..))
import Lainbit.Together.Store as Store
import Lainbit.View.Icon as Icon
import Lainbit.Words.Together (words)
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window as Window

mkTogetherBadge :: Component { route :: Route, title :: String }
mkTogetherBadge = do
  start <- look
  component "TogetherBadge" \{ route, title } -> React.do
    { outcome, moment } /\ setView <- useState' start

    useEffectOnce do
      look >>= setView
      Store.listen (look >>= setView)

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
      Inside { code, room, door } | route /= Together code -> R.div
        { className: "exam-timer together-badge"
        , children:
            [ R.a
                { href: href (Together code)
                , children:
                    [ R.strong_ [ R.text (timeOf room) ]
                    , R.span_
                        [ R.text case Array.last room.talk of
                            _ | not door.isInside -> words.knocking
                            _ | Just guest <- Array.head door.guests -> words.wantsIn guest.name
                            _ | not (Array.null (Room.recorders room)) -> words.recordedBy (map _.name (Room.recorders room))
                            Just line | line.kind == Spoken && line.from /= room.self && moment - line.at < 15000.0 -> words.said line.name line.text
                            _ -> words.people (1 + Array.length (Room.present room))
                        ]
                    ]
                }
            , if room.me.live.voice then R.button { type: "button", onClick: handler_ Stage.toggleVoice, children: [ Icon.microphone, R.text words.mute ] } else empty
            , if Room.isFilming room.me then R.button { type: "button", onClick: handler_ Stage.toggleCamera, children: [ Icon.camera, R.text words.closeCamera ] } else empty
            , if room.me.live.screen then R.button { type: "button", className: "is-screen", onClick: handler_ Stage.toggleScreen, children: [ Icon.screen, R.text words.hideScreen ] } else empty
            ]
        }
      _ -> empty

look :: Effect { outcome :: Outcome, moment :: Number }
look = { outcome: _, moment: _ } <$> Store.current <*> Store.now
