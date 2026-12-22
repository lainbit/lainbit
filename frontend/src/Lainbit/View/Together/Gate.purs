module Lainbit.View.Together.Gate (guestsAt, waiting) where

import Prelude

import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Together.Mesh (Door)
import Lainbit.Together.Session as Session
import Lainbit.Together.Store (Session)
import Lainbit.View.Icon as Icon
import Lainbit.View.Together.Grove (Grove, seat)
import Lainbit.View.Together.Head (headOf)
import Lainbit.Words.Together (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

waiting :: { session :: Session, quit :: Effect Unit, grove :: Grove -> JSX } -> JSX
waiting { session: { room, door, inReach, isBlocked }, quit, grove } = R.div
  { className: "together"
  , children:
      [ R.header
          { className: "together-scene is-lobby"
          , children:
              [ R.button { type: "button", className: "together-leave", title: words.giveUp, _aria: Object.singleton "label" words.giveUp, onClick: handler_ quit, children: [ Icon.chevron, R.text words.giveUp ] }
              , R.div
                  { className: "together-stage"
                  , children:
                      [ grove { bloom: 1.0, isFalling: true }
                      , R.div { className: "together-moon", children: [ R.h1_ [ R.text words.knocking ] ] }
                      , R.ul
                          { className: "together-friends"
                          , children:
                              [ R.li
                                  { className: "together-friend " <> seat 0
                                  , children:
                                      [ R.span { className: "together-bear", children: [ R.img { src: "friends/" <> room.me.tone <> "-rest.webp", alt: "", width: "300", height: "260", draggable: false } ] }
                                      , R.strong_ [ R.text room.me.name ]
                                      ]
                                  }
                              ]
                          }
                      ]
                  }
              , R.p { className: "together-hint", role: "status", children: [ R.text status ] }
              , if isBlocked then R.p { className: "together-hint", role: "status", children: [ R.text words.blocked ] } else empty
              ]
          }
      ]
  }
  where
  status
    | door.hasHost = words.askedHost
    | inReach = words.nobodyInside
    | otherwise = words.looking

guestsAt :: Door -> JSX
guestsAt { guests } = case guests of
  [] -> empty
  _ -> R.ul { className: "together-guests", role: "status", children: map guest guests }
  where
  guest { id, name, tone } = R.li
    { key: id
    , children:
        [ headOf tone
        , R.strong_ [ R.text (words.wantsIn name) ]
        , R.button { type: "button", className: "together-plain", onClick: handler_ (Session.dismiss id), children: [ R.text words.notNow ] }
        , R.button { type: "button", className: "primary", onClick: handler_ (Session.admit id), children: [ R.text words.letIn ] }
        ]
    }
