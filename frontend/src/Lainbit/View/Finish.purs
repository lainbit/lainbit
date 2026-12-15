module Lainbit.View.Finish
  ( Schedule
  , topicFinish
  , listFinish
  , returning
  ) where

import Prelude

import Data.Maybe (Maybe(..), maybe)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Exam (Plan, settleAs, waitFor)
import Lainbit.Exam.Days (Day)
import Lainbit.Look as Look
import Lainbit.Memory as Memory
import Lainbit.Route (Route(..), href)
import Lainbit.Types (Grade(..), Topic)
import Lainbit.View.Icon as Icon
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import Lainbit.Words.Review (words)

type Schedule = { plan :: Plan, day :: Day, revise :: (Plan -> Plan) -> Effect Unit }

topicFinish :: { schedule :: Schedule, next :: Maybe Topic, close :: Effect Unit } -> Topic -> JSX
topicFinish { schedule: { plan, day, revise }, next, close } topic = R.section
  { className: "finish is-topic " <> look.tone
  , role: "status"
  , children:
      [ R.div { className: "finish-scene", children: [ look.art ] }
      , closeButton close
      , R.div
          { className: "finish-body"
          , children:
              [ R.h2_ [ R.text (words.finish.finished topic.title) ]
              , R.p_ [ R.text words.finish.how ]
              , R.div
                  { className: "finish-choices"
                  , role: "group"
                  , children: map choice
                      [ { label: words.finish.hard, grade: Just Hard }
                      , { label: words.finish.good, grade: Just Good }
                      , { label: words.finish.easy, grade: Just Easy }
                      , { label: words.finish.never, grade: Nothing }
                      ]
                  }
              , maybe empty onward next
              ]
          }
      ]
  }
  where
  look = Look.track topic.track

  choice { label, grade } =
    let
      settled = settleAs grade day topic.slug plan
      isChosen = Object.lookup topic.slug settled.kept == Object.lookup topic.slug plan.kept
    in
      R.button
        { key: label
        , type: "button"
        , className: if isChosen then "is-chosen" else ""
        , _aria: Object.singleton "pressed" (if isChosen then "true" else "false")
        , onClick: handler_ (revise (settleAs grade day topic.slug))
        , children: [ R.span_ [ R.text label ], maybe empty (\days -> R.small_ [ R.text (Memory.wait days) ]) (waitFor day topic.slug settled) ]
        }

  onward other = R.a { className: "button", href: href (Topic other.slug), children: [ R.text (words.finish.next other.title) ] }

listFinish :: { count :: Int, kept :: Boolean, keep :: Effect Unit, close :: Effect Unit } -> JSX
listFinish { count, kept, keep, close } = R.section
  { className: "finish is-list"
  , role: "status"
  , children:
      [ R.p_
          if kept then [ R.strong_ [ R.text words.finish.kept ], R.span_ [ R.text words.finish.keptNote ] ]
          else [ R.strong_ [ R.text words.finish.listDone ], R.span_ [ R.text (words.finish.items count) ] ]
      , if kept then R.a { className: "button", href: href Review, children: [ R.text words.finish.see ] }
        else R.button { type: "button", className: "primary", onClick: handler_ keep, children: [ R.text words.finish.later ] }
      , closeButton close
      ]
  }

closeButton :: Effect Unit -> JSX
closeButton close = R.button { type: "button", className: "finish-close", title: words.finish.close, onClick: handler_ close, children: [ Icon.close ] }

returning :: Schedule -> Topic -> JSX
returning { plan, day, revise } topic = case waitFor day topic.slug plan of
  _ | not (Object.member topic.slug plan.kept) -> empty
  Nothing -> R.p
    { className: "returning"
    , children:
        [ R.text words.finish.out
        , R.button { type: "button", onClick: handler_ (revise (settleAs (Just Good) day topic.slug)), children: [ R.text words.finish.again ] }
        ]
    }
  Just days
    | days <= 0 -> R.p { className: "returning", children: [ R.a { href: href Review, children: [ R.text words.finish.due ] } ] }
    | otherwise -> R.p { className: "returning", children: [ R.text (if days == 1 then words.finish.tomorrow else words.finish.returns (Memory.wait days)) ] }
