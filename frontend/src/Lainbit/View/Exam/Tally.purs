module Lainbit.View.Exam.Tally (tally) where

import Prelude

import Data.Array as Array
import Data.Maybe (maybe)
import Effect.Unsafe (unsafePerformEffect)
import Lainbit.Exam (Drill, Origin(..), drill, drilledOn, undrill)
import Lainbit.Exam.Days (toIso)
import Lainbit.Exam.Store as Store
import Lainbit.Stage as Stage
import Lainbit.View.Exam.Desk (Desk)
import Lainbit.View.Select (Align(..), select)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useState', (/\))
import React.Basic.Hooks as React

type Props = { desk :: Desk, track :: String }

tally :: Props -> JSX
tally = unsafePerformEffect mkTally

mkTally :: Component Props
mkTally = component "ExamTally" \{ desk, track } -> React.do
  topic /\ setTopic <- useState' ""
  done /\ setDone <- useState' 0
  right /\ setRight <- useState' 0

  let
    entries = drilledOn desk.day track desk.plan
    own = Array.sortWith _.title (Array.filter (\t -> t.track == track) desk.topics)
    titleOf slug = if slug == "" then "Vários assuntos" else maybe slug _.title (Array.find (\t -> t.slug == slug) desk.topics)
    isValid = done > 0 && right <= done

    save = when isValid do
      desk.revise (drill { day: toIso desk.day, track, topic, done, right, origin: Paper })
      setDone 0
      setRight 0
      when (Array.null entries) Stage.petalsFrom
      desk.touch

    number value change = R.input
      { type: "text"
      , inputMode: "numeric"
      , className: "number"
      , value: if value == 0 then "" else show value
      , placeholder: "0"
      , onChange: Store.onNumber change
      }

    entry :: Drill -> JSX
    entry one = R.li
      { key: one.topic
      , children:
          [ R.span_ [ R.text (titleOf one.topic <> ": ") ]
          , R.strong_ [ R.text (show one.right <> " de " <> show one.done) ]
          , R.button
              { type: "button"
              , className: "tally-remove"
              , title: "Apagar " <> titleOf one.topic
              , onClick: handler_ (desk.revise (undrill one))
              , children: [ R.text "Apagar" ]
              }
          ]
      }

  pure $ R.div
    { className: "tally"
    , children:
        [ if Array.null entries then empty else R.ul { className: "tally-entries", children: map entry entries }
        , R.div
            { className: "tally-form"
            , children:
                [ select
                    { id: ""
                    , className: "tally-topic"
                    , label: "Assunto das questões"
                    , align: Start
                    , value: topic
                    , options: [ { value: "", label: "Vários assuntos", hint: "" } ] <> map (\t -> { value: t.slug, label: t.title, hint: "" }) own
                    , onChange: setTopic
                    }
                , R.label_ [ R.span_ [ R.text "Fiz" ], number done setDone ]
                , R.label_ [ R.span_ [ R.text "Acertei" ], number right setRight ]
                , R.button
                    { type: "button"
                    , className: "primary"
                    , disabled: not isValid
                    , onClick: handler_ save
                    , children: [ R.text "Anotar" ]
                    }
                ]
            }
        , if right > done && done > 0 then R.p { className: "muted", children: [ R.text "Acertos não podem passar do total." ] } else empty
        ]
    }
