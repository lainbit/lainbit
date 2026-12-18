module Lainbit.View.Places (focusOptions, focusMarks, mkFocusSwitch, places) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Lainbit.Focus (Focus, courses, studies, toggle)
import Lainbit.Types (Course(..), Stats)
import Lainbit.View.Icon as Icon
import React.Basic.Hooks (Component, component, useEffect, useState', (/\))
import React.Basic.Hooks as React
import Effect (Effect)
import Foreign.Object as Object
import React.Basic.Events (handler_)
import Lainbit.Dom (onEscape)
import Lainbit.Dom.Event (hits, onWindow)
import Lainbit.Route (Route(..), href, onHashChange)
import Lainbit.Words.App (words)
import Lainbit.Words.Facts as FactWords
import Lainbit.Words.Together as TogetherWords
import React.Basic (JSX, empty)
import React.Basic.DOM as R

type Props = { route :: Route, stats :: Maybe Stats, facts :: Int }

places :: Props -> JSX
places { route, stats, facts } = R.nav
  { className: "exam-group places"
  , children:
      [ R.ul_
          [ place { label: words.journal, target: Journal, mark: "is-bear", isHere: route == Journal, extra: empty }
          , place { label: words.review, target: Review, mark: "is-cards", isHere: route == Review, extra: due }
          , place { label: FactWords.words.place, target: Facts, mark: "is-sums", isHere: route == Facts, extra: if facts > 0 then R.span { className: "due", children: [ R.text (show facts) ] } else empty }
          , place { label: words.overview, target: Overview, mark: "is-map", isHere: route == Overview, extra: empty }
          , place { label: TogetherWords.words.place, target: Together "", mark: "is-friends", isHere: isTogether, extra: empty }
          ]
      ]
  }
  where
  isTogether = case route of
    Together _ -> true
    _ -> false

  due = case stats of
    Just { dueCards } | dueCards > 0 -> R.span { className: "due", children: [ R.text (show dueCards) ] }
    _ -> empty

  place { label, target, mark, isHere, extra } = R.li
    { key: href target
    , children:
        [ R.a
            { className: "tree-row exam-row" <> if isHere then " is-active" else ""
            , href: href target
            , children:
                [ R.span { className: "exam-mark " <> mark }
                , R.span { className: "tree-name", children: [ R.text label ] }
                , extra
                ]
            }
        ]
    }

type SwitchProps = { focus :: Focus, choose :: Focus -> Effect Unit }

type Option = { course :: Course, title :: String, hint :: String, marks :: Array String }

focusOptions :: Array Option
focusOptions =
  [ { course: Enem, title: "Vestibular", hint: "Enem, Fuvest e outras", marks: [ "is-flame" ] }
  , { course: Computing, title: "Computação", hint: "Curso de faculdade", marks: [ "is-laptop" ] }
  , { course: CivilService, title: "Concursos", hint: "Básicas e carreiras públicas", marks: [ "is-scroll" ] }
  ]

focusMarks :: Array String -> JSX
focusMarks marks = R.span
  { className: "focus-marks" <> case Array.length marks of
      1 -> ""
      2 -> " is-pair"
      _ -> " is-pair is-trio"
  , children: map (\mark -> R.span { key: mark, className: "focus-mark " <> mark, children: [] }) marks
  }

mkFocusSwitch :: Component SwitchProps
mkFocusSwitch = component "FocusSwitch" \{ focus, choose } -> React.do
  isOpen /\ setOpen <- useState' false

  useEffect isOpen do
    if isOpen then do
      let close = setOpen false
      stopEscape <- onEscape close
      stopPress <- onWindow "mousedown" \event -> do
        isInside <- hits ".focus" event
        unless isInside close
      stopRoute <- onHashChange close
      pure (stopEscape *> stopPress *> stopRoute)
    else pure (pure unit)

  let
    chosen = Array.filter (\o -> studies focus o.course) focusOptions

    current = { title: titled (map _.title chosen), marks: Array.concatMap _.marks chosen }

    isOn o = studies focus o.course

    isLast o = courses focus == [ o.course ]

    option o = R.li
      { key: o.title
      , children:
          [ R.button
              { type: "button"
              , className: "focus-option" <> if isOn o then " is-chosen" else ""
              , role: "menuitemcheckbox"
              , _aria: Object.singleton "checked" (if isOn o then "true" else "false")
              , title: if isLast o then "Pelo menos uma fica marcada" else ""
              , onClick: handler_ (choose (toggle o.course focus))
              , children:
                  [ focusMarks o.marks
                  , R.span { className: "focus-text", children: [ R.strong_ [ R.text o.title ], R.small_ [ R.text o.hint ] ] }
                  , R.span { className: "focus-check", children: [ Icon.check ] }
                  ]
              }
          ]
      }

  pure $ R.div
    { className: "focus" <> if isOpen then " is-open" else ""
    , children:
        [ R.button
            { type: "button"
            , className: "focus-current"
            , title: "Trocar o que você estuda"
            , _aria: Object.fromHomogeneous { expanded: if isOpen then "true" else "false", haspopup: "menu" }
            , onClick: handler_ (setOpen (not isOpen))
            , children:
                [ focusMarks current.marks
                , R.span
                    { className: "focus-text"
                    , children: [ R.small_ [ R.text "Você estuda" ], R.strong_ [ R.text (current.title) ] ]
                    }
                , Icon.chevron
                ]
            }
        , if isOpen then R.div
            { className: "focus-options"
            , children:
                [ R.p { className: "focus-hint", children: [ R.text "Pode marcar mais de uma." ] }
                , R.ul { role: "menu", children: map option focusOptions }
                , R.button { type: "button", className: "focus-done", onClick: handler_ (setOpen false), children: [ R.text "Pronto" ] }
                ]
            }
          else empty
        ]
    }

titled :: Array String -> String
titled names = case Array.unsnoc names of
  Just { init, last } | not (Array.null init) -> Array.intercalate ", " init <> " e " <> last
  _ -> Array.intercalate "" names
