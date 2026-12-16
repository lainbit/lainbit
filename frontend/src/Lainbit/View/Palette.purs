module Lainbit.View.Palette (mkPalette) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (joinWith, length, toLower, trim)
import Effect (Effect)
import Lainbit.Dom (focusAt, keyHandler, onEdit, pageTitle)
import Lainbit.Language (isBrazilian)
import Lainbit.Route (Corner(..), Route(Page, Topic))
import Lainbit.Route as Route
import Lainbit.Search (finds)
import Lainbit.Tree as Tree
import Lainbit.Types (PageInfo, Topic)
import Lainbit.View.Lectures (roomOf)
import Lainbit.Words.App (words)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault, stopPropagation)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (Component, component, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React

type Props =
  { pages :: Array PageInfo
  , topics :: Array Topic
  , recent :: Array String
  , onCreate :: String -> Effect Unit
  , onCustomize :: Effect Unit
  , commands :: Array Command
  , onClose :: Effect Unit
  }

type Choice = { label :: String, hint :: String, run :: Effect Unit }

type Command = { words :: String, choice :: Choice }

mkPalette :: Component Props
mkPalette = component "Palette" \{ pages, topics, recent, onCreate, onCustomize, commands, onClose } -> React.do
  query /\ setQuery <- useState' ""
  selected /\ setSelected <- useState' 0

  useEffectOnce do
    focusAt "search" 0
    pure (pure unit)

  let
    wanted = trim query
    rank page = { place: fromMaybe 1000 (Array.elemIndex page.name recent), journal: page.journal }
    matches choice = finds wanted choice.label
    called command = wanted /= "" && finds wanted (command.choice.label <> " " <> command.words)

    pageChoice page =
      { label: pageTitle page.name
      , hint: if page.journal then words.palette.journal else joinWith " / " (map _.name (Tree.ancestors pages page.name))
      , run: Route.navigate (Page page.name)
      }

    lectures = if length wanted < 3 then [] else topics >>= \topic -> map (\lesson -> { label: lesson.title, hint: words.palette.lectureOf topic.title, run: Route.navigate (roomOf topic lesson) }) topic.lessons

    details = if length wanted < 3 then [] else topics >>= \topic -> map (\goal -> { label: goal.text, hint: topic.title, run: Route.navigate (Topic topic.slug) }) topic.goals

    isNew = wanted /= "" && not (Array.any (\page -> toLower page.name == toLower wanted) pages)

    choices :: Array Choice
    choices = Array.take 9 (Array.filter matches (map pageChoice (Array.sortWith rank pages) <> map topicChoice topics <> corners <> lectures <> details <> [ { label: words.palette.overview, hint: words.palette.overviewHint, run: Route.navigate Route.Overview }, { label: words.customize, hint: words.palette.customizeHint, run: onCustomize } ]) <> map _.choice (Array.filter called commands))
      <> if isNew then [ { label: wanted, hint: words.palette.create, run: onCreate wanted } ] else []

    open choice = do
      onClose
      choice.run

    move step = setSelected ((selected + step) `mod` max 1 (Array.length choices))

    onKey press = case press.key of
      "ArrowDown" -> Just (move 1)
      "ArrowUp" -> Just (move (-1))
      "Enter" -> Just (for_ (Array.index choices selected) open)
      "Escape" -> Just onClose
      _ -> Nothing

    choiceView index choice = R.div
      { className: if index == selected then "menu-item is-active" else "menu-item"
      , onMouseDown: handler preventDefault \_ -> open choice
      , children:
          [ R.span { className: "menu-label", children: [ R.text choice.label ] }
          , R.span { className: "muted", children: [ R.text choice.hint ] }
          ]
      }

  pure $ R.div
    { className: "veil"
    , onMouseDown: handler_ onClose
    , children:
        [ R.div
            { className: "palette"
            , role: "dialog"
            , onMouseDown: handler stopPropagation \_ -> pure unit
            , children:
                [ R.textarea
                    { id: "search"
                    , rows: 1
                    , value: query
                    , spellCheck: false
                    , placeholder: words.palette.placeholder
                    , onChange: onEdit \edit -> do
                        setQuery edit.value
                        setSelected 0
                    , onKeyDown: keyHandler onKey
                    }
                , R.div { className: "palette-list", children: Array.mapWithIndex choiceView choices }
                ]
            }
        ]
    }
  where
  corners =
    (if isBrazilian then exam else [])
      <>
        [ { label: words.palette.allPages, hint: words.palette.list, run: Route.navigate Route.Library }
        , { label: words.palette.computingCourse, hint: words.palette.computing, run: Route.navigate Route.Path }
        , { label: words.palette.computingAreas, hint: words.palette.computing, run: Route.navigate (Route.Trail "") }
        , { label: words.palette.projects, hint: words.palette.computing, run: Route.navigate Route.Projects }
        ]
  exam =
    [ corner "Estudar hoje" Today
    , corner "Semana" Week
    , corner "Matérias" Subjects
    , corner "Redação" Essays
    , corner "Simulados" Mocks
    , corner "Datas" Dates
    , corner "Seu plano" Setup
    ]
  corner label place = { label, hint: "vestibular", run: Route.navigate (Route.Exam place) }
  topicChoice topic = { label: topic.title, hint: words.palette.topic, run: Route.navigate (Route.Topic topic.slug) }
