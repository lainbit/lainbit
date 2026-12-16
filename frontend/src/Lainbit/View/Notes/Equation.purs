module Lainbit.View.Notes.Equation
  ( Spot
  , equation
  , mathPanel
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), split, trim)
import Data.String.CodeUnits as String
import Effect (Effect)
import Effect.Timer (setTimeout)
import Lainbit.Dom (keyHandler, onEdit, onLeave, selectAt)
import Lainbit.Formula as Formula
import Lainbit.Katex (mathHtml)
import Lainbit.View.Icon as Icon
import Lainbit.Words.Notes (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault, stopPropagation)
import React.Basic.Events (handler, handler_)

type Spot = { value :: String, caret :: Int }

type Props =
  { area :: String
  , inner :: String
  , focused :: Boolean
  , caret :: Maybe Int
  , onShow :: Effect Unit
  , onSource :: Spot -> Effect Unit
  , onSpot :: Spot -> Effect Unit
  , onDone :: Effect Unit
  , onUp :: Maybe (Effect Unit)
  , onDown :: Maybe (Effect Unit)
  , onClear :: Effect Unit
  , onLeave :: Effect Unit
  }

equation :: Props -> JSX
equation props = R.div
  { className: "equation" <> if props.focused then " is-editing" else ""
  , children:
      [ R.div
          { className: "equation-shown"
          , onClick: handler_ props.onShow
          , children:
              [ if trim props.inner == "" then R.span { className: "equation-empty", children: [ Icon.formula, R.text words.addEquation ] }
                else R.div { className: "math-block", dangerouslySetInnerHTML: { __html: mathHtml true props.inner } }
              ]
          }
      , if props.focused then panel props else empty
      ]
  }

panel :: Props -> JSX
panel props = R.div
  { className: "math-panel is-block"
  , onMouseDown: handler stopPropagation (const (pure unit))
  , children:
      [ R.textarea
          { id: props.area
          , className: "equation-source"
          , value: props.inner
          , rows: max 1 (Array.length (split (Pattern "\n") props.inner))
          , spellCheck: false
          , placeholder: words.texPlaceholder
          , onChange: onEdit props.onSource
          , onSelect: onEdit props.onSpot
          , onKeyDown: keyHandler \press -> case press.key of
              "Escape" -> Just props.onDone
              "Enter" | not press.shift -> Just props.onDone
              "ArrowUp" | press.start == 0 && press.end == 0 -> props.onUp
              "ArrowDown" | press.start == String.length press.value -> props.onDown
              "Backspace" | press.value == "" -> Just props.onClear
              _ -> Nothing
          , onBlur: onLeave props.onLeave
          }
      , R.div
          { className: "math-snippets"
          , onMouseDown: handler preventDefault (const (pure unit))
          , children: map snippet Formula.snippets
          }
      , R.div
          { className: "math-actions"
          , children:
              [ R.span { className: "math-tip", children: [ R.text words.newLine ] }
              , R.button
                  { type: "button"
                  , className: "math-done"
                  , onMouseDown: handler preventDefault (const (pure unit))
                  , onClick: handler_ props.onDone
                  , children: [ R.text words.done ]
                  }
              ]
          }
      ]
  }
  where
  end = String.length props.inner
  snippet chosen = snippetButton chosen do
    let
      at = min end (fromMaybe end props.caret)
      value = String.take at props.inner <> chosen.text <> String.drop at props.inner
      landing = at + chosen.back
    props.onSource { value, caret: landing }
    selectLater props.area landing

type PanelProps =
  { area :: String
  , spot :: Spot
  , onInsert :: Spot -> Effect Unit
  , onSpot :: Spot -> Effect Unit
  }

mathPanel :: PanelProps -> JSX
mathPanel { area, spot, onInsert, onSpot } = case Formula.formulaAt spot.value spot.caret of
  Nothing -> empty
  Just found -> R.div
    { className: "math-panel" <> if found.isBlock then " is-block" else ""
    , onMouseDown: handler (preventDefault >>> stopPropagation) (const (pure unit))
    , children:
        [ if trim found.inner == "" then R.div { className: "math-hint", children: [ R.text words.formulaHint ] }
          else R.div { className: "math-preview", dangerouslySetInnerHTML: { __html: mathHtml true found.inner } }
        , R.div { className: "math-snippets", children: map snippet Formula.snippets }
        ]
    }
  where
  snippet chosen = snippetButton chosen do
    let
      value = String.take spot.caret spot.value <> chosen.text <> String.drop spot.caret spot.value
      landing = spot.caret + chosen.back
    onInsert { value, caret: spot.caret + String.length chosen.text }
    onSpot { value, caret: landing }
    selectLater area landing

snippetButton :: Formula.Snippet -> Effect Unit -> JSX
snippetButton chosen effect = R.button
  { type: "button"
  , tabIndex: -1
  , title: chosen.name
  , onClick: handler_ effect
  , dangerouslySetInnerHTML: { __html: mathHtml false chosen.shown }
  }

selectLater :: String -> Int -> Effect Unit
selectLater area at = void (setTimeout 0 (selectAt area at at))
