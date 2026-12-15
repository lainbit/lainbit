module Lainbit.Code.Output
  ( Outcome
  , isBusy
  , output
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Lainbit.Code.Run (Item(..), Language(..), Phase(..), Tone(..))
import Lainbit.Code.Run as Run
import Lainbit.View.Icon as Icon
import Lainbit.Words.Editor (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

type Outcome = { phase :: Phase, items :: Array Item }

isBusy :: Outcome -> Boolean
isBusy { phase } = Array.elem phase [ Queued, Loading, Running ]

engine :: Language -> String
engine = case _ of
  JavaScript -> "JavaScript"
  TypeScript -> "TypeScript"
  Python -> "Python"
  Sql -> "SQLite"
  Lua -> "Lua"
  Haskell -> "Haskell (MicroHs)"

output :: { language :: Language, outcome :: Outcome, onClear :: Effect Unit } -> JSX
output { language, outcome, onClear } = R.div
  { className: "code-output" <> if isBusy outcome then " is-busy" else ""
  , children:
      [ R.div
          { className: "output-body"
          , children: Array.mapWithIndex item outcome.items <> [ status ]
          }
      , if isBusy outcome then empty
        else R.button
          { className: "output-clear"
          , type: "button"
          , title: words.code.clear
          , onClick: handler_ onClear
          , children: [ Icon.close ]
          }
      ]
  }
  where
  note className text = R.p { className: "output-note " <> className, children: [ R.text text ] }
  status = case outcome.phase of
    Queued -> note "is-muted" words.code.queued
    Loading -> note "is-muted" (words.code.loading (engine language))
    Running | Array.null outcome.items -> note "is-muted" words.code.running
    Ran | Array.null outcome.items -> note "is-done" words.code.quiet
    Skipped -> note "is-muted" words.code.skipped
    Halted -> note "is-muted" words.code.halted
    TooSlow -> note "is-problem" (words.code.tooSlow (Run.seconds language))
    Offline -> note "is-problem" (words.code.offline (engine language))
    _ -> empty

item :: Int -> Item -> JSX
item index = case _ of
  Printed tone text -> R.pre
    { key
    , className: "output-text" <> case tone of
        Plain -> ""
        Warning -> " is-warning"
        Problem -> " is-problem"
    , children: [ R.text text ]
    }
  Value text -> R.pre
    { key
    , className: "output-text output-value"
    , children: [ R.span { className: "output-arrow", children: [ R.text "→" ] }, R.text text ]
    }
  Grid grid -> R.div
    { key
    , className: "output-grid"
    , children:
        [ if Array.null grid.columns then empty
          else R.div
            { className: "output-scroll"
            , children:
                [ R.table_
                    [ R.thead_ [ R.tr_ (Array.mapWithIndex (\at name -> R.th { key: show at, children: [ R.text name ] }) grid.columns) ]
                    , R.tbody_ (Array.mapWithIndex row grid.rows)
                    ]
                ]
            }
        , R.p
            { className: "output-count"
            , children:
                [ R.text
                    if grid.total > Array.length grid.rows then words.code.someRows (Array.length grid.rows) grid.total
                    else words.code.rows grid.total
                ]
            }
        ]
    }
  Failure failure -> R.div
    { key
    , className: "output-error"
    , children:
        [ R.p
            { className: "output-error-title"
            , children: [ R.text case failure.line of
                Just line -> words.code.errorAt line
                Nothing -> words.code.error
            ]
            }
        , R.pre { className: "output-text", children: [ R.text failure.text ] }
        ]
    }
  Changed amount -> R.p { key, className: "output-note is-done", children: [ R.text (words.code.changed amount) ] }
  Cut -> R.p { key, className: "output-note is-muted", children: [ R.text words.code.cut ] }
  where
  key = show index
  row at cells = R.tr
    { key: show at
    , children: Array.mapWithIndex (\column value -> R.td { key: show column, className: if value == "NULL" then "is-null" else "", children: [ R.text value ] }) cells
    }
