module Lainbit.Code.Output
  ( Outcome
  , Status(..)
  , isBusy
  , status
  , queued
  , output
  , plainText
  ) where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.String (joinWith)
import Effect (Effect)
import Lainbit.Code.Run (Item(..), Language(..), Phase(..), Progress, Tone(..))
import Lainbit.Code.Run as Run
import Lainbit.View.Icon as Icon
import Lainbit.Words.Editor (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

type Outcome =
  { phase :: Phase
  , items :: Array Item
  , source :: String
  , started :: Number
  , took :: Maybe Number
  , progress :: Maybe Progress
  }

data Status = Waiting | Preparing | Working | Done (Maybe Number) | Failed | Stopped

derive instance Eq Status

queued :: String -> Outcome
queued source = { phase: Queued, items: [], source, started: 0.0, took: Nothing, progress: Nothing }

isBusy :: Outcome -> Boolean
isBusy { phase } = Array.elem phase [ Queued, Loading, Running ]

status :: Outcome -> Status
status outcome = case outcome.phase of
  Queued -> Waiting
  Loading -> Preparing
  Running -> Working
  Ran | Array.any isFailure outcome.items -> Failed
  Ran | Array.any isBlocked outcome.items -> Stopped
  Ran -> Done outcome.took
  TooSlow -> Failed
  Offline -> Failed
  Skipped -> Stopped
  Halted -> Stopped
  where
  isFailure = case _ of
    Failure _ -> true
    _ -> false
  isBlocked = case _ of
    Blocked -> true
    _ -> false

engine :: Language -> String
engine = case _ of
  JavaScript -> "JavaScript"
  TypeScript -> "TypeScript"
  Python -> "Python"
  Sql -> "SQLite"
  Lua -> "Lua"
  Haskell -> "Haskell (MicroHs)"
  Rust -> "Rust (Miri)"

plainText :: Outcome -> String
plainText outcome = joinWith "\n" (Array.mapMaybe text outcome.items)
  where
  text = case _ of
    Printed _ printed -> Just printed
    Value value -> Just value
    Grid grid -> Just (joinWith "\n" (map (joinWith "\t") (Array.cons grid.columns grid.rows)))
    Failure failure -> Just failure.text
    _ -> Nothing

type Props =
  { language :: Language
  , outcome :: Outcome
  , stale :: Boolean
  , copied :: Boolean
  , onClear :: Effect Unit
  , onCopy :: Effect Unit
  , onRerun :: Effect Unit
  , onLine :: Int -> Effect Unit
  }

output :: Props -> JSX
output props = R.div
  { className: "code-output"
      <> (if isBusy outcome then " is-busy" else "")
      <> (if outcome.phase == Loading then " is-loading" else "")
      <> (if props.stale then " is-stale" else "")
  , children:
      [ if props.stale then
          R.div
            { className: "output-stale"
            , children:
                [ R.span_ [ R.text words.code.stale ]
                , R.button
                    { className: "output-again"
                    , type: "button"
                    , onClick: handler_ props.onRerun
                    , children: [ Icon.play, R.text words.code.runAgain ]
                    }
                ]
            }
        else empty
      , R.div
          { className: "output-body"
          , children: Array.mapWithIndex (item props.onLine) outcome.items <> [ note ]
          }
      , if isBusy outcome then empty
        else R.div
          { className: "output-tools"
          , children:
              [ if Array.null outcome.items then empty
                else R.button
                  { className: "output-tool" <> if props.copied then " is-ok" else ""
                  , type: "button"
                  , title: if props.copied then words.code.copied else words.code.copyOutput
                  , onClick: handler_ props.onCopy
                  , children: [ if props.copied then Icon.check else Icon.copy ]
                  }
              , R.button
                  { className: "output-tool"
                  , type: "button"
                  , title: words.code.clear
                  , onClick: handler_ props.onClear
                  , children: [ Icon.close ]
                  }
              ]
          }
      ]
  }
  where
  outcome = props.outcome
  line className text = R.p { className: "output-note " <> className, children: [ R.text text ] }
  note = case outcome.phase of
    Queued -> line "is-muted" words.code.queued
    Loading | Just progress <- outcome.progress -> downloading (engine props.language) progress
    Loading -> line "is-muted" (words.code.loading (engine props.language))
    Running | Array.null outcome.items -> line "is-muted" words.code.running
    Ran | Array.null outcome.items -> quiet props.language
    Skipped -> line "is-muted" words.code.skipped
    Halted -> line "is-muted" words.code.halted
    TooSlow -> line "is-problem" (words.code.tooSlow (Run.seconds props.language))
    Offline -> line "is-problem" (words.code.offline (engine props.language))
    _ -> empty

quiet :: Language -> JSX
quiet language = R.div
  { className: "output-quiet"
  , children:
      [ R.span { className: "quiet-badge", children: [ Icon.check ] }
      , R.div
          { className: "quiet-text"
          , children:
              [ R.p { className: "quiet-title", children: [ R.text words.code.quiet ] }
              , R.p { className: "quiet-hint", children: [ R.text (words.code.quietHint (hintFor language)) ] }
              ]
          }
      ]
  }

hintFor :: Language -> String
hintFor = case _ of
  Sql -> "sql"
  Lua -> "lua"
  Rust -> "rust"
  Haskell -> "haskell"
  Python -> "python"
  _ -> "javascript"

downloading :: String -> Progress -> JSX
downloading name progress = R.div
  { className: "output-download" <> if progress.preparing then " is-preparing" else ""
  , children:
      [ R.p
          { className: "download-title"
          , children: [ R.text if progress.preparing then words.code.preparingEngine name else words.code.downloading name ]
          }
      , R.div
          { className: "download-track"
          , children: [ R.span { className: "download-fill", style: R.css { width: show share <> "%" } } ]
          }
      , R.p
          { className: "download-numbers"
          , children:
              [ R.text
                  if progress.preparing then words.code.almost
                  else words.code.downloaded progress.done progress.total
                    <> " ("
                    <> show (Int.round share)
                    <> "%)"
                    <> (if progress.left >= 0.0 then ", " <> words.code.left progress.left else "")
              ]
          }
      , R.p { className: "download-hint", children: [ R.text words.code.firstTime ] }
      ]
  }
  where
  share = if progress.preparing || progress.total <= 0.0 then 100.0 else min 100.0 (progress.done / progress.total * 100.0)

item :: (Int -> Effect Unit) -> Int -> Item -> JSX
item onLine index = case _ of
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
        [ case failure.line of
            Just at -> R.button
              { className: "output-error-title is-link"
              , type: "button"
              , title: words.code.goToLine
              , onClick: handler_ (onLine at)
              , children: [ R.text (words.code.errorAt at), Icon.arrow ]
              }
            Nothing -> R.p { className: "output-error-title", children: [ R.text words.code.error ] }
        , R.pre { className: "output-text", children: [ R.text failure.text ] }
        ]
    }
  Changed amount -> R.p { key, className: "output-note is-ok", children: [ R.text (words.code.changed amount) ] }
  Cut -> R.p { key, className: "output-note is-muted", children: [ R.text words.code.cut ] }
  Blocked -> R.p { key, className: "output-note is-muted", children: [ R.text words.code.blocked ] }
  where
  key = show index
  row at cells = R.tr
    { key: show at
    , children: Array.mapWithIndex (\column value -> R.td { key: show column, className: if value == "NULL" then "is-null" else "", children: [ R.text value ] }) cells
    }
