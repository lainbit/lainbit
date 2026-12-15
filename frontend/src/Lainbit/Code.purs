module Lainbit.Code
  ( Snippet
  , fromText
  , toText
  , Props
  , mkCodeEditor
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Nullable (Nullable, null)
import Data.String (Pattern(..), stripPrefix, stripSuffix, trim)
import Data.String.CodeUnits (drop, indexOf, take)
import Effect (Effect)
import Lainbit.Code.Editor (Handle, languages, mount)
import Lainbit.Code.Output (Outcome, isBusy, output)
import Lainbit.Code.Run as Run
import Lainbit.View.Icon as Icon
import Lainbit.View.Select (Align(..), select)
import Lainbit.Words.Editor (words)
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (Component, component, readRef, readRefMaybe, useEffect, useRef, writeRef)
import React.Basic.Hooks as React
import Web.DOM (Node)

type Snippet = { language :: String, code :: String }

fromText :: String -> Maybe Snippet
fromText text = do
  body <- stripPrefix (Pattern "```") text >>= stripSuffix (Pattern "```")
  newline <- indexOf (Pattern "\n") body
  let code = drop (newline + 1) body
  pure
    { language: trim (take newline body)
    , code: case stripSuffix (Pattern "\n") code of
        Just withoutBreak -> withoutBreak
        Nothing -> code
    }

toText :: Snippet -> String
toText snippet = "```" <> snippet.language <> "\n" <> snippet.code <> "\n```"

type Props =
  { snippet :: Snippet
  , focused :: Boolean
  , atEnd :: Boolean
  , onEscape :: Effect Unit
  , onChange :: Snippet -> Effect Unit
  , onFocus :: Effect Unit
  , onLeaveUp :: Effect Unit
  , onLeaveDown :: Effect Unit
  , onRemove :: Effect Unit
  , outcome :: Maybe Outcome
  , onRun :: Effect Unit
  , onRunAlone :: Effect Unit
  , count :: Int
  , marked :: Boolean
  , onPreview :: Int -> Effect Unit
  , onStop :: Effect Unit
  , onClear :: Effect Unit
  }

mkCodeEditor :: Component Props
mkCodeEditor = component "CodeEditor" \props -> React.do
  host <- useRef (null :: Nullable Node)
  handle <- useRef (Nothing :: Maybe Handle)
  latest <- useRef props

  React.useLayoutEffectAlways do
    writeRef latest props
    pure (pure unit)

  useEffect props.snippet.language do
    node <- readRefMaybe host
    for_ node \parent -> do
      mounted <- mount parent
        { language: props.snippet.language
        , code: props.snippet.code
        , onChange: \code -> do
            now <- readRef latest
            now.onChange (now.snippet { code = code })
        , onLeaveUp: readRef latest >>= _.onLeaveUp
        , onLeaveDown: readRef latest >>= _.onLeaveDown
        , onRemove: readRef latest >>= _.onRemove
        , onEscape: readRef latest >>= _.onEscape
        , onRun: readRef latest >>= runWith _.onRun
        , onRunAlone: readRef latest >>= runWith _.onRunAlone
        }
      writeRef handle (Just mounted)
    pure do
      readRef handle >>= \current -> for_ current _.destroy
      writeRef handle Nothing

  useEffect props.snippet.code do
    readRef handle >>= \current -> for_ current \h -> h.sync props.snippet.code
    pure (pure unit)

  useEffect (props.outcome >>= Run.problemLine <<< _.items) do
    readRef handle >>= \current -> for_ current \h -> h.mark (fromMaybe 0 (props.outcome >>= Run.problemLine <<< _.items))
    pure (pure unit)

  useEffect { focused: props.focused, language: props.snippet.language } do
    when props.focused do
      readRef handle >>= \current -> for_ current \h -> h.focus props.atEnd
    pure (pure unit)

  let
    known = Array.elem props.snippet.language languages
    choices = if known || props.snippet.language == "" then languages else Array.cons props.snippet.language languages
    option name = { value: name, label: words.code.languageName name, hint: "" }
    busy = maybe false isBusy props.outcome
    many = props.count > 1
    runner = case Run.runnable props.snippet.language of
      Nothing -> empty
      Just _ -> R.button
        { className: "code-run" <> if busy then " is-busy" else ""
        , type: "button"
        , title:
            if busy then words.code.stop
            else if many then words.code.runManyHint props.count
            else words.code.runHint
        , onMouseDown: handler preventDefault \_ -> pure unit
        , onMouseEnter: handler_ (props.onPreview props.count)
        , onMouseLeave: handler_ (props.onPreview 0)
        , onClick: handler_ (if busy then props.onStop else props.onRun)
        , children:
            [ if busy then Icon.stop else Icon.play
            , R.span_
                [ R.text
                    if busy then words.code.stop
                    else if many then words.code.runMany props.count
                    else words.code.run
                ]
            ]
        }
    single = case Run.runnable props.snippet.language of
      Just _ | not busy && many -> R.button
        { className: "code-run is-quiet"
        , type: "button"
        , title: words.code.runAloneHint
        , onMouseDown: handler preventDefault \_ -> pure unit
        , onMouseEnter: handler_ (props.onPreview 1)
        , onMouseLeave: handler_ (props.onPreview 0)
        , onClick: handler_ props.onRunAlone
        , children: [ Icon.play, R.span_ [ R.text words.code.runAlone ] ]
        }
      _ -> empty

  pure $ R.div
    { className: if props.marked then "code-block is-marked" else "code-block"
    , onFocus: handler_ props.onFocus
    , children:
        [ R.div
            { className: "code-head"
            , children:
                [ single
                , runner
                , select
                    { id: ""
                    , className: "code-language"
                    , label: words.code.language
                    , align: End
                    , value: if props.snippet.language == "" then "texto" else props.snippet.language
                    , options: map option choices
                    , onChange: \language -> props.onChange (props.snippet { language = language })
                    }
                ]
            }
        , R.div { className: "code-host", ref: host }
        , case Run.runnable props.snippet.language, props.outcome of
            Just language, Just outcome -> output { language, outcome, onClear: props.onClear }
            _, _ -> empty
        ]
    }

runWith :: (Props -> Effect Unit) -> Props -> Effect Boolean
runWith pick props = case Run.runnable props.snippet.language of
  Just _ -> true <$ pick props
  Nothing -> pure false
