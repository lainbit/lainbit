module Lainbit.Code
  ( Snippet
  , fromText
  , toText
  , Props
  , mkCodeEditor
  ) where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Nullable (Nullable, null)
import Data.String (Pattern(..), stripPrefix, stripSuffix, trim)
import Data.String.CodeUnits (drop, indexOf, take)
import Effect (Effect)
import Effect.Timer (clearTimeout, setTimeout)
import Lainbit.Dom (copyText)
import Lainbit.Code.Editor (Handle, languages, mount)
import Lainbit.Code.Output (Outcome, Status(..), isBusy, output, plainText, status)
import Lainbit.Code.Run as Run
import Lainbit.View.Icon as Icon
import Lainbit.View.Select (Align(..), select)
import Lainbit.Words.Editor (words)
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (Component, component, readRef, readRefMaybe, useEffect, useRef, useState', writeRef, (/\))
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
  copied /\ setCopied <- useState' ""

  React.useLayoutEffectAlways do
    writeRef latest props
    pure (pure unit)

  useEffect props.snippet.language do
    node <- readRefMaybe host
    for_ node \parent -> do
      mounted <- mount parent
        { language: props.snippet.language
        , code: props.snippet.code
        , hint: maybe "" (\_ -> words.code.writeHere (words.code.languageName props.snippet.language)) (Run.runnable props.snippet.language)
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

  useEffect props.snippet.language do
    for_ (Run.runnable props.snippet.language) Run.warm
    pure (pure unit)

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

  useEffect copied do
    if copied == "" then pure (pure unit)
    else do
      timer <- setTimeout 1600 (setCopied "")
      pure (clearTimeout timer)

  let
    known = Array.elem props.snippet.language languages
    choices = if known || props.snippet.language == "" then languages else Array.cons props.snippet.language languages
    option name = { value: name, label: words.code.languageName name, hint: "" }
    runs = isJust (Run.runnable props.snippet.language)
    busy = maybe false isBusy props.outcome
    stale = case props.outcome of
      Just outcome -> not (isBusy outcome) && outcome.source /= props.snippet.code
      Nothing -> false
    many = props.count > 1
    copy kind text = copyText text *> setCopied kind
    quietly = handler preventDefault \_ -> pure unit
    runner =
      if not runs then empty
      else R.button
        { className: "code-run" <> if busy then " is-busy" else ""
        , type: "button"
        , title:
            if busy then words.code.stop
            else if many then words.code.runManyHint props.count
            else words.code.runHint
        , onMouseDown: quietly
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
            , if busy then empty else R.kbd { className: "code-key", children: [ R.text "⇧↵" ] }
            ]
        }
    single =
      if runs && not busy && many then R.button
        { className: "code-run is-quiet"
        , type: "button"
        , title: words.code.runAloneHint
        , onMouseDown: quietly
        , onMouseEnter: handler_ (props.onPreview 1)
        , onMouseLeave: handler_ (props.onPreview 0)
        , onClick: handler_ props.onRunAlone
        , children: [ R.span_ [ R.text words.code.runAlone ] ]
        }
      else empty
    copier = R.button
      { className: "code-tool" <> if copied == "code" then " is-ok" else ""
      , type: "button"
      , title: if copied == "code" then words.code.copied else words.code.copyCode
      , onMouseDown: quietly
      , onClick: handler_ (copy "code" props.snippet.code)
      , children: [ if copied == "code" then Icon.check else Icon.copy ]
      }
    badge className icon text = R.span
      { className: "code-status " <> className
      , children: [ icon, R.span_ [ R.text text ] ]
      }
    spinner = R.span { className: "code-spinner" }
    dot = R.span { className: "code-dot" }
    state = case props.outcome of
      Nothing -> empty
      Just outcome | stale -> badge "is-edited" dot words.code.edited
      Just outcome -> case status outcome of
        Waiting -> badge "is-waiting" dot words.code.waiting
        Preparing -> badge "is-working" spinner case outcome.progress of
          Just progress | not progress.preparing && progress.total > 0.0 ->
            words.code.downloadingShort (Int.round (min 100.0 (progress.done / progress.total * 100.0)))
          _ -> words.code.preparing
        Working -> badge "is-working" spinner words.code.working
        Done took -> badge "is-ok" Icon.check (maybe words.code.quiet words.code.took took)
        Failed -> badge "is-failed" dot words.code.failed
        Stopped -> empty
    tone = case props.outcome of
      Just outcome | not stale -> case status outcome of
        Failed -> " is-failed"
        Preparing -> " is-running"
        Working -> " is-running"
        _ -> ""
      _ -> ""

  pure $ R.div
    { className: "code-block" <> (if props.marked then " is-marked" else "") <> (if runs then " is-runnable" else "") <> tone
    , onFocus: handler_ props.onFocus
    , children:
        [ R.div
            { className: "code-head"
            , children:
                [ select
                    { id: ""
                    , className: "code-language"
                    , label: words.code.language
                    , align: Start
                    , value: if props.snippet.language == "" then "texto" else props.snippet.language
                    , options: map option choices
                    , onChange: \language -> props.onChange (props.snippet { language = language })
                    }
                , state
                , R.span { className: "code-gap" }
                , copier
                , single
                , runner
                ]
            }
        , R.div { className: "code-host", ref: host }
        , case Run.runnable props.snippet.language, props.outcome of
            Just language, Just outcome -> output
              { language
              , outcome
              , stale
              , copied: copied == "output"
              , onClear: props.onClear
              , onCopy: copy "output" (plainText outcome)
              , onRerun: props.onRun
              , onLine: \line -> readRef handle >>= \current -> for_ current \h -> h.goTo line
              }
            _, _ -> empty
        ]
    }

runWith :: (Props -> Effect Unit) -> Props -> Effect Boolean
runWith pick props = case Run.runnable props.snippet.language of
  Just _ -> true <$ pick props
  Nothing -> pure false
