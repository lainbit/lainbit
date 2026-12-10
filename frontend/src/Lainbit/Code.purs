module Lainbit.Code
  ( Snippet
  , fromText
  , toText
  , languages
  , Props
  , mkCodeEditor
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Nullable (Nullable, null)
import Data.String (Pattern(..), stripPrefix, stripSuffix, trim)
import Data.String.CodeUnits (drop, indexOf, take)
import Effect (Effect)
import Effect.Uncurried (EffectFn2, runEffectFn2)
import Lainbit.View.Select (Align(..), select)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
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

type Options =
  { language :: String
  , code :: String
  , onChange :: String -> Effect Unit
  , onLeaveUp :: Effect Unit
  , onLeaveDown :: Effect Unit
  , onRemove :: Effect Unit
  , onEscape :: Effect Unit
  }

type Handle = { destroy :: Effect Unit, focus :: Boolean -> Effect Unit, sync :: String -> Effect Unit }

foreign import mountImpl :: EffectFn2 Node Options Handle
foreign import languages :: Array String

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
      mounted <- runEffectFn2 mountImpl parent
        { language: props.snippet.language
        , code: props.snippet.code
        , onChange: \code -> do
            now <- readRef latest
            now.onChange (now.snippet { code = code })
        , onLeaveUp: readRef latest >>= _.onLeaveUp
        , onLeaveDown: readRef latest >>= _.onLeaveDown
        , onRemove: readRef latest >>= _.onRemove
        , onEscape: readRef latest >>= _.onEscape
        }
      writeRef handle (Just mounted)
    pure do
      readRef handle >>= \current -> for_ current _.destroy
      writeRef handle Nothing

  useEffect props.snippet.code do
    readRef handle >>= \current -> for_ current \h -> h.sync props.snippet.code
    pure (pure unit)

  useEffect { focused: props.focused, language: props.snippet.language } do
    when props.focused do
      readRef handle >>= \current -> for_ current \h -> h.focus props.atEnd
    pure (pure unit)

  let
    known = Array.elem props.snippet.language languages
    choices = if known || props.snippet.language == "" then languages else Array.cons props.snippet.language languages
    option name = { value: name, label: name, hint: "" }

  pure $ R.div
    { className: "code-block"
    , onFocus: handler_ props.onFocus
    , children:
        [ select
            { id: ""
            , className: "code-language"
            , label: "Linguagem"
            , align: End
            , value: if props.snippet.language == "" then "texto" else props.snippet.language
            , options: map option choices
            , onChange: \language -> props.onChange (props.snippet { language = language })
            }
        , R.div { className: "code-host", ref: host }
        ]
    }
