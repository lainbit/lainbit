module Lainbit.Code.Editor
  ( Options
  , Handle
  , mount
  , languages
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits (indexOf', length) as Text
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Words.Editor (words)
import Web.DOM (Node)

type Options =
  { language :: String
  , code :: String
  , onChange :: String -> Effect Unit
  , onLeaveUp :: Effect Unit
  , onLeaveDown :: Effect Unit
  , onRemove :: Effect Unit
  , onEscape :: Effect Unit
  , onRun :: Effect Boolean
  , onRunAlone :: Effect Boolean
  , hint :: String
  }

type Handle =
  { destroy :: Effect Unit
  , focus :: Boolean -> Effect Unit
  , sync :: String -> Effect Unit
  , mark :: Int -> Effect Unit
  , goTo :: Int -> Effect Unit
  }

type Setup =
  { language :: String
  , code :: String
  , label :: String
  , hint :: String
  , phrases :: Object.Object String
  , occurrences :: String -> String -> Array Int
  , onChange :: String -> Effect Unit
  , onLeaveUp :: Effect Unit
  , onLeaveDown :: Effect Unit
  , onRemove :: Effect Unit
  , onEscape :: Effect Unit
  , onRun :: Effect Boolean
  , onRunAlone :: Effect Boolean
  }

foreign import grammarNames :: Array String

foreign import mountImpl :: Node -> Setup -> Effect Handle

languages :: Array String
languages = Array.cons "texto" grammarNames

mount :: Node -> Options -> Effect Handle
mount parent options = mountImpl parent
  { language: options.language
  , code: options.code
  , label: words.code.codeIn options.language
  , hint: options.hint
  , phrases
  , occurrences
  , onChange: options.onChange
  , onLeaveUp: options.onLeaveUp
  , onLeaveDown: options.onLeaveDown
  , onRemove: options.onRemove
  , onEscape: options.onEscape
  , onRun: options.onRun
  , onRunAlone: options.onRunAlone
  }

phrases :: Object.Object String
phrases = Object.fromFoldable
  [ Tuple "Find" words.find.find
  , Tuple "Replace" words.find.replace
  , Tuple "next" words.find.next
  , Tuple "previous" words.find.previous
  , Tuple "all" words.find.all
  , Tuple "match case" words.find.matchCase
  , Tuple "regexp" words.find.regexp
  , Tuple "by word" words.find.byWord
  , Tuple "replace" words.find.replaceOne
  , Tuple "replace all" words.find.replaceAll
  , Tuple "close" words.find.close
  , Tuple "Go to line" words.find.goToLine
  , Tuple "go" words.find.go
  , Tuple "current match" words.find.currentMatch
  , Tuple "on line" words.find.onLine
  , Tuple "replaced match on line $" words.find.replacedOnLine
  , Tuple "replaced $ matches" words.find.replacedMany
  ]

occurrences :: String -> String -> Array Int
occurrences needle text
  | needle == "" = []
  | otherwise = go 0 []
      where
      go start found = case Text.indexOf' (Pattern needle) start text of
        Just at -> go (at + Text.length needle) (Array.snoc found at)
        Nothing -> found
