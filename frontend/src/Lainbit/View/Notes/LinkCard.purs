module Lainbit.View.Notes.LinkCard (linkCard, shortUrl) where

import Prelude

import Control.Alt ((<|>))
import Data.Maybe (fromMaybe)
import Data.String (Pattern(..), stripPrefix, stripSuffix)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Global (copyText)
import Lainbit.View.Icon as Icon
import Lainbit.Words.Notes (words)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault, stopPropagation)
import React.Basic.Events (handler, handler_)

type Props = { onEdit :: String -> Effect Unit, onUnlink :: String -> Effect Unit }

linkCard :: Props -> String -> Array JSX -> JSX
linkCard props url children = R.span
  { className: "link-wrap"
  , children:
      [ R.a { href: url, target: "_blank", rel: "noreferrer", onClick: handler stopPropagation (const (pure unit)), children }
      , R.span
          { className: "link-card"
          , onMouseDown: handler (preventDefault >>> stopPropagation) (const (pure unit))
          , onClick: handler stopPropagation (const (pure unit))
          , children:
              [ R.span { className: "link-url", _data: Object.singleton "url" (shortUrl url) }
              , action words.copyLink Icon.copy (copyText url)
              , action words.editLink Icon.pencil (props.onEdit url)
              , action words.unlink Icon.unlink (props.onUnlink url)
              ]
          }
      ]
  }

action :: String -> JSX -> Effect Unit -> JSX
action label icon effect = R.button
  { type: "button"
  , tabIndex: -1
  , title: label
  , onClick: handler_ effect
  , children: [ icon ]
  }

shortUrl :: String -> String
shortUrl url = fromMaybe trimmed (stripSuffix (Pattern "/") trimmed)
  where
  bare = fromMaybe url (stripPrefix (Pattern "https://") url <|> stripPrefix (Pattern "http://") url)
  trimmed = fromMaybe bare (stripPrefix (Pattern "www.") bare)
