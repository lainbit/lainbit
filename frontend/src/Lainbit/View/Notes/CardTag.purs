module Lainbit.View.Notes.CardTag (cardTag) where

import Prelude

import Data.Array as Array
import Data.Maybe (isJust)
import Data.String (Pattern(..), contains)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Device.Cards (Card)
import Lainbit.Route (Route(..), navigate)
import Lainbit.View.Icon as Icon
import Lainbit.Words.Notes (words)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault, stopPropagation)
import React.Basic.Events (handler)

type Props = { text :: String, cards :: Array Card, isDue :: Boolean, onEmpty :: Effect Unit }

cardTag :: Props -> JSX
cardTag { text, cards, isDue, onEmpty } = R.button
  { className: "card-tag" <> if isDue then " is-due" else if isEmpty then " is-empty" else ""
  , type: "button"
  , tabIndex: -1
  , title: hint
  , _data: Object.singleton "label" label
  , onMouseDown: handler (preventDefault >>> stopPropagation) (const (pure unit))
  , onClick: handler stopPropagation \_ -> if isEmpty then onEmpty else navigate Review
  , children: [ Icon.flashcard ]
  }
  where
  isEmpty = Array.null cards
  kind
    | Array.any (isJust <<< _.options) cards = words.cards.question
    | Array.length cards > 1 || contains (Pattern "{{") text = words.cards.blank
    | otherwise = words.cards.card
  label
    | isEmpty = words.cards.unanswered
    | isDue = words.cards.due kind
    | otherwise = kind
  hint
    | isEmpty = words.cards.unansweredHint
    | isDue = words.cards.dueHint
    | otherwise = words.cards.savedHint
