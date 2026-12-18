module Lainbit.View.Exam.Paper
  ( Mark(..)
  , paper
  , paperUnder
  , figureOf
  , lined
  , languageName
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (intercalate)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), split)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Exam.Questions (Figure, Piece, Question)
import Lainbit.Exam.Questions as Bank
import Lainbit.Markup as Markup
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

data Mark = Open | Picked | Right | Wrong | Faded

derive instance Eq Mark

type Props =
  { question :: Question
  , markOf :: String -> Mark
  , locked :: Boolean
  , onPick :: String -> Effect Unit
  , beside :: String -> JSX
  , after :: JSX
  }

paper :: Props -> JSX
paper props = paperUnder (originOf props.question) props

originOf :: Question -> JSX
originOf q = R.p { className: "question-origin", children: [ R.text (Bank.sourceName q <> " " <> show q.year <> (if Bank.isJudgement q then ", item " else ", questão ") <> show q.number <> languageName q.language <> ", " <> Bank.paperName q) ] }

paperUnder :: JSX -> Props -> JSX
paperUnder heading { question: q, markOf, locked, onPick, beside, after } = R.article
  { key: q.id
  , className: "question"
  , children:
      [ heading
      , R.div { className: "question-support", children: map pieceOf (fromMaybe [] q.support) }
      , R.p { className: "question-statement", children: lined q.statement }
      , R.div { className: "question-support", children: map pieceOf (fromMaybe [] q.below) }
      , R.div { className: "options-list", children: Array.mapWithIndex optionOf q.options }
      , after
      ]
  }
  where
  imageOf index = join (Array.index (fromMaybe [] q.optionImages) index)

  classOf = case _ of
    Open -> ""
    Picked -> " is-picked"
    Right -> " is-right"
    Wrong -> " is-wrong"
    Faded -> " is-faded"

  optionOf index text =
    let
      letter = Bank.letterAt index
    in
      R.button
        { key: letter
        , type: "button"
        , className: "option" <> classOf (markOf letter)
        , disabled: locked
        , _aria: Object.singleton "pressed" (if markOf letter == Picked then "true" else "false")
        , onClick: handler_ (onPick letter)
        , children:
            [ R.span { className: "option-letter", children: [ R.text (Bank.shownLetter q letter) ] }
            , case imageOf index of
                Just figure | text == "" -> figureOf "option-figure" figure
                Just figure -> R.span { className: "option-body", children: [ R.span_ (lined text), figureOf "option-figure" figure ] }
                Nothing -> R.span_ (lined text)
            , beside letter
            ]
        }

pieceOf :: Piece -> JSX
pieceOf piece = case piece.image, piece.kind of
  Just image, _ -> figureOf "question-figure" { image, alt: fromMaybe "" piece.alt, width: fromMaybe 0 piece.width, height: fromMaybe 0 piece.height }
  _, Just "title" -> R.p { className: "question-title", children: lined text }
  _, Just "source" -> R.p { className: "question-source", children: lined text }
  _, _ -> R.p_ (lined text)
  where
  text = fromMaybe "" piece.text

figureOf :: String -> Figure -> JSX
figureOf className figure = R.img
  { className
  , src: "questions/" <> figure.image
  , alt: figure.alt
  , width: show (figure.width * 2 / 3)
  , height: show (figure.height * 2 / 3)
  , loading: "lazy"
  , draggable: false
  }

lined :: String -> Array JSX
lined text = intercalate [ R.br {} ] (map Markup.render (split (Pattern "\n") text))

languageName :: Maybe String -> String
languageName = case _ of
  Just "en" -> ", inglês"
  Just "es" -> ", espanhol"
  _ -> ""
