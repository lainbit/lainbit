module Lainbit.View.Practice
  ( Sheet
  , questionSheet
  , answerKeys
  , backToQuestion
  , stage
  , waitingSheet
  , nothingHere
  , field
  , missedChoice
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, sum)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String as String
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Art (art)
import Lainbit.Dom (onWindowKey)
import Lainbit.Dom.Element as Element
import Lainbit.Exam.Questions (Question)
import Lainbit.Exam.Questions as Bank
import Lainbit.Route (Route(..), href)
import Lainbit.Types (Topic)
import Lainbit.View.Exam.Paper (Mark(..), choices, lined, passages)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

type Sheet =
  { question :: Question
  , title :: String
  , origin :: String
  , picked :: Maybe String
  , owner :: Maybe Topic
  , carded :: Boolean
  , saving :: Boolean
  , onPick :: String -> Effect Unit
  , onBack :: Maybe (Effect Unit)
  , onNext :: Effect Unit
  , onCard :: Effect Unit
  }

questionSheet :: Sheet -> JSX
questionSheet props@{ question: q, picked } = R.article
  { key: q.id
  , className: "drill-question" <> (if Bank.isJudgement q then " is-judgement" else "")
  , children:
      [ R.div { className: "drill-reading", children: [ heading, passages q.support ] <> (if isLong then [] else asking) }
      , R.div
          { className: "drill-answer"
          , children:
              (if isLong then asking else [])
                <> [ choices { question: q, markOf, locked: isJust picked, onPick: props.onPick, beside: const empty, after: empty }, verdict props ]
          }
      ]
  }
  where
  heading = R.header
    { className: "drill-words"
    , title: Bank.paperName q
    , children: [ if props.title == "" then empty else R.strong_ [ R.text props.title ], R.span_ [ R.text props.origin ] ]
    }

  asking = [ R.p { className: "question-statement", children: lined q.statement }, passages q.below ]

  support = fromMaybe [] q.support
  isLong = Array.any (isJust <<< _.image) support || sum (map (maybe 0 String.length <<< _.text) support) > 420

  markOf letter
    | picked == Nothing = Open
    | letter == q.answer = Right
    | picked == Just letter = Wrong
    | otherwise = Faded

verdict :: Sheet -> JSX
verdict { question: q, picked, owner, carded, saving, onBack, onNext, onCard } = case picked of
  Nothing -> R.div
    { className: "drill-skip"
    , children:
        [ foldMap (\effect -> R.button { type: "button", className: "quiet", onClick: handler_ effect, children: [ R.text "Voltar" ] }) onBack
        , R.button { type: "button", className: "quiet", onClick: handler_ onNext, children: [ R.text "Pular" ] }
        , R.span { className: "muted drill-keys", children: [ R.text (if Bank.isJudgement q then "Responda no teclado com C ou E" else "Responda no teclado com a letra") ] }
        ]
    }
  Just letter -> R.div
    { className: "drill-verdict" <> (if letter == q.answer then " is-right" else " is-wrong")
    , children:
        [ art "bit"
        , R.p
            { className: "drill-words"
            , role: "status"
            , children:
                [ R.strong_ [ R.text (if letter == q.answer then "Acertou!" else "Não foi dessa vez") ]
                , R.span_ [ R.text ("Gabarito oficial " <> Bank.answerLabel q) ]
                ]
            }
        , R.div
            { className: "question-actions"
            , children:
                [ cardButton letter
                , foldMap (\topic -> R.a { className: "question-link", href: href (Topic topic.slug), children: [ R.text "Estudar" ] }) owner
                , foldMap (\source -> R.a { className: "question-link", href: source, target: "_blank", rel: "noreferrer", children: [ R.text "Ver na prova" ] }) q.source
                ]
            }
        , R.button { type: "button", className: "primary", onClick: handler_ onNext, children: [ R.text "Próxima" ] }
        ]
    }
  where
  cardButton letter
    | letter == q.answer || Bank.hasFigureOptions q = empty
    | carded = R.span { className: "muted", children: [ R.text "Já virou cartão" ] }
    | otherwise = R.button { type: "button", className: "quiet", disabled: saving, onClick: handler_ onCard, children: [ R.text "Virar cartão" ] }

answerKeys :: { question :: Maybe Question, picked :: Maybe String, onPick :: Question -> String -> Effect Unit, onNext :: Effect Unit } -> Effect (Effect Unit)
answerKeys { question, picked, onPick, onNext } = onWindowKey \key -> question >>= \q -> case picked of
  Nothing | key == "ArrowRight" -> Just onNext
  Nothing -> onPick q <$> letterFor q (String.toUpper key)
  Just _ | key == "Enter" || key == "ArrowRight" -> Just onNext
  _ -> Nothing

letterFor :: Question -> String -> Maybe String
letterFor q key = Array.find (\letter -> Bank.shownLetter q letter == key) (Array.mapWithIndex (\index _ -> Bank.letterAt index) q.options)

stageId :: String
stageId = "drill-question"

stage :: JSX -> JSX
stage body = R.div { id: stageId, className: "drill-stage", children: [ body ] }

backToQuestion :: Effect Unit
backToQuestion = Element.withId stageId \top -> do
  edges <- Element.box top
  when (edges.top < 0.0) (Element.scrollTo "start" top)

waitingSheet :: JSX
waitingSheet = R.div
  { className: "drill-question drill-waiting"
  , role: "status"
  , _aria: Object.singleton "label" "Carregando as questões"
  , children:
      [ R.div { className: "drill-reading", children: lines [ "38%", "100%", "94%", "98%", "61%" ] }
      , R.div { className: "drill-answer", children: lines (Array.replicate 5 "100%") }
      ]
  }
  where
  lines = Array.mapWithIndex \index width -> R.span { key: show index, style: R.css { width } }

nothingHere :: String -> Maybe (Effect Unit) -> JSX
nothingHere line clear = R.div
  { className: "drill-nothing"
  , children:
      [ R.p_ [ R.text line ]
      , foldMap (\effect -> R.button { type: "button", onClick: handler_ effect, children: [ R.text "Limpar filtros" ] }) clear
      ]
  }

field :: String -> Boolean -> JSX -> JSX
field label isSet control = R.div
  { className: "drill-field" <> (if isSet then " is-set" else "")
  , children: [ R.span { className: "drill-label", children: [ R.text label ] }, control ]
  }

missedChoice :: { missed :: Int, onlyWrong :: Boolean, onChange :: Boolean -> Effect Unit } -> JSX
missedChoice { missed, onlyWrong, onChange } =
  if missed == 0 && not onlyWrong then empty
  else R.div
    { className: "drill-field"
    , role: "group"
    , _aria: Object.singleton "label" "Mostrar"
    , children:
        [ R.span { className: "drill-label", children: [ R.text "Mostrar" ] }
        , R.div { className: "drill-modes", children: [ mode false "Todas", mode true ("Que errei (" <> show missed <> ")") ] }
        ]
    }
  where
  mode wrong label = R.button
    { type: "button"
    , className: if onlyWrong == wrong then "is-active" else ""
    , _aria: Object.singleton "pressed" (if onlyWrong == wrong then "true" else "false")
    , onClick: handler_ (unless (onlyWrong == wrong) (onChange wrong))
    , children: [ R.text label ]
    }
