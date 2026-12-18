module Lainbit.View.Together.Question (mkQuestion, questionId) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Random (randomInt)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Exam.Questions (Question, Shelf)
import Lainbit.Exam.Questions as Bank
import Lainbit.Together.Room (Room)
import Lainbit.Together.Room as Room
import Lainbit.Together.Session as Session
import Lainbit.Types (Topic)
import Lainbit.View.Exam.Paper (Mark(..), paper)
import Lainbit.View.Select (Align(..), select)
import React.Basic (JSX, element, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, memo', reactComponent, useEffect, useState', (/\))
import React.Basic.Hooks as React
import Unsafe.Reference (unsafeRefEq)

type Props = { room :: Room, topics :: Array Topic, today :: String, touch :: Effect Unit }

isSame :: Props -> Props -> Boolean
isSame old new =
  old.room.sheet == new.room.sheet
    && old.room.me == new.room.me
    && old.room.others == new.room.others
    && old.today == new.today
    && unsafeRefEq old.topics new.topics
    && unsafeRefEq old.touch new.touch

questionId :: String
questionId = "together-question"

mkQuestion :: Component Props
mkQuestion = map element $ memo' isSame $ reactComponent "TogetherQuestion" \{ room, topics, today, touch } -> React.do
  shelves /\ setShelves <- useState' ([] :: Array Shelf)
  question /\ setQuestion <- useState' (Nothing :: Maybe Question)
  chosen /\ setChosen <- useState' ""
  problem /\ setProblem <- useState' Nothing
  loading /\ setLoading <- useState' false

  let
    onError message = setLoading false *> setProblem (Just message)
    onTable = map (\sheet -> { file: sheet.file, id: sheet.question }) room.sheet

  useEffect unit do
    Api.run onError Bank.shelves setShelves
    pure (pure unit)

  useEffect (onTable /\ Array.length shelves) do
    setQuestion Nothing
    case onTable of
      Just { file, id } | not (Array.null shelves) -> case Array.find (\shelf -> shelf.file == file) shelves of
        Nothing -> setProblem (Just "Essa questão não existe na sua versão do lainbit. Recarregue a página.")
        Just shelf -> do
          setProblem Nothing
          Api.run onError (Bank.questionsIn shelf) (setQuestion <<< Array.find (\q -> q.id == id))
      _ -> pure unit
    pure (pure unit)

  let
    offered = Array.filter (\topic -> Bank.countFor topic.slug shelves > 0) topics
    slug = if chosen == "" then maybe "" _.slug (Array.head offered) else chosen

    draw = do
      setLoading true
      setProblem Nothing
      let
        covering = Array.filter (\shelf -> Object.member slug shelf.topics) shelves
        from shelf = map (\q -> { file: shelf.file, question: q }) <$> Bank.questionsIn shelf
      at <- randomInt 0 (max 0 (Array.length covering - 1))
      Api.run onError (Array.concat <$> traverse from (Array.take 1 (Array.drop at covering))) \found -> do
        let fitting = Array.filter (\{ question: q } -> Array.elem slug q.topics && map _.id question /= Just q.id) found
        index <- randomInt 0 (max 0 (Array.length fitting - 1))
        setLoading false
        case Array.index fitting index of
          Just { file, question: q } -> Session.place { file, question: q.id }
          Nothing -> setProblem (Just "Não achei outra questão agora. Tente sortear de novo.")

    choose q letter = do
      void (Bank.reviseAnswers (Bank.answered today q letter))
      Session.pick letter
      touch

    body sheet q =
      let
        mine = Room.pickOf sheet room.me
        present = Room.present room
        missing = Array.filter (\person -> not (isJust (Room.pickOf sheet person.card))) present
        everyone = Array.cons { name: "Você", tone: room.me.tone, letter: mine } (map (\person -> { name: person.card.name, tone: person.card.tone, letter: Room.pickOf sheet person.card }) present)
        rights = Array.filter (\one -> one.letter == Just q.answer) everyone

        markOf letter
          | sheet.shown = if letter == q.answer then Right else if mine == Just letter then Wrong else Faded
          | mine == Just letter = Picked
          | otherwise = Open

        beside letter = case Array.filter (\one -> sheet.shown && one.letter == Just letter) everyone of
          [] -> empty
          found -> R.span
            { className: "together-tags"
            , children:
                [ R.span { className: "together-heads", children: map (headOf "") found }
                , R.span_ [ R.text (names (map _.name found)) ]
                ]
            }

        tally
          | Array.null present = if mine == Just q.answer then "Acertou!" else "Não foi dessa vez."
          | Array.length rights == Array.length everyone = "Todo mundo acertou!"
          | Array.null rights = "Ninguém acertou essa."
          | otherwise = show (Array.length rights) <> " de " <> show (Array.length everyone) <> " acertaram."

        lesson
          | Array.null present = "Explique em voz alta por que a resposta é essa, com palavras simples. Se precisar de termo difícil, volte ao assunto."
          | Array.null rights = "Escolham uma alternativa errada cada um e expliquem, com palavras simples, por que ela não serve."
          | otherwise = names (map _.name rights) <> (if Array.length rights == 1 then " explica" else " explicam") <> " a resposta como se ninguém aqui conhecesse o assunto. Os outros perguntam sempre que aparecer palavra difícil."

        after
          | sheet.shown = R.div
              { className: "question-verdict"
              , children:
                  [ R.p { role: "status", children: [ R.strong_ [ R.text tally ], R.text (" O gabarito oficial é " <> Bank.answerLabel q <> ".") ] }
                  , R.div
                      { className: "together-lesson"
                      , children:
                          [ R.strong_ [ R.text "Técnica Feynman" ]
                          , R.p_ [ R.text lesson ]
                          ]
                      }
                  , R.div
                      { className: "question-actions"
                      , children:
                          [ if Array.null offered then empty else R.button { type: "button", className: "primary", disabled: loading, onClick: handler_ draw, children: [ R.text "Próxima questão" ] }
                          , foldMap (\source -> R.a { className: "question-link", href: source, target: "_blank", rel: "noreferrer", children: [ R.text "Ver na prova" ] }) q.source
                          ]
                      }
                  ]
              }
          | isJust mine = R.div
              { className: "question-actions"
              , children:
                  [ R.div
                      { className: "together-waiting"
                      , role: "status"
                      , children:
                          [ R.span { className: "together-heads", children: map (\one -> headOf (if isJust one.letter then "" else " is-missing") one) everyone }
                          , R.span_ [ R.text ((if Array.length missing == 1 then "Falta " else "Faltam ") <> names (map _.card.name missing)) ]
                          ]
                      }
                  , R.button { type: "button", className: "quiet", onClick: handler_ Session.reveal, children: [ R.text "Mostrar o gabarito já" ] }
                  ]
              }
          | Array.null present = empty
          | otherwise = R.p { className: "muted", children: [ R.text "As respostas aparecem quando todo mundo marcar." ] }
      in
        paper { question: q, markOf, locked: sheet.shown || isJust mine, onPick: choose q, beside, after }

    picker = R.div
      { className: "together-picker"
      , children:
          [ R.span_ [ R.text "Quero uma de" ]
          , select
              { id: "together-topic"
              , className: "question-topic"
              , label: "Assunto"
              , align: Start
              , value: slug
              , options: map (\topic -> { value: topic.slug, label: topic.title, hint: show (Bank.countFor topic.slug shelves) }) (Array.sortWith _.title offered)
              , onChange: setChosen
              }
          , R.button { type: "button", className: if isJust room.sheet then "" else "primary", disabled: loading, onClick: handler_ draw, children: [ R.text (if isJust room.sheet then "Trocar questão" else "Sortear") ] }
          ]
      }

  pure $ R.section
    { id: questionId
    , className: "exam together-question tone-" <> room.me.tone
    , children:
        [ R.h2_ [ R.text (if isJust room.sheet then "Todo mundo na mesma questão" else "Que tal uma questão juntos?") ]
        , if Array.null shelves && problem == Nothing then R.p { className: "muted", role: "status", children: [ R.text "Carregando os assuntos…" ] }
          else if Array.null offered then empty
          else picker
        , maybe empty (\text -> R.p { role: "alert", children: [ R.text text ] }) problem
        , case room.sheet, question of
            Just sheet, Just q | q.id == sheet.question -> body sheet q
            Just _, _ | problem == Nothing -> R.p { className: "muted", children: [ R.text "Carregando a questão…" ] }
            _, _ -> empty
        ]
    }

headOf :: forall one. String -> { name :: String, tone :: String | one } -> JSX
headOf state { name, tone } = R.img { key: tone, className: "together-head tone-" <> tone <> state, src: "friends/" <> tone <> "-head.webp", alt: name, title: name, width: "168", height: "144", draggable: false }

names :: Array String -> String
names found = case Array.unsnoc found of
  Just { init, last } | not (Array.null init) -> Array.intercalate ", " init <> " e " <> last
  _ -> Array.intercalate "" found
