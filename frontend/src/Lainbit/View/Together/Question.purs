module Lainbit.View.Together.Question (mkQuestion) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, foldl)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Random (randomInt)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Exam.Questions (Question, Shelf)
import Lainbit.Exam.Questions as Bank
import Lainbit.Global (random)
import Lainbit.Together.Room (Room, Table(..))
import Lainbit.Together.Room as Room
import Lainbit.Together.Session as Session
import Lainbit.Types (Topic)
import Lainbit.View.Exam.Paper (Mark(..), paper)
import Lainbit.View.Select (Align(..), select)
import Lainbit.View.Together.Head (headNamed, names)
import Lainbit.View.Together.Round (mkRound)
import React.Basic (element, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, memo', reactComponent, useEffect, useState', (/\))
import React.Basic.Hooks as React
import Unsafe.Reference (unsafeRefEq)

type Props = { room :: Room, topics :: Array Topic, today :: String, touch :: Effect Unit }

isSame :: Props -> Props -> Boolean
isSame old new =
  old.room.sheet == new.room.sheet
    && old.room.round == new.room.round
    && old.room.me == new.room.me
    && old.room.others == new.room.others
    && old.today == new.today
    && unsafeRefEq old.topics new.topics
    && unsafeRefEq old.touch new.touch

mkQuestion :: Component Props
mkQuestion = do
  round <- mkRound
  map element $ memo' isSame $ reactComponent "TogetherQuestion" (view round)
  where
  view round { room, topics, today, touch } = React.do
    shelves /\ setShelves <- useState' ([] :: Array Shelf)
    question /\ setQuestion <- useState' (Nothing :: Maybe Question)
    chosen /\ setChosen <- useState' ""
    problem /\ setProblem <- useState' Nothing
    loading /\ setLoading <- useState' false
    size /\ setSize <- useState' "1"

    let
      sheetNow = case Room.table room of
        Single sheet -> Just sheet
        _ -> Nothing
      roundNow = case Room.table room of
        Many found -> Just found
        _ -> Nothing
      onError message = setLoading false *> setProblem (Just message)
      onTable = map (\sheet -> { file: sheet.file, id: sheet.question }) sheetNow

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
        if size == "1" then drawOne covering from else drawMany covering from

      drawMany covering from = do
        mixed <- shuffled covering
        seen <- Bank.loadAnswers
        let
          amount = fromMaybe 5 (Int.fromString size)
          reach = (foldl (\all shelf -> if all.count >= amount * 3 then all else { count: all.count + fromMaybe 0 (Object.lookup slug shelf.topics), taken: Array.snoc all.taken shelf }) { count: 0, taken: [] } mixed).taken
        Api.run onError (Array.concat <$> traverse from reach) \found -> do
          ready <- shuffled (Array.nubByEq (\a b -> a.question.id == b.question.id) (Array.filter (\{ question: q } -> Array.elem slug q.topics) found))
          setLoading false
          let items = map (\{ file, question: q } -> { file, question: q.id }) (Array.take amount (Array.sortWith (\{ question: q } -> Object.member q.id seen) ready))
          if Array.null items then setProblem (Just "Não achei questões agora. Tente de novo.")
          else Session.begin { topic: maybe "Rodada" _.title (Array.find (\topic -> topic.slug == slug) topics), items, minutes: 3 * Array.length items }

      shuffled :: forall one. Array one -> Effect (Array one)
      shuffled all = map _.one <<< Array.sortWith _.key <$> traverse (\one -> { one, key: _ } <$> random) all

      drawOne covering from = do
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
                  [ R.span { className: "together-heads", children: map (headNamed "") found }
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
                            [ R.span { className: "together-heads", children: map (\one -> headNamed (if isJust one.letter then "" else " is-missing") one) everyone }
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
            [ R.span_ [ R.text "Quero" ]
            , select
                { id: "together-size"
                , className: "question-topic"
                , label: "Quantidade"
                , align: Start
                , value: size
                , options:
                    [ { value: "1", label: "uma questão", hint: "" }
                    , { value: "5", label: "5 questões", hint: "15 min" }
                    , { value: "10", label: "10 questões", hint: "30 min" }
                    ]
                , onChange: setSize
                }
            , R.span_ [ R.text "de" ]
            , select
                { id: "together-topic"
                , className: "question-topic"
                , label: "Assunto"
                , align: Start
                , value: slug
                , options: map (\topic -> { value: topic.slug, label: topic.title, hint: show (Bank.countFor topic.slug shelves) }) (Array.sortWith _.title offered)
                , onChange: setChosen
                }
            , R.button { type: "button", className: if isJust sheetNow then "" else "primary", disabled: loading, onClick: handler_ draw, children: [ R.text (if size /= "1" then "Começar" else if isJust sheetNow then "Trocar questão" else "Sortear") ] }
            ]
        }

    pure $ R.section
      { className: "exam together-question tone-" <> room.me.tone
      , children:
          [ maybe empty (\found -> round { room, round: found, shelves, topics, today, touch }) roundNow
          , case roundNow of
              Just found | not found.shown -> empty
              Just _ -> R.h3_ [ R.text "Mais uma?" ]
              Nothing -> R.h2_ [ R.text (if isJust sheetNow then "Todo mundo na mesma questão" else "Que tal estudar com questões?") ]
          , if maybe false (not <<< _.shown) roundNow then empty
            else if Array.null shelves && problem == Nothing then R.p { className: "muted", role: "status", children: [ R.text "Carregando os assuntos…" ] }
            else if Array.null offered then empty
            else picker
          , maybe empty (\text -> R.p { role: "alert", children: [ R.text text ] }) problem
          , case sheetNow, question of
              Just sheet, Just q | q.id == sheet.question -> body sheet q
              Just _, _ | problem == Nothing -> R.p { className: "muted", children: [ R.text "Carregando a questão…" ] }
              _, _ -> empty
          ]
      }
