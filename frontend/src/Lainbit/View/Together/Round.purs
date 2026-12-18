module Lainbit.View.Together.Round (mkRound) where

import Prelude

import Control.Alt ((<|>))
import Control.Parallel (parTraverse)
import Data.Array as Array
import Data.Foldable (foldl, for_, sum)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Traversable (traverse_)
import Effect (Effect)
import Effect.Timer (clearInterval, setInterval)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Dom.Element (scrollTo, withId)
import Lainbit.Exam.Clock (face)
import Lainbit.Exam.Questions (Question, Shelf)
import Lainbit.Exam.Questions as Bank
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage
import Lainbit.Together.Room (Room, Round)
import Lainbit.Together.Room as Room
import Lainbit.Together.Session as Session
import Lainbit.Together.Store as Store
import Lainbit.Types (Topic)
import Lainbit.View.Exam.Paper (Mark(..), paper)
import Lainbit.View.Exam.Questions (addCard)
import Lainbit.View.Icon as Icon
import Lainbit.View.Together.Head (headNamed, names)
import React.Basic (empty, fragment)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useState, useState', (/\))
import React.Basic.Hooks as React

type Props =
  { room :: Room
  , round :: Round
  , shelves :: Array Shelf
  , topics :: Array Topic
  , today :: String
  , touch :: Effect Unit
  }

type Player = { id :: String, name :: String, tone :: String, letters :: Array String, isDone :: Boolean }

type Talk = { index :: Int, question :: Question, teacher :: Maybe Player, learners :: Array Player }

mkRound :: Component Props
mkRound = do
  countdown <- mkCountdown
  component "TogetherRound" \{ room, round, shelves, topics, today, touch } -> React.do
    questions /\ setQuestions <- useState' (Nothing :: Maybe (Array Question))
    problem /\ setProblem <- useState' Nothing
    at /\ setAt <- useState' 0
    saving /\ setSaving <- useState' false
    carded /\ setCarded <- useState ([] :: Array String)

    let
      files = Array.nub (map _.file round.items)
      covering = Array.filter (\shelf -> Array.elem shelf.file files) shelves
      me = { id: room.self, name: "Você", tone: room.me.tone, letters: Room.lettersIn round room.me, isDone: Room.isDone round room.me }
      friends = map (\{ id, card } -> { id, name: card.name, tone: card.tone, letters: Room.lettersIn round card, isDone: Room.isDone round card }) (Room.present room)
      everyone = Array.cons me friends

    useEffect (round.id /\ Array.length shelves) do
      setQuestions Nothing
      setAt 0
      if Array.null shelves then pure unit
      else Api.run (setProblem <<< Just) (Array.concat <$> parTraverse Bank.questionsIn covering) \found -> do
        let chosen = Array.mapMaybe (\{ question } -> Array.find (\q -> q.id == question) found) round.items
        if Array.length chosen == Array.length round.items then setProblem Nothing *> setQuestions (Just chosen)
        else setProblem (Just "Essa rodada usa questões que não existem na sua versão do lainbit. Recarregue a página.")
      pure (pure unit)

    useEffect round.shown do
      setAt 0
      pure (pure unit)

    useEffect (round.id /\ round.shown /\ isJust questions) do
      for_ questions \found -> when round.shown do
        before <- Storage.read recordedKey
        when (before /= Just round.id) do
          Storage.write recordedKey round.id
          let given = Array.filter (\{ letter } -> letter /= "") (Array.zipWith { letter: _, question: _ } me.letters found)
          void (Bank.reviseAnswers \answers -> foldl (\all { letter, question } -> Bank.answered today question letter all) answers given)
          touch
      pure (pure unit)

    let
      size = Array.length round.items

      go index = do
        setAt index
        withId roundId (scrollTo "start")

      person one = R.li
        { key: one.id
        , className: if one.isDone then "is-done" else ""
        , children:
            [ headNamed "" one
            , R.span_ [ if one.isDone then Icon.check else R.text (show (given one) <> "/" <> show size) ]
            ]
        }

      given one = Array.length (Array.filter (_ /= "") one.letters)
      people = R.ul { className: "round-people", children: map person everyone }

      step index _ = R.li
        { key: show index
        , children:
            [ R.button
                { type: "button"
                , className: (if index == at then "is-current" else "") <> (if Array.index me.letters index == Just "" then "" else " is-given")
                , _aria: Object.singleton "label" ("Questão " <> show (index + 1))
                , onClick: handler_ (go index)
                , children: [ R.text (show (index + 1)) ]
                }
            ]
        }

      blanks = size - given me

      running found = case Array.index found at of
        Nothing -> empty
        Just q -> fragment
          [ R.ol { className: "round-steps", children: Array.mapWithIndex step found }
          , paper
              { question: q
              , markOf: \letter -> if Array.index me.letters at == Just letter then Picked else Open
              , locked: false
              , onPick: \letter -> Session.mark at letter
              , beside: const empty
              , after: R.div
                  { className: "question-actions round-actions"
                  , children:
                      [ if at == 0 then empty else R.button { type: "button", className: "quiet", onClick: handler_ (go (at - 1)), children: [ R.text "Anterior" ] }
                      , if at < size - 1 then R.button { type: "button", className: "primary", onClick: handler_ (go (at + 1)), children: [ R.text "Próxima" ] } else empty
                      , if at == size - 1 || blanks == 0 then R.button { type: "button", className: if at == size - 1 then "primary" else "", onClick: handler_ Session.handIn, children: [ R.text (if blanks == 0 then "Entregar" else "Entregar com " <> show blanks <> " em branco") ] } else empty
                      ]
                  }
              }
          ]

      waiting = R.div
        { className: "round-waiting"
        , children:
            [ R.p { role: "status", children: [ R.text ("Suas respostas foram entregues. " <> (if Array.length late == 1 then "Falta " else "Faltam ") <> names (map _.name late) <> ".") ] }
            , R.button { type: "button", className: "quiet", onClick: handler_ Session.finish, children: [ R.text "Encerrar para todos" ] }
            ]
        }

      late = Array.filter (not <<< _.isDone) friends

      scoreOf found one = sum (Array.zipWith (\letter q -> if letter == q.answer then 1 else 0) one.letters found)

      results found =
        let
          right = sum (map (scoreOf found) everyone)
          misses = Array.filter (\{ letter, question } -> letter /= question.answer && not (Array.elem question.id carded)) (Array.zipWith { letter: _, question: _ } me.letters found)
        in
          fragment
            [ R.h2_ [ R.text (if Array.null friends then "Você acertou " <> show right <> " de " <> show size else "Juntos, vocês acertaram " <> show right <> " de " <> show (size * Array.length everyone)) ]
            , board found
            , lessons (talksOf found everyone)
            , if Array.null misses then empty
              else R.button { type: "button", disabled: saving, onClick: handler_ (keep (map _.question misses)), children: [ R.text (if Array.length misses == 1 then "Levar meu erro para a revisão" else "Levar meus " <> show (Array.length misses) <> " erros para a revisão") ] }
            , if Array.null carded then empty else R.p { className: "muted", role: "status", children: [ R.text "Seus erros viraram cartões em Revisar." ] }
            , maybe empty (solved found) (Array.index found at)
            ]

      board found = R.div
        { className: "round-board"
        , children:
            [ R.table_
                [ R.thead_
                    [ R.tr_
                        ( [ R.td_ [] ]
                            <> Array.mapWithIndex (\index _ -> R.th { key: show index, scope: "col", children: [ R.button { type: "button", className: if index == at then "is-current" else "", _aria: Object.singleton "label" ("Ver a questão " <> show (index + 1)), onClick: handler_ (open index), children: [ R.text (show (index + 1)) ] } ] }) found
                        )
                    ]
                , R.tbody_ (map (row found) everyone)
                ]
            ]
        }

      row found one = R.tr
        { key: one.id
        , children:
            [ R.th { scope: "row", children: [ R.span { className: "round-name", children: [ headNamed "" one, R.span_ [ R.strong_ [ R.text one.name ], R.small_ [ R.text (show (scoreOf found one) <> " de " <> show size) ] ] ] } ] } ]
              <> Array.zipWith markFor one.letters found
        }

      markFor letter q
        | letter == "" = cell "is-blank" "Em branco" (R.text "")
        | letter == q.answer = cell "is-right" "Acertou" Icon.check
        | otherwise = cell "is-wrong" "Errou" Icon.close

      cell kind label icon = R.td_ [ R.span { className: "round-mark " <> kind, title: label, role: "img", _aria: Object.singleton "label" label, children: [ icon ] } ]

      open index = do
        setAt index
        withId solvedId (scrollTo "start")

      lessons talks
        | Array.null talks = R.p { className: "round-perfect", children: [ R.text (if Array.null friends then "Tudo certo. Tente uma rodada mais longa." else "Todo mundo acertou tudo. Tentem um assunto mais difícil.") ] }
        | otherwise = R.div
            { className: "round-lessons"
            , children:
                [ R.h3_ [ R.text (if Array.null friends then "Para rever" else "Quem explica o quê") ]
                , R.ul_ (map lesson talks)
                ]
            }

      lesson { index, question: q, teacher, learners } = R.li
        { key: show index
        , children:
            [ R.button
                { type: "button"
                , onClick: handler_ (open index)
                , children:
                    [ maybe (R.span { className: "round-number", children: [ R.text (show (index + 1)) ] }) (headNamed "") teacher
                    , R.span_
                        [ R.strong_ [ R.text ("Questão " <> show (index + 1)) ]
                        , R.text case teacher of
                            Just one -> (if one.id == me.id then "Você explica para " else one.name <> " explica para ") <> names (map (spoken me.id) learners)
                            Nothing | Array.null friends -> "Descubra por que é a " <> Bank.shownLetter q q.answer
                            Nothing -> "Ninguém acertou. Leiam juntos e descubram por que é a " <> Bank.shownLetter q q.answer
                        ]
                    ]
                }
            ]
        }

      solved found q = R.div
        { id: solvedId
        , className: "round-solved"
        , children:
            [ R.h3_ [ R.text ("Questão " <> show (at + 1)) ]
            , paper
                { question: q
                , markOf: \letter -> if letter == q.answer then Right else if Array.index me.letters at == Just letter then Wrong else Faded
                , locked: true
                , onPick: const (pure unit)
                , beside: \letter -> case Array.filter (\one -> Array.index one.letters at == Just letter) everyone of
                    [] -> empty
                    chosen -> R.span
                      { className: "together-tags"
                      , children: [ R.span { className: "together-heads", children: map (headNamed "") chosen }, R.span_ [ R.text (names (map _.name chosen)) ] ]
                      }
                , after: R.div
                    { className: "question-actions round-actions"
                    , children:
                        [ if at == 0 then empty else R.button { type: "button", className: "quiet", onClick: handler_ (open (at - 1)), children: [ R.text "Anterior" ] }
                        , if at >= Array.length found - 1 then empty else R.button { type: "button", className: "quiet", onClick: handler_ (open (at + 1)), children: [ R.text "Próxima" ] }
                        , maybe empty (\source -> R.a { className: "question-link", href: source, target: "_blank", rel: "noreferrer", children: [ R.text "Ver na prova" ] }) q.source
                        ]
                    }
                }
            ]
        }

      keep chosen = do
        setSaving true
        let
          ownerOf q = Array.head (Array.mapMaybe (\slug -> Array.find (\topic -> topic.slug == slug) topics) q.topics)
          owned = Array.mapMaybe (\q -> { question: q, owner: _ } <$> ownerOf q) chosen
        Api.run (\message -> setSaving false *> setProblem (Just message)) (traverse_ (\{ owner, question } -> addCard owner question) owned) \_ -> do
          setSaving false
          void (Bank.reviseAnswers \answers -> foldl (flip Bank.carded) answers (map _.question.id owned))
          setCarded (_ <> map _.id chosen)
          touch

    pure $ R.div
      { id: roundId
      , className: "together-round"
      , children:
          [ if round.shown then empty
            else R.header
              { className: "round-head"
              , children:
                  [ R.h2_ [ R.text round.topic ]
                  , countdown { until: round.until }
                  , people
                  ]
              }
          , maybe empty (\text -> R.p { role: "alert", children: [ R.text text ] }) problem
          , case questions of
              Nothing -> if isJust problem then empty else R.p { className: "muted", role: "status", children: [ R.text "Carregando as questões…" ] }
              Just found
                | round.shown -> results found
                | me.isDone -> waiting
                | otherwise -> running found
          ]
      }

spoken :: String -> Player -> String
spoken self one = if one.id == self then "você" else one.name

talksOf :: Array Question -> Array Player -> Array Talk
talksOf found everyone = _.talks (foldl add { turns: Map.empty, talks: [] } (Array.mapWithIndex { index: _, question: _ } found))
  where
  add state { index, question } =
    let
      isRight one = Array.index one.letters index == Just question.answer
      { yes, no } = Array.partition isRight everyone
      teacher = Array.head (Array.sortWith (\one -> fromMaybe 0 (Map.lookup one.id state.turns)) yes)
    in
      if Array.null no then state
      else
        { turns: maybe state.turns (\one -> Map.alter (map (_ + 1) >>> (_ <|> Just 1)) one.id state.turns) teacher
        , talks: Array.snoc state.talks { index, question, teacher, learners: no }
        }

mkCountdown :: Component { until :: Number }
mkCountdown = component "RoundCountdown" \{ until } -> React.do
  left /\ setLeft <- useState' (Nothing :: Maybe Int)

  useEffect until do
    let look = Store.now >>= \moment -> setLeft (Just (Room.secondsTo moment until))
    look
    timer <- setInterval 500 look
    pure (clearInterval timer)

  pure $ R.strong
    { className: "round-clock" <> if maybe false (_ < 60) left then " is-short" else ""
    , role: "timer"
    , children: [ R.text (maybe "" face left) ]
    }

recordedKey :: Key String
recordedKey = Storage.key "lainbit.together.recorded"

roundId :: String
roundId = "together-round"

solvedId :: String
solvedId = "round-solved"
