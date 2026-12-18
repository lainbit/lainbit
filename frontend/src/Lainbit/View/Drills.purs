module Lainbit.View.Drills (mkDrills) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (intercalate, sum)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String as String
import Data.Traversable (traverse)
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Art (art, edge)
import Lainbit.Dom (onWindowKey)
import Lainbit.Exam.Questions (Answers, Question, Shelf)
import Lainbit.Exam.Questions as Bank
import Lainbit.Route (Route(..), href, navigate)
import Lainbit.Stage as Stage
import Lainbit.Types (Topic)
import Lainbit.View.Exam.Paper (Mark(..), paper)
import Lainbit.View.Exam.Questions (addCard)
import Lainbit.View.Select (Align(..), select)
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React

type Props =
  { topic :: String
  , catalog :: Array Topic
  , today :: String
  , onError :: String -> Effect Unit
  , onSaved :: Effect Unit
  , touch :: Effect Unit
  }

area :: String
area = "careers"

mkDrills :: Component Props
mkDrills = component "Drills" \{ topic, catalog, today, onError, onSaved, touch } -> React.do
  shelves /\ setShelves <- useState' ([] :: Array Shelf)
  questions /\ setQuestions <- useState' Nothing
  answers /\ setAnswers <- useState' (Object.empty :: Answers)
  onlyWrong /\ setOnlyWrong <- useState' false
  chosenExam /\ setChosenExam <- useState' ""
  order /\ setOrder <- useState' ([] :: Array String)
  current /\ setCurrent <- useState' Nothing
  picked /\ setPicked <- useState' Nothing
  saving /\ setSaving <- useState' false

  useEffectOnce do
    Bank.loadAnswers >>= setAnswers
    Api.run onError Bank.shelves \all -> do
      setShelves (Array.filter (\shelf -> shelf.area == area) all)
    pure (pure unit)

  useEffect (topic /\ Array.length shelves) do
    let needed = Array.filter (\shelf -> topic == "" || Object.member topic shelf.topics) shelves
    unless (Array.null needed) do
      setQuestions Nothing
      Api.run onError (Array.concat <$> traverse Bank.questionsIn needed) (setQuestions <<< Just)
    pure (pure unit)

  let
    topicOf slug = Array.find (\t -> t.slug == slug) catalog
    titleOf slug = maybe slug _.title (topicOf slug)

    covering = Array.filter (\shelf -> topic == "" || Object.member topic shelf.topics) shelves
    examIds = Array.nub (map _.exam covering)
    loaded = fromMaybe [] questions

    fits q = (topic == "" || Array.elem topic q.topics)
      && (chosenExam == "" || q.exam == chosenExam)
      && (not onlyWrong || maybe false (not <<< _.right) (Object.lookup q.id answers))

    pool = Array.filter fits loaded
    fresh = Array.filter (\q -> not (Object.member q.id answers)) pool
    queue = map _.id (fresh <> Array.filter (\q -> Object.member q.id answers) pool)

    question = (current >>= \id -> Array.find (\q -> q.id == id) pool) <|> (Array.head order >>= \id -> Array.find (\q -> q.id == id) pool)

    reset = setCurrent Nothing *> setPicked Nothing

    next = do
      let
        at = fromMaybe (-1) (question >>= \q -> Array.elemIndex q.id order)
        following = Array.index order (at + 1)
      setCurrent following
      setPicked Nothing
      when (following == Nothing) (setOrder queue)

    choose q letter = when (picked == Nothing) do
      setPicked (Just letter)
      Bank.reviseAnswers (Bank.answered today q letter) >>= setAnswers
      when (letter == q.answer) Stage.petalsFrom
      touch

    toCard q = case topicOf =<< Array.head q.topics of
      Nothing -> onError "Não achei a disciplina dessa questão."
      Just owner -> do
        setSaving true
        Api.run (\e -> setSaving false *> onError e) (addCard owner q) \_ -> do
          setSaving false
          Bank.reviseAnswers (Bank.carded q.id) >>= setAnswers
          onSaved
          touch

  useEffect (isJust questions /\ topic /\ onlyWrong /\ chosenExam) do
    setOrder queue
    setCurrent (Array.head queue)
    setPicked Nothing
    pure (pure unit)

  useEffect (map _.id question /\ picked) do
    onWindowKey \key -> question >>= \q -> case picked of
      Nothing -> choose q <$> letterFor q (String.toUpper key)
      Just _ | key == "Enter" || key == "ArrowRight" -> Just next
      _ -> Nothing

  let
    mine =Array.filter (\a -> a.area == area) (Object.values answers)
    rights = Array.length (Array.filter _.right mine)

    summary =
      if Array.null mine then "Questões de provas de verdade, com o gabarito oficial da banca. Errou? Vira cartão com um toque."
      else "Você já respondeu " <> counted (Array.length mine) "questão" "questões" <> " de concursos e acertou " <> show rights <> "."

    weak = Array.take 3 (Array.filter (\s -> s.total >= 2 && s.right * 10 < s.total * 7) (Bank.scores (Object.filter (\a -> a.area == area) answers)))

    weakSection =
      if Array.null weak then empty
      else R.section_
        [ R.h2_ [ R.text "Onde você mais erra" ]
        , R.ul { className: "question-weak", children: map weakRow weak }
        ]

    weakRow s = R.li
      { key: s.slug
      , children:
          [ R.a { href: href (Drills s.slug), children: [ R.text (titleOf s.slug) ] }
          , R.span { className: "muted", children: [ R.text ("acertou " <> show s.right <> " de " <> show s.total) ] }
          ]
      }

    shelfCount shelf = if topic == "" then shelf.count else fromMaybe 0 (Object.lookup topic shelf.topics)
    examCount id = sum (map shelfCount (Array.filter (\shelf -> shelf.exam == id) covering))

    examChoice =
      if Array.length examIds > 1 then select
        { id: "drill-exam"
        , className: "question-exam"
        , label: "Prova"
        , align: Start
        , value: chosenExam
        , options:
            [ { value: "", label: "Todas as provas", hint: show (sum (map shelfCount covering)) } ]
              <> map (\id -> { value: id, label: Bank.examName id, hint: show (examCount id) }) (Array.sortWith Bank.examName examIds)
        , onChange: \id -> setChosenExam id *> reset
        }
      else empty

    topicSlugs = Array.nub (shelves >>= \shelf -> Object.keys shelf.topics)
    countOf slug = Bank.countFor slug shelves

    topicChoice = select
      { id: "drill-topic"
      , className: "question-topic"
      , label: "Disciplina"
      , align: Start
      , value: topic
      , options:
          [ { value: "", label: "Todas as disciplinas", hint: if isJust questions then show (Array.length loaded) else "" } ]
            <> map (\slug -> { value: slug, label: titleOf slug, hint: show (countOf slug) }) (Array.sortWith titleOf topicSlugs)
      , onChange: \slug -> setChosenExam "" *> reset *> navigate (Drills slug)
      }

    wrongToggle = R.button
      { type: "button"
      , className: "exam-chip" <> (if onlyWrong then " is-active" else "")
      , _aria: Object.singleton "pressed" (if onlyWrong then "true" else "false")
      , onClick: handler_ (setOnlyWrong (not onlyWrong) *> reset)
      , children: [ R.text "Só as que errei" ]
      }

    filters = R.div
      { className: "question-filters"
      , children: [ R.div { className: "question-more", children: [ topicChoice, examChoice, wrongToggle ] } ]
      }

    progressLine = if not (isJust questions) then empty else R.p
      { className: "muted"
      , children:
          [ R.text
              ( show (Array.length (Array.filter (\q -> Object.member q.id answers) pool))
                  <> " de "
                  <> counted (Array.length pool) "questão respondida" "questões respondidas"
                  <> " aqui."
              )
          ]
      }

    body = case question of
      _ | not (isJust questions) -> R.p { className: "muted", children: [ R.text "Carregando as questões…" ] }
      Nothing | onlyWrong -> R.p_ [ R.text "Nenhuma errada por aqui. Boa!" ]
      Nothing -> R.p_ [ R.text "Ainda não temos questões dessa disciplina. Tente outra." ]
      Just q -> paper { question: q, markOf: markOf q, locked: isJust picked, onPick: choose q, after: verdict q }

    markOf q letter
      | picked == Nothing = Open
      | letter == q.answer = Right
      | picked == Just letter = Wrong
      | otherwise = Faded

    verdict q = case picked of
      Nothing -> empty
      Just letter -> R.div
        { className: "question-verdict"
        , children:
            [ R.p_
                [ R.strong_ [ R.text (if letter == q.answer then "Acertou!" else "Não foi dessa vez.") ]
                , R.text (" O gabarito oficial é " <> Bank.answerLabel q <> ".")
                ]
            , R.div
                { className: "question-actions"
                , children:
                    [ R.button { type: "button", className: "primary", onClick: handler_ next, children: [ R.text "Próxima" ] }
                    , cardButton q letter
                    , R.a { className: "question-link", href: q.source, target: "_blank", rel: "noreferrer", children: [ R.text "Ver na prova" ] }
                    ]
                }
            ]
        }

    cardButton q letter
      | letter == q.answer = empty
      | maybe false _.carded (Object.lookup q.id answers) = R.span { className: "muted", children: [ R.text "Já virou cartão" ] }
      | otherwise = R.button { type: "button", className: "quiet", disabled: saving, onClick: handler_ (toCard q), children: [ R.text "Virar cartão" ] }

    bancas = Array.nub (Array.mapMaybe (\shelf -> Bank.bancaOf shelf.exam shelf.year) covering)

    credit =
      if Array.null bancas then empty
      else R.p { className: "muted question-credit", children: [ R.text ("Provas e gabaritos oficiais de " <> listed bancas <> ".") ] }

  pure $ R.div
    { className: "exam"
    , children:
        [ R.header
            { className: "cover tone-blue"
            , children:
                [ edge
                , art "CivilService"
                , R.h1_ [ R.text (if topic == "" then "Questões de concursos" else titleOf topic) ]
                , R.p_ [ R.text summary ]
                ]
            }
        , R.div
            { className: "sheet questions tone-blue"
            , children:
                [ weakSection
                , R.section_ [ filters, progressLine, body ]
                , credit
                ]
            }
        ]
    }

counted :: Int -> String -> String -> String
counted n one many = show n <> " " <> (if n == 1 then one else many)

listed :: Array String -> String
listed names = case Array.unsnoc names of
  Just { init, last } | not (Array.null init) -> intercalate ", " init <> " e " <> last
  _ -> intercalate "" names

letterFor :: Question -> String -> Maybe String
letterFor q key = Array.find (\letter -> Bank.shownLetter q letter == key) (Array.mapWithIndex (\index _ -> Bank.letterAt index) q.options)
