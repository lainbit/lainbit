module Lainbit.View.Exam.Questions (mkQuestions, addCard) where

import Prelude

import Control.Alt ((<|>))
import Control.Parallel (parTraverse)
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Effect.Aff (Aff)
import Effect.Ref as Ref
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Art (art, edge, prop)
import Lainbit.Exam (areas, roster, weakest)
import Lainbit.Exam.Days (toIso)
import Lainbit.Exam.Questions (Answers, Question, Shelf)
import Lainbit.Exam.Questions as Bank
import Lainbit.Route (Corner(..), Route(..), href, navigate)
import Lainbit.Stage as Stage
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage
import Lainbit.Types (Topic)
import Lainbit.View.Drills.Subjects (counted, goalBar, thousands)
import Lainbit.View.Exam.Desk (Desk, answeredDrill, strip)
import Lainbit.View.Exam.Paper (languageName)
import Lainbit.View.Icon as Icon
import Lainbit.View.Practice (answerKeys, backToQuestion, field, missedChoice, nothingHere, questionSheet, stage)
import Lainbit.View.Select (Align(..), select)
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React

type Props = { desk :: Desk, topic :: String }

type Filters = { exam :: Maybe String, area :: Maybe String, year :: Maybe Int }

filtersKey :: Key Filters
filtersKey = Storage.key "lainbit.questions.filters"

mkQuestions :: Component Props
mkQuestions = component "ExamQuestions" \{ desk, topic } -> React.do
  shelves /\ setShelves <- useState' ([] :: Array Shelf)
  filters /\ setFilters <- useState' ({ exam: Nothing, area: Nothing, year: Nothing } :: Filters)
  loaded /\ setLoaded <- useState' { key: "", questions: [] :: Array Question }
  answers /\ setAnswers <- useState' (Object.empty :: Answers)
  onlyWrong /\ setOnlyWrong <- useState' false
  order /\ setOrder <- useState' ([] :: Array String)
  current /\ setCurrent <- useState' Nothing
  picked /\ setPicked <- useState' Nothing
  saving /\ setSaving <- useState' false
  language /\ setLanguage <- useState' "en"

  let
    covers shelf = topic == "" || Object.member topic shelf.topics
    examIds = Array.filter (\id -> Array.any (\shelf -> shelf.exam == id) shelves) (map _.id roster)
    hasTopic id = Array.any (\shelf -> shelf.exam == id && covers shelf) shelves
    preferred = Array.filter (\id -> Array.elem id examIds) (Array.fromFoldable filters.exam <> map _.id desk.plan.exams) <> examIds
    exam = fromMaybe "enem" (Array.find hasTopic preferred <|> Array.head preferred)
    shelvesOfExam = Array.filter (\shelf -> shelf.exam == exam) shelves
    areasHere = Array.filter (\a -> Array.any (\shelf -> shelf.area == a.id) shelvesOfExam) areas
    areasOfTopic = map _.area (Array.filter covers shelvesOfExam)
    wanted = Array.catMaybes [ filters.area, weakest desk.plan, Just "languages" ] <> areasOfTopic
    area = fromMaybe "languages" (Array.find (\id -> Array.elem id areasOfTopic) wanted <|> map _.id (Array.head areasHere))
    tone = maybe "tone-yellow" _.tone (Array.find (\a -> a.id == area) areas)
    shelvesHere = Array.filter (\shelf -> shelf.area == area) shelvesOfExam
    here = exam <> ":" <> area

    years = Array.reverse (Array.sort (Array.nub (map _.year (Array.filter covers shelvesHere))))
    year = Array.find (\y -> Just y == filters.year) years

    titleOf slug = maybe slug _.title (topicOf slug)
    topicOf slug = Array.find (\t -> t.slug == slug) desk.catalog
    ownerOf q = topicOf =<< Array.head q.topics

    isReady = not (Array.null shelves) && loaded.key == here
    questions = if isReady then loaded.questions else []

    languagesHere = Array.nub (Array.mapMaybe _.language questions)
    activeLanguage = if Array.length languagesHere > 1 && Array.elem language languagesHere then Just language else Nothing

    inScope = Array.filter fits questions
    fits q = (topic == "" || Array.elem topic q.topics)
      && maybe true (\chosen -> maybe true (_ == chosen) q.language) activeLanguage
      && maybe true (_ == q.year) year

    isAnswered q = Object.member q.id answers
    isMissed q = maybe false (not <<< _.right) (Object.lookup q.id answers)

    pool = if onlyWrong then Array.filter isMissed inScope else inScope
    queue = map _.id (byAnswered.no <> byAnswered.yes)
    byAnswered = Array.partition isAnswered pool

    byId id = Array.find (\q -> q.id == id) questions
    question = (current >>= byId) <|> (Array.head order >>= byId)

    reset = setCurrent Nothing *> setPicked Nothing

    next = do
      let
        at = fromMaybe (-1) (question >>= \q -> Array.elemIndex q.id order)
        following = Array.index order (at + 1)
      setCurrent following
      setPicked Nothing
      when (isNothing following) (setOrder queue)
      backToQuestion

    choose q letter = when (isNothing picked) do
      setCurrent (Just q.id)
      setPicked (Just letter)
      Bank.reviseAnswers (Bank.answered (toIso desk.day) q letter) >>= setAnswers
      desk.revise (answeredDrill desk q letter)
      when (letter == q.answer) Stage.petalsFrom
      desk.touch

    toCard q = case ownerOf q of
      Nothing -> desk.onError "Não achei o assunto dessa questão."
      Just owner -> do
        setSaving true
        Api.run (\e -> setSaving false *> desk.onError e) (addCard owner q) \_ -> do
          setSaving false
          Bank.reviseAnswers (Bank.carded q.id) >>= setAnswers
          desk.onSaved
          desk.touch

    prefer chosen = do
      setFilters chosen
      Storage.write filtersKey chosen
      reset

    toEverything = when (topic /= "") (navigate (Exam (Questions "")))

    pickArea id = do
      prefer { exam: Just exam, area: Just id, year }
      toEverything

    pickExam id = do
      prefer { exam: Just id, area: Just area, year: Nothing }
      unless (hasTopic id) toEverything

    pickLanguage code = do
      setLanguage code
      Bank.saveLanguage code
      reset

    clear = do
      setOnlyWrong false
      prefer filters { year = Nothing }
      toEverything

  useEffectOnce do
    Bank.loadAnswers >>= setAnswers
    Bank.loadLanguage >>= setLanguage
    Storage.read filtersKey >>= maybe (pure unit) setFilters
    Api.run desk.onError Bank.shelves setShelves
    pure (pure unit)

  useEffect (Array.length shelvesHere /\ here) do
    live <- Ref.new true
    when (loaded.key /= here && not (Array.null shelvesHere)) do
      Api.run desk.onError (Array.concat <$> parTraverse Bank.questionsIn shelvesHere) \found -> do
        isLive <- Ref.read live
        when isLive (setLoaded { key: here, questions: Array.sortBy (\a b -> compare b.year a.year <> compare a.number b.number) found })
    pure (Ref.write false live)

  useEffect (loaded.key /\ here /\ topic /\ onlyWrong /\ language /\ year) do
    setOrder queue
    reset
    pure (pure unit)

  useEffect (map _.id question /\ picked) do
    answerKeys { question, picked, onPick: choose, onNext: next }

  let
    mine = Object.filter (\a -> a.area /= "careers") answers
    total = Object.size mine
    rights = Object.size (Object.filter _.right mine)
    weak = Array.take 3 (Array.filter (\s -> s.total >= 2 && s.right * 10 < s.total * 7) (Bank.scores mine))

    done = Array.length (Array.filter isAnswered inScope)
    missed = Array.length (Array.filter isMissed inScope)

    progress
      | not isReady = "Carregando…"
      | onlyWrong = if missed > 0 then counted missed "questão" "questões" <> " para refazer" else "Nada para refazer"
      | done > 0 = thousands done <> " de " <> counted (Array.length inScope) "questão respondida" "questões respondidas"
      | otherwise = counted (Array.length inScope) "questão" "questões" <> (if isJust year then ", na ordem da prova" else ", provas recentes primeiro")

    areaTab a = R.button
      { key: a.id
      , type: "button"
      , className: "exam-chip " <> a.tone <> (if a.id == area then " is-active" else "")
      , _aria: Object.singleton "pressed" (if a.id == area then "true" else "false")
      , onClick: handler_ (unless (a.id == area) (pickArea a.id))
      , children: [ R.text a.name ]
      }

    examChoice =
      if Array.length examIds < 2 then empty
      else field "Prova" false $ select
        { id: "question-exam"
        , className: "question-exam"
        , label: "Prova"
        , align: Start
        , value: exam
        , options: map (\id -> { value: id, label: Bank.examName id, hint: "" }) examIds
        , onChange: pickExam
        }

    yearChoice =
      if Array.length years < 2 then empty
      else field "Ano" (isJust year) $ select
        { id: "question-year"
        , className: "question-exam"
        , label: "Ano"
        , align: Start
        , value: maybe "" show year
        , options: [ { value: "", label: "Todos", hint: "" } ] <> map (\y -> { value: show y, label: show y, hint: "" }) years
        , onChange: \text -> prefer { exam: Just exam, area: Just area, year: Int.fromString text }
        }

    topicSlugs = Array.nub (shelvesHere >>= \shelf -> Object.keys shelf.topics)

    topicChoice = field "Assunto" (topic /= "") $ select
      { id: "question-topic"
      , className: "question-topic"
      , label: "Assunto"
      , align: Start
      , value: topic
      , options:
          [ { value: "", label: "Todos", hint: "" } ]
            <> map (\slug -> { value: slug, label: titleOf slug, hint: thousands (Bank.countFor slug shelvesHere) }) (Array.sortWith titleOf topicSlugs)
      , onChange: \slug -> reset *> navigate (Exam (Questions slug))
      }

    languageChoice =
      if isNothing activeLanguage then empty
      else field "Língua" false $ select
        { id: "question-language"
        , className: "question-exam"
        , label: "Língua estrangeira"
        , align: Start
        , value: language
        , options: [ { value: "en", label: "Inglês", hint: "" }, { value: "es", label: "Espanhol", hint: "" } ]
        , onChange: pickLanguage
        }

    isFiltered = isJust year || topic /= "" || onlyWrong

    clearButton =
      if isFiltered then R.button { type: "button", className: "drill-clear", onClick: handler_ clear, children: [ R.text "Limpar" ] }
      else empty

    clearing = if isFiltered then Just clear else Nothing

    body = case question of
      _ | not isReady -> R.p { className: "muted", children: [ R.text "Carregando as questões…" ] }
      Nothing | onlyWrong -> nothingHere "Nenhuma errada por aqui. Boa!" clearing
      Nothing -> nothingHere "Nenhuma questão com esses filtros." clearing
      Just q -> questionSheet
        { question: q
        , title: if topic == "" then maybe "" _.title (ownerOf q) else ""
        , origin: Bank.sourceName q <> " " <> show q.year <> ", questão " <> show q.number <> languageName q.language <> ", " <> Bank.paperName q
        , picked
        , owner: ownerOf q
        , carded: maybe false _.carded (Object.lookup q.id answers)
        , saving
        , onPick: choose q
        , onNext: next
        , onCard: toCard q
        }

    record =
      if total == 0 then empty
      else R.section_
        ( [ R.h2_ [ R.text (if Array.null weak then "Como você está indo" else "Onde você mais erra") ]
          , R.p { className: "muted", children: [ R.text ("Você já respondeu " <> counted total "questão" "questões" <> " e acertou " <> thousands rights <> ".") ] }
          ] <> (if Array.null weak then [] else [ R.ul { className: "question-weak", children: map weakRow weak } ])
        )

    weakRow s = R.li
      { key: s.slug
      , children:
          [ R.a
              { href: href (Exam (Questions s.slug))
              , children:
                  [ R.strong_ [ R.text (titleOf s.slug) ]
                  , R.span { className: "muted", children: [ R.text ("Acertou " <> show s.right <> " de " <> show s.total) ] }
                  , Icon.chevron
                  ]
              }
          ]
      }

  pure $ R.div
    { className: "exam drill-training " <> tone
    , children:
        [ R.header
            { className: "cover drill-strip"
            , children:
                [ edge
                , R.div
                    { className: "drill-pair"
                    , _aria: Object.singleton "hidden" "true"
                    , children: [ prop (sceneOf area), art "bit" ]
                    }
                , if topic == "" then empty
                  else R.a { className: "drill-back", href: href (Exam (Questions "")), children: [ Icon.chevron, R.text "Todas as questões" ] }
                , R.h1_ [ R.text (if topic == "" then "Questões" else titleOf topic) ]
                , R.p_ [ R.text progress ]
                ]
            }
        , strip (Questions topic)
        , R.div
            { className: "drill-tools question-areas"
            , children:
                [ R.div { className: "exam-chips", role: "group", _aria: Object.singleton "label" "Área", children: map areaTab areasHere }
                , goalBar (toIso desk.day) (Object.values mine)
                ]
            }
        , R.div
            { className: "drill-filters question-filters"
            , children:
                [ examChoice
                , yearChoice
                , topicChoice
                , languageChoice
                , missedChoice { missed, onlyWrong, onChange: \wrong -> setOnlyWrong wrong *> reset }
                , clearButton
                ]
            }
        , stage body
        , R.div
            { className: "sheet question-notes"
            , children:
                [ record
                , R.p { className: "muted question-credit", children: [ R.text ("Textos, figuras e gabaritos: " <> creditOf exam <> ".") ] }
                ]
            }
        ]
    }

sceneOf :: String -> String
sceneOf = case _ of
  "humanities" -> "Geography"
  "sciences" -> "flask"
  "math" -> "SchoolMath"
  _ -> "Portuguese"

addCard :: Topic -> Question -> Aff Unit
addCard owner q = do
  found <- Api.page owner.title
  if Bank.isCarded q found.blocks then pure unit
  else void (Api.savePage owner.title (withoutBlank found.blocks <> Bank.cardOf q))
  where
  withoutBlank blocks = if Array.all (\b -> b.text == "") blocks then [] else blocks

creditOf :: String -> String
creditOf = case _ of
  "enem" -> "Inep"
  "fuvest" -> "Fuvest"
  "unicamp" -> "Comvest, Unicamp"
  "unesp" -> "Vunesp, Unesp"
  other -> Bank.examName other
