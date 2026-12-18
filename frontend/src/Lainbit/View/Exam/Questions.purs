module Lainbit.View.Exam.Questions (mkQuestions, addCard) where

import Prelude

import Control.Alt ((<|>))
import Control.Parallel (parTraverse)
import Data.Array as Array
import Data.Foldable (foldMap, for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String (Pattern(..), stripPrefix)
import Data.Tuple (Tuple(..))
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Art (art, edge, prop)
import Lainbit.Exam (roster)
import Lainbit.Exam.Days (toIso)
import Lainbit.Exam.Questions (Answers, Question, Shelf)
import Lainbit.Exam.Questions as Bank
import Lainbit.Exam.Training (Pick)
import Lainbit.Exam.Training as Training
import Lainbit.Route (Corner(..), Route(..), href)
import Lainbit.Stage as Stage
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage
import Lainbit.Types (Topic)
import Lainbit.View.Exam.Desk (Desk, answeredDrill, strip)
import Lainbit.View.Exam.Logo (logo)
import Lainbit.View.Exam.Paper (languageName)
import Lainbit.View.Practice (answerKeys, backToQuestion, questionSheet, stage, waitingSheet)
import Lainbit.View.Select (Align(..), select)
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useEffectOnce, useState, useState', (/\))
import React.Basic.Hooks as React

type Props = { desk :: Desk, topic :: String }

type Filters = { exam :: Maybe String, area :: Maybe String, year :: Maybe Int }

type Round = { picks :: Array Pick, at :: Int, chosen :: Object String }

filtersKey :: Key Filters
filtersKey = Storage.key "lainbit.questions.filters"

type Discipline = { slug :: String, name :: String, track :: String, language :: Maybe String, scene :: String, tone :: String }

disciplines :: Array Discipline
disciplines =
  [ { slug: "portugues", name: "Português", track: "Portuguese", language: Nothing, scene: "Portuguese", tone: "tone-yellow" }
  , { slug: "ingles", name: "Inglês", track: "Portuguese", language: Just "en", scene: "Career", tone: "tone-coral" }
  , { slug: "espanhol", name: "Espanhol", track: "Portuguese", language: Just "es", scene: "pencil", tone: "tone-orange" }
  , { slug: "matematica", name: "Matemática", track: "SchoolMath", language: Nothing, scene: "SchoolMath", tone: "tone-blue" }
  , { slug: "historia", name: "História", track: "History", language: Nothing, scene: "History", tone: "tone-sand" }
  , { slug: "geografia", name: "Geografia", track: "Geography", language: Nothing, scene: "Geography", tone: "tone-lime" }
  , { slug: "filosofia-sociologia", name: "Filosofia e Sociologia", track: "Society", language: Nothing, scene: "Society", tone: "tone-pink" }
  , { slug: "fisica", name: "Física", track: "Physics", language: Nothing, scene: "Physics", tone: "tone-purple" }
  , { slug: "quimica", name: "Química", track: "Chemistry", language: Nothing, scene: "Chemistry", tone: "tone-green" }
  , { slug: "biologia", name: "Biologia", track: "Biology", language: Nothing, scene: "Biology", tone: "tone-lime" }
  ]

foreignSlug :: String
foreignSlug = "lingua-estrangeira"

missedSlug :: String
missedSlug = "erradas"

mkQuestions :: Component Props
mkQuestions = component "ExamQuestions" \{ desk, topic: asked } -> React.do
  selected /\ setSelected <- useState' asked
  shelves /\ setShelves <- useState' ([] :: Array Shelf)
  filters /\ setFilters <- useState' ({ exam: Nothing, area: Nothing, year: Nothing } :: Filters)
  bank /\ setBank <- useState (Object.empty :: Object (Array Question))
  hasFailed /\ setFailed <- useState' false
  attempt /\ setAttempt <- useState 0
  answers /\ setAnswers <- useState' (Object.empty :: Answers)
  round /\ setRound <- useState' (Nothing :: Maybe Round)
  saving /\ setSaving <- useState' false
  language /\ setLanguage <- useState' "en"

  let
    today = toIso desk.day
    remembered = fromMaybe "portugues" (_.slug <$> (filters.area >>= \id -> Array.find (\d -> d.slug == id) disciplines))
    slug
      | selected == "" = remembered
      | selected == foreignSlug = if remembered == "espanhol" then "espanhol" else "ingles"
      | otherwise = selected
    isForeign = isJust (_.language =<< chosenDiscipline)
    chosenDiscipline = Array.find (\d -> d.slug == slug) disciplines
    topic = if isJust chosenDiscipline || slug == missedSlug then "" else slug
    trackOf id = maybe "" _.track (topicOf id)
    discipline = chosenDiscipline <|> Array.find (\d -> d.track == trackOf topic && isNothing d.language) disciplines
    tone = maybe "tone-yellow" _.tone discipline

    titleOf id = maybe id _.title (topicOf id)
    topicOf id = Array.find (\t -> t.slug == id) desk.catalog
    ownerOf q = topicOf =<< Array.head q.topics

    belongs one id = if isJust one.language then id == foreignSlug else id /= foreignSlug && trackOf id == one.track

    covers shelf = case chosenDiscipline of
      Just one -> Array.any (belongs one) (Object.keys shelf.topics) && (one.language /= Just "es" || shelf.exam == "enem")
      Nothing -> Object.member topic shelf.topics

    examIds = Array.filter (\id -> Array.any (\shelf -> shelf.exam == id) shelves) (map _.id roster)
    reaches id = slug == missedSlug || Array.any (\shelf -> shelf.exam == id && covers shelf) shelves
    preferred = Array.filter (\id -> Array.elem id examIds) (Array.fromFoldable filters.exam <> map _.id desk.plan.exams) <> examIds
    exam = fromMaybe "enem" (Array.find reaches preferred <|> Array.head preferred)

    missedIds = Object.keys (Object.filterWithKey (\id a -> not a.right && a.area /= "careers" && startsWith (exam <> "-") id) answers)
    holdsMissed shelf = Array.any (startsWith (editionOf shelf <> "-")) missedIds
    editionOf shelf = shelf.exam <> "-" <> show shelf.year <> maybe "" ("-" <> _) shelf.edition
    startsWith start id = isJust (stripPrefix (Pattern start) id)

    shelvesWanted = Array.sortBy newest (Array.filter (\shelf -> shelf.exam == exam && (if slug == missedSlug then holdsMissed shelf else covers shelf)) shelves)
    newest a b = compare b.year a.year <> compare (isJust a.edition) (isJust b.edition)
    missing = Array.filter (\shelf -> not (Object.member shelf.file bank)) shelvesWanted
    firstOnes = Array.partition holdsMissed missing
    isWhole = not (Array.null shelves) && Array.null missing
    questions = Array.filter fits (Array.concat (Array.mapMaybe (\shelf -> Object.lookup shelf.file bank) shelvesWanted))
    fits q
      | slug == missedSlug = true
      | otherwise = case chosenDiscipline of
          Just one -> Array.any (belongs one) q.topics && (one.language == Nothing || one.language == q.language)
          Nothing -> Array.elem topic q.topics && (exam /= "enem" || maybe true (_ == language) q.language)

    topicsHere = maybe [] (\one -> Array.filter (belongs one) (Training.frequent shelvesOfDiscipline)) discipline
    shelvesOfDiscipline = Array.filter (\shelf -> shelf.exam == exam) shelves
    weak = map _.slug (Array.filter (\s -> s.total >= 2 && s.right * 10 < s.total * 7) (Bank.scores answers))

    picks
      | slug == missedSlug = Training.retaken { answers, questions }
      | isJust chosenDiscipline = Training.mixed { today, answers, common: Array.take 8 topicsHere, weak: Array.filter (flip Array.elem topicsHere) weak, questions }
      | otherwise = Training.focused { today, answers, questions }

    isReady = isWhole || (slug /= missedSlug && Array.null firstOnes.yes && Array.length picks >= Training.size)

    pickOf now = Array.index now.picks now.at
    question = _.question <$> (round >>= pickOf)
    picked = round >>= \now -> question >>= \q -> Object.lookup q.id now.chosen

    again = setRound Nothing

    move by = for_ round \now -> do
      setRound (Just now { at = now.at + by })
      when (now.at + by == Array.length now.picks && rightsOf now * 10 >= Array.length now.picks * 7) Stage.shower
      backToQuestion

    rightsOf now = Array.length (Array.filter (\{ question: q } -> Object.lookup q.id now.chosen == Just q.answer) now.picks)

    choose q letter = when (isNothing picked) do
      for_ round \now -> setRound (Just now { chosen = Object.insert q.id letter now.chosen })
      Bank.reviseAnswers (Bank.answered today q letter) >>= setAnswers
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

    keep chosen = do
      setFilters chosen
      Storage.write filtersKey chosen

    pickExam id = do
      let next = if id /= "enem" && slug == "espanhol" then "ingles" else slug
      keep { exam: Just id, area: if next == missedSlug then filters.area else _.slug <$> discipline, year: Nothing }
      setSelected next

    pickDiscipline id = do
      keep { exam: Just exam, area: Just id, year: Nothing }
      setSelected id

    load = do
      setFailed false
      setAttempt (_ + 1)

  useEffectOnce do
    Bank.loadAnswers >>= setAnswers
    Bank.loadLanguage >>= setLanguage
    Storage.read filtersKey >>= maybe (pure unit) setFilters
    pure (pure unit)

  useEffect attempt do
    when (Array.null shelves) (Api.run (\_ -> setFailed true) Bank.entranceShelves setShelves)
    pure (pure unit)

  useEffect (Array.length shelves /\ exam /\ slug /\ attempt) do
    live <- Ref.new true
    let
      fetchAll batch = do
        isLive <- liftEffect (Ref.read live)
        when (isLive && not (Array.null batch.now)) do
          found <- parTraverse (\shelf -> Tuple shelf.file <$> Bank.questionsIn shelf) batch.now
          liftEffect (setBank (Object.union (Object.fromFoldable found)))
          fetchAll { now: Array.take 4 batch.later, later: Array.drop 4 batch.later }
      ordered = Array.take 1 firstOnes.no <> firstOnes.yes <> Array.drop 1 firstOnes.no
    Api.run (\_ -> Ref.read live >>= \isLive -> when isLive (setFailed true)) (fetchAll { now: Array.take 1 ordered, later: Array.drop 1 ordered }) pure
    pure (Ref.write false live)

  useEffect asked do
    setSelected asked
    pure (pure unit)

  useEffect (slug /\ exam) do
    again
    pure (pure unit)

  useEffect (slug /\ isReady /\ isNothing round) do
    when (isReady && isNothing round) (setRound (Just { picks, at: 0, chosen: Object.empty }))
    pure (pure unit)

  useEffect (map _.id question /\ picked) do
    answerKeys { question, picked, onPick: choose, onNext: move 1 }

  let
    examTab id = R.button
      { key: id
      , type: "button"
      , className: "exam-chip exam-tab" <> (if id == exam then " is-active" else "")
      , _aria: Object.singleton "pressed" (if id == exam then "true" else "false")
      , onClick: handler_ (pickExam id)
      , children: [ logo id, R.text (Bank.examName id) ]
      }

    tile one = R.button
      { key: one.slug
      , type: "button"
      , className: "question-discipline " <> one.tone <> (if isHere one then " is-active" else "")
      , _aria: Object.singleton "pressed" (if isHere one then "true" else "false")
      , onClick: handler_ (pickDiscipline one.slug)
      , children: [ prop one.scene, R.span_ [ R.text one.name ] ]
      }

    isHere one = slug /= missedSlug && map _.slug discipline == Just one.slug

    offered = Array.filter (\one -> one.language /= Just "es" || exam == "enem") disciplines

    missedToggle =
      if Array.null missedIds && slug /= missedSlug then empty
      else R.button
        { type: "button"
        , className: "question-missed" <> (if slug == missedSlug then " is-active" else "")
        , _aria: Object.singleton "pressed" (if slug == missedSlug then "true" else "false")
        , onClick: handler_ (setSelected (if slug == missedSlug then remembered else missedSlug))
        , children: [ R.text "Refazer erradas", R.span { className: "question-count", children: [ R.text (show (Array.length missedIds)) ] } ]
        }

    failure = R.div
      { className: "drill-nothing"
      , role: "alert"
      , children:
          [ R.p_ [ R.text "As questões não carregaram. Confira a internet e tente de novo." ]
          , R.button { type: "button", onClick: handler_ load, children: [ R.text "Tentar de novo" ] }
          ]
      }

    topicChoice = case discipline of
      Just one | one.language == Nothing && Array.length topicsHere > 1 -> select
        { id: "question-topic"
        , className: "question-topic"
        , label: "Assunto"
        , align: Start
        , value: topic
        , options:
            [ { value: "", label: "Todos os assuntos", hint: "" } ]
              <> map (\id -> { value: id, label: titleOf id, hint: "" }) (Array.sortWith titleOf (if topic == "" || Array.elem topic topicsHere then topicsHere else Array.cons topic topicsHere))
        , onChange: \id -> setSelected (if id == "" then one.slug else id)
        }
      _ -> R.h2_ [ R.text (if slug == missedSlug then "Suas erradas" else maybe "" _.name discipline) ]

    bears now = R.div
      { className: "round-bears"
      , role: "img"
      , _aria: Object.singleton "label" ("Questão " <> show (min (now.at + 1) (Array.length now.picks)) <> " de " <> show (Array.length now.picks))
      , children: Array.mapWithIndex (bear now) now.picks
      }

    bear now index { question: q } = R.span
      { key: show index
      , className: "drill-bear" <> (if index == now.at then " is-here" else "") <> case Object.lookup q.id now.chosen of
          Nothing -> ""
          Just letter -> if letter == q.answer then " is-right" else " is-wrong"
      }

    body = case round of
      Nothing | hasFailed -> failure
      Nothing -> waitingSheet
      Just now | Array.null now.picks -> nothingLeft
      Just now -> maybe (result now) (sheet now) (pickOf now)

    nothingLeft = R.div
      { className: "drill-nothing"
      , children: [ R.p_ [ R.text (if slug == missedSlug then "Nenhuma errada por aqui. Boa!" else "Nenhuma questão desse assunto por enquanto.") ] ]
      }

    sheet now { question: q, wasMissed } = questionSheet
      { question: q
      , title: if topic == "" && not isForeign then maybe "" _.title (ownerOf q) else ""
      , origin: Bank.sourceName q <> " " <> show q.year <> ", questão " <> show q.number <> languageName q.language <> (if wasMissed then ". Você errou esta antes." else "")
      , picked
      , owner: ownerOf q
      , carded: maybe false _.carded (Object.lookup q.id answers)
      , saving
      , onPick: choose q
      , onBack: if now.at == 0 then Nothing else Just (move (-1))
      , onNext: move 1
      , onCard: toCard q
      }

    result now =
      let
        rights = rightsOf now
        total = Array.length now.picks
        lost = Array.filter (\{ question: q } -> Object.lookup q.id now.chosen /= Just q.answer) now.picks
        lostTopics = Array.nub (Array.mapMaybe (\one -> Array.head one.question.topics) lost)
        lostRow id = R.li
          { key: id
          , children:
              [ R.strong_ [ R.text (titleOf id) ]
              , R.button { type: "button", className: "quiet", onClick: handler_ (setSelected id), children: [ R.text "Treinar" ] }
              , if isNothing (topicOf id) then empty else R.a { className: "button", href: href (Topic id), children: [ R.text "Estudar" ] }
              ]
          }
      in
        R.section
          { className: "round-result"
          , children:
              [ R.div
                  { className: "round-score"
                  , children:
                      [ art "bit"
                      , R.div_
                          [ R.h2 { role: "status", children: [ R.text ("Você acertou " <> show rights <> " de " <> show total) ] }
                          , R.p_ [ R.text (if Object.isEmpty now.chosen then "Você pulou todas. Tente responder mesmo sem certeza." else if rights == total then "Gabaritou. Pode subir o nível com outro assunto." else if rights * 10 >= total * 7 then "Mandou bem. Falta acertar estes detalhes." else "Agora você sabe o que estudar.") ]
                          ]
                      ]
                  }
              , if Array.null lostTopics || topic /= "" || isForeign then empty
                else R.div_ [ R.h3_ [ R.text "O que revisar" ], R.ul { className: "round-lost", children: map lostRow lostTopics } ]
              , R.div
                  { className: "actions"
                  , children:
                      [ R.button { type: "button", className: "primary", onClick: handler_ again, children: [ R.text "Mais um treino" ] }
                      , if topic == "" || isNothing (topicOf topic) then empty else R.a { className: "button", href: href (Topic topic), children: [ R.text "Estudar o assunto" ] }
                      ]
                  }
              ]
          }

  pure $ R.div
    { className: "exam drill-training " <> tone
    , children:
        [ R.header
            { className: "cover tone-lime"
            , children:
                [ edge
                , art "sheet"
                , R.h1_ [ R.text "Questões" ]
                , R.p_ [ R.text "Escolha uma disciplina e responda." ]
                ]
            }
        , strip (Questions "")
        , R.div
            { className: "question-exams"
            , children:
                [ if Array.length examIds < 2 then empty else R.div { className: "exam-chips", role: "group", _aria: Object.singleton "label" "Prova", children: map examTab examIds }
                , missedToggle
                ]
            }
        , R.div { className: "question-disciplines", role: "group", _aria: Object.singleton "label" "Disciplina", children: map tile offered }
        , R.div { className: "question-head", children: [ topicChoice, foldMap bears round ] }
        , stage body
        ]
    }

addCard :: Topic -> Question -> Aff Unit
addCard owner q = do
  found <- Api.page owner.title
  if Bank.isCarded q found.blocks then pure unit
  else void (Api.savePage owner.title (withoutBlank found.blocks <> Bank.cardOf q))
  where
  withoutBlank blocks = if Array.all (\b -> b.text == "") blocks then [] else blocks
