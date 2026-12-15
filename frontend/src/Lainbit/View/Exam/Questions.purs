module Lainbit.View.Exam.Questions (mkQuestions) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (intercalate)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), split)
import Data.Traversable (traverse)
import Effect.Aff (Aff)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Art (art, edge)
import Lainbit.Exam (areas, roster, weakest)
import Lainbit.Exam.Days (toIso)
import Lainbit.Exam.Questions (Answers, Figure, Piece, Question, Shelf)
import Lainbit.Exam.Questions as Bank
import Lainbit.Markup as Markup
import Lainbit.Route (Corner(..), Route(..), href, navigate)
import Lainbit.Stage as Stage
import Lainbit.Types (Topic)
import Lainbit.View.Exam.Desk (Desk, strip)
import Lainbit.View.Exam.Logo (logo)
import Lainbit.View.Select (Align(..), select)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React

type Props = { desk :: Desk, topic :: String }

mkQuestions :: Component Props
mkQuestions = component "ExamQuestions" \{ desk, topic } -> React.do
  shelves /\ setShelves <- useState' ([] :: Array Shelf)
  chosenArea /\ setChosenArea <- useState' Nothing
  loaded /\ setLoaded <- useState' { key: "", questions: [] :: Array Question }
  answers /\ setAnswers <- useState' (Object.empty :: Answers)
  onlyWrong /\ setOnlyWrong <- useState' false
  order /\ setOrder <- useState' ([] :: Array String)
  current /\ setCurrent <- useState' Nothing
  picked /\ setPicked <- useState' Nothing
  saving /\ setSaving <- useState' false
  language /\ setLanguage <- useState' "en"
  chosenYear /\ setChosenYear <- useState' Nothing
  chosenExam /\ setChosenExam <- useState' Nothing

  let
    examIds = Array.filter (\id -> Array.any (\shelf -> shelf.exam == id) shelves) (map _.id roster)
    hasTopic id = Array.any (\shelf -> shelf.exam == id && Object.member topic shelf.topics) shelves
    preferred = Array.filter (\id -> Array.elem id examIds) (map _.id desk.plan.exams) <> examIds
    examFallback = fromMaybe "enem" (Array.find (\id -> topic == "" || hasTopic id) preferred <|> Array.head preferred)
    exam = fromMaybe examFallback (Array.find (\id -> Array.elem id examIds) (Array.fromFoldable chosenExam))
    shelvesOfExam = Array.filter (\shelf -> shelf.exam == exam) shelves
    areaIds = Array.filter (\id -> Array.any (\shelf -> shelf.area == id) shelvesOfExam) (map _.id areas)
    areaOfTopic = _.area <$> Array.find (\shelf -> Object.member topic shelf.topics) shelvesOfExam
    wanted = fromMaybe (fromMaybe "languages" (weakest desk.plan)) (chosenArea <|> areaOfTopic)
    area = if Array.elem wanted areaIds || Array.null areaIds then wanted else fromMaybe wanted (Array.head areaIds)
    look = fromMaybe { id: area, name: "", tone: "tone-blue", tracks: [] } (Array.find (\a -> a.id == area) areas)
    shelvesHere = Array.filter (\shelf -> shelf.area == area) shelvesOfExam
    here = exam <> ":" <> area

    titleOf slug = maybe slug _.title (topicOf slug)
    topicOf slug = Array.find (\t -> t.slug == slug) desk.catalog

    languagesHere = Array.nub (Array.mapMaybe _.language loaded.questions)
    activeLanguage = if Array.length languagesHere > 1 && Array.elem language languagesHere then Just language else Nothing

    fits q = (topic == "" || Array.elem topic q.topics)
      && maybe true (\chosen -> maybe true (_ == chosen) q.language) activeLanguage
      && maybe true (_ == q.year) chosenYear
      && (not onlyWrong || maybe false (not <<< _.right) (Object.lookup q.id answers))

    pool = if loaded.key == here then Array.filter fits loaded.questions else []

    fresh = Array.filter (\q -> not (Object.member q.id answers)) pool
    queue = map _.id (fresh <> Array.filter (\q -> Object.member q.id answers) pool)

    question = (current >>= \id -> Array.find (\q -> q.id == id) pool) <|> (Array.head order >>= \id -> Array.find (\q -> q.id == id) pool)

    begin = do
      setOrder queue
      setCurrent (Array.head queue)
      setPicked Nothing

    next = do
      let
        at = fromMaybe (-1) (question >>= \q -> Array.elemIndex q.id order)
        following = Array.index order (at + 1)
      setCurrent following
      setPicked Nothing
      when (following == Nothing) (setOrder queue)

    choose q letter = when (picked == Nothing) do
      setPicked (Just letter)
      Bank.reviseAnswers (Bank.answered (toIso desk.day) q letter) >>= setAnswers
      when (letter == q.answer) Stage.petalsFrom
      desk.touch

    toCard q = case topicOf =<< Array.head q.topics of
      Nothing -> desk.onError "Não achei o assunto dessa questão."
      Just owner -> do
        setSaving true
        Api.run (\e -> setSaving false *> desk.onError e) (addCard owner q) \_ -> do
          setSaving false
          Bank.reviseAnswers (Bank.carded q.id) >>= setAnswers
          desk.onSaved
          desk.touch

    pickArea id = do
      setChosenArea (Just id)
      setCurrent Nothing
      setPicked Nothing
      when (topic /= "") (navigate (Exam (Questions "")))

    pickExam id = do
      setChosenExam (Just id)
      setChosenYear Nothing
      setCurrent Nothing
      setPicked Nothing
      when (topic /= "" && not (hasTopic id)) (navigate (Exam (Questions "")))

    pickTopic slug = do
      setCurrent Nothing
      setPicked Nothing
      navigate (Exam (Questions slug))

  useEffectOnce do
    Bank.loadAnswers >>= setAnswers
    Bank.loadLanguage >>= setLanguage
    Api.run desk.onError Bank.shelves setShelves
    pure (pure unit)

  useEffect (Array.length shelvesHere /\ here) do
    when (loaded.key /= here && not (Array.null shelvesHere)) do
      Api.run desk.onError (Array.concat <$> traverse Bank.questionsIn shelvesHere) \questions ->
        setLoaded { key: here, questions: Array.sortBy (\a b -> compare b.year a.year <> compare a.number b.number) questions }
    pure (pure unit)

  useEffect (loaded.key /\ Array.length loaded.questions /\ topic /\ onlyWrong /\ language /\ chosenYear) do
    begin
    pure (pure unit)

  let
    scores = Bank.scores answers
    total = Array.length (Object.values answers)
    rights = Array.length (Array.filter _.right (Object.values answers))
    weak = Array.take 3 (Array.filter (\s -> s.total >= 2 && s.right * 10 < s.total * 7) scores)

    summary =
      if total == 0 then R.p_ [ R.text "Questões de verdade do Enem e de vestibulares, com o gabarito oficial. Errou? Vira cartão com um toque." ]
      else R.p_ [ R.text ("Você já respondeu " <> counted total "questão" "questões" <> " e acertou " <> show rights <> ".") ]

    weakSection =
      if Array.null weak then empty
      else R.section_
        [ R.h2_ [ R.text "Onde você mais erra" ]
        , R.ul
            { className: "question-weak"
            , children: map weakRow weak
            }
        ]

    weakRow s = R.li
      { key: s.slug
      , children:
          [ R.a { href: href (Exam (Questions s.slug)), children: [ R.text (titleOf s.slug) ] }
          , R.span { className: "muted", children: [ R.text ("acertou " <> show s.right <> " de " <> show s.total) ] }
          ]
      }

    areaChips = R.div
      { className: "exam-chips"
      , children: map areaChip (Array.filter (\a -> Array.elem a.id areaIds) areas)
      }

    examChips =
      if Array.length examIds > 1 then R.div
        { className: "exam-chips question-exams"
        , children: map examChip (Array.filter (\one -> Array.elem one.id examIds) roster)
        }
      else empty

    examChip one = R.button
      { key: one.id
      , type: "button"
      , className: "exam-chip exam-tab" <> (if one.id == exam then " is-active" else "")
      , _aria: Object.singleton "pressed" (if one.id == exam then "true" else "false")
      , onClick: handler_ (pickExam one.id)
      , children: [ logo one.id, R.text (Bank.examName one.id) ]
      }

    areaChip a = R.button
      { key: a.id
      , type: "button"
      , className: "exam-chip " <> a.tone <> (if a.id == area then " is-active" else "")
      , onClick: handler_ (pickArea a.id)
      , children: [ R.text a.name ]
      }

    topicSlugs = Array.nub (shelvesHere >>= \shelf -> Object.keys shelf.topics)
    countOf slug = Bank.countFor slug shelvesHere

    topicChoice = select
      { id: "question-topic"
      , className: "question-topic"
      , label: "Assunto"
      , align: Start
      , value: topic
      , options:
          [ { value: "", label: "Todos os assuntos", hint: show (Array.length loaded.questions) } ]
            <> map (\slug -> { value: slug, label: titleOf slug, hint: show (countOf slug) }) (Array.sortWith titleOf topicSlugs)
      , onChange: pickTopic
      }

    wrongToggle = R.button
      { type: "button"
      , className: "exam-chip" <> (if onlyWrong then " is-active" else "")
      , _aria: Object.singleton "pressed" (if onlyWrong then "true" else "false")
      , onClick: handler_ (setOnlyWrong (not onlyWrong) *> setCurrent Nothing *> setPicked Nothing)
      , children: [ R.text "Só as que errei" ]
      }

    pickLanguage code = do
      setLanguage code
      Bank.saveLanguage code
      setCurrent Nothing
      setPicked Nothing

    languageChip code name = R.button
      { key: code
      , type: "button"
      , className: "exam-chip" <> (if language == code then " is-active" else "")
      , _aria: Object.singleton "pressed" (if language == code then "true" else "false")
      , onClick: handler_ (pickLanguage code)
      , children: [ R.text name ]
      }

    languageChoice =
      if Array.length languagesHere > 1 && loaded.key == here then R.div
        { className: "question-language"
        , role: "group"
        , _aria: Object.singleton "label" "Língua estrangeira"
        , children: [ languageChip "en" "Inglês", languageChip "es" "Espanhol" ]
        }
      else empty

    allYears = Array.reverse (Array.sort (Array.nub (map _.year shelvesOfExam)))

    pickYear year = do
      setChosenYear year
      setCurrent Nothing
      setPicked Nothing

    yearChip year name = R.button
      { key: name
      , type: "button"
      , className: "exam-chip" <> (if chosenYear == year then " is-active" else "")
      , onClick: handler_ (pickYear year)
      , children: [ R.text name ]
      }

    yearChoice =
      if Array.length allYears > 1 then R.div
        { className: "question-years"
        , children: [ yearChip Nothing "Todos os anos" ] <> map (\y -> yearChip (Just y) (show y)) allYears
        }
      else empty

    filters = R.div
      { className: "question-filters"
      , children: [ examChips, areaChips, yearChoice, R.div { className: "question-more", children: [ topicChoice, wrongToggle ] }, languageChoice ]
      }

    years = maybe (Array.reverse (Array.sort (Array.nub (map _.year shelvesHere)))) pure chosenYear

    progressLine = R.p
      { className: "muted"
      , children:
          [ R.text
              ( Bank.examName exam <> " " <> joinYears years <> ". "
                  <> show (Array.length (Array.filter (\q -> Object.member q.id answers) pool))
                  <> " de "
                  <> counted (Array.length pool) "questão respondida" "questões respondidas"
                  <> " aqui."
              )
          ]
      }

    body = case question of
      _ | Array.null shelves || loaded.key /= here -> R.p { className: "muted", children: [ R.text "Carregando as questões…" ] }
      Nothing | onlyWrong -> R.p_ [ R.text "Nenhuma errada por aqui. Boa!" ]
      Nothing -> R.p_ [ R.text "Ainda não temos questões desse jeito. Tente outro assunto ou outro ano." ]
      Just q -> R.article
        { key: q.id
        , className: "question"
        , children:
            [ R.p { className: "question-origin", children: [ R.text (Bank.examName q.exam <> " " <> show q.year <> " · questão " <> show q.number <> languageName q.language <> " · " <> Bank.paperName q) ] }
            , R.div { className: "question-support", children: map pieceOf (fromMaybe [] q.support) }
            , R.p { className: "question-statement", children: lined q.statement }
            , R.div { className: "question-support", children: map pieceOf (fromMaybe [] q.below) }
            , R.div { className: "options-list", children: Array.mapWithIndex (optionOf q) q.options }
            , verdict q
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

    imageOf q index = join (Array.index (fromMaybe [] q.optionImages) index)

    optionOf q index text =
      let
        letter = Bank.letterAt index
        state
          | picked == Nothing = ""
          | letter == q.answer = " is-right"
          | picked == Just letter = " is-wrong"
          | otherwise = " is-faded"
      in
        R.button
          { key: letter
          , type: "button"
          , className: "option" <> state
          , disabled: isJust picked
          , onClick: handler_ (choose q letter)
          , children:
              [ R.span { className: "option-letter", children: [ R.text letter ] }
              , case imageOf q index of
                  Just figure | text == "" -> figureOf "option-figure" figure
                  Just figure -> R.span { className: "option-body", children: [ R.span_ (lined text), figureOf "option-figure" figure ] }
                  Nothing -> R.span_ (lined text)
              ]
          }

    verdict q = case picked of
      Nothing -> empty
      Just letter -> R.div
        { className: "question-verdict"
        , children:
            [ R.p_
                [ R.strong_ [ R.text (if letter == q.answer then "Acertou!" else "Não foi dessa vez.") ]
                , R.text (" O gabarito oficial é " <> q.answer <> ".")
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
      | Bank.hasFigureOptions q = empty
      | maybe false _.carded (Object.lookup q.id answers) = R.span { className: "muted", children: [ R.text "Já virou cartão" ] }
      | otherwise = R.button { type: "button", className: "quiet", disabled: saving, onClick: handler_ (toCard q), children: [ R.text "Virar cartão" ] }

  pure $ R.div
    { className: "exam"
    , children:
        [ R.header
            { className: "cover tone-green"
            , children:
                [ edge
                , art "sheet"
                , R.h1_ [ R.text (if topic == "" then "Questões" else titleOf topic) ]
                , summary
                ]
            }
        , strip (Questions topic)
        , R.div
            { className: "sheet questions " <> look.tone
            , children:
                [ weakSection
                , R.section_ [ filters, progressLine, body ]
                , R.p { className: "muted question-credit", children: [ R.text ("Textos, figuras e gabaritos: " <> creditOf exam <> ".") ] }
                ]
            }
        ]
    }

addCard :: Topic -> Question -> Aff Unit
addCard owner q = do
  found <- Api.page owner.title
  if Bank.isCarded q found.blocks then pure unit
  else void (Api.savePage owner.title (withoutBlank found.blocks <> Bank.cardOf q))
  where
  withoutBlank blocks = if Array.all (\b -> b.text == "") blocks then [] else blocks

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

creditOf :: String -> String
creditOf = case _ of
  "enem" -> "Inep"
  "fuvest" -> "Fuvest"
  "unicamp" -> "Comvest, Unicamp"
  "unesp" -> "Vunesp, Unesp"
  other -> Bank.examName other

languageName :: Maybe String -> String
languageName = case _ of
  Just "en" -> " · inglês"
  Just "es" -> " · espanhol"
  _ -> ""

counted :: Int -> String -> String -> String
counted n one many = show n <> " " <> (if n == 1 then one else many)

joinYears :: Array Int -> String
joinYears = intercalate ", " <<< map show
