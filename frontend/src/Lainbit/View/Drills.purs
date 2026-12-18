module Lainbit.View.Drills (mkDrills) where

import Prelude

import Control.Alt ((<|>))
import Control.Parallel (parTraverse)
import Data.Array as Array
import Data.Char (toCharCode)
import Data.Foldable (foldMap, foldl, intercalate, sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.String as String
import Data.String.CodeUnits (toCharArray)
import Effect (Effect)
import Effect.Ref as Ref
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Art (art, edge, prop)
import Lainbit.Dom (onWindowKey)
import Lainbit.Dom.Element as Element
import Lainbit.Exam.Questions (Answers, Question, Shelf)
import Lainbit.Exam.Questions as Bank
import Lainbit.Route (Route(..), href)
import Lainbit.Stage as Stage
import Lainbit.Storage (Key)
import Lainbit.Storage as Storage
import Lainbit.Types (Topic)
import Lainbit.View.Drills.Subjects (Look, counted, goal, goalBar, lookOf, mixedTile, subjectTile, thousands)
import Lainbit.View.Exam.Paper (Mark(..), choices, lined, passages)
import Lainbit.View.Exam.Questions (addCard)
import Lainbit.View.Icon as Icon
import Lainbit.View.Select (Align(..), select)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useEffectOnce, useMemo, useState', (/\))
import React.Basic.Hooks as React

type Props =
  { topic :: String
  , found :: Array Shelf
  , catalog :: Array Topic
  , today :: String
  , onError :: String -> Effect Unit
  , onSaved :: Effect Unit
  , touch :: Effect Unit
  }

area :: String
area = "careers"

ofArea :: Array Shelf -> Array Shelf
ofArea = Array.filter \shelf -> shelf.area == area

filtersKey :: Key { banca :: String, since :: Int, exam :: Maybe String }
filtersKey = Storage.key "lainbit.drills.filters"

papersAtOnce :: Int
papersAtOnce = 8

questionsAhead :: Int
questionsAhead = 10

mkDrills :: Component Props
mkDrills = component "Drills" \{ topic: place, found: preloaded, catalog, today, onError, onSaved, touch } -> React.do
  shelves /\ setShelves <- useState' (ofArea preloaded)
  questions /\ setQuestions <- useState' Nothing
  waiting /\ setWaiting <- useState' ([] :: Array Shelf)
  answers /\ setAnswers <- useState' (Object.empty :: Answers)
  onlyWrong /\ setOnlyWrong <- useState' (place == "erradas")
  wantedExam /\ setWantedExam <- useState' ""
  chosenBanca /\ setChosenBanca <- useState' ""
  since /\ setSince <- useState' 0
  order /\ setOrder <- useState' ([] :: Array String)
  current /\ setCurrent <- useState' Nothing
  picked /\ setPicked <- useState' Nothing
  saving /\ setSaving <- useState' false

  let
    thisYear = fromMaybe 0 (Int.fromString (String.take 4 today))
    training = place /= ""
    retrying = place == "erradas"
    topic = if retrying || place == "todas" then "" else place

  useEffectOnce do
    Bank.loadAnswers >>= setAnswers
    unless retrying do
      kept <- fromMaybe { banca: "", since: 0, exam: Nothing } <$> Storage.read filtersKey
      setChosenBanca kept.banca
      setSince (if Array.elem kept.since [ thisYear - 1, thisYear - 4 ] then kept.since else 0)
      setWantedExam (fromMaybe "" kept.exam)
    when (Array.null preloaded) (Api.run onError Bank.shelves (setShelves <<< ofArea))
    pure (pure unit)

  stamped <- useMemo (Array.length shelves) \_ ->
    map (\shelf -> { shelf, banca: fromMaybe "" (Bank.bancaOf shelf.exam shelf.year) }) shelves

  covering <- useMemo (Array.length shelves /\ topic) \_ ->
    Array.filter (\{ shelf } -> topic == "" || Object.member topic shelf.topics) stamped

  narrowed <- useMemo (Array.length shelves /\ topic /\ chosenBanca /\ since) \_ ->
    map _.shelf (Array.filter (\{ shelf, banca } -> (chosenBanca == "" || banca == chosenBanca) && shelf.year >= since) covering)

  examOptions <- useMemo (Array.length shelves /\ topic /\ chosenBanca /\ since) \_ -> do
    let counts = Object.fromFoldableWith (+) (map (\shelf -> shelf.exam /\ countIn topic shelf) narrowed)
    Array.sortWith _.label (map (\(id /\ count) -> { value: id, label: Bank.examName id, hint: thousands count }) (Object.toUnfoldable counts))

  hasWanted <- useMemo (Array.length shelves /\ topic /\ chosenBanca /\ since /\ wantedExam) \_ ->
    Array.any (\shelf -> shelf.exam == wantedExam) narrowed

  topicCounts <- useMemo (Array.length shelves /\ topic /\ chosenBanca /\ since /\ wantedExam) \_ ->
    foldl (\found shelf -> Object.unionWith (+) found shelf.topics) Object.empty
      (if hasWanted then Array.filter (\shelf -> shelf.exam == wantedExam) narrowed else narrowed)

  bancaOptions <- useMemo (Array.length shelves /\ topic /\ since) \_ -> do
    let
      none = Object.fromFoldable (map (\{ banca } -> banca /\ 0) stamped)
      found = Object.fromFoldableWith (+) (map (\{ shelf, banca } -> banca /\ countIn topic shelf) (Array.filter (\{ shelf } -> shelf.year >= since) covering))
    map (\(banca /\ count) -> { value: banca, label: banca, hint: thousands count })
      (Array.sortWith (\(_ /\ count) -> negate count) $ Array.filter (\(banca /\ _) -> banca /= "") (Object.toUnfoldable (Object.union found none)))

  let
    chosenExam = if hasWanted then wantedExam else ""
    isMissing = wantedExam /= "" && not hasWanted && not (Array.null shelves)

    prefer exam banca year = do
      setWantedExam exam
      setChosenBanca banca
      setSince year
      unless retrying (Storage.write filtersKey { banca, since: year, exam: if exam == "" then Nothing else Just exam })
      reset

    topicOf slug = Array.find (\t -> t.slug == slug) catalog
    titleOf slug = maybe slug _.title (topicOf slug)

    inScope = if chosenExam == "" then narrowed else Array.filter (\shelf -> shelf.exam == chosenExam) narrowed
    shelfCount = countIn topic
    shelfKey shelf = shelf.exam <> "-" <> show shelf.year
    paperKey id = maybe id (\at -> String.take at id) (String.lastIndexOf (String.Pattern "-") id)
    scopeKeys = Object.fromFoldable (map (\shelf -> shelfKey shelf /\ unit) inScope)

    answeredHere = Array.filter counts (Object.toUnfoldable answers)
    counts (id /\ answer) = answer.area == area
      && (topic == "" || Array.elem topic answer.topics)
      && (not onlyWrong || not answer.right)
      && Object.member (paperKey id) scopeKeys

    answeredByPaper = Object.fromFoldableWith (+) (map (\(id /\ _) -> paperKey id /\ 1) answeredHere)
    answeredIn shelf = fromMaybe 0 (Object.lookup (shelfKey shelf) answeredByPaper)

    reading _
      | onlyWrong = Array.filter (\shelf -> answeredIn shelf > 0) inScope
      | otherwise = mixed papers.yes <> papers.no
          where
          papers = Array.partition (\shelf -> answeredIn shelf < shelfCount shelf) inScope

    mixed = Array.sortWith \shelf -> { old: shelf.year < thisYear - 2, spot: scattered today (shelfKey shelf) }

    dealt = if chosenExam == "" then Array.sortWith (scattered today <<< _.id) else Array.sortWith _.number

    loaded = fromMaybe [] questions

    fits q = (topic == "" || Array.elem topic q.topics)
      && q.year >= since
      && (chosenBanca == "" || Bank.bancaOf q.exam q.year == Just chosenBanca)
      && (chosenExam == "" || q.exam == chosenExam)
      && (not onlyWrong || maybe false (not <<< _.right) (Object.lookup q.id answers))

    pool = Array.filter fits loaded
    fresh = Array.filter (\q -> not (Object.member q.id answers)) pool
    queue = map _.id (fresh <> Array.filter (\q -> Object.member q.id answers) pool)

    byId id = Array.find (\q -> q.id == id) loaded
    question = (current >>= byId) <|> (Array.head order >>= byId)

    ahead = Array.length order - 1 - fromMaybe (-1) (question >>= \q -> Array.elemIndex q.id order)

    clear = do
      setOnlyWrong retrying
      prefer "" "" 0

    isFiltered = chosenExam /= "" || chosenBanca /= "" || since > 0 || (onlyWrong && not retrying)

    reset = setCurrent Nothing *> setPicked Nothing

    next = do
      let
        at = fromMaybe (-1) (question >>= \q -> Array.elemIndex q.id order)
        following = Array.index order (at + 1)
      setCurrent following
      setPicked Nothing
      when (following == Nothing) (setOrder queue)
      Element.withId "drill-question" \top -> do
        edges <- Element.box top
        when (edges.top < 0.0) (Element.scrollTo "start" top)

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

  useEffect (Array.length shelves /\ topic /\ onlyWrong /\ chosenExam /\ chosenBanca /\ since) do
    let papers = if training then reading unit else []
    setQuestions Nothing
    setOrder []
    setCurrent Nothing
    setPicked Nothing
    setWaiting papers
    when (Array.null papers && not (Array.null shelves)) (setQuestions (Just []))
    pure (pure unit)

  useEffect (topic /\ onlyWrong /\ chosenExam /\ chosenBanca /\ since /\ map shelfKey waiting /\ map _.id question) do
    live <- Ref.new true
    unless (not training || Array.null waiting || (isJust questions && ahead >= questionsAhead)) do
      Api.run onError (Array.concat <$> parTraverse Bank.questionsIn (Array.take papersAtOnce waiting)) \batch -> do
        isLive <- Ref.read live
        when isLive do
          let
            arrived = dealt (Array.filter fits batch)
            known = Array.partition (\q -> Object.member q.id answers) arrived
          setQuestions (Just (loaded <> arrived))
          setOrder (order <> map _.id (known.no <> known.yes))
          setWaiting (Array.drop papersAtOnce waiting)
    pure (Ref.write false live)

  useEffect (map _.id question /\ picked) do
    onWindowKey \key -> question >>= \q -> case picked of
      Nothing | key == "ArrowRight" -> Just next
      Nothing -> choose q <$> letterFor q (String.toUpper key)
      Just _ | key == "Enter" || key == "ArrowRight" -> Just next
      _ -> Nothing

  let
    mine = Array.filter (\a -> a.area == area) (Object.values answers)
    missed = Array.length (Array.filter (\a -> not a.right && (topic == "" || Array.elem topic a.topics)) mine)
    scores = Bank.scores (Object.filter (\a -> a.area == area) answers)
    scoreOf slug = Array.find (\s -> s.slug == slug) scores

    total = sum (map _.count shelves)

    headline = R.h1
      { className: "drill-headline"
      , children:
          [ R.strong
              { className: if total == 0 then "is-waiting" else ""
              , children: [ R.text (if total == 0 then "100.000" else thousands total) ]
              }
          , R.text " questões de concursos"
          ]
      }

    origins = R.p
      { className: if total == 0 then "is-waiting" else ""
      , children: [ R.text (thousands (Array.length shelves) <> " provas com gabarito oficial") ]
      }

    latest = Array.head <<< _.topics =<< Array.last (Array.sortWith _.day mine)
    weakest = _.slug <$> Array.find (\s -> Just s.slug /= latest && s.total >= 2 && s.right * 10 < s.total * 7) scores

    hitsOf slug = maybe "" (\s -> "Acertou " <> show s.right <> " de " <> show s.total) (scoreOf slug)

    onward = Array.catMaybes
      [ latest <#> \slug -> (subject slug) { title = "Continuar " <> titleOf slug, fact = hitsOf slug }
      , if missed == 0 then Nothing
        else Just { slug: "erradas", look: retryLook, title: "Refazer erradas", fact: counted missed "questão" "questões" <> " para acertar" }
      , weakest <#> \slug -> (subject slug) { title = "Reforçar " <> titleOf slug, fact = hitsOf slug }
      ]

    subject slug = { slug, look: lookOf slug, title: titleOf slug, fact: counted (countOf slug) "questão" "questões" }

    countOf slug = fromMaybe 0 (Object.lookup slug topicCounts)

    onwardSection =
      if Array.null onward then empty
      else R.section_
        [ R.h2_ [ R.text "Para você agora" ]
        , R.ul { className: "drill-subjects", children: map subjectTile onward }
        ]

    chooser = R.section
      { className: "drill-chooser"
      , children:
          [ R.div
              { className: "drill-choose"
              , children:
                  [ R.h2_ [ R.text "Escolha a disciplina" ]
                  , R.div { className: "drill-filters", children: [ bancaChoice, sinceChoice, examChoice, clearButton ] }
                  ]
              }
          , missingNote
          , if Array.null shelves then R.p { className: "muted", children: [ R.text "Carregando as disciplinas…" ] }
            else R.div { className: "drill-groups", children: map groupView groups }
          ]
      }

    missingNote =
      if isMissing then R.p { className: "muted drill-missing", children: [ R.text (Bank.examName wantedExam <> " não tem questões daqui com esses filtros. Mostrando as outras provas.") ] }
      else empty

    groupView group = case Array.filter (\slug -> countOf slug > 0) group.slugs of
      [] -> empty
      slugs -> R.div
        { key: group.name
        , children:
            [ R.h3_ [ R.text group.name ]
            , R.ul { className: "drill-subjects", children: map (subjectTile <<< noted <<< subject) (Array.sortWith (negate <<< countOf) slugs) <> (if group.mixed then [ mixedTile ] else []) }
            ]
        }

    noted row = row { fact = maybe row.fact (\s -> "Acertou " <> show s.right <> " de " <> show s.total) (scoreOf row.slug) }

    examChoice =
      if Array.length examOptions > 1 || chosenExam /= "" then field "Prova" (chosenExam /= "") $ select
        { id: "drill-exam"
        , className: "question-exam"
        , label: "Prova"
        , align: Start
        , value: chosenExam
        , options: [ { value: "", label: "Todas", hint: "" } ] <> examOptions
        , onChange: \id -> prefer id chosenBanca since
        }
      else empty

    bancaChoice = field "Banca" (chosenBanca /= "") $ select
      { id: "drill-banca"
      , className: "question-exam"
      , label: "Banca"
      , align: Start
      , value: chosenBanca
      , options: [ { value: "", label: "Todas", hint: "" } ] <> bancaOptions
      , onChange: \banca -> prefer "" banca since
      }

    sinceChoice = field "Ano" (since > 0) $ select
      { id: "drill-since"
      , className: "question-exam"
      , label: "Ano"
      , align: Start
      , value: show since
      , options:
          [ { value: "0", label: "Todos", hint: "" }
          , { value: show (thisYear - 1), label: "Últimos 2 anos", hint: "" }
          , { value: show (thisYear - 4), label: "Últimos 5 anos", hint: "" }
          ]
      , onChange: \text -> prefer wantedExam chosenBanca (fromMaybe 0 (Int.fromString text))
      }

    wrongChoice =
      if retrying || (missed == 0 && not onlyWrong) then empty
      else R.div
        { className: "drill-field"
        , role: "group"
        , _aria: Object.singleton "label" "Mostrar"
        , children:
            [ R.span { className: "drill-label", children: [ R.text "Mostrar" ] }
            , R.div { className: "drill-modes", children: [ mode false "Todas", mode true ("Que errei (" <> show missed <> ")") ] }
            ]
        }

    mode wrong label = R.button
      { type: "button"
      , className: if onlyWrong == wrong then "is-active" else ""
      , _aria: Object.singleton "pressed" (if onlyWrong == wrong then "true" else "false")
      , onClick: handler_ (unless (onlyWrong == wrong) (setOnlyWrong wrong *> reset))
      , children: [ R.text label ]
      }

    clearButton =
      if wantedExam == "" && chosenBanca == "" && since == 0 then empty
      else R.button { type: "button", className: "drill-clear", onClick: handler_ clear, children: [ R.text "Limpar" ] }

    filters = R.div { className: "drill-filters", children: [ bancaChoice, sinceChoice, examChoice, wrongChoice, clearButton ] }

    done = Array.length answeredHere

    inScopeCount = sum (map shelfCount inScope)

    progress
      | Array.null shelves = "Carregando…"
      | onlyWrong = if done > 0 then counted done "questão" "questões" <> " para refazer" else "Nada para refazer"
      | done > 0 = thousands done <> " de " <> counted inScopeCount "questão respondida" "questões respondidas"
      | otherwise = counted inScopeCount "questão" "questões" <> (if chosenExam == "" then ", provas recentes primeiro" else ", na ordem da prova")

    body = case question of
      _ | isNothing questions || (isNothing question && not (Array.null waiting)) -> R.p { className: "muted", children: [ R.text "Carregando as questões…" ] }
      Nothing | onlyWrong -> nothingHere "Nenhuma errada por aqui. Boa!"
      Nothing -> nothingHere "Nenhuma questão com esses filtros."
      Just q -> R.article
        { key: q.id
        , className: "drill-question" <> (if Bank.isJudgement q then " is-judgement" else "")
        , children:
            [ R.div { className: "drill-reading", children: [ headingOf q, passages q.support ] <> (if isLong q then [] else asking q) }
            , R.div
                { className: "drill-answer"
                , children:
                    (if isLong q then asking q else [])
                      <> [ choices { question: q, markOf: markOf q, locked: isJust picked, onPick: choose q, beside: const empty, after: empty }, verdict q ]
                }
            ]
        }

    asking q = [ R.p { className: "question-statement", children: lined q.statement }, passages q.below ]

    isLong q = Array.any (isJust <<< _.image) support || sum (map (maybe 0 String.length <<< _.text) support) > 420
      where
      support = fromMaybe [] q.support

    nothingHere line = R.div
      { className: "drill-nothing"
      , children:
          [ R.p_ [ R.text line ]
          , if isFiltered then R.button { type: "button", onClick: handler_ clear, children: [ R.text "Limpar filtros" ] } else empty
          ]
      }

    headingOf q =
      let
        slug = fromMaybe "" (Array.head q.topics)
        banca = maybe "" (_ <> ", ") (Bank.bancaOf q.exam q.year)
        origin = Bank.sourceName q <> " " <> show q.year <> ", " <> banca <> (if Bank.isJudgement q then "item " else "questão ") <> show q.number
      in
        R.header
          { className: "drill-words"
          , title: Bank.paperName q
          , children: [ if topic == "" then R.strong_ [ R.text (titleOf slug) ] else empty, R.span_ [ R.text origin ] ]
          }

    markOf q letter
      | picked == Nothing = Open
      | letter == q.answer = Right
      | picked == Just letter = Wrong
      | otherwise = Faded

    verdict q = case picked of
      Nothing -> R.div
        { className: "drill-skip"
        , children:
            [ R.button { type: "button", className: "quiet", onClick: handler_ next, children: [ R.text "Pular" ] }
            , R.span { className: "muted drill-keys", children: [ R.text (if Bank.isJudgement q then "Responda no teclado com C ou E" else "Responda no teclado com a letra") ] }
            ]
        }
      Just letter -> R.div
        { className: "drill-verdict" <> (if letter == q.answer then " is-right" else " is-wrong")
        , children:
            [ art "bit"
            , R.p
                { className: "drill-words"
                , children:
                    [ R.strong_ [ R.text (if letter == q.answer then "Acertou!" else "Não foi dessa vez") ]
                    , R.span_ [ R.text ("Gabarito oficial " <> Bank.answerLabel q) ]
                    ]
                }
            , R.div
                { className: "question-actions"
                , children:
                    [ cardButton q letter
                    , foldMap (\owner -> R.a { className: "question-link", href: href (Topic owner.slug), children: [ R.text "Estudar" ] }) (topicOf =<< Array.head q.topics)
                    , foldMap (\source -> R.a { className: "question-link", href: source, target: "_blank", rel: "noreferrer", children: [ R.text "Ver na prova" ] }) q.source
                    ]
                }
            , R.button { type: "button", className: "primary", onClick: handler_ next, children: [ R.text "Próxima" ] }
            ]
        }

    cardButton q letter
      | letter == q.answer = empty
      | maybe false _.carded (Object.lookup q.id answers) = R.span { className: "muted", children: [ R.text "Já virou cartão" ] }
      | otherwise = R.button { type: "button", className: "quiet", disabled: saving, onClick: handler_ (toCard q), children: [ R.text "Virar cartão" ] }

    bancas = Array.nub (Array.mapMaybe (\{ banca } -> if banca == "" then Nothing else Just banca) covering)

    credit =
      if Array.null bancas then empty
      else R.p { className: "muted question-credit", children: [ R.text ("Provas e gabaritos oficiais de " <> listed bancas <> ".") ] }

    look
      | retrying = retryLook
      | topic == "" = { scene: "cards", tone: "tone-purple" }
      | otherwise = lookOf topic

    name
      | retrying = "Refazer erradas"
      | topic == "" = "Tudo misturado"
      | otherwise = titleOf topic

    choosingView = R.div
      { className: "exam"
      , children:
          [ R.header
              { className: "cover drill-cover tone-blue"
              , children: [ edge, courthouse, headline, origins ]
              }
          , R.div { className: "sheet drills tone-blue", children: [ goal today mine ] <> [ onwardSection, chooser, credit ] }
          ]
      }

    trainingView = R.div
      { className: "exam drill-training " <> look.tone
      , children:
          [ R.header
              { className: "cover drill-strip"
              , children:
                  [ edge
                  , R.div
                      { className: "drill-pair"
                      , _aria: Object.singleton "hidden" "true"
                      , children: [ prop look.scene, art "bit" ]
                      }
                  , R.a { className: "drill-back", href: href (Drills ""), children: [ Icon.chevron, R.text "Disciplinas" ] }
                  , R.h1_ [ R.text name ]
                  , R.p_ [ R.text progress ]
                  ]
              }
          , R.div { className: "drill-tools", children: [ filters, goalBar today mine ] }
          , missingNote
          , R.div { id: "drill-question", className: "drill-stage", children: [ body ] }
          ]
      }

  pure (if training then trainingView else choosingView)

field :: String -> Boolean -> JSX -> JSX
field label isSet control = R.div
  { className: "drill-field" <> (if isSet then " is-set" else "")
  , children: [ R.span { className: "drill-label", children: [ R.text label ] }, control ]
  }

courthouse :: JSX
courthouse = R.div
  { className: "drill-court"
  , _aria: Object.singleton "hidden" "true"
  , children:
      [ sheet "is-far" "CivilService"
      , sheet "is-high" "cards"
      , R.span { className: "drill-temple", children: [ prop "History" ] }
      , R.span { className: "drill-scales", children: [ prop "Courts" ] }
      , R.span { className: "drill-bear-big", children: [ art "bit" ] }
      , sheet "is-near" "CivilService"
      ]
  }
  where
  sheet place scene = R.span { className: "drill-sheet " <> place, children: [ prop scene ] }

retryLook :: Look
retryLook = { scene: "pencil", tone: "tone-coral" }

groups :: Array { name :: String, mixed :: Boolean, slugs :: Array String }
groups =
  [ { name: "Caem em quase todo concurso"
    , mixed: true
    , slugs: [ "portugues-concursos", "raciocinio-logico", "matematica-concursos", "informatica-concursos", "direito-constitucional", "direito-administrativo", "administracao-publica" ]
    }
  , { name: "Direito"
    , mixed: false
    , slugs: [ "direito-civil", "processo-civil", "direito-penal", "processo-penal", "legislacao-penal-especial", "direitos-humanos", "direito-do-trabalho", "processo-do-trabalho", "direito-previdenciario" ]
    }
  , { name: "Contas, impostos e bancos"
    , mixed: false
    , slugs: [ "contabilidade-geral", "direito-tributario", "estatistica-concursos", "matematica-financeira", "conhecimentos-bancarios", "vendas-negociacao" ]
    }
  ]

countIn :: String -> Shelf -> Int
countIn topic shelf = if topic == "" then shelf.count else fromMaybe 0 (Object.lookup topic shelf.topics)

scattered :: String -> String -> Int
scattered seed name = foldl (\total char -> (total * 31 + toCharCode char) `mod` 999983) 7 (toCharArray (name <> seed))

listed :: Array String -> String
listed names = case Array.unsnoc names of
  Just { init, last } | not (Array.null init) -> intercalate ", " init <> " e " <> last
  _ -> intercalate "" names

letterFor :: Question -> String -> Maybe String
letterFor q key = Array.find (\letter -> Bank.shownLetter q letter == key) (Array.mapWithIndex (\index _ -> Bank.letterAt index) q.options)
