module Lainbit.View.Exam.Mocks (mkMocks) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (for_, maximum, minimum)
import Data.Int (toNumber)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (joinWith, trim)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Art (art, edge, prop)
import Lainbit.Dom (onEdit)
import Lainbit.Dom.Event (preventing)
import Lainbit.Exam (Mock, Part, areas, duration, hitsOf, percentOf, roster, scoreOf, totalOf)
import Lainbit.Exam.Clock as Clock
import Lainbit.Exam.Days (brief, fromIso, toIso)
import Lainbit.Exam.Questions (Shelf)
import Lainbit.Exam.Questions as Bank
import Lainbit.Exam.Scale (Items)
import Lainbit.Exam.Scale as Scale
import Lainbit.Exam.Sitting (Sitting)
import Lainbit.Exam.Sitting as Sitting
import Lainbit.Exam.Store as Store
import Lainbit.Route (Corner(..), Route(..), href, navigate)
import Lainbit.Stage as Stage
import Lainbit.View.Drills.Subjects (counted)
import Lainbit.View.Exam.Desk (Desk, strip)
import Lainbit.View.Exam.Logo (logo)
import Lainbit.View.Icon as Icon
import Lainbit.View.Practice (field)
import Lainbit.View.Select (Align(..), select)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.DOM.SVG as SVG
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React

type Draft = { name :: String, parts :: Array Part, essay :: Int }

newestItems :: (Items -> Effect Unit) -> Array Int -> Effect Unit
newestItems found candidates = for_ (Array.uncons candidates) \{ head, tail } ->
  Api.run (const (newestItems found tail)) (Scale.loadItems head) found

mkMocks :: Component Desk
mkMocks = component "ExamMocks" \desk -> React.do
  chosen /\ setChosen <- useState' (maybe "enem" _.id (Array.head desk.plan.exams))
  draft /\ setDraft <- useState' (Nothing :: Maybe Draft)
  shelves /\ setShelves <- useState' ([] :: Array Shelf)
  pickedAreas /\ setPickedAreas <- useState' ([] :: Array String)
  removing /\ setRemoving <- useState' ""
  pickedYear /\ setPickedYear <- useState' (Nothing :: Maybe Int)
  language /\ setLanguage <- useState' "en"
  active /\ setActive <- useState' (Nothing :: Maybe Sitting)
  items /\ setItems <- useState' (Nothing :: Maybe Items)

  useEffectOnce do
    Sitting.load >>= setActive
    Bank.loadLanguage >>= setLanguage
    Api.run desk.onError Bank.entranceShelves \found -> do
      setShelves found
      newestItems (setItems <<< Just) (Array.reverse (Array.sort (Array.nub (map _.year (Array.filter (\shelf -> shelf.exam == "enem") found)))))
    pure (pure unit)

  let
    { plan } = desk
    sheet = fromMaybe { id: chosen, name: chosen, parts: [], papers: Nothing } (Array.find (\one -> one.id == chosen) roster)
    mocks = Array.sortWith _.day (Array.filter (\mock -> mock.exam == chosen) plan.mocks)
    goal = fromMaybe 0 (Object.lookup chosen plan.goals)
    isEnem = chosen == "enem"

    blankDraft = { name: "", parts: map (\part -> if part.total == 0 then part { total = maybe 0 totalOf (Array.last mocks) } else part) sheet.parts, essay: 0 }

    isValid parts = Array.any (\part -> part.right > 0) parts && Array.all (\part -> part.total > 0 && part.right <= part.total) parts

    save { name, parts: written, essay } = do
      let parts = Array.filter (\part -> part.right > 0) written
      id <- Store.freshId
      Stage.petalsFrom
      desk.touch
      desk.revise \now -> now { mocks = Array.snoc now.mocks { id, day: toIso desk.day, exam: chosen, name: trim name, parts, essay: if essay > 0 then Just (min 1000 essay) else Nothing, scores: estimated parts, taken: Nothing } }
      setDraft Nothing

    estimated parts
      | not isEnem = Nothing
      | otherwise = items <#> \found -> Object.fromFoldable (Array.mapMaybe (\part -> Tuple part.area <$> Scale.fromCount found part.area part.right part.total) (Array.filter (\part -> part.total > 0) parts))

    years = Array.reverse (Array.sort (Array.nub (map _.year (Array.filter (\shelf -> shelf.exam == chosen) shelves))))
    year = fromMaybe 0 (Array.find (\one -> Just one == pickedYear) years <|> Array.head years)
    paperChoices = if year == 0 then [] else Sitting.choices shelves chosen year

    choice = Array.find (\one -> one.areas == pickedAreas) paperChoices <|> Array.head paperChoices

    begin { areas: wanted, minutes } = do
      let
        sitting =
          { exam: chosen
          , year
          , areas: wanted
          , language: if chosen == "enem" && Array.elem "languages" wanted then Just language else Nothing
          , chosen: Object.empty
          , flagged: []
          , at: 0
          , minutes
          , started: toIso desk.day
          }
      Sitting.save sitting
      Clock.start (Sitting.titleOf { exam: chosen, year, areas: wanted }) (href (Exam (Sitting ""))) minutes
      navigate (Exam (Sitting ""))

    examChoice = field "Prova" false $ select
      { id: "mock-exam"
      , className: "question-exam"
      , label: "Prova"
      , align: Start
      , value: chosen
      , options: map (\one -> { value: one.id, label: labelOf one.id, hint: "" }) roster
      , onChange: \id -> setChosen id *> setDraft Nothing *> setPickedYear Nothing
      }

    yearChoice =
      if Array.length years < 2 then empty
      else field "Ano" false $ select
        { id: "mock-year"
        , className: "question-exam"
        , label: "Ano"
        , align: Start
        , value: show year
        , options: map (\one -> { value: show one, label: show one, hint: "" }) years
        , onChange: setPickedYear <<< Int.fromString
        }

    languageChoice =
      if not isEnem then empty
      else field "Língua" false $ select
        { id: "mock-language"
        , className: "question-exam"
        , label: "Língua estrangeira"
        , align: Start
        , value: language
        , options: [ { value: "en", label: "Inglês", hint: "" }, { value: "es", label: "Espanhol", hint: "" } ]
        , onChange: \code -> setLanguage code *> Bank.saveLanguage code
        }

    doneBefore areasOfPaper = Array.last (Array.filter (\mock -> maybe false (\taken -> taken.year == year && taken.areas == areasOfPaper) mock.taken) mocks)

    paperTile one = R.li
      { key: one.label
      , className: if Array.length one.areas > 1 then "is-wide" else ""
      , children:
          [ R.button
              { type: "button"
              , className: "paper-tile " <> (if Array.length one.areas > 1 then toneOfPaper one.areas else maybe "" toneOf (Array.head one.areas)) <> (if Just one.areas == map _.areas choice then " is-active" else "")
              , _aria: Object.singleton "pressed" (if Just one.areas == map _.areas choice then "true" else "false")
              , onClick: handler_ (setPickedAreas one.areas)
              , children:
                  [ R.span { className: "drill-scene", children: map (prop <<< sceneOf) one.areas }
                  , R.span
                      { className: "drill-words"
                      , children:
                          [ R.strong_ [ R.text one.label ]
                          , R.span_ [ R.text (maybe (if one.hint == "" then counted one.count "questão" "questões" else one.hint) (\mock -> "Você acertou " <> show (hitsOf mock) <> " de " <> show (totalOf mock)) (doneBefore one.areas)) ]
                          ]
                      }
                  ]
              }
          ]
      }

    startBar one = R.div
      { className: "paper-bar"
      , children:
          [ R.div
              { className: "drill-words"
              , children:
                  [ R.strong_ [ R.text (Sitting.titleOf { exam: chosen, year, areas: one.areas }) ]
                  , R.span_ [ R.text (counted one.count "questão" "questões" <> " em " <> duration one.minutes), R.span { className: "paper-more", children: [ R.text (". O tempo corre assim que você começar" <> (if isEnem then ", e a nota sai pela TRI." else ".")) ] } ]
                  ]
              }
          , R.button { type: "button", className: "primary", onClick: handler_ (begin one), children: [ R.text "Começar" ] }
          ]
      }

    starter = case active of
      Just now -> R.section
        { className: "paper-going"
        , children:
            [ art "bit"
            , R.div
                { className: "drill-words"
                , children:
                    [ R.h2_ [ R.text "Prova em andamento" ]
                    , R.span_ [ R.text (Sitting.titleOf { exam: now.exam, year: now.year, areas: now.areas } <> ", " <> counted (Object.size now.chosen) "respondida" "respondidas" <> " até agora") ]
                    ]
                }
            , R.a { className: "button primary", href: href (Exam (Sitting "")), children: [ R.text "Continuar a prova" ] }
            ]
        }
      Nothing -> R.section_
        [ R.div
            { className: "drill-choose"
            , children:
                [ R.h2_ [ R.text "Escolha uma prova" ]
                , R.div { className: "drill-filters", children: [ examChoice, yearChoice, languageChoice ] }
                ]
            }
        , papers
        ]

    papers
      | Array.null shelves = R.p { className: "muted", children: [ R.text "Carregando as provas…" ] }
      | Array.null years = R.p { className: "muted", children: [ R.text (if chosen == "other" then "Fez a prova de outra banca? Anote o resultado logo abaixo." else "Ainda não temos provas da " <> labelOf chosen <> " aqui. Faça no papel e anote o resultado logo abaixo.") ] }
      | otherwise = R.div
          { className: "paper-choice"
          , children:
              [ R.ul { className: "paper-tiles", children: map paperTile paperChoices }
              , maybe empty startBar choice
              ]
          }

    number label value change = R.input
      { type: "text", inputMode: "numeric", className: "number", title: label, value: if value == 0 then "" else show value, placeholder: "0", onChange: Store.onNumber change }

    scoreField { key, tone, label, title, value, change, total: outOf } = R.li
      { key
      , className: "paper-score " <> tone
      , children:
          [ R.label_ [ R.span { className: "paper-score-name", children: [ R.text label ] }, number title value change ]
          , R.span { className: "muted", children: outOf }
          ]
      }

    partField now index part = scoreField
      { key: part.area
      , tone: toneOf part.area
      , label: nameOf part.area
      , title: "Acertos em " <> nameOf part.area
      , value: part.right
      , change: \value -> setPart now index part { right = value }
      , total:
          if isEnem then [ R.text ("de " <> show part.total) ]
          else [ R.text "de ", number "Total de questões" part.total (\value -> setPart now index part { total = value }) ]
      }

    setPart now index part = setDraft (Just (now { parts = fromMaybe now.parts (Array.updateAt index part now.parts) }))

    form now = R.form
      { className: "mock-form"
      , _aria: Object.singleton "label" "Anotar uma prova do papel"
      , onSubmit: preventing $ when (isValid now.parts) (save now)
      , children:
          [ R.input { type: "text", className: "mock-name", value: now.name, title: "Nome do simulado", placeholder: "Qual prova? Enem 2023, simulado da escola…", autoFocus: true, onChange: onEdit \edit -> setDraft (Just (now { name = edit.value })) }
          , R.ul { className: "paper-scores", children: Array.mapWithIndex (partField now) now.parts <> if isEnem then [ essayField now ] else [] }
          , if Array.any (\part -> part.total > 0 && part.right > part.total) now.parts then R.p { className: "paper-warning", role: "alert", children: [ R.text "Os acertos não podem passar do total de questões." ] } else empty
          , R.div
              { className: "essay-tools"
              , children:
                  [ R.button { type: "submit", className: "primary", disabled: not (isValid now.parts), children: [ R.text "Guardar" ] }
                  , R.button { type: "button", className: "quiet", onClick: handler_ (setDraft Nothing), children: [ R.text "Deixar para lá" ] }
                  ]
              }
          ]
      }

    essayField now = scoreField
      { key: "essay"
      , tone: "tone-coral"
      , label: "Redação"
      , title: "Nota da redação"
      , value: now.essay
      , change: \value -> setDraft (Just (now { essay = value }))
      , total: [ R.text "de 1000" ]
      }

    total = if isEnem then 180 else maybe 0 totalOf (Array.last mocks)
    hasTrend = Array.length (Array.filter (\mock -> maybe false (not <<< Object.isEmpty) mock.scores) mocks) >= 2

    goalView
      | total == 0 || (Array.null mocks && goal == 0) = empty
      | otherwise = R.label
          { className: "mock-goal"
          , children:
              [ R.text "Meta de acertos"
              , number "Meta de acertos" goal (\value -> desk.revise \now -> now { goals = Object.insert chosen (min total value) now.goals })
              , R.span { className: "muted", children: [ R.text ("de " <> show total) ] }
              ]
          }

    mockRow mock = R.li
      { key: mock.id
      , children:
          [ R.div
              { className: "drill-words"
              , children:
                  [ if isJust mock.taken then R.a { className: "mock-title", href: href (Exam (Sitting mock.id)), children: [ R.strong_ [ R.text mock.name ] ] } else R.strong_ [ R.text (titled mock) ]
                  , R.span_ [ R.text (maybe "" brief (fromIso mock.day) <> if isJust mock.taken then "" else ", feita no papel") ]
                  , if Array.length mock.parts > 1 || isJust mock.scores then R.div { className: "mock-parts", children: map (partView mock) mock.parts <> maybe [] (\value -> [ scoreView "tone-coral" "Redação" value ]) mock.essay } else empty
                  ]
              }
          , case scoreOf mock of
              Just score -> R.p { className: "mock-hits", children: [ R.strong_ [ R.text (show score) ], R.text " de média" ] }
              Nothing -> R.p { className: "mock-hits", children: [ R.strong_ [ R.text (show (hitsOf mock)) ], R.text (" de " <> show (totalOf mock)) ] }
          , if removing == mock.id then R.div
              { className: "mock-asking"
              , children:
                  [ R.button { type: "button", className: "danger", onClick: handler_ (setRemoving "" *> desk.revise \now -> now { mocks = Array.filter (\other -> other.id /= mock.id) now.mocks }), children: [ R.text "Apagar" ] }
                  , R.button { type: "button", className: "quiet", onClick: handler_ (setRemoving ""), children: [ R.text "Manter" ] }
                  ]
              }
            else R.button { type: "button", className: "quiet mock-remove", title: "Apagar " <> titled mock, _aria: Object.singleton "label" ("Apagar " <> titled mock), onClick: handler_ (setRemoving mock.id), children: [ Icon.close ] }
          ]
      }

    titled mock = if mock.name == "" then "Simulado" else mock.name

    results = R.section
      { className: "mock-results"
      , children:
          [ R.div
              { className: "drill-choose"
              , children:
                  [ R.div
                      { className: "drill-words"
                      , children:
                          [ R.h2_ [ R.text "Seus resultados" ]
                          , if Array.null mocks then R.span_ [ R.text "Cada prova que você fizer aqui ou no papel entra nesta lista, para você ver a nota subir." ] else empty
                          ]
                      }
                  , if isJust draft then empty else R.button { type: "button", className: "mock-note", onClick: handler_ (setDraft (Just blankDraft)), children: [ Icon.plus, R.text "Anotar prova do papel" ] }
                  ]
              }
          , maybe empty form draft
          , if isEnem then trend mocks else empty
          , if Array.null mocks || (isEnem && hasTrend) then empty else climb goal total mocks
          , goalView
          , if Array.null mocks then empty else R.ul { className: "mock-list", children: map mockRow (Array.reverse mocks) }
          ]
      }

    summary = case Array.last (Array.sortWith _.day plan.mocks) of
      Nothing -> "Provas de verdade, com o tempo correndo e a correção no fim."
      Just latest -> counted (Array.length plan.mocks) "prova feita" "provas feitas" <> ", " <> show (percentOf latest) <> "% de acertos na última"

    partView mock part = scoreView (toneOf part.area) (nameOf part.area) (fromMaybe part.right (mock.scores >>= Object.lookup part.area))

    scoreView tone name value = R.span { key: name, className: "mock-part " <> tone, children: [ R.span { className: "plan-bear" }, R.text (name <> " " <> show value) ] }

  pure $ R.div
    { className: "exam drill-training tone-blue"
    , children:
        [ R.header
            { className: "cover drill-strip"
            , children:
                [ edge
                , R.div
                    { className: "drill-pair"
                    , _aria: Object.singleton "hidden" "true"
                    , children: [ prop "SchoolMath", art "bit" ]
                    }
                , R.h1_ [ R.text "Simulados" ]
                , R.p_ [ R.text summary ]
                ]
            }
        , strip Mocks
        , R.div
            { className: "sheet"
            , children:
                [ starter
                , results
                , maybe empty (\link -> R.p { className: "exam-name", children: [ logo chosen, R.a { href: link.url, target: "_blank", rel: "noreferrer", children: [ R.text link.label ] } ] }) sheet.papers
                ]
            }
        ]
    }

labelOf :: String -> String
labelOf id = if id == "other" then "Outra" else Bank.examName id

sceneOf :: String -> String
sceneOf = case _ of
  "humanities" -> "Geography"
  "sciences" -> "flask"
  "math" -> "SchoolMath"
  _ -> "Portuguese"

toneOfPaper :: Array String -> String
toneOfPaper wanted
  | Array.elem "languages" wanted && Array.length wanted == 2 = "tone-pink"
  | otherwise = "tone-purple"

nameOf :: String -> String
nameOf id = maybe "Acertos" _.name (Array.find (\area -> area.id == id) areas)

toneOf :: String -> String
toneOf id = maybe "tone-blue" _.tone (Array.find (\area -> area.id == id) areas)

climb :: Int -> Int -> Array Mock -> JSX
climb goal total mocks
  | Array.length mocks < 2 = empty
  | otherwise =
      R.figure
        { className: "climb"
        , _aria: Object.singleton "label" ("Acertos em cada simulado: " <> joinWith ", " (map (show <<< hitsOf) mocks))
        , children:
            [ SVG.svg
                { viewBox: "0 0 100 100"
                , preserveAspectRatio: "none"
                , children:
                    [ if goal == 0 then empty else SVG.line { className: "climb-goal", x1: "0", x2: "100", y1: show (yOf goalPercent), y2: show (yOf goalPercent) }
                    , SVG.polyline { className: "climb-path", points: joinWith " " (Array.mapWithIndex (\index mock -> show (xOf index) <> "," <> show (yOf (toNumber (percentOf mock)))) mocks) }
                    ]
                }
            , if goal == 0 then empty else R.span { className: "climb-label", style: R.css { top: percent (yOf goalPercent) }, children: [ R.text ("meta " <> show goal) ] }
            ] <> Array.mapWithIndex point mocks
        }
      where
      goalPercent = 100.0 * toNumber goal / toNumber (max 1 total)
      values = map (toNumber <<< percentOf) mocks <> if goal == 0 then [] else [ goalPercent ]
      low = fromMaybe 0.0 (minimum values)
      high = max (low + 10.0) (fromMaybe 100.0 (maximum values))
      yOf value = 88.0 - (value - low) / (high - low) * 68.0
      last = Array.length mocks - 1
      xOf index = 6.0 + 86.0 * toNumber index / toNumber last
      percent value = show value <> "%"

      point index mock = R.span
        { key: mock.id
        , className: "climb-point" <> if index == last then " is-last" else if index == 0 then " is-first" else ""
        , style: R.css { left: percent (xOf index), top: percent (yOf (toNumber (percentOf mock))) }
        , tabIndex: 0
        , title: mock.name
        , children: [ R.span { className: "climb-bear" }, R.span { className: "climb-value", children: [ R.text (show (hitsOf mock)) ] } ]
        }

trend :: Array Mock -> JSX
trend mocks =
  if Array.length scored < 2 then empty
  else R.figure
    { className: "trend"
    , _aria: Object.singleton "label" "Nota TRI por área em cada simulado"
    , children:
        [ R.h2_ [ R.text "Sua nota por área" ]
        , R.div
            { className: "trend-plot"
            , children:
                [ SVG.svg
                    { viewBox: "0 0 100 100"
                    , preserveAspectRatio: "none"
                    , children: map rule rules <> map line areas
                    }
                ] <> map ruleLabel rules <> (areas >>= dots)
            }
        , R.ul { className: "trend-legend", children: map legend (Array.filter (\area -> not (Array.null (pointsOf area.id))) areas) }
        ]
    }
  where
  scored = Array.filter (\mock -> maybe false (not <<< Object.isEmpty) mock.scores) mocks
  count = Array.length scored
  values = scored >>= \mock -> maybe [] Object.values mock.scores
  low = (fromMaybe 400 (minimum values) - 30) / 50 * 50
  high = max (low + 150) ((fromMaybe 800 (maximum values) + 79) / 50 * 50)
  xOf index = 4.0 + 92.0 * toNumber index / toNumber (max 1 (count - 1))
  yOf value = 94.0 - toNumber (value - low) / toNumber (high - low) * 86.0
  step = if high - low > 300 then 100 else 50
  rules = Array.filter (\value -> value `mod` step == 0) (Array.range low high)

  pointsOf area = Array.catMaybes (Array.mapWithIndex (\index mock -> { index, value: _ } <$> (mock.scores >>= Object.lookup area)) scored)

  rule value = SVG.line { key: "rule" <> show value, className: "trend-rule", x1: "0", x2: "100", y1: show (yOf value), y2: show (yOf value) }

  ruleLabel value = R.span { key: "label" <> show value, className: "trend-rule-label", style: R.css { top: show (yOf value) <> "%" }, children: [ R.text (show value) ] }

  line area = SVG.polyline
    { key: area.id
    , className: "trend-line " <> area.tone
    , points: joinWith " " (map (\point -> show (xOf point.index) <> "," <> show (yOf point.value)) (pointsOf area.id))
    }

  dots area = map (dot area) (pointsOf area.id)

  dot area point = R.span
    { key: area.id <> show point.index
    , className: "trend-dot " <> area.tone
    , style: R.css { left: show (xOf point.index) <> "%", top: show (yOf point.value) <> "%" }
    , title: area.name <> ": " <> show point.value
    }

  legend area = R.li
    { key: area.id
    , className: area.tone
    , children: [ R.span { className: "trend-swatch" }, R.text area.name, R.strong_ [ R.text (maybe "" (show <<< _.value) (Array.last (pointsOf area.id))) ] ]
    }
