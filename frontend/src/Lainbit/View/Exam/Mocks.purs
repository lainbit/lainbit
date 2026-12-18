module Lainbit.View.Exam.Mocks (mkMocks) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (for_, maximum, minimum)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (joinWith, trim)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Art (art, edge)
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
import Lainbit.View.Exam.Desk (Desk, strip)
import Lainbit.View.Exam.Logo (logo)
import Lainbit.View.Icon as Icon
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
  starting /\ setStarting <- useState' false
  pickedYear /\ setPickedYear <- useState' (Nothing :: Maybe Int)
  language /\ setLanguage <- useState' "en"
  active /\ setActive <- useState' (Nothing :: Maybe Sitting)
  items /\ setItems <- useState' (Nothing :: Maybe Items)

  useEffectOnce do
    Sitting.load >>= setActive
    Bank.loadLanguage >>= setLanguage
    Api.run (const (pure unit)) Bank.shelves \found -> do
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

    save { name, parts, essay } = do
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

    begin choice = do
      let
        sitting =
          { exam: chosen
          , year
          , areas: choice.areas
          , language: if chosen == "enem" && Array.elem "languages" choice.areas then Just language else Nothing
          , chosen: Object.empty
          , flagged: []
          , at: 0
          , minutes: choice.minutes
          , started: toIso desk.day
          }
      Sitting.save sitting
      Clock.start (Sitting.titleOf { exam: chosen, year, areas: choice.areas }) (href (Exam (Sitting ""))) choice.minutes
      navigate (Exam (Sitting ""))

    yearChip one = R.button
      { key: show one
      , type: "button"
      , className: "exam-chip" <> if one == year then " is-active" else ""
      , onClick: handler_ (setPickedYear (Just one))
      , children: [ R.text (show one) ]
      }

    paperCard choice = R.li
      { key: choice.label
      , children:
          [ R.button
              { type: "button"
              , className: "paper-card"
              , onClick: handler_ (begin choice)
              , children:
                  [ R.strong_ [ R.text choice.label ]
                  , R.span { className: "muted", children: [ R.text (choice.hint <> (if choice.hint == "" then "" else ", ") <> show choice.count <> " questões, " <> duration choice.minutes) ] }
                  ]
              }
          ]
      }

    languageChip code name = R.button
      { key: code
      , type: "button"
      , className: "exam-chip" <> if language == code then " is-active" else ""
      , onClick: handler_ (setLanguage code *> Bank.saveLanguage code)
      , children: [ R.text name ]
      }

    starter = case active of
      Just now -> R.section
        { className: "paper-start is-going"
        , children:
            [ R.h2_ [ R.text "Prova em andamento" ]
            , R.p_ [ R.text (Sitting.titleOf { exam: now.exam, year: now.year, areas: now.areas } <> ". " <> show (Object.size now.chosen) <> " respondidas até agora.") ]
            , R.div { className: "essay-tools", children: [ R.a { className: "button primary", href: href (Exam (Sitting "")), children: [ R.text "Continuar a prova" ] } ] }
            ]
        }
      Nothing | starting && not (Array.null years) -> R.section
        { className: "paper-start"
        , children:
            [ R.h2_ [ R.text "Fazer uma prova aqui" ]
            , R.p { className: "muted", children: [ R.text "Questões de verdade, com o tempo da prova correndo. No fim sai a correção e, no Enem, a nota pela TRI." ] }
            , R.div { className: "question-years", children: map yearChip years }
            , if chosen == "enem" then R.div { className: "question-language", children: [ R.span { className: "muted", children: [ R.text "Língua estrangeira" ] }, languageChip "en" "Inglês", languageChip "es" "Espanhol" ] } else empty
            , R.ul { className: "paper-cards", children: map paperCard paperChoices }
            ]
        }
      Nothing | starting -> R.p { className: "muted", children: [ R.text "Ainda não temos provas dessa banca aqui. Dá para anotar o resultado de uma prova feita no papel." ] }
      Nothing -> empty

    examTab exam = R.button
      { key: exam.id
      , type: "button"
      , className: "exam-chip exam-tab" <> if exam.id == chosen then " is-active" else ""
      , onClick: handler_ (setChosen exam.id *> setDraft Nothing)
      , children: [ logo exam.id, R.text exam.name ]
      }

    number label value change = R.input
      { type: "text", inputMode: "numeric", className: "number", title: label, value: if value == 0 then "" else show value, placeholder: "0", onChange: Store.onNumber change }

    partField now index part = R.li
      { key: part.area
      , className: toneOf part.area
      , children:
          [ R.span_ [ R.text (nameOf part.area) ]
          , number ("Acertos em " <> nameOf part.area) part.right (\value -> setPart now index part { right = value })
          , if isEnem then R.span { className: "muted", children: [ R.text ("de " <> show part.total) ] }
            else R.span { className: "muted", children: [ R.text "de ", number "Total de questões" part.total (\value -> setPart now index part { total = value }) ] }
          ]
      }

    setPart now index part = setDraft (Just (now { parts = fromMaybe now.parts (Array.updateAt index part now.parts) }))

    form now = R.form
      { className: "mock-form"
      , onSubmit: preventing $ when (isValid now.parts) (save now)
      , children:
          [ R.input { type: "text", className: "mock-name", value: now.name, title: "Nome do simulado", placeholder: "Qual prova? Enem 2023, simulado da escola...", onChange: onEdit \edit -> setDraft (Just (now { name = edit.value })) }
          , R.ul_ (Array.mapWithIndex (partField now) now.parts <> if isEnem then [ essayField now ] else [])
          , R.div
              { className: "essay-tools"
              , children:
                  [ R.button { type: "submit", className: "primary", disabled: not (isValid now.parts), children: [ R.text "Guardar" ] }
                  , R.button { type: "button", className: "quiet", onClick: handler_ (setDraft Nothing), children: [ R.text "Deixar para lá" ] }
                  ]
              }
          ]
      }

    essayField now = R.li
      { key: "essay"
      , className: "tone-coral"
      , children:
          [ R.span_ [ R.text "Redação" ]
          , number "Nota da redação" now.essay (\value -> setDraft (Just (now { essay = value })))
          , R.span { className: "muted", children: [ R.text "de 1000" ] }
          ]
      }

    total = if isEnem then 180 else maybe 0 totalOf (Array.last mocks)
    hasTrend = Array.length (Array.filter (\mock -> maybe false (not <<< Object.isEmpty) mock.scores) mocks) >= 2

    goalView
      | total == 0 = empty
      | otherwise = R.label
          { className: "mock-goal"
          , children:
              [ R.text "Minha meta"
              , number "Meta de acertos" goal (\value -> desk.revise \now -> now { goals = Object.insert chosen (min total value) now.goals })
              , R.span { className: "muted", children: [ R.text ("de " <> show total) ] }
              ]
          }

    mockRow mock = R.li
      { key: mock.id
      , children:
          [ R.span { className: "theme-source", children: [ R.text (maybe "" brief (fromIso mock.day)) ] }
          , R.div_
              [ if isJust mock.taken then R.a { className: "mock-title", href: href (Exam (Sitting mock.id)), children: [ R.strong_ [ R.text mock.name ] ] } else R.strong_ [ R.text (if mock.name == "" then "Simulado" else mock.name) ]
              , R.div { className: "mock-parts", children: if Array.length mock.parts > 1 || isJust mock.scores then map (partView mock) mock.parts <> maybe [] (\value -> [ scoreView "tone-coral" "Redação" value ]) mock.essay else [] }
              ]
          , case scoreOf mock of
              Just score -> R.span { className: "mock-hits", children: [ R.strong_ [ R.text (show score) ], R.text " de média" ] }
              Nothing -> R.span { className: "mock-hits", children: [ R.strong_ [ R.text (show (hitsOf mock)) ], R.text (" de " <> show (totalOf mock)) ] }
          , R.button { type: "button", className: "quiet", title: "Apagar " <> mock.name, onClick: handler_ (desk.revise \now -> now { mocks = Array.filter (\other -> other.id /= mock.id) now.mocks }), children: [ Icon.close ] }
          ]
      }

    partView mock part = scoreView (toneOf part.area) (nameOf part.area) (fromMaybe part.right (mock.scores >>= Object.lookup part.area))

    scoreView tone name value = R.span { key: name, className: "mock-part " <> tone, children: [ R.span { className: "plan-bear" }, R.text (name <> " " <> show value) ] }

  pure $ R.div
    { className: "exam"
    , children:
        [ R.header
            { className: "cover tone-blue"
            , children:
                [ edge
                , art "SchoolMath"
                , R.h1_ [ R.text "Simulados" ]
                , R.p_ [ R.text "Faça uma prova antiga aqui, com tempo e correção, ou anote uma que fez no papel." ]
                , if draft == Nothing && active == Nothing then R.div
                    { className: "actions"
                    , children:
                        [ R.button { className: "primary", type: "button", onClick: handler_ (setStarting true), children: [ R.text "Fazer uma prova aqui" ] }
                        , R.button { className: "quiet", type: "button", onClick: handler_ (setStarting false *> setDraft (Just blankDraft)), children: [ R.text "Anotar um simulado" ] }
                        ]
                    }
                  else empty
                ]
            }
        , strip Mocks
        , R.div
            { className: "sheet tone-blue"
            , children:
                [ if Array.length plan.exams > 1 then R.div { className: "exam-chips", children: map examTab plan.exams } else empty
                , starter
                , maybe empty form draft
                , if isEnem then trend mocks else empty
                , if Array.null mocks || (isEnem && hasTrend) then empty else climb goal total mocks
                , goalView
                , if Array.null mocks then empty else R.ul { className: "mock-list", children: map mockRow (Array.reverse mocks) }
                , maybe empty (\papers -> R.p { className: "exam-name", children: [ if Array.length plan.exams > 1 then empty else logo chosen, R.a { href: papers.url, target: "_blank", rel: "noreferrer", children: [ R.text papers.label ] } ] }) sheet.papers
                ]
            }
        ]
    }

nameOf :: String -> String
nameOf id = maybe "Acertos" _.name (Array.find (\area -> area.id == id) areas)

toneOf :: String -> String
toneOf id = maybe "tone-blue" _.tone (Array.find (\area -> area.id == id) areas)

climb :: Int -> Int -> Array Mock -> JSX
climb goal total mocks
  | Array.length mocks < 2 = empty
  | otherwise = R.figure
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
trend mocks = if Array.length scored < 2 then empty else R.figure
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
