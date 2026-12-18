module Lainbit.View.Exam.Sitting (mkSitting) where

import Prelude

import Data.Array as Array
import Data.Either (hush)
import Control.Alt ((<|>))
import Data.Foldable (foldMap, foldl, for_, sum)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, attempt)
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Art (art, edge)
import Lainbit.Exam (Mock, areas, scoreOf)
import Lainbit.Exam.Clock as Clock
import Lainbit.Exam.Days (fromIso, spoken, toIso)
import Lainbit.Exam.Questions (Question)
import Lainbit.Exam.Questions as Bank
import Lainbit.Exam.Scale (Items)
import Lainbit.Exam.Scale as Scale
import Lainbit.Exam.Sitting (Sitting)
import Lainbit.Exam.Sitting as Sitting
import Lainbit.Exam.Store as Store
import Lainbit.Route (Corner(..), Route(..), href, navigate)
import Lainbit.Stage as Stage
import Lainbit.View.Exam.Desk (Desk, answeredDrill, strip)
import Lainbit.View.Exam.Paper (Mark(..), paper)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useState', (/\))
import React.Basic.Hooks as React

type Props = { desk :: Desk, timer :: JSX, id :: String }

type Loaded = { key :: String, questions :: Array Question, items :: Maybe Items }

data Ask = Nobody | Handing | Leaving

derive instance Eq Ask

questionsFor :: { exam :: String, year :: Int, areas :: Array String, language :: Maybe String } -> Aff (Array Question)
questionsFor wanted = do
  shelves <- Bank.entranceShelves
  let here = Array.filter (\shelf -> shelf.exam == wanted.exam && isNothing shelf.edition && shelf.year == wanted.year && Array.elem shelf.area wanted.areas) shelves
  found <- Array.concat <$> traverse Bank.questionsIn here
  pure (Sitting.ordered { areas: wanted.areas, language: wanted.language } found)

itemsFor :: String -> Int -> Aff (Maybe Items)
itemsFor exam year
  | exam == "enem" = hush <$> attempt (Scale.loadItems year)
  | otherwise = pure Nothing

mkSitting :: Component Props
mkSitting = component "ExamSitting" \{ desk, timer, id } -> React.do
  sitting /\ setSitting <- useState' (Nothing :: Maybe Sitting)
  ready /\ setReady <- useState' false
  loaded /\ setLoaded <- useState' { key: "", questions: [], items: Nothing }
  ask /\ setAsk <- useState' Nobody
  shown /\ setShown <- useState' 0

  let
    mock = if id == "" then Nothing else Array.find (\one -> one.id == id) desk.plan.mocks

    wanted = case mock, sitting of
      Just one, _ -> (\taken -> { exam: one.exam, year: taken.year, areas: taken.areas, language: taken.language }) <$> one.taken
      Nothing, Just now -> Just { exam: now.exam, year: now.year, areas: now.areas, language: now.language }
      _, _ -> Nothing

    keyOf w = w.exam <> ":" <> show w.year <> ":" <> show w.areas <> ":" <> fromMaybe "" w.language
    wantedKey = maybe "" keyOf wanted
    questions = if loaded.key == wantedKey then loaded.questions else []

  useEffect id do
    Sitting.load >>= setSitting
    setReady true
    setShown 0
    setAsk Nobody
    pure (pure unit)

  useEffect wantedKey do
    for_ wanted \w -> when (loaded.key /= wantedKey) do
      Api.run desk.onError (Tuple <$> questionsFor w <*> itemsFor w.exam w.year) \(Tuple found items) ->
        setLoaded { key: wantedKey, questions: found, items }
    pure (pure unit)

  useEffect (id /\ isJust loaded.items /\ Array.length questions) do
    for_ mock \one -> for_ one.taken \taken -> for_ loaded.items \items ->
      when (isNothing one.scores && not (Array.null questions)) do
        let scores = Object.fromFoldable (Array.mapMaybe (\area -> Tuple area <$> Scale.estimate items area (Sitting.responsesIn area questions taken.chosen)) taken.areas)
        unless (Object.isEmpty scores) (desk.revise \plan -> plan { mocks = map (\other -> if other.id == one.id then other { scores = Just scores } else other) plan.mocks })
    pure (pure unit)

  let
    revise change = for_ sitting \now -> do
      let after = change now
      Sitting.save after
      setSitting (Just after)

    hand now = do
      mockId <- Store.freshId
      let
        parts = Sitting.partsOf now.areas questions now.chosen
        scores = loaded.items <#> \items -> Object.fromFoldable (Array.mapMaybe (\area -> Tuple area <$> Scale.estimate items area (Sitting.responsesIn area questions now.chosen)) now.areas)
        made =
          { id: mockId
          , day: toIso desk.day
          , exam: now.exam
          , name: Sitting.titleOf { exam: now.exam, year: now.year, areas: now.areas }
          , parts
          , essay: Nothing
          , scores
          , taken: Just { year: now.year, areas: now.areas, language: now.language, chosen: now.chosen }
          }
      desk.revise \plan -> foldl (\acc q -> maybe acc (\letter -> answeredDrill desk q letter acc) (Object.lookup q.id now.chosen)) (plan { mocks = Array.snoc plan.mocks made }) questions
      void (Bank.reviseAnswers \answers -> foldl (\acc q -> maybe acc (\letter -> Bank.answered (toIso desk.day) q letter acc) (Object.lookup q.id now.chosen)) answers questions)
      Sitting.clear
      Clock.stop
      Stage.shower
      desk.touch
      navigate (Exam (Sitting mockId))

    leave = do
      Sitting.clear
      Clock.stop
      navigate (Exam Mocks)

  pure case mock, sitting of
    Just one, _ -> result one loaded.items questions shown setShown
    Nothing, Just now | id == "" -> taking { desk, timer, now, questions, revise, ask, setAsk, hand, leave }
    _, _ | not ready -> empty
    _, _ -> nothing

type Taking =
  { desk :: Desk
  , timer :: JSX
  , now :: Sitting
  , questions :: Array Question
  , revise :: (Sitting -> Sitting) -> Effect Unit
  , ask :: Ask
  , setAsk :: Ask -> Effect Unit
  , hand :: Sitting -> Effect Unit
  , leave :: Effect Unit
  }

taking :: Taking -> JSX
taking { timer, now, questions, revise, ask, setAsk, hand, leave } = R.div
  { className: "exam sitting"
  , children:
      [ R.header
          { className: "sitting-head"
          , children:
              [ R.div_
                  [ R.h1_ [ R.text (Sitting.titleOf { exam: now.exam, year: now.year, areas: now.areas }) ]
                  , R.p { className: "muted", children: [ R.text (show answeredCount <> " de " <> show total <> " respondidas" <> flaggedLine) ] }
                  ]
              , R.div { className: "sitting-meter", children: [ R.span { style: R.css { width: show (if total == 0 then 0 else answeredCount * 100 / total) <> "%" } } ] }
              ]
          }
      , timer
      , if Array.null questions then R.p { className: "muted", children: [ R.text "Carregando a prova…" ] } else body
      ]
  }
  where
  total = Array.length questions
  answeredCount = Array.length (Array.filter (\q -> Object.member q.id now.chosen) questions)
  flaggedCount = Array.length now.flagged
  flaggedLine = if flaggedCount == 0 then "" else ", " <> show flaggedCount <> " para revisar"
  at = clamp 0 (max 0 (total - 1)) now.at
  current = Array.index questions at
  blank = total - answeredCount

  go index = revise (_ { at = clamp 0 (total - 1) index })

  pick q letter = revise \s -> s { chosen = if Object.lookup q.id s.chosen == Just letter then Object.delete q.id s.chosen else Object.insert q.id letter s.chosen }

  flag q = revise \s -> s { flagged = if Array.elem q.id s.flagged then Array.delete q.id s.flagged else Array.snoc s.flagged q.id }

  markOf q letter = if Object.lookup q.id now.chosen == Just letter then Picked else Open

  body = R.div
    { className: "sitting-body"
    , children:
        [ R.div
            { className: "sitting-paper"
            , children:
                [ maybe empty (\q -> paper { question: q, markOf: markOf q, locked: false, onPick: pick q, beside: const empty, after: moves q }) current
                ]
            }
        , R.aside
            { className: "sitting-side"
            , children:
                [ R.h2_ [ R.text "Cartão-resposta" ]
                , R.ol { className: "answer-sheet", children: Array.mapWithIndex cell questions }
                , handing
                ]
            }
        ]
    }

  moves q = R.div
    { className: "sitting-moves"
    , children:
        [ R.button { type: "button", className: "quiet", disabled: at == 0, onClick: handler_ (go (at - 1)), children: [ R.text "Anterior" ] }
        , R.button
            { type: "button"
            , className: "quiet" <> if Array.elem q.id now.flagged then " is-flagged" else ""
            , onClick: handler_ (flag q)
            , children: [ R.text (if Array.elem q.id now.flagged then "Marcada para revisar" else "Revisar depois") ]
            }
        , if at + 1 < total then R.button { type: "button", className: "primary", onClick: handler_ (go (at + 1)), children: [ R.text "Próxima" ] }
          else R.button { type: "button", className: "primary", onClick: handler_ (setAsk Handing), children: [ R.text "Entregar" ] }
        ]
    }

  cell index q = R.li
    { key: q.id
    , children:
        [ R.button
            { type: "button"
            , className: joinClasses
                [ "sheet-cell"
                , if Object.member q.id now.chosen then "is-answered" else ""
                , if Array.elem q.id now.flagged then "is-flagged" else ""
                , if index == at then "is-current" else ""
                ]
            , title: "Questão " <> show q.number
            , onClick: handler_ (go index)
            , children: [ R.text (show q.number), maybe empty (\letter -> R.small_ [ R.text letter ]) (Object.lookup q.id now.chosen) ]
            }
        ]
    }

  handing = case ask of
    Handing -> R.div
      { className: "sitting-ask"
      , children:
          [ R.p_ [ R.text (if blank == 0 then "Tudo respondido. Entregar a prova?" else "Ficaram " <> show blank <> " em branco. Entregar mesmo assim?") ]
          , R.div
              { className: "essay-tools"
              , children:
                  [ R.button { type: "button", className: "primary", onClick: handler_ (hand now), children: [ R.text "Entregar" ] }
                  , R.button { type: "button", className: "quiet", onClick: handler_ (setAsk Nobody), children: [ R.text "Voltar à prova" ] }
                  ]
              }
          ]
      }
    Leaving -> R.div
      { className: "sitting-ask"
      , children:
          [ R.p_ [ R.text "Sair sem entregar apaga as respostas desta prova." ]
          , R.div
              { className: "essay-tools"
              , children:
                  [ R.button { type: "button", className: "primary", onClick: handler_ leave, children: [ R.text "Sair" ] }
                  , R.button { type: "button", className: "quiet", onClick: handler_ (setAsk Nobody), children: [ R.text "Voltar à prova" ] }
                  ]
              }
          ]
      }
    Nobody -> R.div
      { className: "essay-tools"
      , children:
          [ R.button { type: "button", className: "primary", onClick: handler_ (setAsk Handing), children: [ R.text "Entregar a prova" ] }
          , R.button { type: "button", className: "quiet", onClick: handler_ (setAsk Leaving), children: [ R.text "Desistir" ] }
          ]
      }

result :: Mock -> Maybe Items -> Array Question -> Int -> (Int -> Effect Unit) -> JSX
result mock items questions shown setShown = R.div
  { className: "exam"
  , children:
      [ R.header
          { className: "cover tone-blue"
          , children:
              [ edge
              , art "SchoolMath"
              , R.h1_ [ R.text mock.name ]
              , R.p_ [ R.text (maybe "" spoken (fromIso mock.day) <> ". " <> show hits <> " de " <> show count <> " certas" <> maybe "" (\score -> ", média " <> show score) average <> ".") ]
              ]
          }
      , strip (Sitting mock.id)
      , R.div
          { className: "sheet tone-blue"
          , children:
              [ R.ul { className: "result-areas", children: map areaCard mock.parts }
              , scaleNote
              , if Array.null questions then R.p { className: "muted", children: [ R.text "Carregando as questões…" ] } else review
              , R.p_ [ R.a { href: href (Exam Mocks), children: [ R.text "Voltar aos simulados" ] } ]
              ]
          }
      ]
  }
  where
  chosen = maybe Object.empty _.chosen mock.taken
  hits = Array.length (Array.filter (\q -> Object.lookup q.id chosen == Just q.answer) questions)
  count = Array.length questions
  average = scoreOf mock <|> (mock.scores >>= \scores -> let values = Object.values scores in if Array.null values then Nothing else Just (sum values / Array.length values))

  scoreIn area = mock.scores >>= Object.lookup area

  areaCard part = R.li
    { key: part.area
    , className: toneOf part.area
    , children:
        [ R.span { className: "result-name", children: [ R.text (nameOf part.area) ] }
        , case scoreIn part.area of
            Just score -> R.strong { className: "result-score", children: [ R.text (show score) ] }
            Nothing -> R.strong { className: "result-score", children: [ R.text (show part.right) ] }
        , R.span { className: "muted", children: [ R.text (show part.right <> " de " <> show part.total <> " certas") ] }
        , case scoreIn part.area, items of
            Just score, Just found -> bar (Scale.lowest found part.area) (Scale.highest found part.area) score
            _, _ -> bar 0 part.total part.right
        ]
    }

  bar low high value = R.span
    { className: "result-bar"
    , children: [ R.span { style: R.css { width: show (clamp 2 100 (if high <= low then 0 else (value - low) * 100 / (high - low))) <> "%" } } ]
    }

  scaleNote
    | mock.exam /= "enem" = empty
    | isJust mock.scores = R.p { className: "muted result-note", children: [ R.text "Nota estimada pela TRI com os parâmetros oficiais das questões, publicados pelo Inep. A nota real pode variar alguns pontos." ] }
    | otherwise = R.p { className: "muted result-note", children: [ R.text "Ainda não temos os parâmetros da TRI deste ano, então mostramos só os acertos." ] }

  at = clamp 0 (max 0 (count - 1)) shown
  current = Array.index questions at

  stateOf q = case Object.lookup q.id chosen of
    Nothing -> "is-blank"
    Just letter | letter == q.answer -> "is-right"
    _ -> "is-wrong"

  review = R.section_
    [ R.h2_ [ R.text "Correção" ]
    , R.ol { className: "answer-sheet is-graded", children: Array.mapWithIndex cell questions }
    , maybe empty (\q -> paper { question: q, markOf: markOf q, locked: true, onPick: const (pure unit), beside: const empty, after: after q }) current
    ]

  cell index q = R.li
    { key: q.id
    , children:
        [ R.button
            { type: "button"
            , className: joinClasses [ "sheet-cell", stateOf q, if index == at then "is-current" else "" ]
            , title: "Questão " <> show q.number
            , onClick: handler_ (setShown index)
            , children: [ R.text (show q.number) ]
            }
        ]
    }

  markOf q letter
    | letter == q.answer = Right
    | Object.lookup q.id chosen == Just letter = Wrong
    | otherwise = Faded

  after q = R.div
    { className: "question-verdict"
    , children:
        [ R.p_
            [ R.strong_ [ R.text (verdictOf q) ]
            , R.text (" O gabarito oficial é " <> q.answer <> ".")
            ]
        , R.div
            { className: "question-actions"
            , children:
                [ if at + 1 < count then R.button { type: "button", className: "primary", onClick: handler_ (setShown (at + 1)), children: [ R.text "Próxima" ] } else empty
                , foldMap (\source -> R.a { className: "question-link", href: source, target: "_blank", rel: "noreferrer", children: [ R.text "Ver na prova" ] }) q.source
                ]
            }
        ]
    }

  verdictOf q = case Object.lookup q.id chosen of
    Nothing -> "Ficou em branco."
    Just letter | letter == q.answer -> "Acertou!"
    _ -> "Errou essa."

nothing :: JSX
nothing = R.div
  { className: "exam"
  , children:
      [ strip Mocks
      , R.div
          { className: "sheet"
          , children:
              [ R.p_ [ R.text "Nenhuma prova em andamento." ]
              , R.p_ [ R.a { href: href (Exam Mocks), children: [ R.text "Escolher uma prova" ] } ]
              ]
          }
      ]
  }

nameOf :: String -> String
nameOf id = maybe "Acertos" _.name (Array.find (\area -> area.id == id) areas)

toneOf :: String -> String
toneOf id = maybe "tone-blue" _.tone (Array.find (\area -> area.id == id) areas)

joinClasses :: Array String -> String
joinClasses = Array.intercalate " " <<< Array.filter (_ /= "")
