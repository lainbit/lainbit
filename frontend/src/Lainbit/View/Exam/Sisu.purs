module Lainbit.View.Exam.Sisu (mkSisu) where

import Prelude

import Data.Array as Array
import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number.Format (fixed, toStringWith)
import Data.String (Pattern(..), split, trim)
import Data.String as String
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Art (art, edge)
import Lainbit.Dom (onEdit)
import Lainbit.Exam.Sisu (Choices, Offer, Table)
import Lainbit.Exam.Sisu as Sisu
import Lainbit.Exam.Store as Store
import Lainbit.Route (Corner(..))
import Lainbit.Search as Search
import Lainbit.View.Exam.Desk (Desk, strip)
import Lainbit.View.Icon as Icon
import React.Basic (empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffectOnce, useMemo, useState', (/\))
import React.Basic.Hooks as React

type Found = { offer :: Offer, key :: String, text :: String }

mkSisu :: Component Desk
mkSisu = component "ExamSisu" \desk -> React.do
  table /\ setTable <- useState' (Nothing :: Maybe Table)
  choices /\ setChoices <- useState' ({ targets: [], mine: Nothing } :: Choices)
  query /\ setQuery <- useState' ""
  reachable /\ setReachable <- useState' false

  useEffectOnce do
    Sisu.loadChoices >>= setChoices
    Api.run desk.onError Sisu.loadTable (setTable <<< Just)
    pure (pure unit)

  index <- useMemo (maybe "" _.edition table) \_ -> case table of
    Nothing -> []
    Just found -> map (\offer -> { offer, key: Sisu.keyOf found offer, text: Search.fold (haystack found offer) }) found.offers

  let
    fromMocks = Sisu.latestScores desk.plan
    mine = fromMaybe fromMocks choices.mine
    hasScores = Array.any (_ > 0) mine

    change next = do
      Sisu.saveChoices next
      setChoices next

    setScore position value = change choices { mine = Just (fromMaybe mine (Array.updateAt position (min 1000 value) mine)) }

    add key = change choices { targets = Array.nub (Array.snoc choices.targets key) }
    drop key = change choices { targets = Array.delete key choices.targets }

    words = Array.filter (_ /= "") (split (Pattern " ") (Search.fold (trim query)))
    matches = if Array.null words then [] else Array.filter (\one -> Array.all (\word -> String.contains (Pattern word) one.text) words) index
    shown = Array.take 40 (Array.sortBy (\a b -> compare b.offer.cutoff a.offer.cutoff) (if reachable && hasScores then Array.filter (\one -> scoreFor one.offer >= one.offer.cutoff) matches else matches))

    scoreFor offer = Sisu.weighted offer.weights mine

    targets = Array.mapMaybe (\key -> Array.find (\one -> one.key == key) index) choices.targets

    scoreField position label tone = R.label
      { key: label
      , className: "sisu-score " <> tone
      , children:
          [ R.span_ [ R.text label ]
          , R.input
              { type: "text"
              , inputMode: "numeric"
              , className: "number"
              , value: maybe "" (\value -> if value == 0 then "" else show value) (Array.index mine position)
              , placeholder: "0"
              , onChange: Store.onNumber (setScore position)
              }
          ]
      }

    scores = R.section
      { className: "sisu-mine"
      , children:
          [ R.h2_ [ R.text "Suas notas" ]
          , R.p { className: "muted", children: [ R.text (if isJust choices.mine then "Você digitou estas notas." else if hasScores then "Do seu último simulado do Enem, pela TRI. Dá para mudar." else "Faça um simulado do Enem aqui ou digite suas notas.") ] }
          , R.div
              { className: "sisu-scores"
              , children:
                  [ scoreField 0 "Linguagens" "tone-yellow"
                  , scoreField 1 "Humanas" "tone-orange"
                  , scoreField 2 "Natureza" "tone-green"
                  , scoreField 3 "Matemática" "tone-blue"
                  , scoreField 4 "Redação" "tone-coral"
                  ]
              }
          , if isJust choices.mine then R.button { type: "button", className: "quiet", onClick: handler_ (change choices { mine = Nothing }), children: [ R.text "Usar as notas dos simulados" ] } else empty
          ]
      }

    gapOf offer = scoreFor offer - offer.cutoff

    verdict offer
      | not hasScores = empty
      | not (Array.null (Sisu.misses offer mine)) = R.span { className: "sisu-gap is-short", children: [ R.text "abaixo da nota mínima" ] }
      | gapOf offer >= 0.0 = R.span { className: "sisu-gap is-over", children: [ R.text ("+" <> gap (gapOf offer)) ] }
      | otherwise = R.span { className: "sisu-gap is-short", children: [ R.text ("faltam " <> gap (-(gapOf offer))) ] }

    collegeLine offer = case table of
      Just found ->
        let
          college = Sisu.shortOf found offer
        in
          college.short <> ", " <> offer.city <> " (" <> college.state <> ")" <> (if offer.campus == "" then "" else ", " <> offer.campus)
      Nothing -> ""

    courseLine offer = offer.course <> ", " <> offer.degree <> ", " <> offer.shift

    weightsLine offer = "pesos " <> String.joinWith ", " (Array.zipWith (\name w -> name <> " " <> number w) [ "L", "H", "N", "M", "R" ] offer.weights)

    targetCard one = R.li
      { key: one.key
      , children:
          [ R.div
              { className: "sisu-target-head"
              , children:
                  [ R.div_
                      [ R.strong_ [ R.text (courseLine one.offer) ]
                      , R.span { className: "muted", children: [ R.text (collegeLine one.offer) ] }
                      ]
                  , R.button { type: "button", className: "quiet", title: "Tirar dos meus cursos", onClick: handler_ (drop one.key), children: [ Icon.close ] }
                  ]
              }
          , R.div
              { className: "sisu-compare"
              , children:
                  [ R.span_ [ R.span { className: "muted", children: [ R.text "corte " ] }, R.strong_ [ R.text (points one.offer.cutoff) ] ]
                  , if hasScores then R.span_ [ R.span { className: "muted", children: [ R.text "você " ] }, R.strong_ [ R.text (points (scoreFor one.offer)) ] ] else empty
                  , verdict one.offer
                  ]
              }
          , if hasScores then meter one.offer else empty
          , R.span { className: "muted sisu-weights", children: [ R.text (weightsLine one.offer <> ", " <> show one.offer.seats <> " vagas na ampla") ] }
          ]
      }

    meter offer =
      let
        low = offer.cutoff - 150.0
        high = offer.cutoff + 100.0
        at value = clampNumber 0.0 100.0 ((value - low) / (high - low) * 100.0)
      in
        R.div
          { className: "sisu-meter" <> if gapOf offer >= 0.0 then " is-over" else ""
          , children:
              [ R.span { className: "sisu-meter-fill", style: R.css { width: show (at (scoreFor offer)) <> "%" } }
              , R.span { className: "sisu-meter-cut", style: R.css { left: show (at offer.cutoff) <> "%" } }
              ]
          }

    resultRow one = R.li
      { key: one.key
      , children:
          [ R.div_
              [ R.strong_ [ R.text (courseLine one.offer) ]
              , R.span { className: "muted", children: [ R.text (collegeLine one.offer) ] }
              ]
          , R.span { className: "sisu-cut", children: [ R.strong_ [ R.text (points one.offer.cutoff) ], verdict one.offer ] }
          , if Array.elem one.key choices.targets then R.span { className: "muted", children: [ R.text "nos seus cursos" ] }
            else R.button { type: "button", className: "quiet", onClick: handler_ (add one.key), children: [ R.text "Adicionar" ] }
          ]
      }

    search = R.section
      { className: "sisu-search"
      , children:
          [ R.h2_ [ R.text "Procurar curso" ]
          , R.input
              { type: "search"
              , className: "sisu-query"
              , value: query
              , placeholder: "Medicina UFMG, direito são paulo, engenharia noturno..."
              , onChange: onEdit \edit -> setQuery edit.value
              }
          , if hasScores then R.button
              { type: "button"
              , className: "exam-chip" <> if reachable then " is-active" else ""
              , _aria: Object.singleton "pressed" (if reachable then "true" else "false")
              , onClick: handler_ (setReachable (not reachable))
              , children: [ R.text "Só onde eu passaria" ]
              }
            else empty
          , case table of
              Nothing -> R.p { className: "muted", children: [ R.text "Carregando os cursos…" ] }
              Just _ | Array.null words -> empty
              Just _ | Array.null shown -> R.p { className: "muted", children: [ R.text "Nenhum curso encontrado assim." ] }
              Just _ -> R.ul { className: "sisu-results", children: map resultRow shown }
          , if Array.length matches > 40 && not (Array.null words) then R.p { className: "muted", children: [ R.text ("Mostrando 40 de " <> show (Array.length matches) <> ". Escreva mais para filtrar.") ] } else empty
          ]
      }

    credit = case table of
      Just found -> R.p
        { className: "muted question-credit"
        , children:
            [ R.text ("Notas de corte da chamada regular do Sisu " <> found.edition <> ", ampla concorrência" <> (if found.cutoffKind == "official" then "" else ", pela menor nota aprovada") <> ". Fonte: ")
            , R.a { href: found.source, target: "_blank", rel: "noreferrer", children: [ R.text "dados abertos do MEC" ] }
            , R.text ". O corte muda de um ano para o outro."
            ]
        }
      Nothing -> empty

  pure $ R.div
    { className: "exam"
    , children:
        [ R.header
            { className: "cover tone-purple"
            , children:
                [ edge
                , art "Career"
                , R.h1_ [ R.text "Sisu" ]
                , R.p_ [ R.text "Compare sua nota com o corte de cada curso, já com os pesos de cada um." ]
                ]
            }
        , strip Sisu
        , R.div
            { className: "sheet tone-purple"
            , children:
                [ scores
                , if Array.null targets then empty else R.section_ [ R.h2_ [ R.text "Meus cursos" ], R.ul { className: "sisu-targets", children: map targetCard targets } ]
                , search
                , credit
                ]
            }
        ]
    }

haystack :: Table -> Offer -> String
haystack table offer = String.joinWith " " [ offer.course, offer.degree, offer.shift, college.short, college.name, college.state, offer.city, offer.campus ]
  where
  college = Sisu.shortOf table offer

points :: Number -> String
points = decimals 2

gap :: Number -> String
gap = decimals 1

decimals :: Int -> Number -> String
decimals digits value = String.replaceAll (Pattern ".") (String.Replacement ",") (toStringWith (fixed digits) value)

number :: Number -> String
number value = if toNumber (round value) == value then show (round value) else gap value

clampNumber :: Number -> Number -> Number -> Number
clampNumber low high = max low <<< min high
