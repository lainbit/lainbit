module Lainbit.View.Exam.Sisu (mkSisu) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, maximum, minimum)
import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number.Format (fixed, toStringWith)
import Data.String (Pattern(..), split)
import Data.String as String
import Foreign.Object as Object
import Lainbit.Api as Api
import Lainbit.Art (art, edge, prop)
import Lainbit.Dom (onEdit)
import Lainbit.Exam.Sisu (Choices, Offer, Table)
import Lainbit.Exam.Sisu as Sisu
import Lainbit.Exam.Store as Store
import Lainbit.Route (Corner(..))
import Lainbit.Search as Search
import Lainbit.View.Exam.Desk (Desk, andList, counted, strip)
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
    Just found -> map (\offer -> { offer, key: Sisu.keyOf found offer, text: " " <> String.joinWith " " (wordsOf (haystack found offer)) <> " " }) found.offers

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

    states = maybe [] (Array.nub <<< map (Search.fold <<< _.state) <<< _.colleges) table
    words = wordsOf query <#> \word -> " " <> word <> if Array.elem word states then " " else ""
    matches = if Array.null words then [] else Array.filter (\one -> Array.all (\word -> String.contains (Pattern word) one.text) words) index
    reached = if reachable && hasScores then Array.filter (\one -> scoreFor one.offer >= one.offer.cutoff && Array.null (Sisu.misses one.offer mine)) matches else matches
    shown = Array.take 40 (Array.sortBy (\a b -> compare b.offer.cutoff a.offer.cutoff) reached)

    scoreFor offer = Sisu.weighted offer.weights mine

    targets = Array.mapMaybe (\key -> Array.find (\one -> one.key == key) index) choices.targets

    scoreField position area = R.label
      { key: area.name
      , className: "sisu-score " <> area.tone
      , children:
          [ R.span { className: "sisu-scene", children: [ prop area.prop ] }
          , R.span { className: "sisu-area", children: [ R.text area.name ] }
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
          [ R.div
              { className: "sisu-heading"
              , children:
                  [ R.div_
                      [ R.h2_ [ R.text "Suas notas" ]
                      , R.p { className: "muted", children: [ R.text (if isJust choices.mine then "Você digitou estas notas." else if hasScores then "Do seu último simulado do Enem, pela TRI. Dá para mudar." else "Faça um simulado do Enem aqui ou digite suas notas.") ] }
                      ]
                  , if hasScores then R.p { className: "sisu-mean", children: [ R.span { className: "muted", children: [ R.text "média simples" ] }, R.strong_ [ R.text (gap (Sisu.weighted [ 1.0, 1.0, 1.0, 1.0, 1.0 ] mine)) ] ] } else empty
                  ]
              }
          , R.div { className: "sisu-scores", children: Array.mapWithIndex scoreField areas }
          , if isJust choices.mine then R.button { type: "button", className: "quiet", onClick: handler_ (change choices { mine = Nothing }), children: [ R.text "Usar as notas dos simulados" ] } else empty
          ]
      }

    gapOf offer = scoreFor offer - offer.cutoff

    verdict offer
      | not hasScores = empty
      | otherwise = case Array.mapMaybe (Array.index areas) (Sisu.misses offer mine) of
          [] | gapOf offer >= 0.0 -> pill "is-over" ("sobram " <> gap (gapOf offer))
          [] -> pill "is-short" ("faltam " <> gap (-(gapOf offer)))
          short -> pill "is-short" ("abaixo da mínima em " <> andList (map _.name short))

    pill state label = R.span { className: "sisu-gap " <> state, children: [ R.text label ] }

    collegeLine offer = case table of
      Just found ->
        let
          college = Sisu.shortOf found offer
        in
          college.short <> ", " <> offer.city <> " (" <> college.state <> ")" <> (if offer.campus == "" then "" else ", " <> offer.campus)
      Nothing -> ""

    detailLine offer = offer.degree <> ", " <> offer.shift

    targetCard one = R.li
      { key: one.key
      , children:
          [ R.div
              { className: "sisu-target-head"
              , children:
                  [ R.div
                      { className: "sisu-name"
                      , children:
                          [ R.h3_ [ R.text one.offer.course ]
                          , R.span_ [ R.text (collegeLine one.offer) ]
                          , R.span { className: "muted", children: [ R.text (detailLine one.offer <> ", " <> counted one.offer.seats "vaga" "vagas" <> " na ampla") ] }
                          ]
                      }
                  , R.button { type: "button", className: "quiet", title: "Tirar dos meus cursos", _aria: Object.singleton "label" ("Tirar " <> one.offer.course <> " dos meus cursos"), onClick: handler_ (drop one.key), children: [ Icon.close ] }
                  ]
              }
          , if hasScores then climb one.offer
            else R.p { className: "sisu-cut-alone", children: [ R.span { className: "muted", children: [ R.text "corte" ] }, R.strong_ [ R.text (points one.offer.cutoff) ] ] }
          , weights one.offer
          ]
      }

    climb offer =
      let
        low = offer.cutoff - 150.0
        at value = clampNumber 4.0 96.0 ((value - low) / 2.5)
        here = at (scoreFor offer)
        place = show here <> "%"
        isOver = gapOf offer >= 0.0 && Array.null (Sisu.misses offer mine)
      in
        R.div
          { className: "sisu-climb" <> if isOver then " is-over" else ""
          , children:
              [ R.div
                  { className: "sisu-you" <> if here > 50.0 then " is-late" else ""
                  , style: R.css { left: place }
                  , children:
                      [ R.img { src: "art/bit.webp", alt: "", draggable: false }
                      , R.span_ [ R.span { className: "muted", children: [ R.text "você" ] }, R.strong_ [ R.text (points (scoreFor offer)) ] ]
                      ]
                  }
              , R.div { className: "sisu-path", children: [ R.span { style: R.css { width: place } } ] }
              , R.div { className: "sisu-goal", style: R.css { left: show (at offer.cutoff) <> "%" }, children: [ R.span { className: "muted", children: [ R.text "corte" ] }, R.strong_ [ R.text (points offer.cutoff) ] ] }
              , verdict offer
              ]
          }

    weights offer =
      let
        most = fromMaybe 1.0 (maximum offer.weights)
      in
        R.ul
          { className: "sisu-weights"
          , children: Array.zipWith
              ( \area weight -> R.li
                  { key: area.name
                  , className: area.tone
                  , children:
                      [ R.span { className: "muted", children: [ R.text area.name ] }
                      , R.strong_ [ R.text ("peso " <> number weight) ]
                      , R.span { className: "sisu-weight", children: [ R.span { style: R.css { width: show (weight / max 1.0 most * 100.0) <> "%" } } ] }
                      ]
                  }
              )
              areas
              offer.weights
          }

    resultRow one =
      let
        isKept = Array.elem one.key choices.targets
        label = if isKept then "Tirar dos meus cursos" else "Guardar nos meus cursos"
      in
        R.li
          { key: one.key
          , children:
              [ R.div
                  { className: "sisu-name"
                  , children:
                      [ R.h3_ [ R.text one.offer.course ]
                      , R.span_ [ R.text (collegeLine one.offer) ]
                      , R.span { className: "muted", children: [ R.text (detailLine one.offer) ] }
                      ]
                  }
              , R.div
                  { className: "sisu-cut"
                  , children:
                      [ R.span_ [ R.span { className: "muted", children: [ R.text "corte" ] }, R.strong_ [ R.text (points one.offer.cutoff) ] ]
                      , verdict one.offer
                      ]
                  }
              , R.button
                  { type: "button"
                  , className: "sisu-keep" <> if isKept then " is-kept" else ""
                  , title: label
                  , _aria: Object.fromHomogeneous { label: label <> ", " <> one.offer.course, pressed: if isKept then "true" else "false" }
                  , onClick: handler_ ((if isKept then drop else add) one.key)
                  , children: [ if isKept then Icon.check else Icon.plus ]
                  }
              ]
          }

    ideas = popular <#> \course ->
      let
        cuts = Array.filter (_ > 0.0) (map _.offer.cutoff (Array.filter (\one -> one.offer.course == course) index))
      in
        R.li
          { key: course
          , children:
              [ R.button
                  { type: "button"
                  , onClick: handler_ (setQuery course)
                  , children:
                      [ R.strong_ [ R.text course ]
                      , case minimum cuts, maximum cuts of
                          Just least, Just most -> R.span { className: "muted", children: [ R.text ("corte de " <> show (round least) <> " a " <> show (round most)) ] }
                          _, _ -> empty
                      ]
                  }
              ]
          }

    search = R.section
      { className: "sisu-search"
      , children:
          [ R.h2_ [ R.text "Procurar curso" ]
          , R.label
              { className: "sisu-query"
              , children:
                  [ Icon.search
                  , R.input
                      { type: "search"
                      , value: query
                      , _aria: Object.singleton "label" "Procurar curso"
                      , placeholder: "Medicina UFMG, direito são paulo, engenharia noturno..."
                      , onChange: onEdit \edit -> setQuery edit.value
                      }
                  ]
              }
          , if hasScores && not (Array.null words) then R.button
              { type: "button"
              , className: "exam-chip" <> if reachable then " is-active" else ""
              , _aria: Object.singleton "pressed" (if reachable then "true" else "false")
              , onClick: handler_ (setReachable (not reachable))
              , children: [ R.text "Só onde eu passaria" ]
              }
            else empty
          , case table of
              Nothing -> R.p { className: "muted", children: [ R.text "Carregando os cursos…" ] }
              Just _ | Array.null words -> R.ul { className: "sisu-ideas", children: ideas }
              Just _ | Array.null shown -> R.div { className: "sisu-nothing", children: [ art "sleep", R.p { className: "muted", children: [ R.text (if Array.null matches then "Nenhum curso encontrado assim." else "Com estas notas, nenhum destes cursos ainda.") ] } ] }
              Just _ -> R.ul { className: "sisu-results", children: map resultRow shown }
          , if Array.length reached > 40 then R.p { className: "muted", children: [ R.text ("Mostrando 40 de " <> show (Array.length reached) <> ". Escreva mais para filtrar.") ] } else empty
          ]
      }

    credit = case table of
      Just found -> R.p
        { className: "muted question-credit"
        , children:
            [ R.text ("Notas de corte da chamada regular do Sisu " <> found.edition <> ", ampla concorrência" <> (if found.cutoffKind == "official" then "" else ", pela menor nota aprovada") <> ". Os números vêm dos ")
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

areas :: Array { name :: String, tone :: String, prop :: String }
areas =
  [ { name: "Linguagens", tone: "tone-yellow", prop: "Portuguese" }
  , { name: "Humanas", tone: "tone-orange", prop: "History" }
  , { name: "Natureza", tone: "tone-green", prop: "flask" }
  , { name: "Matemática", tone: "tone-blue", prop: "SchoolMath" }
  , { name: "Redação", tone: "tone-coral", prop: "Writing" }
  ]

popular :: Array String
popular = [ "Medicina", "Direito", "Psicologia", "Ciência da Computação", "Engenharia Civil", "Pedagogia" ]

wordsOf :: String -> Array String
wordsOf = Array.filter (_ /= "") <<< split (Pattern " ") <<< spaced <<< Search.fold
  where
  spaced text = foldl (\kept mark -> String.replaceAll (Pattern mark) (String.Replacement " ") kept) text [ "/", "-", "(", ")", ",", "." ]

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
