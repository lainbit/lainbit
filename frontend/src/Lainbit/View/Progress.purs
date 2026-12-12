module Lainbit.View.Progress (mkProgress) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Lainbit.Api as Api
import Lainbit.Art (art, edge)
import Lainbit.Look as Look
import Lainbit.Types (Course(..), DayCount, Stats, Track, courseName)
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.Hooks (Component, component, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React

mkProgress :: Component { onError :: String -> Effect Unit }
mkProgress = component "Progress" \{ onError } -> React.do
  loaded /\ setLoaded <- useState' Nothing

  useEffectOnce do
    Api.run onError Api.stats (setLoaded <<< Just)
    pure (pure unit)

  pure case loaded of
    Nothing -> R.p { className: "muted", children: [ R.text "Carregando..." ] }
    Just stats -> view stats

view :: Stats -> JSX
view stats = R.div
  { className: "progress"
  , children:
      [ R.header
          { className: "cover tone-orange"
          , children:
              [ edge
              , art "flame"
              , R.h1_ [ R.text (streakTitle stats.streak) ]
              , R.p_ [ R.text ("Nível " <> show stats.level <> ". Faltam " <> show (stats.levelEnd - stats.xp) <> " XP para o próximo.") ]
              ]
          }
      , R.div { className: "course", children: [ R.div { className: "heatmap", children: map cell stats.heatmap } ] }
      , courseTracks Computing
      , courseTracks Enem
      ]
  }
  where
  courseTracks course = R.section
    { className: "course"
    , children: [ R.h2_ [ R.text (courseName course) ] ] <> map trackRow (Array.filter (\t -> t.course == course) stats.tracks)
    }

streakTitle :: Int -> String
streakTitle = case _ of
  0 -> "Comece hoje"
  1 -> "1 dia seguido"
  days -> show days <> " dias seguidos"

cell :: DayCount -> JSX
cell d = R.div { className: "cell heat-" <> show heat, title: d.day <> ": " <> amount }
  where
  amount = case d.count of
    0 -> "sem atividade"
    1 -> "1 atividade"
    n -> show n <> " atividades"
  heat
    | d.count == 0 = 0
    | d.count < 3 = 1
    | d.count < 8 = 2
    | d.count < 20 = 3
    | otherwise = 4

trackRow :: Track -> JSX
trackRow t = R.div
  { key: t.track
  , className: "track-row " <> (Look.track t.track).tone
  , children:
      [ R.span_ [ R.text t.name ]
      , R.span
          { className: "segments"
          , role: "img"
          , title: amount
          , children: map segment (Array.range 1 t.total)
          }
      ]
  }
  where
  amount = show t.learned <> " de " <> show t.total
  segment n = R.span { className: if n <= t.learned then "segment is-filled" else "segment", children: [] }
