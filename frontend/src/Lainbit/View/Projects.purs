module Lainbit.View.Projects (projects) where

import Prelude

import Data.Array as Array
import Data.Maybe (fromMaybe)
import Lainbit.Art (art, edge)
import Lainbit.Look as Look
import Lainbit.Route (Route(..), href)
import Lainbit.Types (Course(..), Roadmap, Status(..), Topic)
import Lainbit.View.Icon as Icon
import Lainbit.View.Path (bearState, trackNameOf)
import Lainbit.View.Topic (courseTopics)
import React.Basic (JSX, empty)
import React.Basic.DOM as R

projects :: Roadmap -> JSX
projects plan = R.div
  { className: "course-page projects-page"
  , children:
      [ R.header
          { className: "cover tone-sand"
          , children:
              [ edge
              , art "Software"
              , R.h1_ [ R.text "Projetos" ]
              , R.p_ [ R.text lead ]
              ]
          }
      , group "Dá para fazer agora" "As disciplinas que você está cursando ou que já estão liberadas." ready
      , group "Feitos" "Cada um destes já pode ir para o seu portfólio." done
      , if Array.null later then empty
        else R.details
          { className: "project-group is-later"
          , children:
              [ R.summary_ [ R.h2_ [ R.text ("Mais adiante (" <> show (Array.length later) <> ")") ], Icon.chevron ]
              , list later
              ]
          }
      ]
  }
  where
  own = Array.sortWith (fromMaybe top <<< _.step) (courseTopics Computing plan)
  withStatus wanted = Array.filter (\t -> Array.elem t.status wanted) own
  ready = withStatus [ Learning, Available ]
  done = withStatus [ Learned ]
  later = withStatus [ Locked ]

  lead
    | Array.null done = "Cada disciplina termina com algo para construir. Feitos, eles viram o seu portfólio."
    | otherwise = show (Array.length done) <> " de " <> show (Array.length own) <> " projetos prontos para mostrar. Cada disciplina termina com algo para construir."

  group title note topics
    | Array.null topics = empty
    | otherwise = R.section
        { className: "project-group"
        , children:
            [ R.h2_ [ R.text title ]
            , R.p { className: "project-note", children: [ R.text note ] }
            , list topics
            ]
        }

  list topics = R.ul { className: "project-list", children: map item topics }

  item :: Topic -> JSX
  item topic = R.li
    { key: topic.slug
    , className: "project " <> (Look.track topic.track).tone
    , children:
        [ R.span { className: "bear " <> bearState topic }
        , R.div_
            [ R.a { href: href (Topic topic.slug), children: [ R.strong_ [ R.text topic.title ], R.small_ [ R.text (trackNameOf plan topic) ] ] }
            , R.p_ [ R.text topic.project ]
            ]
        ]
    }
