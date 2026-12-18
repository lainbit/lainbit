module Lainbit.Mobile.Screen.Projects
  ( projects
  ) where

import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Lainbit.Curriculum (stepOf)
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Tokens
import Lainbit.Roadmap (Status (..), Topic (..), trackName)
import Lainbit.Study qualified as Study
import Native.View

projects :: Model -> View Msg
projects model =
  column
    [keyed "projects", padding 0 0 120 0]
    ( [cover sand (Just "art/Software.webp") 30 142 [] [headline sand "Projetos", lead sand summary]]
        <> group "Dá para fazer agora" "As disciplinas que você está cursando ou que já estão liberadas." ready
        <> group "Feitos" "Cada um destes já pode ir para o seu portfólio." done
        <> [later | not (null locked)]
    )
  where
    own = sortOn (fromMaybe maxBound . stepOf . (.slug)) (concatMap Study.topicsOf computing)
    having statuses = filter ((`elem` statuses) . statusOf model) own
    ready = having [Learning, Available]
    done = having [Learned]
    locked = having [Locked]
    closing = "Cada disciplina termina com algo para construir."
    summary
      | null done = closing <> " Feitos, eles viram o seu portfólio."
      | otherwise =
          number (length done)
            <> " de "
            <> number (length own)
            <> " projetos prontos para mostrar. "
            <> closing
    group title note topics =
      [ column
          [keyed title, margin 0 20 44 20]
          [ label
              ( [ keyed "title"
                , balance
                , ink foreground
                , leading 29.9
                , tracking (-0.02)
                ]
                  <> display 800 26
              )
              title
          , label ([keyed "note", ink muted, margin 6 0 18 0] <> copyText) note
          , listing model topics
          ]
      | not (null topics)
      ]
    later =
      column
        [keyed "later", margin 0 20 44 20, gap 16]
        ( row
            [keyed "summary", hug, gap 6, onTap ToggleLater]
            [ label
                ( [ keyed "title"
                  , ink muted
                  , leading 26.8
                  , tracking (-0.02)
                  ]
                    <> display 800 21
                )
                ("Mais adiante (" <> number (length locked) <> ")")
            , icon (if model.later then "chevron-down" else "chevron-right") 16 muted [keyed "chevron"]
            ]
            : [listing model locked | model.later]
        )

listing :: Model -> [Topic] -> View Msg
listing model topics = column [keyed "list", gap 6] (map (project model) topics)

project :: Model -> Topic -> View Msg
project model topic =
  row
    [keyed topic.slug, padding 12 0 12 0, gap 14]
    [ bear (statusOf model topic) (toneOf topic.track) [place Start Start, margin 1 0 0 0]
    , column
        [keyed "text", grow, gap 2]
        [ flow
            [keyed "names", margin 0 (-10) 0 0, onTap (Go (Discipline topic.slug))]
            [ named "title" 0 ([ink foreground] <> body 650 16) topic.title
            , named "track" 3 ([ink muted] <> body 400 13.5) (trackName topic.track)
            ]
        , label
            ( [ keyed "brief"
              , ink (faded foreground 0.82)
              ]
                <> copyText
                <> [leading 24]
            )
            topic.project
        ]
    ]
  where
    named :: Text -> Double -> [Attr Msg] -> Text -> View Msg
    named name drop' look = label ([keyed name, margin drop' 10 2 0] <> look)
