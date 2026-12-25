module Lainbit.Mobile.Screen.Start
  ( start
  ) where

import Data.Maybe (isJust)
import Data.Text (Text)
import Lainbit.Exam (Plan (..))
import Lainbit.Mobile.Lessons (isStudying, studiesOf)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Screen.Exam.Desk (opening)
import Lainbit.Mobile.Studies (Studies (..), offered)
import Lainbit.Mobile.Tokens
import Lainbit.Roadmap (Course (..), Track (Core))
import Native.View

start :: Model -> View Msg
start model =
  column
    [keyed "start", padding 0 0 60 0]
    [ opening
        green
        (drawing "bit")
        Nothing
        "Vamos começar"
        "Me conta o que você está estudando que eu organizo o resto. Se quiser só anotar, tudo bem também, é só pular."
        []
    , column
        [keyed "sheet", margin 0 gutter 0 gutter]
        [ label ([keyed "question", ink foreground] <> headingText) "O que você está estudando?"
        , label
            ([keyed "note", ink muted, margin 12 0 14 0] <> asideText)
            "Pode marcar mais de um. Dá pra mudar depois."
        , column [keyed "choices", gap 14] (map (choice model) offered)
        , flow
            [keyed "tools", margin 48 (-12) (-12) 0, gap 12]
            [ button
                ( [ keyed "continue"
                  , padding 11 20 11 20
                  , corner radius.card
                  , fill accent
                  , ink darkInk
                  , onTap (Embark (destination model))
                  ]
                    <> actionText
                )
                "Continuar"
            , button
                ( [keyed "skip", padding 12 0 12 0, ink muted, onTap (Embark Journal)]
                    <> entryText
                )
                "Agora não, só quero anotar"
            ]
        ]
    ]

destination :: Model -> Screen
destination model
  | (studiesOf model).courses == [Computing] = Course
  | isJust model.exam.started = Journal
  | (studiesOf model).courses == [CivilService] = Careers Core
  | otherwise = Vestibular Setup

choice :: Model -> Course -> View Msg
choice model course =
  stack
    ( [keyed name, wide, corner radius.sheet, fill raised, onTap (Pursue course)]
        <> [stroke 3 hue.tone | isChosen]
    )
    ( [ column
          [keyed "inside", wide]
          [ stack
              [keyed "scenery", wide, height 150, fill hue.air, alpha (if isChosen then 1 else 0.55)]
              [ image [keyed "scene", wide, tall, filledAt 0.5 0.65] ("scenery/" <> hue.scene <> "-thumb.webp")
              , image [keyed "art", width 172, height 172, contain, place Middle End, margin 0 0 (-10) 0] picture
              ]
          , column
              [keyed "words", padding 18 22 22 22, gap 5]
              [ label ([keyed "name", ink foreground, leading 25.2] <> display 650 21) name
              , label
                  ( [keyed "hint", ink (mix foreground raised 0.78), limit 300]
                      <> body 450 15
                      <> [leading 21]
                  )
                  promise
              ]
          ]
      ]
        <> [ stack
               (circle 30 <> [keyed "check", place End Start, margin 16 16 0 0, fill paper])
               [icon "check-bold" 17 darkInk [keyed "icon", place Middle Middle]]
           | isChosen
           ]
    )
  where
    isChosen = isStudying model course
    (name, promise, hue, picture) = faceOf course

faceOf :: Course -> (Text, Text, Tone, Text)
faceOf = \case
  Computing ->
    ( "Computação"
    , "Tudo de uma faculdade de computação, em cursos gratuitos"
    , purple
    , drawing "Algorithms"
    )
  CivilService ->
    ( "Concursos"
    , "As básicas de todo edital e as disciplinas de cada carreira, em cursos gratuitos"
    , blue
    , drawing "CivilService"
    )
  Enem ->
    ( "Vestibular"
    , "Enem, Fuvest e outras provas, com um pouquinho por dia"
    , orange
    , drawing "flame"
    )
