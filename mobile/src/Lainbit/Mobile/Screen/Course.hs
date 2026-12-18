module Lainbit.Mobile.Screen.Course
  ( course
  ) where

import Data.List (find)
import Data.Maybe (isNothing, mapMaybe)
import Data.Text qualified as T
import Data.Time.Calendar (addGregorianMonthsClip)
import Lainbit.Calendar (monthYearOf)
import Lainbit.Curriculum (stages, stepOf)
import Lainbit.Lessons (lessonsOf)
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Tokens
import Lainbit.Roadmap (Lesson (..), Stage (..), Status (..), Topic (..), trackName)
import Lainbit.Study qualified as Study
import Native.View

course :: Model -> View Msg
course model =
  column
    [keyed "course", padding 0 0 120 0]
    [ cover
        green
        (Just "art/Algorithms.webp")
        30
        142
        []
        [ headline green "Computação"
        , lead green welcome
        , actions hero
        ]
    , paceCard model
    , column
        [ keyed "stages"
        , margin 8 20 0 20
        , unclip
        ]
        (zipWith3 (chapter model) [1 ..] stages states)
    , prose [keyed "more", margin 4 20 0 20] 4.2 more
    ]
  where
    states = chapterStates model
    learned = length (filter ((== Learned) . statusOf model) pathTopics)
    total = length pathTopics
    welcome
      | learned == 0 =
          "Um curso completo para estudar sozinho: "
            <> number total
            <> " disciplinas em "
            <> number (length stages)
            <> " semestres, cada uma com aulas inteiras de universidade, de graça. Nunca programou? Comece pela primeira."
      | learned == total =
          "Você terminou os "
            <> number (length stages)
            <> " semestres. Agora é escolher as optativas e aprofundar."
      | otherwise = case [(index, stage) | (index, stage, Current) <- zip3 [1 :: Int ..] stages states] of
          (index, stage) : _ ->
            "Você está no "
              <> number index
              <> "º semestre, "
              <> stage.name
              <> ". "
              <> number learned
              <> " de "
              <> number total
              <> " disciplinas concluídas."
          [] -> number learned <> " de " <> number total <> " disciplinas concluídas."
    hero = case nextOnPath model of
      Nothing -> []
      Just topic -> case nextLesson model topic of
        Just (n, lesson) ->
          [ primary
              green
              "watch"
              True
              ("Assistir a aula " <> number n <> " de " <> topic.title)
              Nothing
              (Visit lesson.url)
          , plain "Ver a disciplina" (Go (Discipline topic.slug))
          ]
        Nothing ->
          [resume green model topic]
    electives = length [t | t <- concatMap Study.topicsOf computing, isNothing (stepOf t.slug)]
    soft = [ink muted] <> copyText
    strongLink msg = [ink foreground, onTap msg] <> actionText
    more =
      [ Words
          soft
          ("Além do curso, há " <> number electives <> " disciplinas optativas para quando der vontade.")
      , Words (strongLink (Go (Areas Nothing))) "Ver todas as áreas"
      , Words soft "ou"
      , Words (strongLink (Go Projects)) "escolher um projeto"
      , Words soft "."
      ]

data Phase = Complete | Current | Ahead
  deriving stock (Eq)

chapterStates :: Model -> [Phase]
chapterStates model = go False (map finished stages)
  where
    finished stage =
      let topics = mapMaybe Study.topicAt stage.slugs
       in not (null topics) && all ((== Learned) . statusOf model) topics
    go _ [] = []
    go seen (done : rest)
      | done = Complete : go seen rest
      | seen = Ahead : go seen rest
      | otherwise = Current : go True rest

paceCard :: Model -> View Msg
paceCard model =
  column
    [keyed "pace", margin 0 20 40 20, padding 16 20 16 20, corner radius.bar, fill panel]
    ( prose
        [keyed "pace-text"]
        4.2
        [ Words plainText ("Faltam " <> number hours <> " h de aula. Estudando")
        , Chip trigger
        , Words plainText (", você termina o curso em " <> finish <> ".")
        ]
        : [options | model.choosing == Just PaceChoice]
    )
  where
    plainText = [ink foreground] <> copyText <> [leading 30.4]
    remaining =
      sum
        [ lesson.minutes
        | topic <- pathTopics
        , statusOf model topic /= Learned
        , lesson <- lessonsOf topic.slug
        , not (watched model lesson)
        ]
    hours = (remaining + 30) `div` 60
    weeks = ceiling (fromIntegral remaining / fromIntegral (model.pace * 60) :: Double) :: Int
    ahead = round (fromIntegral weeks * 7 / 30.44 :: Double) :: Integer
    finish = monthYearOf (addGregorianMonthsClip ahead model.today)
    trigger =
      stack
        [keyed "pace-choice", height 30.4]
        [ row
            [ keyed "trigger"
            , place Start Middle
            , padding 2 8 2 10
            , corner radius.menu
            , fill raised
            , gap 4
            , onTap (Choose PaceChoice)
            ]
            [ label
                ([keyed "label", ink foreground] <> body 700 15 <> [leading 21])
                (number model.pace <> " h por semana")
            , icon "chevron-down" 16 foreground [keyed "chevron", alpha 0.75]
            ]
        ]
    options =
      column
        [keyed "pace-options", margin 10 0 0 0, pad 6, corner radius.bar, fill raised, gap 2]
        [ label
            ( [ keyed (number h)
              , padding 8 12 8 12
              , corner radius.control
              , onTap (Pace h)
              , ink (if h == model.pace then accent else foreground)
              ]
                <> entryText
                <> [leading 21]
            )
            (number h <> " h por semana")
        | h <- [2, 3, 5, 8, 12, 20]
        ]

chapter :: Model -> Int -> Stage -> Phase -> View Msg
chapter model index stage phase =
  stack
    [keyed ("stage-" <> number index), wide, unclip]
    ( [ column
          [ keyed "rail"
          , width 3
          , tall
          , margin 40 0 4 19
          , corner 2
          , fill (if phase == Complete then green.tone else line)
          ]
          []
      | index < length stages
      ]
        <> [ row
               [keyed "stage-row", wide, padding 0 0 44 0, gap 14, unclip]
               [ badge
               , column
                   [keyed "stage-body", grow, padding 4 0 0 0, place Start Start]
                   [ row
                       [keyed "head", wide]
                       [ column
                           [keyed "names", grow, margin 5 0 0 0, place Start Start]
                           [ label
                               ( [ keyed "semester"
                                 , ink muted
                                 , leading 13
                                 , tracking 0.06
                                 , margin 0 0 4 0
                                 ]
                                   <> display 700 13
                               )
                               (T.toUpper (number index <> "º semestre"))
                           , label
                               ( [ keyed "name"
                                 , balance
                                 , ink (if phase == Ahead then faded foreground 0.78 else foreground)
                                 , leading 24.15
                                 , tracking (-0.02)
                                 ]
                                   <> display 800 21
                               )
                               stage.name
                           ]
                       , label
                           ( [ keyed "count"
                             , ink muted
                             , place Start Start
                             , margin 0 0 0 14
                             ]
                               <> controlText
                           )
                           (number learned <> " de " <> number (length topics) <> lectureTime (sum (map minutesOf topics)))
                       ]
                   , label
                       ( [ keyed "summary"
                         , ink muted
                         , margin 8 0 16 0
                         ]
                           <> copyText
                           <> [leading 24]
                       )
                       stage.summary
                   , column [keyed "topics", gap 8] (map (topicRow model) topics)
                   ]
               ]
           ]
    )
  where
    topics = mapMaybe Study.topicAt stage.slugs
    learned = length (filter ((== Learned) . statusOf model) topics)
    badge =
      stack
        [keyed "number", width 40, height 40, unclip, place Start Start]
        ( [ column
              ( circle 52
                  <> [ keyed "halo"
                     , fill (faded green.tone 0.22)
                     , margin (-6) 0 0 (-6)
                     ]
              )
              []
          | phase == Current
          ]
            <> [ case phase of
                   Complete ->
                     stack
                       ( circle 40
                           <> [ keyed "disc"
                              , fill (mix green.tone panel 0.24)
                              ]
                       )
                       [icon "check-bold" 26 green.tone [place Middle Middle]]
                   _ ->
                     button
                       ( circle 40
                           <> [keyed "digit"]
                           <> [leading 18]
                           <> display 800 18
                           <> if phase == Current then [fill green.tone, ink darkInk] else [fill panel, ink muted]
                       )
                       (number index)
               ]
        )

topicRow :: Model -> Topic -> View Msg
topicRow model topic =
  row
    [ keyed topic.slug
    , padding 6 14 6 6
    , gap 14
    , corner radius.card
    , onTap (Go (Discipline topic.slug))
    ]
    [ thumb [alpha (if locked then 0.55 else 1)] hue topic.track 64 52
    , column
        [keyed "names", grow, gap 3]
        [ label
            ( [ keyed "title"
              , ink foreground
              , alpha (if locked then 0.55 else 1)
              ]
                <> body 700 16
                <> [leading 20]
            )
            topic.title
        , label ([keyed "meta", ink muted, single] <> body 400 13.5) meta
        ]
    , bear status hue []
    ]
  where
    hue = toneOf topic.track
    status = statusOf model topic
    locked = status == Locked
    meta = trackName topic.track <> lectureTime (minutesOf topic) <> ", " <> state
    state = case status of
      Learned -> "aprendido"
      Learning -> "estudando"
      Available -> "liberado"
      Locked ->
        maybe
          "mais adiante"
          (\t -> "depois de " <> t.title)
          (find ((/= Learned) . statusOf model) (Study.before topic))
