module Lainbit.Mobile.Screen.Areas
  ( areas
  ) where

import Control.Applicative ((<|>))
import Data.List (intercalate)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Lainbit.Curriculum (stepOf)
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Screen.Parts (Place (..), partList)
import Lainbit.Mobile.Tokens
import Lainbit.Roadmap (Status (..), Topic (..), Track (..), trackName)
import Lainbit.Study qualified as Study
import Native.View

areas :: Model -> Maybe Track -> View Msg
areas model wanted =
  column
    [keyed "areas", padding 0 0 120 0]
    ( [ cover
          green
          (Just "art/Foundations.webp")
          30
          152
          []
          [ headline green "Áreas"
          , lead green intro
          , actions start
          ]
      , slide
          [keyed "chips", wide, margin 0 0 20 0]
          (row [keyed "chip-row", padding 2 20 6 20, gap 8] (map chip computing))
      , areaCard model chosen
      ]
        <> [unfolding model topic | Just topic <- [model.unfolded >>= Study.topicAt]]
    )
  where
    chosen = fromMaybe Foundations (wanted <|> ((.track) <$> nextOnPath model))
    intro =
      "A computação inteira em "
        <> number (length computing)
        <> " áreas. Os números são a ordem do curso; as optativas esperam até dar vontade."
    start = case nextOnPath model of
      Nothing -> []
      Just topic ->
        [resume green model topic]
    chip track =
      let hue = toneOf track
          topics = Study.topicsOf track
          learned = length (filter ((== Learned) . statusOf model) topics)
          share = fromIntegral (learned * 100 `div` max 1 (length topics)) / 100 :: Double
          picked = track == chosen
       in row
            ( [ keyed (trackKey track)
              , width 176
              , height 62
              , padding 8 12 8 8
              , corner radius.card
              , gap 12
              , fill (if picked then raised else panel)
              , onTap (Go (Areas (Just track)))
              ]
                <> [stroke 2 hue.tone | picked]
            )
            [ stack
                [ keyed "tile"
                , width 46
                , height 46
                , corner radius.control
                , fill (faded hue.tone 0.22)
                ]
                [image [keyed "art", width 40, height 40, contain, place Middle Middle] (art track)]
            , column
                [keyed "text", grow, gap 3]
                [ label
                    ( [ keyed "name"
                      , ink foreground
                      , single
                      ]
                        <> body 650 14
                        <> [leading 16.8]
                    )
                    (trackName track)
                , label
                    ([keyed "count", ink muted] <> body 400 12)
                    (number learned <> " de " <> number (length topics))
                , stack
                    [keyed "bar", wide, height 4, corner 2, fill (faded foreground 0.12)]
                    [ column
                        [ keyed "done"
                        , width (max 0.01 (98 * share))
                        , height 4
                        , corner 2
                        , fill hue.tone
                        , alpha (if share > 0 then 1 else 0)
                        ]
                        []
                    ]
                ]
            ]

areaCard :: Model -> Track -> View Msg
areaCard model track =
  stack
    [keyed ("area-" <> trackKey track), margin 0 20 0 20, corner radius.sheet, fill hue.air]
    [ image [keyed "land", wide, tall, filled] ("scenery/" <> hue.scene <> "-small.webp")
    , image
        [ keyed "art"
        , width 112
        , height 94
        , contain
        , place End Start
        , margin 14 14 0 0
        ]
        (art track)
    , column
        [keyed "inside", wide, padding 24 0 8 0, unclip]
        ( [ column
              [keyed "header", padding 0 132 0 20]
              ( flow
                  [keyed "titles", margin 0 (-12) (-2) 0]
                  [ label
                      ( [ keyed "name"
                        , balance
                        , ink hue.front
                        , leading 28.6
                        , tracking (-0.02)
                        , margin 0 12 2 0
                        ]
                          <> display 800 26
                      )
                      (trackName track)
                  , label ([keyed "count", ink hue.front, margin 0 12 2 0] <> actionText) counted
                  ]
                  : [teacherChoice | not (null teachers)]
              )
          ]
            <> [teacherOptions | isOpen]
            <> [ stack
                   [ keyed "path"
                   , wide
                   , height (fromIntegral (length stops) * 102)
                   , margin 18 0 0 0
                   , padding 0 0 0 8
                   , unclip
                   ]
                   ( image
                       [ keyed "dots"
                       , width 150
                       , height (fromIntegral (length stops) * 102 + 20)
                       , margin (-10) 0 0 (-10)
                       ]
                       ("path/down-" <> number (max 1 (min 12 (length stops))) <> ".png")
                       : zipWith stop [0 :: Int ..] stops
                   )
               ]
        )
    ]
  where
    hue = toneOf track
    stops = Study.topicsOf track
    teachers = Study.teachersOf track
    preferred = Map.lookup (trackKey track) model.teachers
    essential = length [t | t <- stops, isJust (stepOf t.slug)]
    optional = length stops - essential
    learned = length (filter ((== Learned) . statusOf model) stops)
    plural n one many = number n <> " " <> (if n == 1 then one else many)
    counted
      | learned > 0 = number learned <> " de " <> number (length stops) <> " aprendidos"
      | essential == 0 = plural optional "disciplina optativa" "disciplinas optativas"
      | optional == 0 = plural essential "disciplina" "disciplinas"
      | otherwise =
          plural essential "disciplina" "disciplinas" <> ", " <> plural optional "optativa" "optativas"
    isOpen = model.choosing == Just (TeacherChoice track)
    teacherChoice =
      row
        ( [ keyed "teacher"
          , hug
          , padding 6 8 6 12
          , corner radius.control
          , gap 4
          , margin 0 0 0 (-12)
          , onTap (Choose (TeacherChoice track))
          ]
            <> [fill (faded darkInk 0.14) | isOpen]
        )
        [ label
            ( [ keyed "label"
              , ink hue.front
              , single
              ]
                <> controlText
                <> [leading 21]
            )
            (fromMaybe "Qualquer professor" preferred)
        , icon "chevron-down" 16 hue.front [keyed "chevron", alpha 0.75]
        ]
    teacherOptions =
      column
        [keyed "teacher-options", margin 8 20 0 20, pad 6, corner radius.bar, fill raised, gap 2]
        [ label
            ( [ keyed (fromMaybe "" choice)
              , padding 8 12 8 12
              , corner radius.control
              , onTap (Prefer track choice)
              , ink (if choice == preferred then accent else foreground)
              ]
                <> entryText
                <> [leading 21]
            )
            (fromMaybe "Qualquer professor" choice)
        | choice <- Nothing : map Just teachers
        ]
    stop index topic =
      let status = statusOf model topic
          done = Study.goalsDone model.progress topic
          goals = length topic.goals
          share
            | status == Learned = 1
            | otherwise = fromIntegral (Set.size done) / fromIntegral (max 1 goals) :: Double
          side = if even index then 2 else 40
          hueTone = hue.tone
          learnedHere = status == Learned
          shown = model.unfolded == Just topic.slug
          bearColor
            | learnedHere = darkInk
            | status == Locked = mix hueTone darkInk 0.42
            | otherwise = hueTone
          dimmed = status == Locked && not shown
          nameInk
            | shown = bg
            | dimmed = muted
            | otherwise = foreground
          note
            | isJust (stepOf topic.slug) && Set.size done > 0 && not learnedHere =
                Just (number (Set.size done) <> " de " <> number goals)
            | isJust (stepOf topic.slug) = Nothing
            | otherwise = Just "optativa"
       in row
            [ keyed topic.slug
            , place Start Start
            , margin (fromIntegral index * 102 + 15) 0 0 side
            , gap 10
            , unclip
            , onTap (Unfold topic.slug)
            ]
            [ stack
                [keyed "mark", width 72, height 72, unclip]
                ( [ column
                      ( circle 72
                          <> [ keyed "lip"
                             , fill (if learnedHere then mix hueTone darkInk 0.6 else rgb 0x0c0a12)
                             , margin 5 0 0 0
                             ]
                      )
                      []
                  , if learnedHere
                      then column (circle 72 <> [keyed "ring", fill hueTone]) []
                      else
                        column
                          [ keyed "ring"
                          , width 72
                          , height 72
                          , sweep hueTone (rgb 0x35304a) share
                          ]
                          []
                  ]
                    <> [ column
                           ( circle 60.5
                               <> [ keyed "disc"
                                  , fill darkInk
                                  , place Middle Middle
                                  ]
                           )
                           []
                       | not learnedHere
                       ]
                    <> [mask "bear" 38 bearColor [keyed "bear", place Middle Middle]]
                    <> [ button
                           ( [ keyed "step"
                             , height 26
                             , if n < 10 then width 26 else hug
                             , padding 0 6 0 6
                             , corner 13
                             , fill paper
                             , ink darkInk
                             , margin (-5) 0 0 (-5)
                             ]
                               <> body 800 14
                               <> [leading 26]
                           )
                           (number n)
                       | Just n <- [stepOf topic.slug]
                       ]
                    <> [ stack
                           ( circle 26
                               <> [ keyed "check"
                                  , fill darkInk
                                  , place End End
                                  , margin 0 (-4) (-2) 0
                                  ]
                           )
                           [icon "check-heavy" 14 paper [place Middle Middle]]
                       | learnedHere
                       ]
                    <> [ image
                           [ keyed "bit"
                           , width 78
                           , height 81
                           , contain
                           , margin (-43) 0 0 (-3)
                           ]
                           "art/bit.webp"
                       | status == Learning
                       ]
                )
            , column
                [ keyed "pill"
                , padding 6 12 6 12
                , corner radius.control
                , fill (if shown then foreground else faded bg 0.88)
                ]
                ( label
                    ( [ keyed "name"
                      , balance
                      , ink nameInk
                      , limit 166
                      ]
                        <> body (if dimmed then 500 else 600) 14.5
                        <> [leading 18.125]
                    )
                    topic.title
                    : [ label
                          ( [ keyed "note"
                            , ink muted
                            , limit 166
                            ]
                              <> body 500 13
                          )
                          n
                      | Just n <- [note]
                      ]
                )
            ]

unfolding :: Model -> Topic -> View Msg
unfolding model topic =
  column
    [ keyed ("unfolded-" <> topic.slug)
    , margin 26 20 0 20
    , padding 20 18 24 18
    , corner radius.sheet
    , fill (mix hue.tone bg 0.09)
    , gap 26
    , reveal
    ]
    [ flow
        [keyed "header", margin 0 (-18) (-6) 0]
        ( [ label
              ( [ keyed "title"
                , grow
                , balance
                , ink foreground
                , leading 28.8
                , tracking (-0.025)
                , apart
                ]
                  <> display 700 24
              )
              topic.title
          , button
              ( [ keyed "open"
                , padding 11 20 11 20
                , corner radius.card
                , fill raised
                , ink foreground
                , apart
                , onTap (Go (Discipline topic.slug))
                ]
                  <> actionText
              )
              "Abrir com notas"
          , stack
              [ keyed "close"
              , width 38
              , height 38
              , apart
              , onTap (Unfold topic.slug)
              ]
              [icon "close" 20 muted [place Middle Middle]]
          , label ([keyed "summary", wide, ink muted, apart] <> copyText) topic.summary
          ]
            <> [prose [keyed "before", wide, apart] 4.2 (easier missing) | not (null missing)]
        )
    , partList Unfolded model topic
    ]
  where
    hue = toneOf topic.track
    apart = margin 0 18 6 0
    missing = filter ((/= Learned) . statusOf model) (Study.before topic)
    quietly = [ink muted] <> copyText
    linked other =
      Chip
        ( label
            ( [ keyed other.slug
              , ink foreground
              , underline
              , onTap (Go (Discipline other.slug))
              ]
                <> copyText
            )
            other.title
        )
    easier others =
      Words quietly "Fica mais fácil depois de"
        : intercalate [Words quietly ","] (map (pure . linked) others)
