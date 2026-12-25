module Lainbit.Mobile.Screen.Exam.Questions
  ( questions
  , topicMenu
  ) where

import Data.List (nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Exam (Board, examName)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Menu
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces (gridOf)
import Lainbit.Mobile.Practice
import Lainbit.Mobile.Screen.Exam.Desk
import Lainbit.Mobile.Screen.Exam.Sheet (placeOf)
import Lainbit.Mobile.Screen.Quiz
import Lainbit.Mobile.Tokens
import Lainbit.Questions hiding (placeOf)
import Lainbit.Roadmap (Slug, Topic (..), Track (..))
import Lainbit.Search (simplify)
import Lainbit.Study qualified as Study
import Lainbit.Training
import Native.Runtime (Window (..))
import Native.View

questions :: Model -> View Msg
questions model =
  column
    [keyed "exam-questions", padding 0 0 120 0]
    [ opening lime (drawing "sheet") Nothing "Questões" "Escolha uma disciplina e responda." []
    , strip Questions
    , column
        [keyed "sheet", margin 0 gutter 0 gutter]
        ( [boardTabs hue practice board | length (boards practice) > 1]
            <> [missedToggle practice missed | missed > 0 || focus == OnMissed]
            <> [ column [keyed "subjects"] [gridOf 5 6 6 (map (subjectTile model focus) (subjects board))]
               , column
                   [keyed "head", margin 24 0 0 0, gap 12]
                   (heading model : [bears room hue now | Just now <- [practice.ongoing], not (null now.picks)])
               ]
            <> foldMap (stage model hue) practice.ongoing
        )
    ]
  where
    practice = model.practice
    board = here model.exam practice
    focus = focusOf practice
    missed = length (missedHere model.exam practice)
    hue = maybe yellow (fst . lookFor) (subjectHere practice)
    room = model.window.across - 2 * gutter

titleOf :: Slug -> Text
titleOf slug = maybe slug (.title) (Study.topicAt slug)

lookFor :: Subject -> (Tone, Text)
lookFor = \case
  Subject _ (Just English) -> (coral, "Career")
  Subject _ (Just Spanish) -> (orange, "pencil")
  Subject track _ -> (hueOf track, T.pack (show track))
  where
    hueOf = \case
      History -> sand
      Geography -> lime
      track -> toneOf track

boardTabs :: Tone -> Practice -> Board -> View Msg
boardTabs hue practice board = row [keyed "boards", gap 8, margin 0 0 16 0] (map tab (boards practice))
  where
    tab one =
      stack
        [ keyed (examName one)
        , grow
        , height 44
        , corner 14
        , fill (if one == board then hue.tone else panel)
        , onTap (Train (OnBoard one))
        ]
        [ label
            ( [keyed "name", hug, single, place Middle Middle, ink (if one == board then darkInk else foreground)]
                <> actionText
            )
            (examName one)
        ]

missedToggle :: Practice -> Int -> View Msg
missedToggle practice missed =
  row
    ( [ keyed "missed"
      , hug
      , height 44
      , margin (-4) 0 16 0
      , padding 0 10 0 4
      , gap 10
      , corner 14
      , onTap (Train (Focusing (if isActive then OnSubject practice.subject else OnMissed)))
      ]
        <> [fill danger | isActive]
    )
    [ label
        ([keyed "name", single, ink (if isActive then darkInk else foreground)] <> actionText)
        "Refazer erradas"
    , label
        ( [ keyed "count"
          , hug
          , least 26
          , padding 2 9 2 9
          , corner 13
          , centered
          , fill (if isActive then darkInk else danger)
          , ink (if isActive then danger else darkInk)
          ]
            <> body 700 14
        )
        (number missed)
    ]
  where
    isActive = focusOf practice == OnMissed

subjectTile :: Model -> Focus -> Subject -> View Msg
subjectTile model focus subject =
  column
    [ keyed (subjectName subject)
    , grow
    , tall
    , padding 8 0 8 0
    , gap 6
    , corner radius.bar
    , fill (if isHere then hue.tone else panel)
    , onTap (Train (Focusing (OnSubject subject)))
    ]
    [ image [keyed "prop", width 34, height 34, contain, place Middle Start] ("props/" <> prop <> ".webp")
    , stack
        [keyed "words", wide, grow]
        [ label
            ( [keyed "name", hug, centered, place Middle Middle, ink (if isHere then darkInk else foreground)]
                <> body 600 points
                <> [leading (points * 1.2)]
            )
            (subjectName subject)
        ]
    ]
  where
    (hue, prop) = lookFor subject
    isHere = subjectOf focus == Just subject
    points = min 11.5 (11.5 * (model.window.across - 64) / 330)

heading :: Model -> View Msg
heading model = case subjectHere practice of
  Just subject
    | hasTopics model ->
        row
          [keyed "topic", hug, padding 4 10 4 0, gap 8, onTapAt (Choose . ExamMenu AboutTopic)]
          [ label ([keyed "name", ink foreground] <> titleText) focusName
          , icon "chevron-down" 20 foreground [keyed "chevron", alpha 0.75]
          ]
    | otherwise -> title (subjectName subject)
  Nothing -> title "Suas erradas"
  where
    practice = model.practice
    focusName = case focusOf practice of
      OnTopic slug -> titleOf slug
      _ -> "Todos os assuntos"
    title = label ([keyed "title", ink foreground] <> titleText)
    titleText = display 700 19 <> [leading 23.75, tracking (-0.025)]

hasTopics :: Model -> Bool
hasTopics model =
  maybe False (isNothing . (.tongue)) (subjectHere model.practice)
    && length (topicsHere model.exam model.practice) > 1

topicMenu :: Model -> Contact -> [View Msg]
topicMenu model at = case subjectHere practice of
  Nothing -> []
  Just subject ->
    menu model Start 330 at $
      entry "all" "Todos os assuntos" (OnSubject subject)
        : [entry slug (titleOf slug) (OnTopic slug) | slug <- sortOn (simplify . titleOf) slugs]
  where
    practice = model.practice
    slugs = nub ([slug | OnTopic slug <- [focusOf practice]] <> topicsHere model.exam practice)
    entry key name focus =
      Entry {key, name, count = Nothing, chosen = focusOf practice == focus, msg = Train (Focusing focus)}

bears :: Double -> Tone -> Round -> View Msg
bears room hue now = row [keyed "bears", height side, gap between, unclip] (zipWith bear [0 ..] now.picks)
  where
    side = 24
    between =
      if length now.picks < 2
        then 0
        else (room - side * fromIntegral (length now.picks)) / fromIntegral (length now.picks - 1)
    bear index pick =
      stack
        [keyed (number index), width side, height side, unclip]
        [ mask
            "bear"
            (if index == now.at then side * 1.3 else side)
            (colorOf index pick)
            [keyed "bear", place Middle Middle]
        ]
    colorOf index pick = case isRight pick.question <$> repliedTo now pick.question of
      Just True -> rgb 0x4fbf93
      Just False -> danger
      Nothing -> if index == now.at then hue.tone else line

stage :: Model -> Tone -> Round -> [View Msg]
stage model hue now = case facing now of
  Just pick -> [drill model hue now pick]
  Nothing
    | null now.picks ->
        [ label
            ([keyed "nothing", margin 56 0 0 0, ink foreground] <> copyText)
            ( if focusOf model.practice == OnMissed
                then "Nenhuma errada por aqui. Boa!"
                else "Nenhuma questão desse assunto por enquanto."
            )
        ]
    | otherwise -> [outcome model hue now]

drill :: Model -> Tone -> Round -> Pick -> View Msg
drill model hue now pick =
  quiz
    model
    Quiz
      { hue
      , question
      , title = if hasTitle then titleOf <$> listToMaybe question.topics else Nothing
      , origin = placeOf question <> (if pick.wasMissed then ". Você errou esta antes." else "")
      , picked = repliedTo now question
      , isTurning = now.isTurning
      , reply = Train . Reply
      , next = Train (Moving 1)
      , card = Train Carding
      , skipping = skipping now
      }
  where
    question = pick.question
    hasTitle = case focusOf model.practice of
      OnTopic _ -> False
      OnSubject subject -> isNothing subject.tongue
      OnMissed -> True

skipping :: Round -> View Msg
skipping now =
  row
    [keyed "skipping"]
    ( [softly "back" "Voltar" (Train (Moving (-1))) | now.at > 0]
        <> [column [keyed "space", grow] [] | now.at > 0]
        <> [softly "skip" "Pular" (Train (Moving 1))]
    )

outcome :: Model -> Tone -> Round -> View Msg
outcome model hue now =
  column
    ([keyed "outcome", margin 24 0 0 0, gap 36] <> [reveal | now.isTurning])
    ( [ row
          [keyed "score", padding 20 20 0 20, corner radius.sheet, fill hue.tone, gap 16]
          [ image [keyed "bit", width 92, height 98, contain] (drawing "bit")
          , column
              [keyed "words", grow, padding 0 0 20 0, gap 10]
              [ label
                  ([keyed "rights", ink darkInk] <> display 700 25 <> [leading 28.75, tracking (-0.025)])
                  ("Você acertou " <> number rights <> " de " <> number total)
              , label ([keyed "said", ink darkInk] <> body 500 16) said
              ]
          ]
      ]
        <> [ column
               [keyed "lost", gap 12]
               [ label
                   ([keyed "heading", ink foreground] <> display 700 20 <> [leading 21, tracking (-0.025)])
                   "O que revisar"
               , column [keyed "topics", corner 22, fill panel] (drop 1 (concatMap ruled lost))
               ]
           | not (null lost)
           , hasReview
           ]
        <> [ flow
               [keyed "actions", margin 20 (-10) (-10) 0, gap 10]
               ( button
                   ( [ keyed "again"
                     , hug
                     , padding 11 20 11 20
                     , corner radius.card
                     , fill accent
                     , ink darkInk
                     , onTap (Train Restarting)
                     ]
                       <> actionText
                   )
                   "Mais um treino"
                   : [ studying "Estudar o assunto" slug
                     | OnTopic slug <- [focusOf model.practice]
                     , isJust (Study.topicAt slug)
                     ]
               )
           ]
    )
  where
    rights = rightsOf now
    total = length now.picks
    lost =
      nub
        [ slug
        | pick <- now.picks
        , repliedTo now pick.question /= Just pick.question.answer
        , slug <- take 1 pick.question.topics
        ]
    hasReview = case focusOf model.practice of
      OnTopic _ -> False
      OnSubject subject -> isNothing subject.tongue
      OnMissed -> True
    said
      | Map.null now.replies = "Você pulou todas. Tente responder mesmo sem certeza."
      | rights == total = "Gabaritou. Pode subir o nível com outro assunto."
      | rights * 10 >= total * 7 = "Mandou bem. Falta acertar estes detalhes."
      | otherwise = "Agora você sabe o que estudar."
    ruled slug = [column [keyed ("line-" <> slug), wide, height 1, fill line] [], lostRow slug]
    lostRow slug =
      row
        [keyed slug, padding 12 14 12 20, gap 18]
        ( [ label ([keyed "name", grow, ink foreground] <> body 650 17) (titleOf slug)
          , label
              ( [keyed "train", hug, single, padding 8 10 8 10, ink muted, onTap (Train (Focusing (OnTopic slug)))]
                  <> body 500 15
              )
              "Treinar"
          ]
            <> [studying "Estudar" slug | isJust (Study.topicAt slug)]
        )
    studying content slug =
      button
        ( [ keyed "study"
          , hug
          , padding 11 20 11 20
          , corner radius.card
          , fill raised
          , ink foreground
          , onTap (Go (Discipline slug))
          ]
            <> actionText
        )
        content
