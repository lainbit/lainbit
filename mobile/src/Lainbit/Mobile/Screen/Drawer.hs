module Lainbit.Mobile.Screen.Drawer
  ( drawer
  , pageOptions
  ) where

import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Editor (Msg (SetProperty))
import Lainbit.Exam qualified as Exam
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model hiding (Msg)
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Session (Session (..))
import Lainbit.Mobile.Tokens
import Lainbit.Notes (PageInfo (..), PageName, pageInfo)
import Lainbit.Roadmap (Status (Learned))
import Lainbit.Study qualified as Study
import Lainbit.Tree qualified as Tree
import Native.Runtime (Window (..))
import Native.View

drawer :: Model -> [View Model.Msg]
drawer model =
  [ veil 0.6
  , scroll
      [ keyed "drawer"
      , width across
      , tall
      , place Start Start
      , fill panel
      , motion
          [ Tween
              { axis = Across
              , values = [negate across, 0]
              , seconds = 0.26
              , elapsed = 0
              , curve = Curve 0.2 0.9 0.2 1
              , cycle = Once
              }
          ]
      ]
      ( column
          [keyed "tree", padding (covering + 20) 16 (covering + 24) 16]
          ( [places, examPlaces, computingPlaces]
              <> [ column
                     [ keyed "pinned"
                     , gap 1
                     , margin 0 0 14 0
                     ]
                     (map (pageRow False) pinned)
                 | not (null pinned)
                 ]
              <> [column [keyed "pages", gap 1] (map branch (Tree.roots infos))]
              <> [ label
                     ( [ keyed "notice"
                       , ink foreground
                       , margin 6 10 6 10
                       ]
                         <> body 500 14
                         <> [leading 20]
                     )
                     problem
                 | problem <- maybeToList model.notice
                 ]
              <> [newPage]
          )
      )
  ]
  where
    across = min 310 (model.window.across * 0.86)
    here = listToMaybe model.screens
    infos = map pageInfo model.pages
    pinned = filter (Map.member "fixada" . (.properties)) infos
    places =
      column
        [keyed "places", gap 1, margin 0 0 22 0]
        [ spot "journal" "Diário" (here == Just Journal) (Tab Journal) []
        , spot
            "review"
            "Revisar"
            (here == Just Review)
            (Tab Review)
            [tally (length model.session.queue) | not (null model.session.queue)]
        ]
    examPlaces =
      column
        [keyed "exam", gap 1, margin 0 0 22 0]
        [ row
            [keyed "heading", height 34, padding 0 10 0 10, onTap (Go (Vestibular Setup))]
            ( label ([keyed "name", grow, ink muted] <> captionText) "Vestibular"
                : [label ([keyed "left", ink muted] <> body 400 14) left | left <- maybeToList countdown]
            )
        , spot
            "exam-today"
            "Hoje"
            (here == Just (Vestibular Today))
            (Tab (Vestibular Today))
            [tally remaining | remaining > 0]
        , spot "exam-week" "Semana" (here == Just (Vestibular Week)) (Tab (Vestibular Week)) []
        , spot "exam-subjects" "Matérias" (here == Just (Vestibular Subjects)) (Tab (Vestibular Subjects)) []
        , spot
            "exam-essays"
            "Redação"
            (here == Just (Vestibular Essays) || isComposing here)
            (Tab (Vestibular Essays))
            []
        , spot "exam-mocks" "Simulados" (isRehearsing here) (Tab (Vestibular Mocks)) []
        , spot "exam-sisu" "Sisu" (here == Just (Vestibular Sisu)) (Tab (Vestibular Sisu)) []
        , spot "exam-dates" "Datas" (here == Just (Vestibular Dates)) (Tab (Vestibular Dates)) []
        , spot
            "exam-questions"
            "Questões"
            (here == Just (Vestibular Questions))
            (Tab (Vestibular Questions))
            []
        ]
    isComposing = \case
      Just (Vestibular (Composing _)) -> True
      _ -> False
    isRehearsing = \case
      Just (Vestibular Mocks) -> True
      Just (Vestibular Taking) -> True
      Just (Vestibular (Result _)) -> True
      _ -> False
    remaining = length (Exam.pending model.today model.progress model.exam)
    countdown = case Exam.daysUntil model.today model.exam of
      Nothing -> Nothing
      Just 0 -> Just "é hoje"
      Just 1 -> Just "é amanhã"
      Just days -> Just (number days <> " dias")
    computingPlaces =
      column
        [keyed "computing", gap 1, margin 0 0 22 0]
        ( row
            [keyed "heading", hug, height 34, padding 0 10 0 10, gap 6, onTap FoldCourses]
            ( label ([keyed "name", ink muted] <> captionText) "Computação"
                : [icon "chevron-right" 14 muted [keyed "chevron"] | model.folded]
            )
            : if model.folded then [] else courses
        )
    courses =
      [ spot "course" "Curso" (here == Just Course) (Tab Course) [learned]
      , spot "areas" "Áreas" (isAreas here) (Go (Areas Nothing)) []
      , spot "projects" "Projetos" (here == Just Projects) (Go Projects) []
      ]
    isAreas = \case
      Just (Areas _) -> True
      _ -> False
    learned =
      label
        ([keyed "learned", ink muted] <> body 400 14)
        ( number (length (filter ((== Learned) . statusOf model) pathTopics))
            <> "/"
            <> number (length pathTopics)
        )
    spot shape title active msg extra =
      row
        ( [ keyed shape
          , height 42
          , padding 0 10 0 8
          , gap 9
          , corner radius.control
          , onTap msg
          ]
            <> [fill raised | active]
        )
        ( [ image
              [keyed "mark", width 26, height 26, contain, alpha (if active then 1 else 0.92)]
              ("marks/" <> shape <> ".png")
          , named active title
          ]
            <> extra
        )
    named active =
      label
        ( [ keyed "name"
          , grow
          , single
          , ink (if active then foreground else muted)
          ]
            <> body (if active then 600 else 400) 16
        )
    branch info
      | null inner = leaf
      | otherwise = column [keyed (info.name <> "-branch"), gap 1] (leaf : [nested | isOpen])
      where
        inner = Tree.childrenOf infos info.name
        isOpen = info.name `Set.member` model.opened
        leaf = pageRow (not (null inner)) info
        nested =
          row
            [keyed "inner", margin 0 0 0 18]
            [ column [keyed "thread", width 2, tall, corner 1, fill line, margin 2 0 6 0] []
            , column [keyed "leaves", grow, gap 1] (map branch inner)
            ]
    pageRow isParent info =
      row
        ( [ keyed info.name
          , height 42
          , padding 0 6 0 10
          , gap 11
          , corner radius.control
          , onTap (Open info.name)
          ]
            <> [fill raised | active]
        )
        [ if isParent then toggle info else pageMark info
        , case model.naming of
            Just (renamed, draft) | renamed == info.name -> renaming info.name draft
            _ -> named active info.name
        , stack
            [keyed "more", width 40, height 40, alpha 0.7, onTapAt (Choose . PageOptions info.name)]
            [ icon
                "more"
                18
                (if active then foreground else muted)
                [ keyed "icon"
                , place Middle Middle
                ]
            ]
        ]
      where
        active = here == Just (Note info.name)
    renaming name =
      field
        ( [ keyed "renaming"
          , grow
          , corner 8
          , padding 2 8 2 8
          , fill raised
          , ink foreground
          , tint accent
          , caret (T.length name) 0
          , onType (const . Naming name)
          ]
            <> copyText
        )
    toggle info =
      stack
        [keyed "toggle", width 18, height 42, onTap (Fold info.name)]
        ( [ mask
              "bear"
              16
              (mix (fst (pageLook info.name info.properties)).tone bg 0.5)
              [ keyed "behind"
              , place Start Start
              , margin 8 0 0 7
              ]
          | isNothing (Map.lookup "icone" info.properties)
          ]
            <> [column [keyed "front", hug, place Start Middle, margin 0 0 0 (-4)] [pageMark info]]
        )
    newPage =
      row
        [keyed "new-page", hug, height 38, padding 0 10 0 10, gap 10, onTap (NewPage Nothing)]
        [ icon "plus" 18 muted [keyed "plus"]
        , label ([keyed "text", ink muted] <> copyText) "Nova página"
        ]

pageOptions :: Model -> PageName -> Contact -> Bool -> [View Model.Msg]
pageOptions model name at removing =
  [ column [keyed "options-veil", wide, tall, onTap (Choose Menu)] []
  , scroll
      [ keyed "options"
      , width 280
      , place Start Start
      , margin (covering + top) 0 0 left
      , corner 24
      , fill raised
      ]
      ( column
          [keyed "inside", pad 14]
          [ gridOf 5 4 4 (paint Nothing muted : [paint (Just key') hue.tone | (key', hue) <- palette])
          , column
              [keyed "actions", margin 10 0 10 0]
              ( [action "plus" "Página aqui dentro" (NewPage (Just name))]
                  <> [action "pencil" "Renomear" (Naming name name) | not isTopic]
                  <> [ action "copy" "Duplicar" (Duplicate name)
                     , action "pin" (if pinned then "Desafixar" else "Fixar no topo") (Pin name)
                     ]
                  <> [removal | not isTopic]
              )
          , row
              [keyed "steps", padding 0 0 0 10, gap 2]
              [ label ([keyed "label", grow, ink muted] <> asideText) "Mover"
              , step "up" steps.up
              , step "down" steps.down
              , step "outdent" steps.outward
              , step "indent" steps.inward
              ]
          ]
      )
  ]
  where
    top = max 8 (min at.down (model.window.down - 380))
    left = max 8 (min at.across (model.window.across - 290))
    infos = map pageInfo model.pages
    steps =
      maybe
        (Tree.Steps Nothing Nothing Nothing Nothing)
        (Tree.steps infos)
        (find ((== name) . (.name)) infos)
    properties = propertiesOf model name
    pinned = Map.member "fixada" properties
    isTopic = isJust (Study.topicNamed name)
    paint value color =
      let active = value == Map.lookup "cor" properties
       in stack
            ( [ keyed (fromMaybe "none" value)
              , grow
              , height 48
              , corner 15
              , onTap (Write name [SetProperty "cor" value])
              ]
                <> (if active then [fill (faded color 0.3), stroke 2 color] else [])
            )
            [mask "bear" 32 color [keyed "bear", place Middle Middle]]
    action shape title = option shape title foreground []
    removal
      | removing = option "trash" "Excluir mesmo" darkInk [fill danger] (Remove name)
      | otherwise = action "trash" "Excluir" (Choose (PageRemoval name at))
    option :: Text -> Text -> Color -> [Attr Model.Msg] -> Model.Msg -> View Model.Msg
    option shape title color extra msg =
      row
        ([keyed shape, padding 8 10 8 10, gap 10, corner radius.menu, onTap msg] <> extra)
        [icon shape 18 color [keyed "icon"], label ([keyed "title", ink color] <> entryText) title]
    step shape target =
      stack
        ( [ keyed shape
          , width 34
          , height 34
          , alpha (if isJust target then 1 else 0.3)
          ]
            <> [onTap (Move name to) | to <- maybeToList target]
        )
        [icon shape 18 foreground [keyed "icon", place Middle Middle]]
