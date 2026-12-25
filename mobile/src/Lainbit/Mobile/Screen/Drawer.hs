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
import Lainbit.Drills (listed)
import Lainbit.Editor (Msg (SetProperty))
import Lainbit.Exam qualified as Exam
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model hiding (Msg)
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Pieces
import Lainbit.Mobile.Reckoning qualified as Reckoning
import Lainbit.Mobile.Screen.Copies (copyFoot)
import Lainbit.Mobile.Screen.Exam.Timer (timer)
import Lainbit.Mobile.Session (Session (..))
import Lainbit.Mobile.Studies (Studies (..), offered)
import Lainbit.Mobile.Tokens
import Lainbit.Notes (PageInfo (..), PageName, pageInfo)
import Lainbit.Roadmap (Course (..), Status (Learned), trackName)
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
          ( [switch model, places]
              <> [examPlaces | isStudying model Enem]
              <> [computingPlaces | isStudying model Computing]
              <> [careerPlaces | isStudying model CivilService]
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
              <> [newPage, copyFoot model]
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
        , place'
            "facts"
            "props/Mathematics.webp"
            "Contas"
            (here == Just Facts)
            (Tab Facts)
            [tally sums | sums > 0]
        , place' "overview" "props/Intelligence.webp" "Panorama" (here == Just Overview) (Tab Overview) []
        ]
    sums = Reckoning.leftOn model.today model.reckoning
    examPlaces =
      column
        [keyed "exam", gap 1, margin 0 0 22 0]
        ( [ row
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
          , place'
              "exam-anatomy"
              "art/Biology.webp"
              "Corpo humano"
              (here == Just (Vestibular Anatomy))
              (Tab (Vestibular Anatomy))
              []
          , spot
              "exam-questions"
              "Questões"
              (here == Just (Vestibular Questions))
              (Tab (Vestibular Questions))
              []
          ]
            <> [timer raised [margin 6 0 0 0] clock | clock <- maybeToList model.clock]
        )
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
    careerPlaces =
      column
        [keyed "careers", gap 1, margin 0 0 22 0]
        ( row
            [keyed "heading", hug, height 34, padding 0 10 0 10]
            [label ([keyed "name", ink muted] <> captionText) "Concursos"]
            : spot "exam-questions" "Questões" (isDrilling here) (Tab (Drills Nothing)) []
            : map career careers
        )
    career track =
      place'
        ("career-" <> trackKey track)
        ("props/" <> trackKey track <> ".webp")
        (trackName track)
        (here == Just (Careers track))
        (Tab (Careers track))
        [ label
            ([keyed "learned", ink muted] <> body 400 14)
            (number seen <> "/" <> number (length (Study.topicsOf track)))
        | seen > 0
        ]
      where
        seen = length (filter ((== Learned) . statusOf model) (Study.topicsOf track))
    isDrilling = \case
      Just (Drills _) -> True
      _ -> False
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
    spot shape = place' shape ("marks/" <> shape <> ".png")
    place' key picture title active msg extra =
      row
        ( [ keyed key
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
              picture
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

switch :: Model -> View Model.Msg
switch model =
  column
    [keyed "studies", margin 0 0 14 0]
    ( row
        [ keyed "current"
        , least 54
        , padding 8 12 8 8
        , gap 10
        , onTap (Choose (if isOpen then Menu else StudiesChoice))
        ]
        [ marksOf chosen
        , column
            [keyed "text", grow, gap 1]
            [ label ([keyed "caption", ink muted] <> body 500 12.5 <> [leading 15.6]) "Você estuda"
            , label
                ([keyed "names", ink foreground] <> body 650 15 <> [leading 18])
                (listed (map nameOf chosen))
            ]
        , icon "chevron-down" 16 muted [keyed "chevron", turned (if isOpen then 180 else 0)]
        ]
        : [options | isOpen]
    )
  where
    isOpen = model.choosing == Just StudiesChoice
    chosen = (studiesOf model).courses
    options =
      column
        [keyed "options", margin 6 0 0 0, pad 6, corner radius.card, stroke 1 line]
        [ label
            ([keyed "hint", ink foreground, margin 6 10 8 10] <> body 400 14 <> [leading 18.9])
            "Pode marcar mais de uma."
        , column [keyed "courses", gap 2] (map option offered)
        , button
            ( [ keyed "done"
              , margin 8 0 0 0
              , pad 10
              , corner radius.control
              , fill accent
              , ink darkInk
              , onTap (Choose Menu)
              ]
                <> body 650 15
            )
            "Pronto"
        ]
    option course =
      row
        ( [keyed (nameOf course), pad 8, corner radius.control, gap 8, onTap (Pursue course)]
            <> [fill raised | course `elem` chosen]
        )
        [ stack
            [keyed "mark", width 38, height 38, corner radius.control, fill (groundOf course)]
            [markOf course 28 [place Middle Middle]]
        , column
            [keyed "text", grow, gap 2]
            [ label ([keyed "name", ink foreground] <> body 650 16 <> [leading 20]) (nameOf course)
            , label
                ([keyed "hint", ink (mix foreground panel 0.9)] <> body 500 13.5 <> [leading 17.5])
                (hintOf course)
            ]
        , stack
            ( [keyed "check", width 24, height 24, corner 7]
                <> (if course `elem` chosen then [fill accent] else [stroke 2 muted])
            )
            [icon "check-bold" 15 darkInk [keyed "icon", place Middle Middle] | course `elem` chosen]
        ]

marksOf :: [Course] -> View Model.Msg
marksOf chosen =
  stack
    [keyed "marks", width 38, height 38, corner radius.control, fill bg]
    ( case chosen of
        [one] -> [markOf one 28 [place Middle Middle]]
        [_, _] ->
          zipWith
            (`markOf` 24)
            chosen
            [[place Start Start, margin 3 0 0 3], [place End End, margin 0 2 3 0]]
        _ ->
          zipWith
            (`markOf` 20)
            chosen
            [ [place Middle Start, margin 2 0 0 0]
            , [place Start End, margin 0 0 2 1]
            , [place End End, margin 0 1 2 0]
            ]
    )

markOf :: Course -> Double -> [Attr Model.Msg] -> View Model.Msg
markOf course side attrs =
  image
    ([keyed ("mark-" <> nameOf course), width side, height side, contain] <> attrs)
    ( case course of
        Enem -> "marks/exam-today.png"
        Computing -> "marks/course.png"
        CivilService -> "props/CivilService.webp"
    )

nameOf, hintOf :: Course -> Text
nameOf = \case
  Enem -> "Vestibular"
  Computing -> "Computação"
  CivilService -> "Concursos"
hintOf = \case
  Enem -> "Enem, Fuvest e outras"
  Computing -> "Curso de faculdade"
  CivilService -> "Básicas e carreiras públicas"

groundOf :: Course -> Color
groundOf = \case
  Enem -> rgb 0xffd3bf
  Computing -> rgb 0xd9ccff
  CivilService -> rgb 0xbfe8d2
