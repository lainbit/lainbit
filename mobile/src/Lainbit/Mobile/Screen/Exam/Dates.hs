module Lainbit.Mobile.Screen.Exam.Dates
  ( dates
  , alertList
  , warningMenu
  ) where

import Data.List (nub, sort)
import Data.Maybe (isJust, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar
  ( Day
  , addDays
  , addGregorianMonthsClip
  , dayOfWeek
  , fromGregorian
  , toGregorian
  )
import Lainbit.Calendar
import Lainbit.Dates
import Lainbit.Exam (Plan (..))
import Lainbit.Mobile.Look
import Lainbit.Mobile.Menu
import Lainbit.Mobile.Milestones
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces (gridOf)
import Lainbit.Mobile.Screen.Exam.Desk
import Lainbit.Mobile.Tokens
import Native.View

dates :: Model -> View Msg
dates model =
  column
    [keyed "exam-dates", padding 0 0 120 0]
    [ opening
        coral
        (drawing "alarm")
        Nothing
        "Datas"
        "Toque em uma etapa e escolha o dia. Quando estiver perto, o aviso aparece em Hoje."
        []
    , strip Dates
    , column
        [keyed "sheet", margin 0 gutter 0 gutter, gap 40]
        ( map (examDates model) (plan.exams <> undated plan.exams plan.dates)
            <> [link "setup" "Vai fazer outra prova? Adicione no plano" (Go (Vestibular Setup)) actionText]
        )
    ]
  where
    plan = model.exam

link :: Text -> Text -> Msg -> [Attr Msg] -> View Msg
link key content msg style = label ([keyed key, hug, ink (legible coral.tone), onTap msg] <> style) content

examDates :: Model -> Chosen -> View Msg
examDates model exam =
  column
    [keyed (T.pack (show exam.board)), gap 16]
    [ flow
        [keyed "exam", margin 0 (-14) (-8) 0]
        ( map spaced $
            [ row
                [keyed "title", hug, grow, gap 14]
                [ logo exam.board 68 40
                , label ([keyed "name", grow, ink foreground] <> headingText) exam.label
                ]
            ]
              <> [ link "site" "Ver datas no site oficial" (Visit site) (padding 8 0 8 0 : controlText)
                 | site <- maybeToList (officialSite exam.board)
                 ]
        )
    , column
        [keyed "milestones", corner radius.bar, fill panel]
        (zipWith (milestone model) [0 ..] (rowsOf model.today plan.exams plan.dates opened exam))
    ]
  where
    plan = model.exam
    opened = model.milestones.active
    spaced item = item {props = item.props <> [Margin 0 14 8 0]}

milestone :: Model -> Int -> Row -> View Msg
milestone model index one =
  column
    [keyed (T.pack (show one.slot))]
    ( [column [keyed "line", wide, height 1, fill line] [] | index > 0]
        <> [ row
               [ keyed "row"
               , least 76
               , gap 16
               , padding 8 18 8 14
               , onTap (Dating (if isOpen then Folding else Opening one))
               ]
               [ stack [keyed "mark", hug, dimmed] [maybe blankLeaf (leaf smallLeaf . (.deadline.day)) one.found]
               , column
                   [keyed "words", grow, gap 2, dimmed]
                   ( label
                       ([keyed "stage", ink foreground] <> display 700 16 <> [leading 20])
                       (stageName one.board one.stage)
                       : [label ([keyed "note"] <> noteLook) note | note <- maybeToList noted]
                   )
               , label
                   ([keyed "act", hug, single, ink muted] <> body 600 15)
                   (if isOpen then "Fechar" else if isJust one.found then "Mudar" else "Escolher o dia")
               ]
           ]
        <> [ column
               [keyed "panel", padding 4 14 18 14, gap 12]
               [calendar model one, options model one]
           | isOpen
           ]
    )
  where
    isOpen = model.milestones.active == Just one.slot
    left = (.left) <$> one.found
    isNear = maybe False (\found -> found.left >= 0 && found.left <= found.deadline.warning) one.found
    dimmed = alpha (if maybe False (< 0) left then 0.55 else 1)
    noted = case one.found of
      Just found -> Just (weekdayOf found.deadline.day <> ", " <> whenLeft found.left)
      Nothing -> stageHint one.stage
    noteLook
      | isNear = [ink (legible accent)] <> body 700 14
      | otherwise = [ink muted] <> body 400 14

calendar :: Model -> Row -> View Msg
calendar model one =
  column
    [keyed "calendar", limit 380, gap 6]
    [ row
        [keyed "head"]
        [ turn "chevron-left" (-1)
        , label
            ([keyed "month", grow, centered, ink foreground] <> body 700 16)
            (monthYearOf first)
        , turn "chevron-right" 1
        ]
    , gridOf 7 2 2 (map weekday [6, 0, 1, 2, 3, 4, 5] <> map blankDay [1 .. skipped] <> map dayCell days)
    ]
  where
    (year, month, _) = toGregorian model.milestones.month
    first = fromGregorian year month 1
    days = takeWhile (< addGregorianMonthsClip 1 first) (iterate (addDays 1) first)
    skipped = fromEnum (dayOfWeek first) `mod` 7
    turn shape step =
      stack
        [keyed shape, width 44, height 44, onTap (Dating (Turning (addGregorianMonthsClip step first)))]
        [icon shape 20 foreground [keyed "icon", place Middle Middle]]
    weekday index =
      label
        ([keyed ("weekday-" <> number index), grow, centered, ink muted, padding 4 0 4 0] <> body 400 13)
        (T.toLower (T.take 3 (T.concat (take 1 (drop index weekdayNames)))))
    blankDay :: Int -> View Msg
    blankDay index = column [keyed ("blank-" <> number index), grow, height 44] []
    dayCell day =
      stack
        ( [ keyed (nameOf day)
          , grow
          , height 44
          , corner radius.control
          , onTap (Dating (Marking one day))
          ]
            <> [fill coral.tone | isChosen day]
            <> [stroke 2 line | day == model.today, not (isChosen day)]
        )
        [label ([keyed "date", hug, place Middle Middle] <> dateLook day) (number (numberOf day))]
    isChosen day = fmap (.deadline.day) one.found == Just day
    dateLook day
      | isChosen day = [ink darkInk] <> body 600 16
      | day < model.today = [ink muted] <> body 400 16
      | otherwise = [ink foreground] <> body 600 16

options :: Model -> Row -> View Msg
options model one =
  flow
    [keyed "options", margin 0 (-8) (-4) 0]
    ( map spaced $
        [ trigger "warning" muted [] (warningName model.milestones.ahead) (Choose . ExamMenu (Warned one))
        | not (isExamDay one)
        ]
          <> [ light "another" "Marcar outra chamada" (Opening one {slot = Blank one.board Call, found = Nothing})
             | one.stage == Call
             , isJust one.found
             ]
          <> [light "unmark" "Tirar a data" (Unmarking one) | isJust one.found]
    )
  where
    spaced item = item {props = item.props <> [Margin 0 8 4 0]}
    light key content step =
      label
        ([keyed key, hug, padding 8 10 8 10, ink muted, onTap (Dating step)] <> body 500 15)
        content

warningMenu :: Model -> Row -> Contact -> [View Msg]
warningMenu model one at = menu model Start 240 at (map entry (sort (nub (now : [0, 1, 3, 7, 14, 30]))))
  where
    now = model.milestones.ahead
    entry days =
      Entry
        { key = number days
        , name = warningName days
        , count = Nothing
        , chosen = days == now
        , msg = Dating (Warning one days)
        }

warningName :: Int -> Text
warningName = \case
  0 -> "Avisar no dia"
  1 -> "Avisar 1 dia antes"
  days -> "Avisar " <> number days <> " dias antes"

alertList :: Model -> Maybe (View Msg)
alertList model
  | null found = Nothing
  | otherwise = Just (column [keyed "alerts", margin 4 gutter 32 gutter, gap 18] (map alert found))
  where
    found = alerts model.today model.exam.exams model.exam.dates
    alert one =
      row
        [keyed (T.pack (show one.slot)), gap 16, onTap (Go (Vestibular Dates))]
        [ stack [keyed "mark", hug, turned (-4), unclip] [leaf largeLeaf one.deadline.day]
        , column
            [keyed "words", grow, gap 2]
            [ label
                ([keyed "stage", ink foreground] <> display 750 18 <> [leading 21.6])
                (stageName one.deadline.board one.deadline.stage <> ", " <> one.deadline.label)
            , label ([keyed "left", ink (legible accent)] <> body 700 14) (soon one.left)
            ]
        ]
    soon = \case
      0 -> "É hoje"
      1 -> "É amanhã"
      left -> "Daqui a " <> number left <> " dias"

data Leaf = Leaf
  { paint :: Color
  , across :: Double
  , caption :: Double
  , top :: Double
  , figure :: Double
  , bottom :: Double
  }

smallLeaf, largeLeaf :: Leaf
smallLeaf = Leaf {paint = coral.tone, across = 46, caption = 11, top = 22, figure = 19, bottom = 30}
largeLeaf = Leaf {paint = accent, across = 54, caption = 12, top = 25, figure = 24, bottom = 41}

leaf :: Leaf -> Day -> View Msg
leaf look day =
  stack
    [keyed "leaf", width look.across, height (ringed + page + stacked)]
    [ sheetBelow "last" 3 stacked 0.45
    , sheetBelow "next" 1 3 0.72
    , column
        [keyed "page", wide, height page, margin ringed 0 0 0, corner 9, fill paper]
        [ stack
            [keyed "head", wide, height look.top, fill look.paint]
            [ label
                ( [keyed "month", hug, place Middle End, margin 0 0 2 0, ink darkInk]
                    <> body 700 look.caption
                    <> [leading (look.caption * 1.2)]
                )
                (shortMonthOf day)
            ]
        , stack
            [keyed "foot", wide, height look.bottom]
            [ label
                ( [keyed "date", hug, place Middle Middle, ink darkInk]
                    <> display 800 look.figure
                    <> [leading look.figure]
                )
                (number (numberOf day))
            ]
        ]
    , ring "left" Start (margin 0 0 0 (look.across * 0.29))
    , ring "right" End (margin 0 (look.across * 0.29) 0 0)
    ]
  where
    ringed = 4
    stacked = 5
    page = look.top + look.bottom
    sheetBelow key inwards overhang share =
      column
        [ keyed key
        , width (look.across - 2 * inwards)
        , height 20
        , margin (ringed + page + overhang - 20) 0 0 inwards
        , corner 9
        , fill (mix paper muted share)
        ]
        []
    ring key side apart =
      column
        [keyed key, width 4, height 9, corner 2, place side Start, apart, fill (mix foreground bg 0.55)]
        []

blankLeaf :: View Msg
blankLeaf =
  stack
    [keyed "blank", width 46, height 46, corner 9, dashed 2 (faded muted 0.55)]
    [icon "plus" 20 muted [keyed "plus", place Middle Middle]]
