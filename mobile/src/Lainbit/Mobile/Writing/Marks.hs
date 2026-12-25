module Lainbit.Mobile.Writing.Marks
  ( marks
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Editor (Fold (..), Line (..), Msg (ToggleFold, ToggleTask))
import Lainbit.Format (Kind (..), isItem)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model (Model (..))
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Settings (Bullets (Dashes), Settings (..), textSize)
import Lainbit.Mobile.Tokens hiding (line)
import Lainbit.Mobile.Writing.Block
import Lainbit.Mobile.Writing.Lettering
import Lainbit.Moment (Moment (..))
import Lainbit.Moment qualified as Moment
import Lainbit.Numbered (shownAt)
import Native.View

marks :: Block -> [View Model.Msg]
marks block = foldMark block <> kindMark block

markWidth, markGap, hang :: Double
markWidth = 24
markGap = 5
hang = markWidth + markGap

kindMark :: Block -> [View Model.Msg]
kindMark block = case block.line.kind of
  Task -> [checkbox "box" rim]
  Done -> [checkbox "box-done" accent]
  Bullet -> [beside "dot" markWidth [] [dot block]]
  Number digits -> [numeral (shownAt block.line.nest digits)]
  Toggle -> [beside "toggle" markWidth [onTap (write block [ToggleFold block.line.key])] (toggle block)]
  Quote -> [column [keyed "bar", width 3, tall, fill (faded block.tone 0.85), margin 0 13 0 0] []]
  Callout ->
    [ label
        ( [ keyed "lamp"
          , ink foreground
          , width 30
          , margin 0 markGap 0 0
          , place Start Start
          , single
          ]
            <> lettering
        )
        "💡"
    ]
  Timed marker ->
    [ row
        [ keyed "minute"
        , height (high * 0.94)
        , place Start Start
        , margin 0 (markGap + 1) 0 0
        , padding 0 9 0 7
        , corner 9
        , gap 5
        , fill (faded block.tone 0.22)
        , onTap (Model.Visit (Moment.address moment))
        ]
        [ icon "play-solid" 12 (legible block.tone) [keyed "play"]
        , label
            ([keyed "clock", single, ink (legible block.tone)] <> body 600 (textSize settings * 0.9))
            (Moment.clock moment.seconds)
        ]
    | Just (_, moment) <- [Moment.leading marker]
    ]
  _ -> []
  where
    settings = block.model.settings
    hanging = unmarked settings
    high = rowHeight settings
    lettering = body 400 (textSize settings) <> [leading high]
    beside key' across attrs =
      stack
        ( [ keyed key'
          , width across
          , height high
          , place Start Start
          , margin 0 markGap 0 (if hanging then -(across + markGap) else 0)
          ]
            <> attrs
        )
    checkbox shape color =
      mask
        shape
        markWidth
        color
        [ keyed "task"
        , place Start Start
        , margin (high / 2 - 13.5) markGap 0 (if hanging then -hang else 0)
        , onTap (write block [ToggleTask block.line.key])
        ]
    numeral shown =
      label
        ( [ keyed "number"
          , width reach
          , height high
          , single
          , ink (written block.paint)
          , place Start Start
          , margin
              0
              markGap
              0
              (if hanging then negate (min 16 (reach + markGap)) else max 0 (markWidth - reach))
          ]
            <> lettering
        )
        shown
      where
        reach = textSize settings * 0.5 * fromIntegral (T.length shown)

dot :: Block -> View msg
dot block = case block.line.nest `mod` 3 of
  1 -> mark (circle 7 <> [stroke 1.5 color])
  2 -> mark [width 6, height 6, corner 1, fill color]
  _ -> mark (circle 7 <> [fill color])
  where
    color = written block.paint
    mark attrs = column ([keyed "ink", place Middle Middle] <> attrs) []

toggle :: Block -> [View msg]
toggle block =
  [ icon "toggle-head" 22 headed [keyed "head", place Middle Middle]
  , icon
      "toggle-arrow"
      22
      arrow
      [ keyed "arrow"
      , place Middle Middle
      , margin 1.4 0 0 0
      , turned (if block.line.fold == Expanded then 90 else 0)
      ]
  ]
  where
    (headed, arrow) = case block.line.fold of
      Expanded -> (block.tone, darkInk)
      Collapsed -> (mix rim bg 0.55, foreground)
      Leaf -> (mix rim bg 0.22, faded muted 0.75)

foldMark :: Block -> [View Model.Msg]
foldMark block
  | not (unmarked settings) = [handle]
  | block.line.kind == Toggle = []
  | otherwise = case block.line.fold of
      Leaf -> []
      Expanded -> [chevron "fold" muted]
      Collapsed -> [chevron "chevron-right" accent]
  where
    settings = block.model.settings
    foldable =
      [ onTap (write block [ToggleFold block.line.key]) | block.line.fold /= Leaf, block.line.kind /= Toggle
      ]
    closed = block.line.fold == Collapsed && block.line.kind /= Toggle
    chevron :: Text -> Color -> View Model.Msg
    chevron shape color =
      stack
        ( [ keyed "fold"
          , width 20
          , height (rowHeight settings)
          , place Start Start
          , margin 0 (beyond - 20) 0 (-beyond)
          ]
            <> foldable
        )
        [icon shape 14 color [keyed "chevron", place Middle Middle]]
    beyond = if isItem block.line.kind then 21 + hang else 21
    handle =
      stack
        ( [ keyed "handle"
          , width 20
          , height (leadingOf settings block.line.kind)
          , place Start Start
          , margin 0 markGap 0 0
          ]
            <> foldable
        )
        ( [column ([keyed "halo", fill raised, place Middle Middle] <> circle 14) [] | closed]
            <> [ column
                   ( [ keyed "bullet"
                     , fill (if closed then accent else bulletColor)
                     , place Middle Middle
                     ]
                       <> bulletShape
                   )
                   []
               ]
        )
    bulletShape = if settings.bullets == Dashes then [width 10, height 2, corner 1] else circle 6
