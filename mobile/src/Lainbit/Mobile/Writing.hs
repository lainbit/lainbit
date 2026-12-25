module Lainbit.Mobile.Writing
  ( outline
  , reading
  , isWritten
  ) where

import Data.Maybe (isJust)
import Data.Text qualified as T
import Lainbit.Editor
  ( Chapter (..)
  , Content (..)
  , Field (..)
  , Fold (Collapsed)
  , Line (..)
  , Msg (..)
  , Screen (..)
  )
import Lainbit.Editor qualified as Editor
import Lainbit.Format (Kind (..), isItem)
import Lainbit.Formula (blockOf)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model (Model (..))
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Notebook qualified as Notebook
import Lainbit.Mobile.Pieces (lookOf)
import Lainbit.Mobile.Rich (Touch (..), formula, runs, touched)
import Lainbit.Mobile.Settings (Settings (..), blockGap, textSize)
import Lainbit.Mobile.Tokens hiding (line)
import Lainbit.Mobile.Tokens qualified as Tokens
import Lainbit.Mobile.Writing.Block
import Lainbit.Mobile.Writing.CardTag (cardTag)
import Lainbit.Mobile.Writing.Figure (figure)
import Lainbit.Mobile.Writing.Lettering
import Lainbit.Mobile.Writing.Marks (marks)
import Lainbit.Mobile.Writing.MindMap (mindMap, opening)
import Lainbit.Mobile.Writing.Table (table)
import Lainbit.Mobile.Writing.Voice (voice)
import Lainbit.Notes (PageName, isJournal)
import Native.View

outline :: Model -> PageName -> Maybe Double -> View Model.Msg
outline = lined False

lined :: Bool -> Model -> PageName -> Maybe Double -> View Model.Msg
lined isRead model page room =
  column
    [keyed ("outline-" <> page)]
    ( zipWith (\first -> mapping . blockFor first) (True : repeat False) shown
        <> [below free | Just free <- [room]]
    )
  where
    shown = (Editor.screen (Notebook.sheet page model.notebook)).body
    below free = column [keyed "write-here", height free, onTap (Model.Write page [WriteAtEnd])] []
    links
      | isJournal page = accent
      | otherwise = (fst (lookOf model page)).tone
    blockFor first line = Block {model, page, line, paint, tone, first, alone = length shown == 1, isRead}
      where
        paint = maybe Bare paintOf line.tint
        tone = case paint of
          Filled color -> color
          Inked color -> color
          Bare -> links

reading :: Model -> PageName -> View Model.Msg
reading model page = opened <$> lined True model page Nothing
  where
    opened = \case
      Model.Write name _ -> Model.Open name
      msg -> msg

isWritten :: Model -> PageName -> Bool
isWritten model page = not (all (T.null . (.source)) (Editor.screen (Notebook.sheet page model.notebook)).body)

mapping :: Block -> View Model.Msg
mapping block = case block.line.mapped of
  Nothing -> framed block
  Just nodes ->
    column
      [keyed ("map-" <> number block.line.key)]
      [ framed block
      , column
          [keyed "map", padding 0 gutter 0 gutter]
          [if block.line.fold == Collapsed then mindMap block nodes else opening block]
      ]

framed :: Block -> View Model.Msg
framed block
  | guided =
      row
        [ identity
        , margin above 0 0 0
        , padding 0 gutter 0 (origin + 11)
        ]
        (map rail [1 .. line.level] <> [boxed [keyed "line", grow] 0 0 13])
  | otherwise = boxed [identity] above gutter (origin + step * fromIntegral line.level)
  where
    line = block.line
    settings = block.model.settings
    marked = not (unmarked settings)
    guided = marked && settings.guides && line.level > 0
    origin = if marked then gutter - 7 else gutter
    above = if block.first then 0 else spaceAbove settings line.kind
    identity = keyed (if isJust line.field && not isAttached then "writing" else number line.key)
    isAttached = case line.content of
      Figure _ -> True
      Voice _ -> True
      Grid _ _ -> True
      _ -> False
    rail level =
      column
        [ keyed ("rail-" <> number level)
        , width 2
        , tall
        , fill Tokens.line
        , margin 0 0 0 (if level == 1 then 0 else step - 2)
        ]
        []
    boxed attrs top right left
      | line.kind == Callout =
          row
            ( attrs
                <> [ margin (top + 6) right 6 left
                   , padding 12 14 12 14
                   , corner radius.block
                   , fill callout
                   ]
            )
            inside
      | otherwise =
          row
            ( attrs
                <> [ margin top 0 0 0
                   , padding around right (around + slackBelow settings line.kind) left
                   ]
            )
            inside
    inside = marks block <> [content block [grow, place Start Start]]
    around
      | Figure _ <- line.content = 10
      | Voice _ <- line.content = 8
      | isItem line.kind = max 0 (blockGap settings - 1)
      | otherwise = blockGap settings + 4
    callout = mix block.tone bg (case block.paint of Filled _ -> wash; _ -> 0.13)

content :: Block -> [Attr Model.Msg] -> View Model.Msg
content block placing = case (line.content, line.field) of
  (Voice sound, _) -> voice block sound placing
  (Figure picture, _) -> figure block picture placing
  (Grid found cell, _) -> table block found cell placing
  (_, Just writing) -> editing block writing (attrs <> dressed block)
  (Code _ source, _) ->
    label
      ( attrs
          <> [ padding 12 16 12 16
             , corner radius.block
             , fill ground
             , ink foreground
             , leading 24
             , face "mono" 400
             , size 15
             , focusing block
             ]
      )
      source
  (Divider, _) ->
    stack
      (attrs <> [height (rowHeight settings), focusing block])
      [ column
          [ keyed "rule"
          , wide
          , height 2
          , fill raised
          , place Middle Middle
          ]
          []
      ]
  (Contents chapters, _) ->
    column
      (attrs <> [padding 6 0 6 0, focusing block])
      ( [ label
            ([keyed "empty", ink muted] <> body 400 (textSize settings))
            "Os títulos desta página vão aparecer aqui."
        | null chapters
        ]
          <> [ rich
                 ( [ keyed (number chapter.key)
                   , ink muted
                   , padding 3 8 3 (22 * fromIntegral chapter.level)
                   , onTap (write block [Focus chapter.key (T.length chapter.title)])
                   ]
                     <> body 400 (textSize settings)
                 )
                 (runs "body" muted chapter.title)
             | chapter <- chapters
             ]
      )
  (Prose _, _) -> phrase block placing
  where
    attrs = keyed "text" : placing
    line = block.line
    settings = block.model.settings
    ground = case block.paint of
      Filled color -> mix color deep 0.16
      _ -> deep

phrase :: Block -> [Attr Model.Msg] -> View Model.Msg
phrase block placing
  | T.null source =
      label
        ( attrs
            <> dressed block
            <> [ ink (faded muted 0.7)
               , focusing block
               ]
        )
        (if block.alone then "Escreva aqui" else "")
  | Just equation <- blockOf source =
      rich
        ( attrs
            <> dressed block
            <> [ centered
               , leading (textSize settings * 2)
               , padding 8 0 8 0
               , focusing block
               ]
        )
        (formula equation)
  | Just question <- T.stripSuffix " #card" source =
      flow
        ([keyed "card", gap 4, focusing block] <> washed block <> placing)
        [ sentence (keyed "text" : lettered settings block.paint line.kind) question
        , cardTag block
        ]
  | Just title <- T.stripSuffix " #map" source =
      flow
        ([keyed "mapped", gap 6, focusing block] <> washed block <> placing)
        [ sentence (keyed "text" : lettered settings block.paint line.kind) title
        , stack
            [keyed "tag", height (leadingOf settings line.kind)]
            [icon "branches" (textSize settings) muted [keyed "icon", place Middle Middle]]
        ]
  | otherwise = sentence (attrs <> dressed block) source
  where
    attrs = keyed "text" : placing
    line = block.line
    source = line.source
    settings = block.model.settings
    sentence dressing shown =
      rich
        (dressing <> [onTapAt (reach . touched shown . (.offset))])
        (runs (letteringOf line.kind).family block.tone shown)
    reach = \case
      On page -> Model.Open page
      Out address -> Model.Visit address
      At offset -> write block [Focus line.key offset]

focusing :: Block -> Attr Model.Msg
focusing block = onTap (write block [Focus block.line.key (T.length block.line.source)])

dressed :: Block -> [Attr msg]
dressed block = lettered block.model.settings block.paint block.line.kind <> washed block

washed :: Block -> [Attr msg]
washed block = case block.paint of
  Filled color
    | block.line.kind /= Callout ->
        [ margin 2 0 2 0
        , padding 8 14 8 14
        , corner radius.block
        , fill (mix color bg wash)
        ]
  _ -> []

editing :: Block -> Field -> [Attr Model.Msg] -> View Model.Msg
editing block writing attrs =
  field
    ( attrs
        <> [ caret writing.cursor writing.revision
           , tint accent
           , onType (Model.Typing block.page)
           , onSelect Model.Picked
           , onErase (write block [if block.line.kind == Paragraph then JoinAbove else Unstyle])
           ]
    )
    writing.input
