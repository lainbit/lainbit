module Lainbit.View.Outliner.Prose
  ( mkProse
  ) where

import Prelude
import Lainbit.Dom.Event (fromSynthetic, isShifted)
import Prim hiding (Row)

import Control.Alternative (guard)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Timer (setTimeout)
import Effect.Uncurried (mkEffectFn1, runEffectFn1)
import Lainbit.Device.Cards (cardsIn)
import Lainbit.Dom (keyHandler, onCopyRange, onEdit, onLeave, onPoint)
import Lainbit.Editor.Command as Command
import Lainbit.Editor.Focus (Landing(..))
import Lainbit.Editor.Focus as Focus
import Lainbit.Editor.Rows (familyOf, headingLevel, linkSpan, prefixLength, unlinked)
import Lainbit.Format as Format
import Lainbit.Markup as Markup
import Lainbit.Outline (Row)
import Lainbit.Outline as Outline
import Lainbit.Rich as Rich
import Lainbit.View.Bubble (mkBubble)
import Lainbit.View.Outliner.CardTag (cardTag)
import Lainbit.View.Outliner.Completions (completions)
import Lainbit.View.Outliner.Contents (contents)
import Lainbit.View.Outliner.Context (Context)
import Lainbit.View.Outliner.Equation (mathPanel)
import Lainbit.View.Outliner.Formatting (decorate, format, relink)
import Lainbit.View.Outliner.LinkCard (linkCard)
import Lainbit.View.Outliner.Paste (pasteInto)
import Lainbit.Words.Outliner (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (EventHandler, handler_)

mkProse :: Effect (Context -> Row -> JSX)
mkProse = do
  bubble <- mkBubble
  let
    prose ctx row
      | ctx.edits.isFocused row = editor ctx row
      | otherwise = display ctx row

    editor ctx@{ edits, commands } row = R.div
      { className: if isRule then "block-editor is-rule" else "block-editor"
      , children:
          [ R.div { className: "block-mirror", children: if isRule then [ R.hr {} ] else Markup.live (Format.body row.text) <> [ R.text " " ] }
          , inlineMath ctx row
          , R.textarea
              { id: edits.area row.id
              , value: Rich.shown (Format.body row.text)
              , onPaste: pasteInto edits row
              , onCopy: copying row
              , onCut: copying row
              , rows: 1
              , spellCheck: false
              , placeholder: placeholderFor (Format.kindOf row.text)
              , onChange: onEdit \typed -> do
                  edits.write row typed
                  ctx.setMathSpot { id: row.id, value: typed.value, caret: typed.caret }
              , onSelect: onEdit \{ value, caret } -> ctx.setMathSpot { id: row.id, value, caret }
              , onKeyDown: keyHandler (commands.onKey row)
              , onFocus: handler_ (edits.setFocus (Focus.entered row.id))
              , onBlur: onLeave (edits.setFocus (Focus.left row.id <<< Focus.closedMenu))
              }
          , case edits.focus.menu of
              Just open | commands.showsMenu open -> completions
                { choices: commands.choices
                , menu: open
                , onPoint: commands.perform <<< Command.PointMenu
                , onChoose: commands.choose row
                , onClose: commands.perform Command.CloseMenu
                }
              _ -> empty
          , bubble
              { area: edits.area row.id
              , source: Format.body row.text
              , kind: Format.label (Format.kindOf row.text)
              , linkRequests: ctx.linkRequests
              , onMark: decorate edits
              , onFormula: format edits Format.formula
              , onPage: format edits Format.link
              , onLink: relink edits row
              , onMore: ctx.blockMenu.open row.id
              }
          ]
      }
      where
      isRule = row.text == "---"

  pure prose

display :: Context -> Row -> JSX
display ctx row = R.div
  { className: "block-text"
  , onClick: mkEffectFn1 \event -> do
      shifted <- isShifted (fromSynthetic event)
      unless shifted $ runEffectFn1
        ( onPoint (Rich.shown (Format.body row.text)) \{ start, end } ->
            ctx.edits.land (Shown start end) { id: row.id, offset: prefixLength row.text + end }
        )
        event
  , children: rowContent ctx row
  }

rowContent :: Context -> Row -> Array JSX
rowContent ctx@{ edits } row
  | row.text == "" = [ R.span { className: "placeholder", children: [ R.text words.writeHere ] } ]
  | row.text == "---" = [ R.hr {} ]
  | row.text == "[TOC]" = [ contents edits.jumpTo (Array.mapMaybe entryOf edits.doc.rows) ]
  | otherwise = Markup.renderWith
      { tag: if Outline.isCard row then cardFor ctx row else Markup.plainLook.tag
      , link: linkCard { onEdit: editLink ctx row, onUnlink: unlink ctx row }
      }
      (Format.body row.text)

entryOf :: Row -> Maybe { id :: Outline.RowId, level :: Int, text :: String }
entryOf row = headingLevel row <#> \level -> { id: row.id, level, text: Rich.shown (Format.body row.text) }

editLink :: Context -> Row -> String -> Effect Unit
editLink ctx row url = for_ (linkSpan url row.text) \{ start, end } -> do
  let before = prefixLength row.text
  ctx.edits.land (At (start - before) (end - before)) { id: row.id, offset: end }
  void (setTimeout 60 ctx.askLink)

unlink :: Context -> Row -> String -> Effect Unit
unlink { edits } row url = for_ (unlinked url row.text) \text -> edits.change (Outline.setText row.id text edits.doc)

cardFor :: Context -> Row -> JSX
cardFor { name, edits, dueIds } row = cardTag
  { text: row.text
  , cards
  , isDue: Array.any (\card -> Array.elem card.cardId dueIds) cards
  , onEmpty: edits.apply (Outline.addChild row.id edits.doc)
  }
  where
  cards = cardsIn { name, lines: map (\line -> { indent: Int.toNumber line.indent, text: line.text }) (Array.cons row (familyOf row edits.doc)) }

inlineMath :: Context -> Row -> JSX
inlineMath ctx row = fromMaybe empty do
  spot <- ctx.mathSpot
  guard (spot.id == row.id && spot.value == Rich.shown (Format.body row.text))
  pure $ mathPanel
    { area: ctx.edits.area row.id
    , spot: { value: spot.value, caret: spot.caret }
    , onInsert: ctx.edits.write row
    , onSpot: \{ value, caret } -> ctx.setMathSpot { id: row.id, value, caret }
    }

copying :: Row -> EventHandler
copying row = onCopyRange \range -> Just (Rich.copied (Format.body row.text) range)

placeholderFor :: Format.Kind -> String
placeholderFor = case _ of
  Format.Title -> words.placeholders.title
  Format.Subtitle -> words.placeholders.subtitle
  Format.Heading -> words.placeholders.heading
  Format.Task -> words.placeholders.task
  Format.Bullet -> words.placeholders.list
  Format.Number _ -> words.placeholders.list
  Format.Quote -> words.placeholders.quote
  Format.Toggle -> words.placeholders.toggle
  Format.Callout -> words.placeholders.callout
  _ -> words.placeholders.text
