module Lainbit.Mobile.Writing.Toolbar
  ( toolbar
  , suggestions
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Completion (Item (..))
import Lainbit.Editor (Msg (Apply, Choose, InsertCode, Nest, Redo, Reshape, Undo))
import Lainbit.Editor qualified as Editor
import Lainbit.Format (Style (Card, Checkbox, Formula))
import Lainbit.Format qualified as Format
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Notebook (Notebook (..), sheet)
import Lainbit.Mobile.Tokens
import Lainbit.Notes (PageName)
import Lainbit.Table (Change (..))
import Native.View

toolbar :: Notebook -> PageName -> View Model.Msg
toolbar book name =
  slide
    [keyed "toolbar", place Middle End, margin 0 12 12 12, height 46, corner 18, fill raised]
    ( row
        [keyed "tools", pad 5]
        (maybe writing shaping (Editor.focusedGrid (sheet name book)))
    )
  where
    writing =
      [ symbol "bold" (Apply Format.Bold book.range)
      , divider "marks"
      , insert "block" "Código" purple.tone (InsertCode "")
      , insert "task" "Tarefa" green.tone (Apply Checkbox book.range)
      , insert "card" "Cartão" pink.tone (Apply Card book.range)
      , insert "blank" "Lacuna" accent (Apply Format.Blank book.range)
      , insert "formula" "Fórmula" yellow.tone (Apply Formula book.range)
      , insert "link" "Link" blue.tone (Apply Format.PageLink book.range)
      , divider "blocks"
      , symbol "outdent" (Nest (-1))
      , symbol "indent" (Nest 1)
      , divider "history"
      , symbol "undo-thin" Undo
      , symbol "redo" Redo
      ]
    shaping key =
      [ symbol "bold" (Apply Format.Bold book.range)
      , insert "formula" "Fórmula" yellow.tone (Apply Formula book.range)
      , divider "grow"
      , insert "row-add" "Linha" foreground (Reshape key AddRow)
      , insert "column-add" "Coluna" foreground (Reshape key AddColumn)
      , divider "drop"
      , insert "row-drop" "Tirar linha" foreground (Reshape key DropRow)
      , insert "column-drop" "Tirar coluna" foreground (Reshape key DropColumn)
      , divider "history"
      , symbol "undo-thin" Undo
      , symbol "redo" Redo
      ]
    divider place' = column [keyed place', width 2, height 20, margin 0 7 0 7, fill line] []
    symbol shape msg =
      stack
        [keyed shape, width 38, height 36, onTap (Model.Write name [msg])]
        [icon shape 18 foreground [keyed "icon", place Middle Middle]]
    insert shape title hue msg =
      row
        [keyed shape, height 36, padding 0 10 0 10, gap 7, onTap (Model.Write name [msg])]
        [ icon shape 18 (legible hue) [keyed "icon"]
        , label ([keyed "title", ink foreground, single] <> controlText <> [leading 20]) title
        ]

suggestions :: Editor.Model -> PageName -> [View Model.Msg]
suggestions model name =
  [ scroll
      [ keyed "suggestions"
      , place Start End
      , margin 0 0 66 24
      , width 320
      , height
          ( min
              248
              ( itemHeight * fromIntegral (length offered)
                  + (if all (T.null . (.group)) offered then 8 else 38)
              )
          )
      , corner 10
      , fill raised
      ]
      (column [keyed "items", pad 4] (concat (zipWith3 section [0 ..] offered ("" : map (.group) offered))))
  | not (null offered)
  ]
  where
    offered = Editor.choices model
    itemHeight = 40
    section :: Int -> Item -> Text -> [View Model.Msg]
    section index choice before =
      [ label
          ([keyed ("group-" <> choice.group), ink muted, padding 10 8 4 8] <> body 600 12 <> [leading 16])
          choice.group
      | choice.group /= before
      , not (T.null choice.group)
      ]
        <> [item index choice]
    item :: Int -> Item -> View Model.Msg
    item index choice =
      row
        ( [ keyed (number index)
          , height itemHeight
          , padding 0 8 0 8
          , gap 10
          , corner 6
          , onTap (Model.Write name [Choose index])
          ]
            <> [fill (faded foreground 0.09) | index == 0]
        )
        [ label
            ( [ keyed "label"
              , grow
              , ink foreground
              , single
              ]
                <> body 400 14.5
                <> [leading 19.6]
            )
            choice.label
        , label ([keyed "hint", ink muted, single] <> body 400 12.5 <> [leading 17]) choice.hint
        ]
