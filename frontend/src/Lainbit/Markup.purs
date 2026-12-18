module Lainbit.Markup
  ( render
  , renderWith
  , Look
  , plainLook
  , live
  , renderOutline
  , moment
  , plain
  , withoutTask
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (intercalate)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), Replacement(..), replaceAll, split, stripPrefix, trim)
import Data.String.CodeUnits (drop, indexOf, length)
import Foreign.Object as Object
import Lainbit.Dom.Event (containing, stopping)
import Lainbit.Katex (math)
import Lainbit.Format (Kind(..), body, isItem, kindOf)
import Lainbit.Moment as Moment
import Lainbit.Picture (Picture)
import Lainbit.Picture as Picture
import Lainbit.Player as Player
import Lainbit.Rich (Mark(..), Node)
import Lainbit.Rich as Rich
import Lainbit.Route (href)
import Lainbit.Route as Route
import Lainbit.Sound (Sound)
import Lainbit.Sound as Sound
import Lainbit.Table (Table)
import Lainbit.Table as Table
import Lainbit.Types (Block)
import Lainbit.View.Icon as Icon
import Lainbit.Words.Syntax (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (EventHandler)

plain :: String -> String
plain = withoutTask >>> Rich.parse >>> map content >>> intercalate ""
  where
  content = case _ of
    Rich.Plain { text } -> text
    Rich.Solid { solid: Rich.Fence, inner } -> dropLanguage inner
    Rich.Solid { inner } -> replaceAll (Pattern "\\") (Replacement "") inner
    Rich.Marked { inside } -> intercalate "" (map content inside)

withoutTask :: String -> String
withoutTask text = fromMaybe text (stripPrefix (Pattern "TODO ") text <|> stripPrefix (Pattern "DONE ") text)

dropLanguage :: String -> String
dropLanguage code = maybe code (\end -> drop (end + 1) code) (indexOf (Pattern "\n") code)

live :: String -> Array JSX
live = Rich.parse >>> map piece
  where
  piece = case _ of
    Rich.Plain { text } -> R.span_ (livePlain text)
    Rich.Solid { solid, text } -> R.span { className: if solid == Rich.Fence then "live-code" else "live-math", children: [ R.text text ] }
    Rich.Marked { mark, inside } -> R.span { className: liveClass mark, children: map piece inside }

livePlain :: String -> Array JSX
livePlain text = intercalate [ R.text " " ] (map (Array.singleton <<< word) (split (Pattern " ") text))
  where
  word w
    | w == "#card" = R.span { className: "live-tag is-card", children: [ R.text w, Icon.flashcard ] }
    | w == "#map" = R.span { className: "live-tag is-map", children: [ R.text w, Icon.branches ] }
    | otherwise = R.text w

liveClass :: Mark -> String
liveClass = case _ of
  Bold -> "live-bold"
  Italic -> "live-italic"
  Strike -> "live-strike"
  Highlight -> "live-highlight"
  Blank -> "live-blank"
  Web _ -> "live-link"
  Page -> "live-link"
  Code -> "live-code"

type Look = { tag :: JSX, link :: String -> Array JSX -> JSX }

plainLook :: Look
plainLook =
  { tag: R.span { className: "card-tag", title: words.cardTag, _data: Object.singleton "label" words.card, children: [ Icon.flashcard ] }
  , link: \url children -> R.a { href: url, target: "_blank", rel: "noreferrer", title: url, onClick: keepClick, children }
  }

render :: String -> Array JSX
render = renderWith plainLook

renderWith :: Look -> String -> Array JSX
renderWith look = Rich.parse >=> renderNode look

renderNode :: Look -> Node -> Array JSX
renderNode look = case _ of
  Rich.Plain { text } -> renderPlain look text
  Rich.Solid { solid: Rich.Fence, inner } -> [ R.pre_ [ R.code_ [ R.text (dropLanguage inner) ] ] ]
  Rich.Solid { solid: Rich.Math, inner } -> [ math { display: false, source: inner, className: "math-inline" } ]
  Rich.Solid { solid: Rich.MathBlock, inner } -> [ math { display: true, source: inner, className: "math-block" } ]
  Rich.Marked { mark, inside } -> renderMark look mark inside

renderMark :: Look -> Mark -> Array Node -> Array JSX
renderMark look mark inside = case mark of
  Bold -> [ R.strong_ children ]
  Italic -> [ R.em_ children ]
  Strike -> [ R.s_ children ]
  Highlight -> [ R.mark { className: "highlight", children } ]
  Code -> [ R.code_ [ R.text text ] ]
  Blank
    | text == "?" -> [ R.span { className: "hole", title: words.blank, children: [ R.text "?" ] } ]
    | otherwise -> [ R.mark { className: "blank", children } ]
  Web url
    | Just found <- Moment.read ("[" <> text <> "](" <> url <> ")") -> [ moment found ]
    | otherwise -> [ look.link url children ]
  Page -> [ pageLink (trim text) ]
  where
  children = inside >>= renderNode look
  text = intercalate "" (map wordsOf inside)
  wordsOf = case _ of
    Rich.Plain node -> node.text
    Rich.Solid node -> node.text
    Rich.Marked node -> intercalate "" (map wordsOf node.inside)

pageLink :: String -> JSX
pageLink name = R.a
  { className: "page-link"
  , href: href (Route.Page name)
  , title: words.openBeside
  , onClick: keepClick
  , children: [ R.text name ]
  }

moment :: Moment.Moment -> JSX
moment { label, video, seconds, prefix } = R.a
  { className: "moment"
  , href: fromMaybe "" (Array.head (split (Pattern ")") (drop (length label + 3) prefix)))
  , title: words.jumpTo label
  , onMouseDown: keepPress
  , onClick: Player.visit video seconds
  , children: [ Icon.play, R.text label ]
  }

renderPlain :: Look -> String -> Array JSX
renderPlain look text = intercalate [ R.text " " ] (map (Array.singleton <<< word) (split (Pattern " ") text))
  where
  word w
    | w == "#card" = look.tag
    | w == "#map" = R.span { className: "map-tag", children: [ Icon.branches ] }
    | isUrl w = R.a { href: w, target: "_blank", rel: "noreferrer", onClick: keepClick, children: [ R.text w ] }
    | otherwise = R.text w

  isUrl w = startsWith "https://" w || startsWith "http://" w
  startsWith prefix w = stripPrefix (Pattern prefix) w /= Nothing

keepPress :: EventHandler
keepPress = containing (pure unit)

keepClick :: EventHandler
keepClick = stopping (pure unit)

renderOutline :: { picture :: Picture -> JSX, sound :: Sound -> JSX } -> Array Block -> JSX
renderOutline views blocks = R.div { className: "outline", children: map row blocks }
  where
  row block = R.div
    { className: "block " <> styleOf (kindOf block.text)
    , style: R.css { "--depth": block.indent }
    , children:
        [ R.span { className: "handle", children: [ R.span { className: "bullet", children: [] } ] }
        , lead block.text
        , case Table.fromText block.text, Sound.fromText block.text, Picture.fromText block.text of
            Just table, _, _ -> renderTable table
            _, Just sound, _ -> views.sound sound
            _, _, Just picture -> views.picture picture
            _, _, _
              | block.text == "---" -> R.hr {}
              | otherwise -> R.div { className: "block-text", children: render (body block.text) }
        ]
    }

  lead text = case kindOf text of
    Bullet -> mark "" [ R.span { className: "list-dot" } ]
    Number number -> mark " list-number" [ R.text (trim number) ]
    Toggle -> mark " fold is-open" [ Icon.caret ]
    Task -> box false
    Done -> box true
    Callout -> R.span { className: "callout-icon", children: [ R.text "💡" ] }
    Moment _ -> maybe empty moment (Moment.read text)
    _ -> empty

  mark name children = R.span { className: "list-mark" <> name, children }

  box checked = R.input { type: "checkbox", className: "task", checked, readOnly: true, disabled: true }

  styleOf = case _ of
    Title -> "is-title"
    Subtitle -> "is-subtitle"
    Heading -> "is-heading"
    Quote -> "is-quote"
    Callout -> "is-callout"
    Done -> "is-item is-checked"
    kind -> if isItem kind then "is-item" else ""

renderTable :: Table -> JSX
renderTable { head, rows } = R.div
  { className: "table"
  , children:
      [ R.table_
          [ R.thead_ [ R.tr_ (map (\cell -> R.th_ (render cell)) head) ]
          , R.tbody_ (map (\row -> R.tr_ (map (\cell -> R.td_ (render cell)) row)) rows)
          ]
      ]
  }
