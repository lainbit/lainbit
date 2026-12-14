module Lainbit.Markup
  ( Token(..)
  , tokenize
  , render
  , live
  , renderOutline
  , moment
  , plain
  , withoutTask
  ) where

import Prelude

import Control.Alternative (guard, (<|>))
import Data.Array as Array
import Data.Foldable (foldl, intercalate)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), Replacement(..), contains, replaceAll, split, stripPrefix, toLower, toUpper, trim)
import Data.String.CodeUnits (drop, indexOf, lastIndexOf, length, take)
import Lainbit.Katex (mathHtml)
import Lainbit.Format (body)
import Lainbit.Moment as Moment
import Lainbit.Player as Player
import Lainbit.Route (Route(..), href)
import Lainbit.Types (Block)
import Lainbit.View.Icon as Icon
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.DOM.Events (preventDefault, stopPropagation)
import React.Basic.Events (EventHandler, handler)

data Token
  = Plain String
  | Bold String
  | Italic String
  | Strike String
  | Code String
  | CodeBlock String
  | Math String
  | MathBlock String
  | Link String
  | WebLink { label :: String, url :: String }
  | Blank String

derive instance Eq Token

type Delimiter = { open :: String, close :: String, hugs :: Boolean, make :: String -> Token }

type Match = { at :: Int, token :: Token, delimiter :: Delimiter, rest :: String }

delimiters :: Array Delimiter
delimiters =
  [ { open: "```", close: "```", hugs: false, make: CodeBlock <<< dropLanguage }
  , { open: "`", close: "`", hugs: false, make: Code }
  , { open: "$$", close: "$$", hugs: false, make: MathBlock }
  , { open: "$", close: "$", hugs: true, make: Math }
  , { open: "**", close: "**", hugs: false, make: Bold }
  , { open: "*", close: "*", hugs: true, make: Italic }
  , { open: "~~", close: "~~", hugs: true, make: Strike }
  , { open: "[[", close: "]]", hugs: false, make: Link <<< trim }
  , { open: "{{", close: "}}", hugs: false, make: Blank }
  ]

plain :: String -> String
plain = withoutTask >>> tokenize >>> map content >>> intercalate ""
  where
  content = case _ of
    Plain text -> text
    Bold text -> text
    Italic text -> text
    Strike text -> text
    Code text -> text
    CodeBlock text -> text
    Math text -> replaceAll (Pattern "\\") (Replacement "") text
    MathBlock text -> replaceAll (Pattern "\\") (Replacement "") text
    Link text -> text
    WebLink link -> link.label
    Blank text -> text

withoutTask :: String -> String
withoutTask text = fromMaybe text (stripPrefix (Pattern "TODO ") text <|> stripPrefix (Pattern "DONE ") text)

dropLanguage :: String -> String
dropLanguage code = maybe code (\end -> drop (end + 1) code) (indexOf (Pattern "\n") code)

tokenize :: String -> Array Token
tokenize = go []
  where
  go acc "" = acc
  go acc source = case firstMatch source of
    Nothing -> Array.snoc acc (Plain source)
    Just found ->
      let
        before = if found.at == 0 then acc else Array.snoc acc (Plain (take found.at source))
      in
        go (Array.snoc before found.token) found.rest

firstMatch :: String -> Maybe Match
firstMatch source = foldl earliest Nothing (Array.mapMaybe match delimiters <> Array.fromFoldable (webLink source))
  where
  earliest :: Maybe Match -> Match -> Maybe Match
  earliest best candidate = case best of
    Just b | b.at <= candidate.at -> best
    _ -> Just candidate

  match :: Delimiter -> Maybe Match
  match = matchFrom 0

  matchFrom :: Int -> Delimiter -> Maybe Match
  matchFrom start d = do
    at <- (start + _) <$> indexOf (Pattern d.open) (drop start source)
    let
      body = drop (at + length d.open) source
      found = do
        end <- indexOf (Pattern d.close) body
        guard (end > 0)
        guard (not d.hugs || hugs (take 1 (drop (at - 1) (take at source))) (take end body))
        pure { at, token: d.make (take end body), delimiter: d, rest: drop (end + length d.close) body }
    if d.hugs then found <|> matchFrom (at + length d.open) d else found

webLink :: String -> Maybe Match
webLink source = do
  middle <- indexOf (Pattern "](http") source
  at <- lastIndexOf (Pattern "[") (take middle source)
  size <- indexOf (Pattern ")") (drop (middle + 2) source)
  let
    label = drop (at + 1) (take middle source)
    url = take size (drop (middle + 2) source)
  guard (label /= "" && not (contains (Pattern " ") url))
  pure
    { at
    , token: WebLink { label, url }
    , delimiter: { open: "[", close: ")", hugs: false, make: Plain }
    , rest: drop (middle + 3 + size) source
    }

hugs :: String -> String -> Boolean
hugs previous inner =
  not (isWordEnd previous) && trim inner == inner && take 1 inner /= "*" && indexOf (Pattern "\n") inner == Nothing

isWordEnd :: String -> Boolean
isWordEnd text = toLower text /= toUpper text || (text >= "0" && text <= "9")

live :: String -> Array JSX
live source = case firstMatch source of
  Nothing -> [ R.text source ]
  Just found ->
    let
      { open, close } = found.delimiter
      raw = take (length source - length found.rest - found.at) (drop found.at source)
      inner = take (length raw - length open - length close) (drop (length open) raw)
    in
      [ R.text (take found.at source)
      , R.span
          { className: "live " <> liveClass found.token
          , children: [ mark open, R.text inner, mark close ]
          }
      ] <> live found.rest
  where
  mark text = R.span { className: "live-mark", children: [ R.text text ] }

liveClass :: Token -> String
liveClass = case _ of
  Bold _ -> "live-bold"
  Italic _ -> "live-italic"
  Strike _ -> "live-strike"
  Link _ -> "live-link"
  WebLink _ -> "live-link"
  Math _ -> "live-math"
  MathBlock _ -> "live-math"
  Blank _ -> "live-blank"
  _ -> "live-code"

render :: String -> Array JSX
render source = tokenize source >>= renderToken

renderToken :: Token -> Array JSX
renderToken = case _ of
  Plain text -> renderPlain text
  Bold text -> [ R.strong_ [ R.text text ] ]
  Italic text -> [ R.em_ [ R.text text ] ]
  Strike text -> [ R.s_ [ R.text text ] ]
  Code text -> [ R.code_ [ R.text text ] ]
  CodeBlock text -> [ R.pre_ [ R.code_ [ R.text text ] ] ]
  Math source -> [ R.span { dangerouslySetInnerHTML: { __html: mathHtml false source } } ]
  MathBlock source -> [ R.div { className: "math-block", dangerouslySetInnerHTML: { __html: mathHtml true source } } ]
  Blank "?" -> [ R.span { className: "hole", title: "Lacuna", children: [ R.text "?" ] } ]
  Blank text -> [ R.mark { className: "blank", children: render text } ]
  WebLink { label, url }
    | Just found <- Moment.read ("[" <> label <> "](" <> url <> ")") -> [ moment found ]
    | otherwise -> [ R.a { href: url, target: "_blank", rel: "noreferrer", title: url, onClick: keepClick, children: [ R.text label ] } ]
  Link name ->
    [ R.a { className: "page-link", href: href (Page name), title: "Shift+clique abre ao lado", onClick: keepClick, children: [ R.text name ] } ]

moment :: Moment.Moment -> JSX
moment { label, video, seconds, prefix } = R.a
  { className: "moment"
  , href: fromMaybe "" (Array.head (split (Pattern ")") (drop (length label + 3) prefix)))
  , title: "Ir para " <> label <> " da aula"
  , onMouseDown: keepPress
  , onClick: Player.visit video seconds
  , children: [ Icon.play, R.text label ]
  }

renderPlain :: String -> Array JSX
renderPlain text = intercalate [ R.text " " ] (map (Array.singleton <<< word) (split (Pattern " ") text))
  where
  word w
    | w == "#card" = R.span { className: "card-tag", children: [ R.text "#card" ] }
    | isUrl w = R.a { href: w, target: "_blank", rel: "noreferrer", onClick: keepClick, children: [ R.text w ] }
    | otherwise = R.text w

  isUrl w = startsWith "https://" w || startsWith "http://" w
  startsWith prefix w = stripPrefix (Pattern prefix) w /= Nothing

keepPress :: EventHandler
keepPress = handler (preventDefault <<< stopPropagation) \_ -> pure unit

keepClick :: EventHandler
keepClick = handler stopPropagation \_ -> pure unit

renderOutline :: Array Block -> JSX
renderOutline blocks = R.div { className: "outline", children: map row blocks }
  where
  row block = R.div
    { className: "block"
    , style: R.css { "--depth": block.indent }
    , children:
        [ R.span { className: "handle", children: [ R.span { className: "bullet", children: [] } ] }
        , R.div { className: "block-text", children: render (body block.text) }
        ]
    }
