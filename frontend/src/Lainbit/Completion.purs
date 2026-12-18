module Lainbit.Completion
  ( Trigger(..)
  , Match
  , Item
  , Insertion(..)
  , detect
  , items
  , accept
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains, stripPrefix, toLower, trim)
import Data.String.CodeUnits (drop, indexOf, lastIndexOf, length, take)
import Lainbit.Emoji (emojis)
import Lainbit.Format (Kind(..), turnInto)
import Lainbit.Look as Look
import Lainbit.Search (finds, simplify)
import Lainbit.View.Icon as Icon
import Lainbit.Words.Completion (aliases, words)
import React.Basic (JSX)
import React.Basic.DOM as R

data Trigger = Command | Mention | PageLink | Symbol

derive instance Eq Trigger

type Match = { trigger :: Trigger, query :: String, from :: Int, to :: Int }

data Insertion = Insert String Int | TurnInto Kind | NewPage | NewTable | NewCode String | NewPicture Boolean | NewSound | Quiz | Paint (Maybe String) | Duplicate | Erase

type Item = { label :: String, hint :: String, icon :: JSX, group :: String, action :: Insertion }

detect :: String -> Int -> Maybe Match
detect text caret = case pageLink of
  Just found -> Just found
  Nothing -> opened "/" Command (\query -> not (contains (Pattern " ") query)) <|> opened "@" Mention (\query -> take 1 query /= " " && length query < 40)
    <|> opened ":" Symbol (\query -> length query > 1 && not (contains (Pattern " ") query))
  where
  before = take caret text

  pageLink = do
    at <- lastIndexOf (Pattern "[[") before
    let query = drop (at + 2) before
    if contains (Pattern "]") query || contains (Pattern "\n") query then Nothing
    else Just { trigger: PageLink, query, from: at, to: caret }

  opened mark trigger accepts = do
    at <- lastIndexOf (Pattern mark) before
    let
      query = drop (at + 1) before
      previous = take 1 (drop (at - 1) before)
      opensWord = at == 0 || previous == " " || previous == "\n"
    if opensWord && accepts query && not (contains (Pattern "\n") query) then Just { trigger, query, from: at, to: caret }
    else Nothing

items :: String -> Array String -> Match -> Array Item
items today pages match = case match.trigger of
  Command | query == "" -> map _.item (commands today)
  Command ->
    let
      { yes, no } = Array.partition (\c -> startsWith c.item.label) (commands today)
      others = Array.filter (\c -> finds query (c.item.label <> " " <> c.words <> " " <> c.group)) no
    in
      map (\c -> c.item { group = "" }) (yes <> others)
  Symbol -> Array.take 8 (map emojiItem (Array.filter (\emoji -> finds match.query (emoji.name <> " " <> emoji.words)) emojis))
  Mention ->
    let
      day = if finds query (words.today <> " " <> aliases.today) then [ { label: words.today, hint: words.journal, icon: Icon.day, group: "", action: Insert ("[[" <> today <> "]] ") 0 } ] else []
    in
      day <> Array.take 7 (map (link " " "") (Array.filter matches pages))
  PageLink ->
    let
      wanted = trim match.query
      existing = Array.filter matches pages
      isNew = wanted /= "" && not (Array.any (\page -> toLower page == toLower wanted) pages)
      create = if isNew then [ link "" words.createPage wanted ] else []
    in
      Array.take 7 (map (link "" "") existing) <> create
  where
  query = simplify match.query
  matches = finds match.query
  emojiItem { symbol, name } =
    { label: name
    , hint: ""
    , icon: R.span { className: "menu-emoji", children: [ R.text symbol ] }
    , group: ""
    , action: Insert (symbol <> " ") 0
    }
  startsWith label = stripPrefix (Pattern query) (simplify label) /= Nothing
  link after hint page = { label: page, hint, icon: Icon.page, group: "", action: Insert ("[[" <> page <> "]]" <> after) 0 }

type Command = { group :: String, words :: String, item :: Item }

commands :: String -> Array Command
commands today =
  [ basic _.text "" Icon.text (TurnInto Text)
  , basic _.title "#" Icon.title (TurnInto Title)
  , basic _.subtitle "##" Icon.subtitle (TurnInto Subtitle)
  , basic _.heading "###" Icon.heading (TurnInto Heading)
  , basic _.task "[]" Icon.task (TurnInto Task)
  , basic _.bullet "-" Icon.list (TurnInto Bullet)
  , basic _.numbered "1." Icon.numbers (TurnInto (Number "1. "))
  , basic _.toggle "+" Icon.triangle (TurnInto Toggle)
  , basic _.callout "!" Icon.callout (TurnInto Callout)
  , basic _.quote ">" Icon.quote (TurnInto Quote)
  , basic _.table words.hints.table Icon.table NewTable
  , basic _.picture words.hints.picture Icon.image (NewPicture false)
  , basic _.photo words.hints.photo Icon.camera (NewPicture true)
  , basic _.sound words.hints.sound Icon.microphone NewSound
  , basic _.mindMap words.hints.mindMap Icon.branches (Insert " #map" 5)
  , basic _.divider "---" Icon.divider (Insert "---" 0)
  , basic _.contents words.hints.contents Icon.contents (Insert "[TOC]" 0)
  , basic _.page words.hints.page Icon.page NewPage
  , study _.card words.hints.card Icon.card (Insert " #card" 6)
  , study _.blank words.hints.blank Icon.blank (Insert " #card" 6)
  , study _.question words.hints.question Icon.choices Quiz
  , insert _.link "[[" Icon.link (Insert "[[" 0)
  , insert _.today "@" Icon.day (Insert ("[[" <> today <> "]]") 0)
  , insert _.highlight "==" Icon.highlight (Insert "====" 2)
  , insert _.formula "$" Icon.formula (Insert "$$" 1)
  , insert _.formulaBlock "$$" Icon.formula (Insert "$$$$" 2)
  , snippet "Haskell" "haskell"
  , snippet "Python" "python"
  , snippet "C" "c"
  , snippet "C++" "cpp"
  , snippet "Rust" "rust"
  , snippet "JavaScript" "javascript"
  , snippet "TypeScript" "typescript"
  , snippet "SQL" "sql"
  , snippet "Bash" "bash"
  , block _.duplicate "Ctrl D" Icon.copy Duplicate
  , block _.erase "" Icon.trash Erase
  , paint (entry _.noColor) "" Nothing
  ] <> map filled Look.colors
    <> map inked Look.colors
  where
  basic = listed _.basic
  study = listed _.study
  insert = listed _.insert
  block = listed _.block
  listed groupOf entryOf hint icon action = command groupOf (entry entryOf) hint icon action
  entry entryOf =
    let
      shown = entryOf words.commands
      alias = entryOf aliases.commands
    in
      { label: shown.label, words: shown.words <> " " <> alias.label <> " " <> alias.words }
  filled { name, tone, label, alias } =
    paint { label: words.background label, words: words.paint <> " " <> aliases.paint <> " " <> aliases.background alias } ("is-filled " <> tone) (Just name)
  inked { name, tone, label, alias } =
    paint { label: words.ink label, words: words.paint <> " " <> words.lettering <> " " <> aliases.paint <> " " <> aliases.lettering <> " " <> aliases.ink alias } tone (Just (Look.inked name))
  paint found tone color =
    command _.color found "" (R.span { className: "paint-mark " <> tone, children: [ R.text "A" ] }) (Paint color)
  snippet label language = command _.code { label, words: words.code <> " " <> aliases.code } "" Icon.code (NewCode language)
  command groupOf { label, words: found } hint icon action =
    let
      group = groupOf words.groups
    in
      { group, words: found <> " " <> groupOf aliases.groups, item: { label, hint, icon, group, action } }

accept :: String -> Match -> Item -> String -> { text :: String, caret :: Int }
accept newPage match item text = case item.action of
  NewPage -> accept newPage match (item { action = Insert ("[[" <> newPage <> "]]") 0 }) text
  Quiz -> bare
  NewTable -> bare
  NewCode _ -> bare
  NewPicture _ -> bare
  NewSound -> bare
  Paint _ -> bare
  Duplicate -> bare
  Erase -> bare
  Insert new caretBack -> { text: before <> new <> remaining, caret: match.from + length new - caretBack }
  TurnInto kind ->
    let
      turned = turnInto kind (before <> after)
    in
      { text: turned, caret: length turned - length after }
  where
  before = take match.from text
  after = drop match.to text
  bare = { text: before <> after, caret: match.from }
  remaining = case match.trigger, indexOf (Pattern "]]") after of
    PageLink, Just end | not (contains (Pattern "[[") (take end after) || contains (Pattern "\n") (take end after)) -> drop (end + 2) after
    _, _ -> after
