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
import React.Basic (JSX)
import React.Basic.DOM as R

data Trigger = Command | Mention | PageLink | Symbol

derive instance Eq Trigger

type Match = { trigger :: Trigger, query :: String, from :: Int, to :: Int }

data Insertion = Insert String Int | TurnInto Kind | NewPage | NewTable | Quiz | Paint (Maybe String) | Duplicate | Erase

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
      day = if finds query "Hoje" then [ { label: "Hoje", hint: "diário", icon: Icon.day, group: "", action: Insert ("[[" <> today <> "]] ") 0 } ] else []
    in
      day <> Array.take 7 (map (link " " "") (Array.filter matches pages))
  PageLink ->
    let
      wanted = trim match.query
      existing = Array.filter matches pages
      isNew = wanted /= "" && not (Array.any (\page -> toLower page == toLower wanted) pages)
      create = if isNew then [ link "" "Criar página" wanted ] else []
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
  [ basic "Texto" "" "paragrafo" Icon.text (TurnInto Text)
  , basic "Título" "#" "h1 cabecalho" Icon.title (TurnInto Title)
  , basic "Subtítulo" "##" "h2 cabecalho" Icon.subtitle (TurnInto Subtitle)
  , basic "Tópico" "###" "h3 cabecalho subtitulo menor" Icon.heading (TurnInto Heading)
  , basic "Tarefa" "[]" "todo checkbox marcar" Icon.task (TurnInto Task)
  , basic "Lista" "-" "bullet marcador topico" Icon.list (TurnInto Bullet)
  , basic "Lista numerada" "1." "ordem passos" Icon.numbers (TurnInto (Number "1. "))
  , basic "Lista que abre e fecha" "+" "toggle alternante recolher esconder" Icon.triangle (TurnInto Toggle)
  , basic "Destaque" "!" "callout aviso dica caixa frase" Icon.callout (TurnInto Callout)
  , basic "Citação" ">" "quote" Icon.quote (TurnInto Quote)
  , basic "Tabela" "linhas e colunas" "table planilha grade" Icon.table NewTable
  , basic "Divisória" "---" "linha separador" Icon.divider (Insert "---" 0)
  , basic "Índice" "títulos da página" "sumario toc conteudo" Icon.contents (Insert "[TOC]" 0)
  , basic "Página" "dentro desta" "subpagina nova" Icon.page NewPage
  , study "Cartão" "pergunta e resposta" "card flashcard revisar" Icon.card (Insert " #card" 6)
  , study "Lacuna" "selecione o que esconder" "cloze card completar" Icon.blank (Insert " #card" 6)
  , study "Questão" "com alternativas" "quiz prova multipla" Icon.choices Quiz
  , insert "Link" "[[" "pagina ligar" Icon.link (Insert "[[" 0)
  , insert "Hoje" "@" "data diario dia" Icon.day (Insert ("[[" <> today <> "]]") 0)
  , insert "Marca-texto" "==" "destacar grifar highlight" Icon.highlight (Insert "====" 2)
  , insert "Fórmula" "$" "latex matematica" Icon.formula (Insert "$$" 1)
  , insert "Fórmula em destaque" "$$" "latex matematica bloco" Icon.formula (Insert "$$$$" 2)
  , snippet "Haskell" "haskell"
  , snippet "Python" "python"
  , snippet "C" "c"
  , snippet "C++" "cpp"
  , snippet "Rust" "rust"
  , snippet "JavaScript" "javascript"
  , snippet "TypeScript" "typescript"
  , snippet "SQL" "sql"
  , snippet "Bash" "bash"
  , block "Duplicar" "Ctrl D" "copiar repetir" Icon.copy Duplicate
  , block "Excluir" "" "apagar remover deletar" Icon.trash Erase
  , paint "Sem cor" "tirar padrao" "" Nothing
  ] <> map filled Look.colors
    <> map inked Look.colors
  where
  basic = command "Básico"
  study = command "Para revisar"
  insert = command "Inserir"
  block = command "Este bloco"
  filled { name, tone } = paint ("Fundo " <> name) "cor pintar" ("is-filled " <> tone) (Just name)
  inked { name, tone } = paint ("Texto " <> name) "cor pintar letra" tone (Just (Look.inked name))
  paint label words tone color =
    command "Cor" label "" words (R.span { className: "paint-mark " <> tone, children: [ R.text "A" ] }) (Paint color)
  snippet label language = command "Código" label "" "codigo programa" Icon.code (Insert ("```" <> language <> "\n\n```") 4)
  command group label hint words icon action = { group, words, item: { label, hint, icon, group, action } }

accept :: String -> Match -> Item -> String -> { text :: String, caret :: Int }
accept newPage match item text = case item.action of
  NewPage -> accept newPage match (item { action = Insert ("[[" <> newPage <> "]]") 0 }) text
  Quiz -> bare
  NewTable -> bare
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
