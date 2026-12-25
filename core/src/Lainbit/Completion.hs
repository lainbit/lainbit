module Lainbit.Completion
  ( Trigger (..)
  , Match (..)
  , Item (..)
  , Insertion (..)
  , Lens (..)
  , detect
  , items
  , accept
  , pageLink
  ) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.List (partition)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Emoji (Emoji (..), emojis)
import Lainbit.Format (Kind (..), codeBlock, turnInto)
import Lainbit.Search (finds, simplify)

data Trigger = Command | Link | Mention | Symbol
  deriving stock (Show, Eq)

data Match = Match
  { trigger :: Trigger
  , query :: Text
  , from :: Int
  , to :: Int
  }
  deriving stock (Show, Eq)

data Lens = Album | Camera
  deriving stock (Show, Eq, Enum, Bounded)

data Insertion
  = Insert Text Int
  | TurnInto Kind
  | NewPage
  | NewTable
  | Quiz
  | Shoot Lens
  | Speak
  | Repeat
  | Discard
  | Tinted (Maybe Text)
  deriving stock (Show, Eq)

data Item = Item
  { label :: Text
  , hint :: Text
  , group :: Text
  , insertion :: Insertion
  }
  deriving stock (Show, Eq)

detect :: Text -> Int -> Maybe Match
detect source caret = link <|> command <|> mention <|> symbol
  where
    before = T.take caret source
    link = do
      (upTo, query) <- opened "[["
      guard (not (T.any (== ']') query))
      pure (Match Link query (T.length upTo - 2) caret)
    command = word "/" Command (not . T.any (== ' '))
    mention = word "@" Mention (\query -> not (" " `T.isPrefixOf` query) && T.length query < 40)
    symbol = word ":" Symbol (\query -> T.length query > 1 && not (T.any (== ' ') query))
    word mark trigger accepts = do
      (upTo, query) <- opened mark
      guard (T.takeEnd 1 (T.dropEnd 1 upTo) `elem` ["", " ", "\n"] && accepts query)
      pure (Match trigger query (T.length upTo - 1) caret)
    opened mark = do
      let (upTo, query) = T.breakOnEnd mark before
      guard (not (T.null upTo) && not (T.any (== '\n') query))
      pure (upTo, query)

items :: Text -> [Text] -> Match -> [Item]
items today pages match = case match.trigger of
  Command
    | T.null wanted -> map (.item) (commands today)
    | otherwise -> map (ungrouped . (.item)) (opening <> filter mentioned others)
  Link -> take 7 [link "" page | page <- pages, matches page] <> [link "Criar página" wanted | isNew]
  Mention ->
    [ Item {label = "Hoje", hint = "diário", group = "", insertion = mentioning today}
    | matches "hoje today"
    ]
      <> take
        7
        [ Item {label = page, hint = "", group = "", insertion = mentioning page}
        | page <- pages
        , matches page
        ]
  Symbol ->
    take
      8
      [ Item
          { label = emoji.symbol <> "  " <> emoji.name
          , hint = ""
          , group = ""
          , insertion = Insert (emoji.symbol <> " ") 0
          }
      | emoji <- emojis
      , matches (emoji.name <> " " <> emoji.aliases)
      ]
  where
    mentioning page = Insert ("[[" <> page <> "]] ") 0
    matches = finds match.query
    wanted = T.strip match.query
    isNew = not (T.null wanted) && all ((/= T.toLower wanted) . T.toLower) pages
    link hint page = Item {label = page, hint, group = "", insertion = pageLink page}
    (opening, others) = partition ((simplify wanted `T.isPrefixOf`) . simplify . (.item.label)) (commands today)
    mentioned command = matches (T.unwords [command.item.label, command.item.hint, command.aliases, command.item.group])
    ungrouped item = Item {label = item.label, hint = item.hint, group = "", insertion = item.insertion}

pageLink :: Text -> Insertion
pageLink page = Insert ("[[" <> page <> "]]") 0

data Entry = Entry
  { item :: Item
  , aliases :: Text
  }

commands :: Text -> [Entry]
commands today =
  [ basic "Texto" "" "paragrafo text" (TurnInto Paragraph)
  , basic "Título" "#" "h1 cabecalho title" (TurnInto Title)
  , basic "Subtítulo" "##" "h2 cabecalho subtitle" (TurnInto Subtitle)
  , basic "Tópico" "###" "h3 cabecalho subtitulo menor heading" (TurnInto Heading)
  , basic "Tarefa" "[]" "todo checkbox marcar task" (TurnInto Task)
  , basic "Lista" "-" "bullet marcador topico list" (TurnInto Bullet)
  , basic "Lista numerada" "1." "ordem passos numbered" (TurnInto (Number "1"))
  , basic "Lista que abre e fecha" "+" "toggle alternante recolher esconder" (TurnInto Toggle)
  , basic "Destaque" "!" "callout aviso dica caixa frase" (TurnInto Callout)
  , basic "Citação" ">" "quote" (TurnInto Quote)
  , basic "Tabela" "linhas e colunas" "table planilha grade" NewTable
  , basic "Imagem" "foto do celular" "foto figura arquivo enviar picture" (Shoot Album)
  , basic "Foto do caderno" "abre a câmera" "camera caderno tirar foto imagem photo" (Shoot Camera)
  , basic "Áudio" "explique falando" "gravar voz falar microfone som explicar sound" Speak
  , basic
      "Mapa mental"
      "a lista abaixo vira mapa"
      "mapa mental ideias ramos esquema mind map"
      (Insert " #map" 5)
  , basic "Divisória" "---" "linha separador divider" (Insert "---" 0)
  , basic "Índice" "títulos da página" "sumario toc conteudo contents" (Insert "[TOC]" 0)
  , basic "Página" "dentro desta" "subpagina nova page" NewPage
  , study "Cartão" "pergunta e resposta" "card flashcard revisar" (Insert " #card" 6)
  , study "Lacuna" "selecione o que esconder" "cloze card completar blank" (Insert " #card" 6)
  , study "Questão" "com alternativas" "quiz prova multipla question" Quiz
  , insert "Link" "[[" "pagina ligar" (Insert "[[" 0)
  , insert "Hoje" "@" "data diario dia today" (pageLink today)
  , insert "Marca-texto" "==" "destacar grifar highlight" (Insert "====" 2)
  , insert "Fórmula" "$" "latex matematica formula" (Insert "$$" 1)
  , insert "Fórmula em destaque" "$$" "latex matematica bloco formula" (Insert "$$$$" 2)
  , code "Haskell" "haskell"
  , code "Python" "python"
  , code "C" "c"
  , code "C++" "cpp"
  , code "Rust" "rust"
  , code "JavaScript" "javascript"
  , code "TypeScript" "typescript"
  , code "SQL" "sql"
  , code "Bash" "bash"
  , block "Duplicar" "copiar repetir duplicate" Repeat
  , block "Excluir" "apagar remover deletar delete" Discard
  , paint "Sem cor" "tirar padrao" Nothing
  ]
    <> [paint ("Fundo " <> color) "pintar fundo" (Just color) | color <- colors]
    <> [paint ("Texto " <> color) "pintar letra" (Just ("texto " <> color)) | color <- colors]
  where
    basic = command "Básico"
    study = command "Para revisar"
    insert = command "Inserir"
    block label = command "Este bloco" label ""
    paint label aliases = command "Cor" label "" aliases . Tinted
    code label language = command "Código" label "" "bloco de código" (Insert (codeBlock language) 4)
    command group label hint aliases insertion = Entry {item = Item {label, hint, group, insertion}, aliases}

colors :: [Text]
colors = ["azul", "amarelo", "roxo", "coral", "verde", "laranja", "rosa", "lima", "areia"]

accept :: Match -> Insertion -> Text -> (Text, Int)
accept match insertion source = case insertion of
  Insert new caretBack -> (before <> new <> remaining, match.from + T.length new - caretBack)
  TurnInto kind ->
    let turned = turnInto kind (before <> after)
     in (turned, T.length turned - T.length after)
  _ -> (before <> after, match.from)
  where
    before = T.take match.from source
    after = T.drop match.to source
    remaining = case (match.trigger, T.breakOn "]]" after) of
      (Link, (inside, closing))
        | not (T.null closing || "[[" `T.isInfixOf` inside || "\n" `T.isInfixOf` inside) -> T.drop 2 closing
      _ -> after
