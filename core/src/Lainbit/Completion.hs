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

import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Format (Kind (..), codeBlock, turnInto)
import Lainbit.Search (finds)

data Trigger = Command | Link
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

data Insertion = Insert Text Int | TurnInto Kind | NewPage | NewTable | Quiz | Shoot Lens | Speak
  deriving stock (Show, Eq)

data Item = Item
  { label :: Text
  , hint :: Text
  , insertion :: Insertion
  }
  deriving stock (Show, Eq)

detect :: Text -> Int -> Maybe Match
detect source caret
  | not (T.null upToLink) && not (T.any (`elem` ("]\n" :: String)) linkQuery) =
      Just (Match Link linkQuery (T.length upToLink - 2) caret)
  | not (T.null upToCommand) && opensWord && not (T.any (`elem` (" \n" :: String)) commandQuery) =
      Just (Match Command commandQuery (T.length upToCommand - 1) caret)
  | otherwise = Nothing
  where
    before = T.take caret source
    (upToLink, linkQuery) = T.breakOnEnd "[[" before
    (upToCommand, commandQuery) = T.breakOnEnd "/" before
    opensWord = T.takeEnd 1 (T.dropEnd 1 upToCommand) `elem` ["", " ", "\n"]

items :: Text -> [Text] -> Match -> [Item]
items today pages match = case match.trigger of
  Command -> [item | item <- commands today, matches (item.label <> " " <> item.hint)]
  Link -> take 7 [link "" page | page <- pages, matches page] <> [link "Criar página" wanted | isNew]
  where
    matches = finds match.query
    wanted = T.strip match.query
    isNew = not (T.null wanted) && all ((/= T.toLower wanted) . T.toLower) pages
    link hint page = Item page hint (pageLink page)

pageLink :: Text -> Insertion
pageLink page = Insert ("[[" <> page <> "]]") 0

commands :: Text -> [Item]
commands today =
  [ Item "Página" "criar aqui dentro" NewPage
  , Item "Título" "# no começo" (TurnInto Title)
  , Item "Subtítulo" "## no começo" (TurnInto Subtitle)
  , Item "Tarefa" "caixa para marcar" (TurnInto Task)
  , Item "Lista" "- no começo" (TurnInto Bullet)
  , Item "Cartão" "pergunta e resposta" (Insert " #card" 6)
  , Item "Lacuna" "selecione o que esconder" (Insert " #card" 6)
  , Item "Questão" "com alternativas" Quiz
  , Item "Citação" "> no começo" (TurnInto Quote)
  , Item "Link" "ligar a outra página" (Insert "[[" 0)
  , Item "Fórmula" "LaTeX na linha" (Insert "$$" 1)
  , Item "Fórmula em destaque" "LaTeX em bloco" (Insert "$$$$" 2)
  , Item "Tabela" "linhas e colunas" NewTable
  , Item "Imagem" "foto do celular" (Shoot Album)
  , Item "Foto do caderno" "abre a câmera" (Shoot Camera)
  , Item "Áudio" "explique falando" Speak
  , Item "Mapa mental" "a lista abaixo vira mapa" (Insert " #map" 5)
  , Item "Divisória" "---" (Insert "---" 0)
  , Item "Hoje" "link para o diário" (pageLink today)
  , code "Haskell" "haskell"
  , code "Rust" "rust"
  , code "C" "c"
  , code "Python" "python"
  , code "TypeScript" "typescript"
  , code "SQL" "sql"
  , code "Bash" "bash"
  ]
  where
    code name language = Item name "bloco de código" (Insert (codeBlock language) 4)

accept :: Match -> Insertion -> Text -> (Text, Int)
accept match insertion source = case insertion of
  Insert new caretBack -> (before <> new <> after, match.from + T.length new - caretBack)
  TurnInto kind ->
    let turned = turnInto kind (before <> after)
     in (turned, T.length turned - T.length after)
  NewPage -> (before <> after, match.from)
  NewTable -> (before <> after, match.from)
  Quiz -> (before <> after, match.from)
  Shoot _ -> (before <> after, match.from)
  Speak -> (before <> after, match.from)
  where
    before = T.take match.from source
    after = T.drop match.to source
