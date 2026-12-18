module Lainbit.Words.Completion (Entry, Groups, Commands, Words, words, aliases) where

import Prelude

import Data.String (toUpper)
import Data.String.CodeUnits (drop, take)
import Lainbit.Language (pick)

type Entry = { label :: String, words :: String }

type Groups =
  { basic :: String
  , study :: String
  , insert :: String
  , block :: String
  , color :: String
  , code :: String
  }

type Commands =
  { text :: Entry
  , title :: Entry
  , subtitle :: Entry
  , heading :: Entry
  , task :: Entry
  , bullet :: Entry
  , numbered :: Entry
  , toggle :: Entry
  , callout :: Entry
  , quote :: Entry
  , table :: Entry
  , picture :: Entry
  , photo :: Entry
  , sound :: Entry
  , mindMap :: Entry
  , divider :: Entry
  , contents :: Entry
  , page :: Entry
  , card :: Entry
  , blank :: Entry
  , question :: Entry
  , link :: Entry
  , today :: Entry
  , highlight :: Entry
  , formula :: Entry
  , formulaBlock :: Entry
  , duplicate :: Entry
  , erase :: Entry
  , noColor :: Entry
  }

type Words =
  { today :: String
  , journal :: String
  , createPage :: String
  , groups :: Groups
  , commands :: Commands
  , hints ::
      { table :: String
      , picture :: String
      , photo :: String
      , sound :: String
      , mindMap :: String
      , contents :: String
      , page :: String
      , card :: String
      , blank :: String
      , question :: String
      }
  , background :: String -> String
  , ink :: String -> String
  , paint :: String
  , lettering :: String
  , code :: String
  }

words :: Words
words = pick { pt, en }

aliases :: Words
aliases = pick { pt: en, en: pt }

pt :: Words
pt =
  { today: "Hoje"
  , journal: "diário"
  , createPage: "Criar página"
  , groups:
      { basic: "Básico"
      , study: "Para revisar"
      , insert: "Inserir"
      , block: "Este bloco"
      , color: "Cor"
      , code: "Código"
      }
  , commands:
      { text: { label: "Texto", words: "paragrafo" }
      , title: { label: "Título", words: "h1 cabecalho" }
      , subtitle: { label: "Subtítulo", words: "h2 cabecalho" }
      , heading: { label: "Tópico", words: "h3 cabecalho subtitulo menor" }
      , task: { label: "Tarefa", words: "todo checkbox marcar" }
      , bullet: { label: "Lista", words: "bullet marcador topico" }
      , numbered: { label: "Lista numerada", words: "ordem passos" }
      , toggle: { label: "Lista que abre e fecha", words: "toggle alternante recolher esconder" }
      , callout: { label: "Destaque", words: "callout aviso dica caixa frase" }
      , quote: { label: "Citação", words: "quote" }
      , table: { label: "Tabela", words: "table planilha grade" }
      , picture: { label: "Imagem", words: "foto figura arquivo enviar" }
      , photo: { label: "Foto do caderno", words: "camera caderno tirar foto imagem" }
      , sound: { label: "Áudio", words: "gravar voz falar microfone som explicar" }
      , mindMap: { label: "Mapa mental", words: "mapa mental ideias ramos esquema" }
      , divider: { label: "Divisória", words: "linha separador" }
      , contents: { label: "Índice", words: "sumario toc conteudo" }
      , page: { label: "Página", words: "subpagina nova" }
      , card: { label: "Cartão", words: "card flashcard revisar" }
      , blank: { label: "Lacuna", words: "cloze card completar" }
      , question: { label: "Questão", words: "quiz prova multipla" }
      , link: { label: "Link", words: "pagina ligar" }
      , today: { label: "Hoje", words: "data diario dia" }
      , highlight: { label: "Marca-texto", words: "destacar grifar highlight" }
      , formula: { label: "Fórmula", words: "latex matematica" }
      , formulaBlock: { label: "Fórmula em destaque", words: "latex matematica bloco" }
      , duplicate: { label: "Duplicar", words: "copiar repetir" }
      , erase: { label: "Excluir", words: "apagar remover deletar" }
      , noColor: { label: "Sem cor", words: "tirar padrao" }
      }
  , hints:
      { table: "linhas e colunas"
      , picture: "do computador ou do celular"
      , photo: "abre a câmera"
      , sound: "explique falando"
      , mindMap: "a lista abaixo vira mapa"
      , contents: "títulos da página"
      , page: "dentro desta"
      , card: "pergunta e resposta"
      , blank: "selecione o que esconder"
      , question: "com alternativas"
      }
  , background: \color -> "Fundo " <> color
  , ink: \color -> "Texto " <> color
  , paint: "cor pintar"
  , lettering: "letra"
  , code: "codigo programa"
  }

en :: Words
en =
  { today: "Today"
  , journal: "journal"
  , createPage: "Create page"
  , groups:
      { basic: "Basic"
      , study: "To review"
      , insert: "Insert"
      , block: "This block"
      , color: "Color"
      , code: "Code"
      }
  , commands:
      { text: { label: "Text", words: "paragraph plain" }
      , title: { label: "Heading 1", words: "h1 title" }
      , subtitle: { label: "Heading 2", words: "h2 subtitle" }
      , heading: { label: "Heading 3", words: "h3 topic small" }
      , task: { label: "To-do", words: "todo task checkbox check" }
      , bullet: { label: "Bulleted list", words: "bullet list point" }
      , numbered: { label: "Numbered list", words: "ordered steps" }
      , toggle: { label: "Toggle list", words: "collapse expand fold hide" }
      , callout: { label: "Callout", words: "note tip warning box" }
      , quote: { label: "Quote", words: "blockquote" }
      , table: { label: "Table", words: "grid spreadsheet" }
      , picture: { label: "Image", words: "photo figure file upload" }
      , photo: { label: "Notebook photo", words: "camera notebook take picture" }
      , sound: { label: "Audio", words: "record voice speak microphone sound explain" }
      , mindMap: { label: "Mind map", words: "mind map ideas branches diagram" }
      , divider: { label: "Divider", words: "line separator rule" }
      , contents: { label: "Table of contents", words: "toc outline summary" }
      , page: { label: "Page", words: "subpage new" }
      , card: { label: "Card", words: "flashcard review" }
      , blank: { label: "Blank", words: "cloze card fill gap" }
      , question: { label: "Question", words: "quiz test multiple choice" }
      , link: { label: "Link", words: "page connect" }
      , today: { label: "Today", words: "date journal day" }
      , highlight: { label: "Highlight", words: "highlighter mark" }
      , formula: { label: "Formula", words: "latex math equation" }
      , formulaBlock: { label: "Formula block", words: "latex math equation display" }
      , duplicate: { label: "Duplicate", words: "copy repeat" }
      , erase: { label: "Delete", words: "remove erase" }
      , noColor: { label: "No color", words: "clear default reset" }
      }
  , hints:
      { table: "rows and columns"
      , picture: "from computer or phone"
      , photo: "opens the camera"
      , sound: "explain it out loud"
      , mindMap: "the list below becomes a map"
      , contents: "page headings"
      , page: "inside this one"
      , card: "question and answer"
      , blank: "select what to hide"
      , question: "multiple choice"
      }
  , background: \color -> capitalized color <> " background"
  , ink: \color -> capitalized color <> " text"
  , paint: "color paint"
  , lettering: "font letters"
  , code: "code program snippet"
  }
  where
  capitalized color = toUpper (take 1 color) <> drop 1 color
