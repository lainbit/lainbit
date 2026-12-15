module Lainbit.Words.Editor (Words, words) where

import Prelude

import Lainbit.Language (count, pick)

type Words =
  { marks ::
      { bold :: String
      , italic :: String
      , strike :: String
      , highlight :: String
      , code :: String
      , formula :: String
      , link :: String
      }
  , toolbar ::
      { code :: String
      , task :: String
      , card :: String
      , formula :: String
      , link :: String
      , outdent :: String
      , indent :: String
      , undo :: String
      , redo :: String
      }
  , bubble ::
      { kindAndColor :: String
      , linkPage :: String
      , blankHint :: String
      , blank :: String
      , linkPlaceholder :: String
      , unlink :: String
      }
  , menu ::
      { search :: String
      , block :: String
      , turnInto :: String
      , color :: String
      , textColor :: String
      , backgroundColor :: String
      , defaultText :: String
      , inked :: String -> String
      , filled :: String -> String
      , duplicate :: String
      , moveUp :: String
      , moveDown :: String
      , remove :: String
      , nothingFound :: String
      , size :: Int -> Int -> String
      }
  , table ::
      { rowBelow :: String
      , columnRight :: String
      , removeRow :: String
      , removeColumn :: String
      , newRow :: String
      , newColumn :: String
      }
  , select ::
      { search :: String
      , searchIn :: String -> String
      , nothingFound :: String
      }
  , swatches ::
      { color :: String
      , defaultColor :: String
      }
  , colorName :: String -> String
  , code ::
      { language :: String
      , languageName :: String -> String
      , codeIn :: String -> String
      }
  }

words :: Words
words = pick { pt, en }

pt :: Words
pt =
  { marks:
      { bold: "Negrito (Ctrl+B)"
      , italic: "Itálico (Ctrl+I)"
      , strike: "Riscado (Ctrl+Shift+S)"
      , highlight: "Marca-texto (Ctrl+Shift+H)"
      , code: "Código (Ctrl+E)"
      , formula: "Fórmula"
      , link: "Link (Ctrl+K)"
      }
  , toolbar:
      { code: "Código"
      , task: "Tarefa"
      , card: "Cartão"
      , formula: "Fórmula"
      , link: "Link"
      , outdent: "Recuar (Shift+Tab)"
      , indent: "Avançar (Tab)"
      , undo: "Desfazer (Ctrl+Z)"
      , redo: "Refazer (Ctrl+Shift+Z)"
      }
  , bubble:
      { kindAndColor: "Tipo e cor do bloco (Ctrl+/)"
      , linkPage: "Ligar a uma página"
      , blankHint: "Esconder este pedaço num cartão"
      , blank: "Lacuna"
      , linkPlaceholder: "Cole o endereço do link"
      , unlink: "Tirar o link"
      }
  , menu:
      { search: "Buscar ações"
      , block: "Bloco"
      , turnInto: "Transformar em"
      , color: "Cor"
      , textColor: "Cor do texto"
      , backgroundColor: "Cor de fundo"
      , defaultText: "Texto padrão"
      , inked: \name -> "Texto " <> name
      , filled: \name -> "Fundo " <> name
      , duplicate: "Duplicar"
      , moveUp: "Mover para cima"
      , moveDown: "Mover para baixo"
      , remove: "Excluir"
      , nothingFound: "Nada com esse nome"
      , size: \wordCount letters -> count wordCount "palavra" "palavras" <> ", " <> count letters "letra" "letras"
      }
  , table:
      { rowBelow: "Linha embaixo"
      , columnRight: "Coluna à direita"
      , removeRow: "Excluir linha"
      , removeColumn: "Excluir coluna"
      , newRow: "Nova linha"
      , newColumn: "Nova coluna"
      }
  , select:
      { search: "Buscar"
      , searchIn: \label -> "Buscar em " <> label
      , nothingFound: "Nada encontrado"
      }
  , swatches:
      { color: "Cor"
      , defaultColor: "Cor padrão"
      }
  , colorName: identity
  , code:
      { language: "Linguagem"
      , languageName: identity
      , codeIn: \language -> "Código em " <> language
      }
  }

en :: Words
en =
  { marks:
      { bold: "Bold (Ctrl+B)"
      , italic: "Italic (Ctrl+I)"
      , strike: "Strikethrough (Ctrl+Shift+S)"
      , highlight: "Highlight (Ctrl+Shift+H)"
      , code: "Code (Ctrl+E)"
      , formula: "Formula"
      , link: "Link (Ctrl+K)"
      }
  , toolbar:
      { code: "Code"
      , task: "Task"
      , card: "Card"
      , formula: "Formula"
      , link: "Link"
      , outdent: "Outdent (Shift+Tab)"
      , indent: "Indent (Tab)"
      , undo: "Undo (Ctrl+Z)"
      , redo: "Redo (Ctrl+Shift+Z)"
      }
  , bubble:
      { kindAndColor: "Block type and color (Ctrl+/)"
      , linkPage: "Link to a page"
      , blankHint: "Hide this part on a card"
      , blank: "Blank"
      , linkPlaceholder: "Paste a link"
      , unlink: "Remove link"
      }
  , menu:
      { search: "Search actions"
      , block: "Block"
      , turnInto: "Turn into"
      , color: "Color"
      , textColor: "Text color"
      , backgroundColor: "Background color"
      , defaultText: "Default text"
      , inked: \name -> englishColor name <> " text"
      , filled: \name -> englishColor name <> " background"
      , duplicate: "Duplicate"
      , moveUp: "Move up"
      , moveDown: "Move down"
      , remove: "Delete"
      , nothingFound: "No matches"
      , size: \wordCount letters -> count wordCount "word" "words" <> ", " <> count letters "character" "characters"
      }
  , table:
      { rowBelow: "Row below"
      , columnRight: "Column to the right"
      , removeRow: "Delete row"
      , removeColumn: "Delete column"
      , newRow: "New row"
      , newColumn: "New column"
      }
  , select:
      { search: "Search"
      , searchIn: \label -> "Search " <> label
      , nothingFound: "Nothing found"
      }
  , swatches:
      { color: "Color"
      , defaultColor: "Default color"
      }
  , colorName: englishColor
  , code:
      { language: "Language"
      , languageName: \language -> if language == "texto" then "text" else language
      , codeIn: \language -> if language == "" || language == "texto" then "Code" else "Code in " <> language
      }
  }

englishColor :: String -> String
englishColor = case _ of
  "azul" -> "Blue"
  "amarelo" -> "Yellow"
  "roxo" -> "Purple"
  "coral" -> "Coral"
  "verde" -> "Green"
  "laranja" -> "Orange"
  "rosa" -> "Pink"
  "lima" -> "Lime"
  "areia" -> "Sand"
  name -> name
