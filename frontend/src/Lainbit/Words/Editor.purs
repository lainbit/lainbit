module Lainbit.Words.Editor (Words, words) where

import Prelude

import Data.String (drop, take, toUpper)
import Data.Int (round, toNumber)
import Lainbit.Language (count, decimal, number, pick)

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
      , clear :: String
      , nothingFound :: String -> String
      }
  , swatches ::
      { color :: String
      , defaultColor :: String
      }
  , code ::
      { language :: String
      , languageName :: String -> String
      , codeIn :: String -> String
      , run :: String
      , runHint :: String
      , runMany :: Int -> String
      , runManyHint :: Int -> String
      , runAlone :: String
      , runAloneHint :: String
      , stop :: String
      , clear :: String
      , queued :: String
      , loading :: String -> String
      , running :: String
      , quiet :: String
      , quietHint :: String -> String
      , skipped :: String
      , halted :: String
      , tooSlow :: Int -> String
      , offline :: String -> String
      , error :: String
      , errorAt :: Int -> String
      , changed :: Int -> String
      , rows :: Int -> String
      , someRows :: Int -> Int -> String
      , cut :: String
      , copyCode :: String
      , copyOutput :: String
      , copied :: String
      , took :: Number -> String
      , goToLine :: String
      , stale :: String
      , runAgain :: String
      , writeHere :: String -> String
      , runKey :: String
      , waiting :: String
      , preparing :: String
      , working :: String
      , failed :: String
      , edited :: String
      , blocked :: String
      , downloading :: String -> String
      , preparingEngine :: String -> String
      , downloaded :: Number -> Number -> String
      , left :: Number -> String
      , almost :: String
      , firstTime :: String
      , downloadingShort :: Int -> String
      }
  , find ::
      { find :: String
      , replace :: String
      , next :: String
      , previous :: String
      , all :: String
      , matchCase :: String
      , regexp :: String
      , byWord :: String
      , replaceOne :: String
      , replaceAll :: String
      , close :: String
      , goToLine :: String
      , go :: String
      , currentMatch :: String
      , onLine :: String
      , replacedOnLine :: String
      , replacedMany :: String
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
      , clear: "Limpar busca"
      , nothingFound: \query -> "Nada com “" <> query <> "”"
      }
  , swatches:
      { color: "Cor"
      , defaultColor: "Cor padrão"
      }
  , code:
      { language: "Linguagem"
      , languageName: pretty
      , codeIn: \language -> "Código em " <> language
      , run: "Rodar"
      , runHint: "Rodar este bloco (Shift+Enter)"
      , runMany: \amount -> "Rodar " <> count amount "bloco" "blocos"
      , runManyHint: \amount -> "Roda em ordem os " <> number amount <> " blocos desta linguagem, do primeiro da página até este. O que um define, o de baixo usa. (Shift+Enter)"
      , runAlone: "Só este"
      , runAloneHint: "Roda só este bloco, sem os de cima. Nomes definidos lá em cima não existem aqui. (Ctrl+Shift+Enter)"
      , stop: "Parar"
      , clear: "Limpar saída"
      , queued: "Esperando os blocos de cima…"
      , loading: \engine -> "Ligando o " <> engine <> "…"
      , running: "Rodando…"
      , quiet: "Rodou sem erros"
      , quietHint: \language -> case language of
          "sql" -> "Termine com um select para ver uma tabela aqui."
          "lua" -> "Use print(...) para ver algo aqui."
          "rust" -> "Use println!(...) ou deixe um valor na última linha."
          "haskell" -> "Use putStrLn ou deixe uma expressão na última linha."
          "python" -> "Use print(...) ou deixe um valor na última linha."
          _ -> "Use console.log(...) ou deixe um valor na última linha."
      , skipped: "Não rodou: um bloco de cima deu erro."
      , halted: "Parado."
      , tooSlow: \seconds -> "Parei depois de " <> count seconds "segundo" "segundos" <> ". Tem algum laço infinito?"
      , offline: \engine -> "Não consegui baixar o " <> engine <> ". Confira a internet."
      , error: "Erro"
      , errorAt: \line -> "Erro na linha " <> number line
      , changed: \amount -> count amount "linha alterada" "linhas alteradas"
      , rows: \amount -> if amount == 0 then "Nenhuma linha" else count amount "linha" "linhas"
      , someRows: \shown total -> "Mostrando " <> number shown <> " de " <> count total "linha" "linhas"
      , cut: "A saída ficou grande demais e foi cortada."
      , copyCode: "Copiar código"
      , copyOutput: "Copiar saída"
      , copied: "Copiado!"
      , took: elapsed
      , goToLine: "Ir para a linha"
      , stale: "Você mudou o código depois de rodar."
      , runAgain: "Rodar de novo"
      , writeHere: \language -> "Escreva " <> language <> " aqui. Shift+Enter roda."
      , runKey: "Shift+Enter"
      , waiting: "Na fila"
      , preparing: "Preparando"
      , working: "Rodando"
      , failed: "Deu erro"
      , edited: "Editado"
      , blocked: "Não rodou: o programa não compilou por causa de um bloco aqui embaixo."
      , downloading: \engine -> "Baixando o " <> engine
      , preparingEngine: \engine -> "Preparando o " <> engine <> "…"
      , downloaded: \done total -> megabytes done <> " de " <> megabytes total
      , left: \seconds -> "falta " <> remaining seconds
      , almost: "Quase lá, só mais alguns segundos."
      , firstTime: "Só na primeira vez. Depois fica guardado neste navegador e abre na hora."
      , downloadingShort: \percent -> "Baixando " <> show percent <> "%"
      }
  , find:
      { find: "Buscar"
      , replace: "Substituir"
      , next: "próximo"
      , previous: "anterior"
      , all: "todos"
      , matchCase: "maiúsculas"
      , regexp: "regex"
      , byWord: "palavra inteira"
      , replaceOne: "substituir"
      , replaceAll: "substituir todos"
      , close: "fechar"
      , goToLine: "Ir para a linha"
      , go: "ir"
      , currentMatch: "ocorrência atual"
      , onLine: "na linha"
      , replacedOnLine: "ocorrência substituída na linha $"
      , replacedMany: "$ ocorrências substituídas"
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
      , inked: \name -> capital name <> " text"
      , filled: \name -> capital name <> " background"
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
      , clear: "Clear search"
      , nothingFound: \query -> "Nothing matches “" <> query <> "”"
      }
  , swatches:
      { color: "Color"
      , defaultColor: "Default color"
      }
  , code:
      { language: "Language"
      , languageName: \language -> if language == "texto" then "text" else pretty language
      , codeIn: \language -> if language == "" || language == "texto" then "Code" else "Code in " <> language
      , run: "Run"
      , runHint: "Run this block (Shift+Enter)"
      , runMany: \amount -> "Run " <> count amount "block" "blocks"
      , runManyHint: \amount -> "Runs the " <> number amount <> " blocks in this language in order, from the first on the page down to this one. What one defines, the next can use. (Shift+Enter)"
      , runAlone: "Only this"
      , runAloneHint: "Runs only this block, without the ones above. Names defined up there do not exist here. (Ctrl+Shift+Enter)"
      , stop: "Stop"
      , clear: "Clear output"
      , queued: "Waiting for the blocks above…"
      , loading: \engine -> "Starting " <> engine <> "…"
      , running: "Running…"
      , quiet: "Ran without errors"
      , quietHint: \language -> case language of
          "sql" -> "End with a select to see a table here."
          "lua" -> "Use print(...) to see something here."
          "rust" -> "Use println!(...) or leave a value on the last line."
          "haskell" -> "Use putStrLn or leave an expression on the last line."
          "python" -> "Use print(...) or leave a value on the last line."
          _ -> "Use console.log(...) or leave a value on the last line."
      , skipped: "Did not run: a block above failed."
      , halted: "Stopped."
      , tooSlow: \seconds -> "Stopped after " <> count seconds "second" "seconds" <> ". Is there an infinite loop?"
      , offline: \engine -> "Could not download " <> engine <> ". Check your connection."
      , error: "Error"
      , errorAt: \line -> "Error on line " <> number line
      , changed: \amount -> count amount "row changed" "rows changed"
      , rows: \amount -> if amount == 0 then "No rows" else count amount "row" "rows"
      , someRows: \shown total -> "Showing " <> number shown <> " of " <> count total "row" "rows"
      , cut: "The output got too large and was cut."
      , copyCode: "Copy code"
      , copyOutput: "Copy output"
      , copied: "Copied!"
      , took: elapsed
      , goToLine: "Go to line"
      , stale: "You changed the code after running it."
      , runAgain: "Run again"
      , writeHere: \language -> "Write " <> language <> " here. Shift+Enter runs it."
      , runKey: "Shift+Enter"
      , waiting: "Queued"
      , preparing: "Preparing"
      , working: "Running"
      , failed: "Failed"
      , edited: "Edited"
      , blocked: "Did not run: the program did not compile because of a block below."
      , downloading: \engine -> "Downloading " <> engine
      , preparingEngine: \engine -> "Getting " <> engine <> " ready…"
      , downloaded: \done total -> megabytes done <> " of " <> megabytes total
      , left: \seconds -> remaining seconds <> " left"
      , almost: "Almost there, just a few more seconds."
      , firstTime: "Only the first time. After that it stays in this browser and opens right away."
      , downloadingShort: \percent -> "Downloading " <> show percent <> "%"
      }
  , find:
      { find: "Find"
      , replace: "Replace"
      , next: "next"
      , previous: "previous"
      , all: "all"
      , matchCase: "match case"
      , regexp: "regexp"
      , byWord: "by word"
      , replaceOne: "replace"
      , replaceAll: "replace all"
      , close: "close"
      , goToLine: "Go to line"
      , go: "go"
      , currentMatch: "current match"
      , onLine: "on line"
      , replacedOnLine: "replaced match on line $"
      , replacedMany: "replaced $ matches"
      }
  }

capital :: String -> String
capital text = toUpper (take 1 text) <> drop 1 text

pretty :: String -> String
pretty = case _ of
  "javascript" -> "JavaScript"
  "typescript" -> "TypeScript"
  "python" -> "Python"
  "sql" -> "SQL"
  "lua" -> "Lua"
  "haskell" -> "Haskell"
  "rust" -> "Rust"
  "cpp" -> "C++"
  "c" -> "C"
  "bash" -> "Bash"
  other -> other

elapsed :: Number -> String
elapsed milliseconds
  | milliseconds < 1000.0 = show (max 1 (round milliseconds)) <> " ms"
  | otherwise = decimal (toNumber (round (milliseconds / 100.0)) / 10.0) <> " s"

megabytes :: Number -> String
megabytes bytes = decimal (toNumber (round (bytes / 100000.0)) / 10.0) <> " MB"

remaining :: Number -> String
remaining seconds
  | seconds < 60.0 = "~" <> show (max 1 (round seconds)) <> " s"
  | otherwise = "~" <> show (round (seconds / 60.0)) <> " min"
