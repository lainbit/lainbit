module Lainbit.Words.Outliner (Words, words) where

import Prelude

import Lainbit.Language (count, pick)

type Words =
  { writeAtEnd :: String
  , writeHere :: String
  , blocks :: Int -> String
  , wordCount :: Int -> String
  , duplicate :: String
  , remove :: String
  , close :: String
  , recall :: String -> String
  , closeToggle :: String
  , openToggle :: String
  , handle :: String
  , addBelow :: String
  , expand :: String
  , collapse :: String
  , copyLink :: String
  , editLink :: String
  , unlink :: String
  , cards ::
      { question :: String
      , blank :: String
      , card :: String
      , unanswered :: String
      , due :: String -> String
      , unansweredHint :: String
      , dueHint :: String
      , savedHint :: String
      }
  , contentsEmpty :: String
  , formulaHint :: String
  , addEquation :: String
  , texPlaceholder :: String
  , newLine :: String
  , done :: String
  , placeholders ::
      { title :: String
      , subtitle :: String
      , heading :: String
      , task :: String
      , list :: String
      , quote :: String
      , toggle :: String
      , callout :: String
      , text :: String
      }
  , closeMenu :: String
  , noCommand :: String
  , saved :: String
  , saving :: String
  , unsaved :: String
  , picture ::
      { caption :: String
      , loading :: String
      , missing :: String
      , remove :: String
      , enlarge :: String
      , map :: String
      , outline :: String
      }
  , sound ::
      { caption :: String
      , asking :: String
      , recording :: String
      , stop :: String
      , saving :: String
      , missing :: String
      , refused :: String
      , record :: String
      , unkept :: String
      , remove :: String
      , play :: String
      , pause :: String
      , position :: String
      , speed :: String
      }
  }

words :: Words
words = pick { pt, en }

pt :: Words
pt =
  { writeAtEnd: "Escrever no fim"
  , writeHere: "Escreva aqui"
  , blocks: \total -> count total "bloco" "blocos"
  , wordCount: \total -> count total "palavra" "palavras"
  , duplicate: "Duplicar (Ctrl+D)"
  , remove: "Excluir (Delete)"
  , close: "Fechar (Esc)"
  , recall: \page -> "O que tinha na lista de " <> page <> "?"
  , closeToggle: "Fechar"
  , openToggle: "Abrir"
  , handle: "Arraste para mover, clique para opções (Ctrl+/)"
  , addBelow: "Adicionar embaixo"
  , expand: "Expandir"
  , collapse: "Recolher"
  , copyLink: "Copiar link"
  , editLink: "Editar link"
  , unlink: "Tirar o link"
  , cards:
      { question: "Questão"
      , blank: "Lacuna"
      , card: "Cartão"
      , unanswered: "sem resposta"
      , due: \kind -> kind <> " para hoje"
      , unansweredHint: "Escreva a resposta na linha de dentro, ou selecione palavras e toque em Lacuna. Clique para criar a linha"
      , dueHint: "Está na revisão de hoje. Clique para revisar"
      , savedHint: "Já está nos seus cartões. Clique para abrir Revisar"
      }
  , contentsEmpty: "Os títulos desta página vão aparecer aqui."
  , formulaHint: "Escreva a fórmula. Ex.: x^2 + 1"
  , addEquation: "Adicionar uma equação"
  , texPlaceholder: "Escreva em TeX. Ex.: \\frac{a}{b}"
  , newLine: "Shift+Enter quebra a linha"
  , done: "Concluído"
  , placeholders:
      { title: "Título"
      , subtitle: "Subtítulo"
      , heading: "Tópico"
      , task: "Tarefa"
      , list: "Lista"
      , quote: "Citação"
      , toggle: "Abre e fecha"
      , callout: "Escreva uma dica ou um aviso"
      , text: "Escreva, ou aperte / para ver os comandos"
      }
  , closeMenu: "Fechar menu"
  , noCommand: "Nenhum comando com esse nome"
  , saved: "Salvo"
  , saving: "Salvando..."
  , unsaved: "Não salvo"
  , picture:
      { caption: "Legenda"
      , loading: "Guardando a imagem..."
      , missing: "Esta imagem ficou em outro aparelho"
      , remove: "Tirar imagem"
      , enlarge: "Ver em tela cheia"
      , map: "Ver como mapa"
      , outline: "Ver como lista"
      }
  , sound:
      { caption: "Legenda"
      , asking: "Esperando o microfone..."
      , recording: "Gravando"
      , stop: "Parar e guardar"
      , saving: "Guardando o áudio..."
      , missing: "Este áudio não está neste aparelho"
      , refused: "A gravação não começou. Libere o microfone no navegador e tente de novo."
      , record: "Gravar"
      , unkept: "Não coube no navegador. Este áudio some quando você fechar a página."
      , remove: "Tirar áudio"
      , play: "Ouvir"
      , pause: "Pausar"
      , position: "Posição do áudio"
      , speed: "Velocidade"
      }
  }

en :: Words
en =
  { writeAtEnd: "Write at the end"
  , writeHere: "Write here"
  , blocks: \total -> count total "block" "blocks"
  , wordCount: \total -> count total "word" "words"
  , duplicate: "Duplicate (Ctrl+D)"
  , remove: "Delete (Delete)"
  , close: "Close (Esc)"
  , recall: \page -> "What was on the list in " <> page <> "?"
  , closeToggle: "Close"
  , openToggle: "Open"
  , handle: "Drag to move, click for options (Ctrl+/)"
  , addBelow: "Add below"
  , expand: "Expand"
  , collapse: "Collapse"
  , copyLink: "Copy link"
  , editLink: "Edit link"
  , unlink: "Remove link"
  , cards:
      { question: "Question"
      , blank: "Blank"
      , card: "Card"
      , unanswered: "no answer"
      , due: \kind -> kind <> " for today"
      , unansweredHint: "Write the answer on the line inside, or select words and tap Blank. Click to add the line"
      , dueHint: "It's in today's review. Click to review"
      , savedHint: "It's already in your cards. Click to open Review"
      }
  , contentsEmpty: "Headings on this page will show up here."
  , formulaHint: "Write the formula. E.g. x^2 + 1"
  , addEquation: "Add an equation"
  , texPlaceholder: "Write in TeX. E.g. \\frac{a}{b}"
  , newLine: "Shift+Enter starts a new line"
  , done: "Done"
  , placeholders:
      { title: "Title"
      , subtitle: "Subtitle"
      , heading: "Heading"
      , task: "Task"
      , list: "List"
      , quote: "Quote"
      , toggle: "Toggle"
      , callout: "Write a tip or a heads-up"
      , text: "Write, or press / for commands"
      }
  , closeMenu: "Close menu"
  , noCommand: "No command by that name"
  , saved: "Saved"
  , saving: "Saving..."
  , unsaved: "Not saved"
  , picture:
      { caption: "Caption"
      , loading: "Saving the image..."
      , missing: "This image stayed on another device"
      , remove: "Remove image"
      , enlarge: "View full screen"
      , map: "Show as map"
      , outline: "Show as list"
      }
  , sound:
      { caption: "Caption"
      , asking: "Waiting for the microphone..."
      , recording: "Recording"
      , stop: "Stop and save"
      , saving: "Saving the audio..."
      , missing: "This audio is not on this device"
      , refused: "Recording did not start. Allow the microphone in your browser and try again."
      , record: "Record"
      , unkept: "It did not fit in the browser. This audio goes away when you close the page."
      , remove: "Remove audio"
      , play: "Listen"
      , pause: "Pause"
      , position: "Audio position"
      , speed: "Speed"
      }
  }
