module Lainbit.Words.Copy (Words, words) where

import Prelude

import Lainbit.Language (pick)

type Words =
  { onlyHere :: Array String
  , download :: String
  , downloadHint :: Array String
  , bring :: String
  , bringHint :: String
  , ready :: String
  , lookFor :: String
  , inDownloads :: String
  , latest :: String
  , never :: String
  , todayAt :: String -> String
  , rowTitle :: String
  , rowLabel :: String
  , done :: String
  , today :: String
  , yesterday :: String
  , daysAgo :: Int -> String
  , monthsAgo :: Int -> String
  , fromCopy :: String -> String
  , notACopy :: String
  , broken :: String
  , locked :: String -> String
  , unpackable :: String -> String
  , unreadable :: String
  , full :: String
  }

words :: Words
words = pick { pt, en }

pt :: Words
pt =
  { onlyHere:
      [ "Suas notas ficam só neste navegador. "
      , "Se ele for limpo ou o aparelho trocar, elas somem. "
      , "Guarde uma cópia de vez em quando."
      ]
  , download: "Baixar minhas notas"
  , downloadHint:
      [ "Vem um .zip com um arquivo para cada página, que abre em qualquer computador. "
      , "No celular, mande o .zip para você por e-mail ou WhatsApp."
      ]
  , bring: "Trazer de uma cópia"
  , bringHint: "Escolha o .zip que você baixou. Nada do que já está aqui é apagado."
  , ready: "Pronto!"
  , lookFor: " Procure "
  , inDownloads: " nos seus downloads."
  , latest: "Última cópia "
  , never: "Você ainda não baixou nenhuma cópia"
  , todayAt: \time -> "hoje, às " <> time
  , rowTitle: "Baixar um arquivo com todas as suas notas"
  , rowLabel: "Baixar notas"
  , done: "baixei"
  , today: "hoje"
  , yesterday: "ontem"
  , daysAgo: \days -> "há " <> show days <> " dias"
  , monthsAgo: \months -> "há " <> show months <> " meses"
  , fromCopy: \name -> name <> " (da cópia)"
  , notACopy: "Esse arquivo não é uma cópia do lainbit."
  , broken: "Esse arquivo veio incompleto ou estragado. Suas notas daqui continuam como estavam. Baixe ou envie o arquivo de novo."
  , locked: \file -> "Esse .zip tem senha. Abra no computador e escolha o arquivo " <> file <> " que está dentro dele."
  , unpackable: \file -> "Este navegador não consegue abrir esse .zip. Abra você e escolha o arquivo " <> file <> " que está dentro dele."
  , unreadable: "Não deu para montar a cópia. Recarregue a página e tente de novo."
  , full: "Este navegador não deixou salvar, talvez por falta de espaço. Baixe uma cópia das suas notas em Personalizar."
  }

en :: Words
en =
  { onlyHere:
      [ "Your notes live only in this browser. "
      , "If it gets cleared or you switch devices, they're gone. "
      , "Download a backup every now and then."
      ]
  , download: "Download my notes"
  , downloadHint:
      [ "You get a .zip with one file per page that opens on any computer. "
      , "On your phone, email the .zip to yourself or send it to a chat."
      ]
  , bring: "Restore from a backup"
  , bringHint: "Pick the .zip you downloaded. Nothing already here gets deleted."
  , ready: "Done!"
  , lookFor: " Look for "
  , inDownloads: " in your downloads."
  , latest: "Last backup "
  , never: "You haven't downloaded a backup yet"
  , todayAt: \time -> "today at " <> time
  , rowTitle: "Download a file with all your notes"
  , rowLabel: "Download notes"
  , done: "saved"
  , today: "today"
  , yesterday: "yesterday"
  , daysAgo: \days -> show days <> " days ago"
  , monthsAgo: \months -> show months <> " months ago"
  , fromCopy: \name -> name <> " (from backup)"
  , notACopy: "This file isn't a lainbit backup."
  , broken: "This file is incomplete or damaged. Your notes here are just as they were. Download or send the file again."
  , locked: \file -> "This .zip has a password. Open it on your computer and pick the " <> file <> " file inside."
  , unpackable: \file -> "This browser can't open this .zip. Open it yourself and pick the " <> file <> " file inside."
  , unreadable: "Couldn't put the backup together. Reload the page and try again."
  , full: "This browser wouldn't save, maybe because it's out of space. Download a backup of your notes in Customize."
  }
