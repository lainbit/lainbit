module Lainbit.Words.Copy (Words, words) where

import Prelude

import Lainbit.Dom.Day (fullDate, fullDay)
import Lainbit.Exam.Days (Day)
import Lainbit.Exam.Days as Days
import Lainbit.Language (pick)

type Words =
  { archive ::
      { readme :: String
      , journal :: String
      , pages :: String
      , dated :: Day -> String
      , dayTitle :: Day -> String
      , guide :: { saved :: String, full :: String } -> Array String
      }
  , onlyHere :: Array String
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
  , localOnly :: String
  , reminder ::
      { tag :: String
      , overdue :: String
      , unsaved :: String
      , lastSaved :: Int -> String
      , why :: String
      , save :: String
      , later :: String
      }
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
  { archive:
      { readme: "LEIA-ME.txt"
      , journal: "Diário"
      , pages: "Páginas"
      , dated: portugueseDate
      , dayTitle: \day -> Days.weekdayName (Days.weekdayOf day) <> ", " <> portugueseDate day
      , guide: \{ saved, full } ->
          [ "SUAS NOTAS DO LAINBIT"
          , "Cópia salva em " <> saved <> "."
          , ""
          , "O QUE TEM AQUI"
          , "Páginas: suas páginas, uma em cada arquivo."
          , "Diário: um arquivo para cada dia."
          , "Redações: seus textos, se você escreveu algum."
          , full <> ": tudo junto, para trazer de volta ao lainbit."
          , ""
          , "PARA LER"
          , "Os arquivos terminados em .md são texto comum. Abra com o Bloco de Notas ou outro editor de texto."
          , "Eles também abrem no Obsidian e no Logseq: escolha esta pasta lá dentro."
          , ""
          , "PARA TRAZER DE VOLTA"
          , "1. Abra o lainbit no navegador."
          , "2. Toque em Personalizar e depois em Notas."
          , "3. Escolha Trazer de uma cópia e aponte para o arquivo .zip que você baixou. O " <> full <> " também serve."
          , "Nada do que já estiver lá é apagado."
          , ""
          , "Mudar um arquivo .md aqui não muda o que está no lainbit."
          , "Guarde esta cópia em mais de um lugar, como um pendrive ou seu e-mail."
          , ""
          ]
      }
  , onlyHere:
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
  , localOnly: "Sem sincronização por enquanto. Suas notas ficam só neste navegador."
  , reminder:
      { tag: "Lembrete"
      , overdue: "Faz tempo que você não salva o seu progresso"
      , unsaved: "Você ainda não salvou o seu progresso"
      , lastSaved: \days -> "A última cópia foi há " <> show days <> " dias."
      , why: "Suas notas ficam só neste navegador. Baixe uma cópia para não perder nada se limpar o navegador ou trocar de aparelho."
      , save: "Salvar agora"
      , later: "Depois"
      }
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
  { archive:
      { readme: "README.txt"
      , journal: "Journal"
      , pages: "Pages"
      , dated: englishDate fullDate
      , dayTitle: englishDate fullDay
      , guide: \{ saved, full } ->
          [ "YOUR LAINBIT NOTES"
          , "Backup saved on " <> saved <> "."
          , ""
          , "WHAT'S INSIDE"
          , "Pages: your pages, one file each."
          , "Journal: one file for each day."
          , full <> ": everything together, to bring back into lainbit."
          , ""
          , "TO READ"
          , "Files ending in .md are plain text. Open them with Notepad or any text editor."
          , "They also open in Obsidian and Logseq: just pick this folder there."
          , ""
          , "TO BRING IT BACK"
          , "1. Open lainbit in your browser."
          , "2. Tap Customize, then Notes."
          , "3. Choose Restore from a backup and pick the .zip you downloaded. The " <> full <> " file works too."
          , "Nothing already there gets deleted."
          , ""
          , "Changing a .md file here doesn't change anything in lainbit."
          , "Keep this backup in more than one place, like a USB drive or your email."
          , ""
          ]
      }
  , onlyHere:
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
  , localOnly: "No sync yet. Your notes live only in this browser."
  , reminder:
      { tag: "Reminder"
      , overdue: "It's been a while since you saved your progress"
      , unsaved: "You haven't saved your progress yet"
      , lastSaved: \days -> "Your last backup was " <> show days <> " days ago."
      , why: "Your notes live only in this browser. Download a backup so nothing is lost if you clear the browser or switch devices."
      , save: "Save now"
      , later: "Later"
      }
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

portugueseDate :: Day -> String
portugueseDate day = Days.spoken day <> " de " <> show (Days.parts day).year

englishDate :: (String -> String) -> Day -> String
englishDate spell = spell <<< Days.toIso
