module Lainbit.Words.App (Words, words) where

import Prelude

import Lainbit.Language (pick)

type Words =
  { journal :: String
  , spokenOn :: String -> String
  , pages :: String
  , review :: String
  , overview :: String
  , computing :: String
  , showPages :: String
  , hidePages :: String
  , search :: String
  , customize :: String
  , dismiss :: String
  , copyOf :: String -> String
  , httpError :: Int -> String
  , commands ::
      { save :: { words :: String, label :: String, hint :: String }
      , bring :: { words :: String, label :: String, hint :: String }
      }
  , palette ::
      { placeholder :: String
      , journal :: String
      , lectureOf :: String -> String
      , topic :: String
      , overview :: String
      , overviewHint :: String
      , customizeHint :: String
      , create :: String
      , allPages :: String
      , list :: String
      , computingCourse :: String
      , computingAreas :: String
      , projects :: String
      , computing :: String
      }
  , day ::
      { written :: String
      , today :: String
      , shake :: String
      , earlier :: String
      , reviewCards :: Int -> String
      , continue :: String -> String
      , start :: String -> String
      , watch :: Int -> String -> String
      , lectureMinutes :: Int -> String
      , pickUp :: String
      , nextTopic :: String
      , streak :: Int -> String
      , wroteDays :: Int -> String
      , setUp :: String
      , setUpHint :: String
      , previousMonth :: String
      , nextMonth :: String
      , forToday :: Int -> String -> String
      , allDone :: String
      , rest :: String
      , afterThis :: String
      , firstStep :: String
      , lectureOf :: Int -> String -> String
      , nothingLeft :: String
      }
  }

words :: Words
words = pick { pt, en }

pt :: Words
pt =
  { journal: "Diário"
  , spokenOn: \day -> "Explicação de " <> day
  , pages: "Páginas"
  , review: "Revisar"
  , overview: "Panorama"
  , computing: "Computação"
  , showPages: "Mostrar páginas"
  , hidePages: "Esconder páginas"
  , search: "Buscar"
  , customize: "Personalizar"
  , dismiss: "Fechar"
  , copyOf: \name -> name <> " (cópia)"
  , httpError: \status -> "Erro HTTP " <> show status
  , commands:
      { save: { words: "salvar exportar copia backup computador zip", label: "Baixar minhas notas", hint: "cópia em .zip" }
      , bring: { words: "importar restaurar copia backup zip", label: "Trazer de uma cópia", hint: "abrir um .zip" }
      }
  , palette:
      { placeholder: "Buscar ou criar página"
      , journal: "diário"
      , lectureOf: \topic -> "aula de " <> topic
      , topic: "assunto"
      , overview: "Panorama"
      , overviewHint: "seus números de estudo"
      , customizeHint: "tema, fontes e formato"
      , create: "criar página"
      , allPages: "Todas as páginas"
      , list: "lista"
      , computingCourse: "Curso de computação"
      , computingAreas: "Áreas da computação"
      , projects: "Projetos"
      , computing: "computação"
      }
  , day:
      { written: ", você escreveu"
      , today: "hoje"
      , shake: "Balançar a árvore"
      , earlier: "Dias anteriores"
      , reviewCards: \due -> if due == 1 then "Revisar 1 cartão" else "Revisar " <> show due <> " cartões"
      , continue: \topic -> "Continuar " <> topic
      , start: \topic -> "Começar " <> topic
      , watch: \number topic -> "Assistir a aula " <> show number <> " de " <> topic
      , lectureMinutes: \minutes -> show minutes <> " min"
      , pickUp: "Continue de onde parou"
      , nextTopic: "Próximo assunto"
      , streak: \days -> if days == 1 then "1 dia seguido" else show days <> " dias seguidos"
      , wroteDays: \days -> if days == 0 then "Nenhum dia escrito" else if days == 1 then "1 dia escrito" else show days <> " dias escritos"
      , setUp: "Montar meu plano"
      , setUpHint: "Para saber o que estudar hoje"
      , previousMonth: "Mês anterior"
      , nextMonth: "Próximo mês"
      , forToday: \count time -> (if count == 1 then "1 coisa" else show count <> " coisas") <> " para hoje, " <> time
      , allDone: "Pronto por hoje"
      , rest: "Agora é descansar. Amanhã tem mais."
      , afterThis: "Depois desta"
      , firstStep: "Primeiro passo"
      , lectureOf: \number topic -> "Aula " <> show number <> " de " <> topic
      , nothingLeft: "Última aula da disciplina"
      }
  }

en :: Words
en =
  { journal: "Journal"
  , spokenOn: \day -> "Explanation from " <> day
  , pages: "Pages"
  , review: "Review"
  , overview: "Overview"
  , computing: "Computing"
  , showPages: "Show pages"
  , hidePages: "Hide pages"
  , search: "Search"
  , customize: "Customize"
  , dismiss: "Dismiss"
  , copyOf: \name -> name <> " (copy)"
  , httpError: \status -> "HTTP error " <> show status
  , commands:
      { save: { words: "save export download copy backup computer zip", label: "Download my notes", hint: "backup as .zip" }
      , bring: { words: "import restore upload copy backup zip", label: "Restore from a backup", hint: "open a .zip" }
      }
  , palette:
      { placeholder: "Search or create a page"
      , journal: "journal"
      , lectureOf: \topic -> "lecture in " <> topic
      , topic: "topic"
      , overview: "Overview"
      , overviewHint: "your study numbers"
      , customizeHint: "theme, fonts and layout"
      , create: "create page"
      , allPages: "All pages"
      , list: "list"
      , computingCourse: "Computing course"
      , computingAreas: "Areas of computing"
      , projects: "Projects"
      , computing: "computing"
      }
  , day:
      { written: ", you wrote"
      , today: "today"
      , shake: "Shake the tree"
      , earlier: "Earlier days"
      , reviewCards: \due -> if due == 1 then "Review 1 card" else "Review " <> show due <> " cards"
      , continue: \topic -> "Continue " <> topic
      , start: \topic -> "Start " <> topic
      , watch: \number topic -> "Watch lecture " <> show number <> " of " <> topic
      , lectureMinutes: \minutes -> show minutes <> " min"
      , pickUp: "Pick up where you left off"
      , nextTopic: "Next topic"
      , streak: \days -> if days == 1 then "1-day streak" else show days <> "-day streak"
      , wroteDays: \days -> if days == 0 then "No days written" else if days == 1 then "1 day written" else show days <> " days written"
      , setUp: "Set up my plan"
      , setUpHint: "To know what to study today"
      , previousMonth: "Previous month"
      , nextMonth: "Next month"
      , forToday: \count time -> (if count == 1 then "1 thing" else show count <> " things") <> " for today, " <> time
      , allDone: "Done for today"
      , rest: "Time to rest. More tomorrow."
      , afterThis: "After this one"
      , firstStep: "First step"
      , lectureOf: \number topic -> "Lecture " <> show number <> " of " <> topic
      , nothingLeft: "Last lecture of the course"
      }
  }
