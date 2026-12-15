module Lainbit.Words.App (Words, words) where

import Prelude

import Lainbit.Language (pick)

type Words =
  { journal :: String
  , pages :: String
  , review :: String
  , computing :: String
  , showPages :: String
  , hidePages :: String
  , search :: String
  , customize :: String
  , dismiss :: String
  , course :: String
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
      , progress :: String
      , progressHint :: String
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
      , nextLecture :: String
      , lectureOf :: Int -> Int -> String
      , lectureMinutes :: Int -> String
      , pickUp :: String
      , nextTopic :: String
      , streak :: Int -> String
      }
  }

words :: Words
words = pick { pt, en }

pt :: Words
pt =
  { journal: "Diário"
  , pages: "Páginas"
  , review: "Revisar"
  , computing: "Computação"
  , showPages: "Mostrar páginas"
  , hidePages: "Esconder páginas"
  , search: "Buscar"
  , customize: "Personalizar"
  , dismiss: "Fechar"
  , course: "Disciplina"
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
      , progress: "Seu progresso"
      , progressHint: "dias seguidos e trilhas"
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
      { written: " · você escreveu"
      , today: "hoje"
      , shake: "Balançar a árvore"
      , earlier: "Dias anteriores"
      , reviewCards: \due -> if due == 1 then "Revisar 1 cartão" else "Revisar " <> show due <> " cartões"
      , continue: \topic -> "Continuar " <> topic
      , start: \topic -> "Começar " <> topic
      , watch: \number topic -> "Assistir a aula " <> show number <> " de " <> topic
      , nextLecture: "Próxima aula"
      , lectureOf: \number total -> "aula " <> show number <> " de " <> show total
      , lectureMinutes: \minutes -> show minutes <> " min"
      , pickUp: "Continue de onde parou"
      , nextTopic: "Próximo assunto"
      , streak: \days -> if days == 1 then "1 dia seguido" else show days <> " dias seguidos"
      }
  }

en :: Words
en =
  { journal: "Journal"
  , pages: "Pages"
  , review: "Review"
  , computing: "Computing"
  , showPages: "Show pages"
  , hidePages: "Hide pages"
  , search: "Search"
  , customize: "Customize"
  , dismiss: "Dismiss"
  , course: "Course"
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
      , progress: "Your progress"
      , progressHint: "streak and tracks"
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
      { written: " · you wrote"
      , today: "today"
      , shake: "Shake the tree"
      , earlier: "Earlier days"
      , reviewCards: \due -> if due == 1 then "Review 1 card" else "Review " <> show due <> " cards"
      , continue: \topic -> "Continue " <> topic
      , start: \topic -> "Start " <> topic
      , watch: \number topic -> "Watch lecture " <> show number <> " of " <> topic
      , nextLecture: "Next lecture"
      , lectureOf: \number total -> "lecture " <> show number <> " of " <> show total
      , lectureMinutes: \minutes -> show minutes <> " min"
      , pickUp: "Pick up where you left off"
      , nextTopic: "Next topic"
      , streak: \days -> if days == 1 then "1-day streak" else show days <> "-day streak"
      }
  }
