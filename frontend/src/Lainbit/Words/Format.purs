module Lainbit.Words.Format (Words, words) where

import Lainbit.Language (pick)

type Words =
  { text :: String
  , bullet :: String
  , numbered :: String
  , toggle :: String
  , title :: String
  , subtitle :: String
  , heading :: String
  , quote :: String
  , callout :: String
  , task :: String
  , lesson :: String
  }

words :: Words
words = pick { pt, en }

pt :: Words
pt =
  { text: "Texto"
  , bullet: "Lista"
  , numbered: "Numerada"
  , toggle: "Abre e fecha"
  , title: "Título"
  , subtitle: "Subtítulo"
  , heading: "Tópico"
  , quote: "Citação"
  , callout: "Destaque"
  , task: "Tarefa"
  , lesson: "Aula"
  }

en :: Words
en =
  { text: "Text"
  , bullet: "List"
  , numbered: "Numbered"
  , toggle: "Toggle"
  , title: "Heading 1"
  , subtitle: "Heading 2"
  , heading: "Heading 3"
  , quote: "Quote"
  , callout: "Callout"
  , task: "To-do"
  , lesson: "Lesson"
  }
