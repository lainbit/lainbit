module Lainbit.Words.Syntax (Words, words) where

import Prelude

import Lainbit.Language (count, pick)

type Words =
  { cardTag :: String
  , card :: String
  , blank :: String
  , openBeside :: String
  , jumpTo :: String -> String
  , untitled :: String
  , stillSaving :: String
  , today :: String
  , tomorrow :: String
  , days :: Int -> String
  , months :: Int -> String
  , years :: Int -> String
  , formulas ::
      { fraction :: String
      , root :: String
      , power :: String
      , subscript :: String
      , times :: String
      , dot :: String
      , plusMinus :: String
      , atMost :: String
      , atLeast :: String
      , notEqual :: String
      , approximately :: String
      , pi :: String
      , delta :: String
      , theta :: String
      , degrees :: String
      , arrow :: String
      , infinity :: String
      , sum :: String
      }
  }

words :: Words
words = pick { pt, en }

pt :: Words
pt =
  { cardTag: "Vira cartão em Revisar"
  , card: "Cartão"
  , blank: "Lacuna"
  , openBeside: "Shift+clique abre ao lado"
  , jumpTo: \label -> "Ir para " <> label <> " da aula"
  , untitled: "Sem título"
  , stillSaving: "Ainda salvando. Tente de novo em um instante."
  , today: "hoje"
  , tomorrow: "amanhã"
  , days: \n -> count n "dia" "dias"
  , months: \n -> count n "mês" "meses"
  , years: \n -> count n "ano" "anos"
  , formulas:
      { fraction: "Fração"
      , root: "Raiz"
      , power: "Potência"
      , subscript: "Índice"
      , times: "Vezes"
      , dot: "Ponto"
      , plusMinus: "Mais ou menos"
      , atMost: "Menor ou igual"
      , atLeast: "Maior ou igual"
      , notEqual: "Diferente"
      , approximately: "Aproximado"
      , pi: "Pi"
      , delta: "Delta"
      , theta: "Teta"
      , degrees: "Graus"
      , arrow: "Seta"
      , infinity: "Infinito"
      , sum: "Somatório"
      }
  }

en :: Words
en =
  { cardTag: "Becomes a card in Review"
  , card: "Card"
  , blank: "Blank"
  , openBeside: "Shift+click to open on the side"
  , jumpTo: \label -> "Jump to " <> label <> " in the lesson"
  , untitled: "Untitled"
  , stillSaving: "Still saving. Try again in a moment."
  , today: "today"
  , tomorrow: "tomorrow"
  , days: \n -> count n "day" "days"
  , months: \n -> count n "month" "months"
  , years: \n -> count n "year" "years"
  , formulas:
      { fraction: "Fraction"
      , root: "Square root"
      , power: "Power"
      , subscript: "Subscript"
      , times: "Times"
      , dot: "Dot"
      , plusMinus: "Plus or minus"
      , atMost: "Less than or equal"
      , atLeast: "Greater than or equal"
      , notEqual: "Not equal"
      , approximately: "Approximately"
      , pi: "Pi"
      , delta: "Delta"
      , theta: "Theta"
      , degrees: "Degrees"
      , arrow: "Arrow"
      , infinity: "Infinity"
      , sum: "Sum"
      }
  }
