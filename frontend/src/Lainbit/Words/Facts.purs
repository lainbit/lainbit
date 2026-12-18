module Lainbit.Words.Facts (Words, Drills, words) where

import Prelude

import Data.Array as Array
import Data.Maybe (fromMaybe)
import Data.String as String
import Lainbit.Language (pick)

type Drills =
  { add :: String
  , subtract :: String
  , multiply :: String
  , divide :: String
  , squares :: String
  , roots :: String
  , powers :: String
  , complements :: String
  , doubles :: String
  , halves :: String
  , percents :: String
  }

type Words =
  { place :: String
  , title :: String
  , lead :: String
  , drills :: Drills
  , hints :: Drills
  , todayTitle :: String
  , todayDone :: String
  , todayLead :: Int -> Int -> String
  , todayStart :: String
  , tomorrow :: Int -> String
  , streak :: Int -> String
  , weekday :: Int -> String
  , freeTitle :: String
  , freeHint :: String
  , tablesGroup :: String
  , othersGroup :: String
  , tables :: String
  , groups :: String
  , tableOf :: Int -> String
  , everyTable :: String
  , start :: String
  , round :: Int -> String
  , answerLabel :: String
  , typeIt :: String
  , double :: String
  , half :: String
  , percentOf :: String
  , outOf :: Int -> Int -> String
  , stop :: String
  , doneTitle :: Int -> Int -> String
  , doneLead :: Int -> String
  , cheer :: Int -> String
  , cheerLead :: Int -> String
  , statRight :: String
  , statTime :: String
  , statCombo :: String
  , combo :: String
  , tipLabel :: String
  , tipsTitle :: String -> String
  , slowest :: String
  , missed :: String
  , again :: String
  , change :: String
  , seconds :: Int -> String
  , board :: String
  , boardHint :: String
  , levels :: { unseen :: String, shaky :: String, growing :: String, known :: String }
  , known :: Int -> Int -> String
  }

words :: Words
words = pick { pt, en }

pt :: Words
pt =
  { place: "Contas"
  , title: "Contas de cabeça"
  , lead: "Treine tabuada e contas rápidas um pouquinho por dia, até saber tudo de cabeça."
  , drills:
      { add: "Adição"
      , subtract: "Subtração"
      , multiply: "Multiplicação"
      , divide: "Divisão"
      , squares: "Quadrados"
      , roots: "Raízes"
      , powers: "Potências"
      , complements: "Completar"
      , doubles: "Dobros"
      , halves: "Metades"
      , percents: "Porcentagem"
      }
  , hints:
      { add: "7 + 8"
      , subtract: "15 − 8"
      , multiply: "6 × 7"
      , divide: "42 ÷ 6"
      , squares: "13²"
      , roots: "√144"
      , powers: "2⁸, 4³"
      , complements: "64 + ? = 100"
      , doubles: "dobro de 37"
      , halves: "metade de 74"
      , percents: "25% de 48"
      }
  , todayTitle: "Treino de hoje"
  , todayDone: "Feito por hoje"
  , todayLead: \reviews fresh -> case reviews, fresh of
      0, _ -> plural fresh "conta nova" "contas novas"
      _, 0 -> plural reviews "conta para revisar" "contas para revisar"
      _, _ -> show reviews <> " para revisar e " <> plural fresh "nova" "novas"
  , todayStart: "Começar"
  , tomorrow: \count -> if count == 0 then "Amanhã não tem revisão, só contas novas." else "Amanhã " <> plural count "conta volta" "contas voltam" <> "."
  , streak: \count -> if count == 1 then "dia seguido" else "dias seguidos"
  , weekday: letter [ "S", "T", "Q", "Q", "S", "S", "D" ]
  , freeTitle: "Treino livre"
  , freeHint: "Treine o que quiser. As contas novas do treino de hoje saem do que estiver marcado aqui."
  , tablesGroup: "Tabuadas"
  , othersGroup: "Outros treinos"
  , tables: "Tabuadas"
  , groups: "Grupos"
  , tableOf: \table -> "Tabuada do " <> show table
  , everyTable: "Todas"
  , start: "Começar"
  , round: \count -> show count <> " contas por rodada"
  , answerLabel: "Resposta"
  , typeIt: "Digite a resposta certa para seguir"
  , double: "dobro de"
  , half: "metade de"
  , percentOf: "de"
  , outOf: \done total -> show done <> " de " <> show total
  , stop: "Parar"
  , doneTitle: \right total -> show right <> " de " <> show total
  , doneLead: \millis -> "Em média você levou " <> tenths millis <> " segundos por conta."
  , cheer: \share -> if share == 100 then "Gabaritou!" else if share >= 90 then "Mandou muito bem" else if share >= 70 then "Boa!" else "Faz parte"
  , cheerLead: \share -> if share >= 70 then "Amanhã tem mais." else "As que você errou voltam amanhã."
  , statRight: "acertos"
  , statTime: "por conta, em média"
  , statCombo: "seguidas, no máximo"
  , combo: "seguidas"
  , tipLabel: "Macete"
  , tipsTitle: \drill -> "Macetes de " <> String.toLower drill
  , slowest: "Mais demoradas"
  , missed: "Erradas"
  , again: "Outra rodada"
  , change: "Voltar"
  , seconds: \millis -> tenths millis <> " s"
  , board: "O que já grudou"
  , boardHint: "As verdes você já sabe e só voltam daqui a algumas semanas."
  , levels: { unseen: "Ainda não vista", shaky: "Errou da última vez", growing: "Aprendendo", known: "Fixada" }
  , known: \count total -> show count <> " de " <> show total <> " fixadas"
  }

en :: Words
en =
  { place: "Math facts"
  , title: "Mental math"
  , lead: "Practice times tables and quick math a little every day, until you know it all by heart."
  , drills:
      { add: "Addition"
      , subtract: "Subtraction"
      , multiply: "Multiplication"
      , divide: "Division"
      , squares: "Squares"
      , roots: "Roots"
      , powers: "Powers"
      , complements: "Make it whole"
      , doubles: "Doubles"
      , halves: "Halves"
      , percents: "Percent"
      }
  , hints:
      { add: "7 + 8"
      , subtract: "15 − 8"
      , multiply: "6 × 7"
      , divide: "42 ÷ 6"
      , squares: "13²"
      , roots: "√144"
      , powers: "2⁸, 4³"
      , complements: "64 + ? = 100"
      , doubles: "double 37"
      , halves: "half of 74"
      , percents: "25% of 48"
      }
  , todayTitle: "Today's practice"
  , todayDone: "Done for today"
  , todayLead: \reviews fresh -> case reviews, fresh of
      0, _ -> english fresh "new fact" "new facts"
      _, 0 -> english reviews "fact to review" "facts to review"
      _, _ -> show reviews <> " to review and " <> show fresh <> " new"
  , todayStart: "Start"
  , tomorrow: \count -> if count == 0 then "No reviews tomorrow, just new facts." else "Tomorrow " <> english count "fact comes" "facts come" <> " back."
  , streak: \count -> if count == 1 then "day in a row" else "days in a row"
  , weekday: letter [ "M", "T", "W", "T", "F", "S", "S" ]
  , freeTitle: "Free practice"
  , freeHint: "Practice whatever you want. New facts for today's practice come from what is picked here."
  , tablesGroup: "Tables"
  , othersGroup: "More drills"
  , tables: "Tables"
  , groups: "Groups"
  , tableOf: \table -> "Table of " <> show table
  , everyTable: "All"
  , start: "Start"
  , round: \count -> show count <> " facts per round"
  , answerLabel: "Answer"
  , typeIt: "Type the right answer to go on"
  , double: "double"
  , half: "half of"
  , percentOf: "of"
  , outOf: \done total -> show done <> " of " <> show total
  , stop: "Stop"
  , doneTitle: \right total -> show right <> " of " <> show total
  , doneLead: \millis -> "On average you took " <> tenths millis <> " seconds per fact."
  , cheer: \share -> if share == 100 then "Perfect!" else if share >= 90 then "Great job" else if share >= 70 then "Nice!" else "That happens"
  , cheerLead: \share -> if share >= 70 then "More tomorrow." else "The ones you missed come back tomorrow."
  , statRight: "right"
  , statTime: "per fact, on average"
  , statCombo: "in a row, at best"
  , combo: "in a row"
  , tipLabel: "Trick"
  , tipsTitle: \drill -> drill <> " tricks"
  , slowest: "Slowest"
  , missed: "Missed"
  , again: "Another round"
  , change: "Back"
  , seconds: \millis -> tenths millis <> " s"
  , board: "What stuck"
  , boardHint: "You know the green ones, they only come back in a few weeks."
  , levels: { unseen: "Not seen yet", shaky: "Missed last time", growing: "Learning", known: "Fixed in memory" }
  , known: \count total -> show count <> " of " <> show total <> " memorized"
  }

tenths :: Int -> String
tenths millis = show (whole / 10) <> separator <> show (whole `mod` 10)
  where
  whole = (millis + 50) / 100
  separator = pick { pt: ",", en: "." }

plural :: Int -> String -> String -> String
plural count one many = show count <> " " <> if count == 1 then one else many

english :: Int -> String -> String -> String
english = plural

letter :: Array String -> Int -> String
letter names index = fromMaybe "" (Array.index names index)
