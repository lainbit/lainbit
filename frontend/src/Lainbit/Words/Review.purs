module Lainbit.Words.Review (Words, Recipe, words) where

import Prelude

import Lainbit.Language (pick)

type Recipe = { name :: String, command :: String, how :: String, example :: String }

type Words =
  { loading :: String
  , waiting :: String
  , rest :: Int -> String
  , learnMore :: Int -> String
  , partDone :: String
  , nothing :: String
  , allDone :: String
  , score :: Int -> Int -> String
  , tomorrow :: Int -> String
  , grades :: { again :: String, hard :: String, good :: String, easy :: String }
  , reread :: String
  , remind ::
      { title :: String
      , hint :: String
      , hour :: String
      , at :: Int -> String
      , add :: String
      , set :: Int -> String
      , event :: String
      , eventText :: String
      , file :: String
      }
  , firstCard :: String
  , moreCards :: String
  , question :: Recipe
  , blank :: Recipe
  , choice :: Recipe
  , typing :: String
  , journal :: String
  , undoHint :: String
  , undo :: String
  , topicDone :: String
  , tried :: String
  , showAnswer :: String
  , space :: String
  , aloud :: String
  , noNotes :: String
  , notebook :: String
  , lectures :: String
  , stubborn :: Int -> String
  , againSoon :: String
  , outOf :: Int -> Int -> String
  , what :: String
  , everything :: String
  , finish ::
      { finished :: String -> String
      , how :: String
      , hard :: String
      , good :: String
      , easy :: String
      , never :: String
      , next :: String -> String
      , kept :: String
      , keptNote :: String
      , listDone :: String
      , items :: Int -> String
      , see :: String
      , later :: String
      , close :: String
      , out :: String
      , again :: String
      , due :: String
      , tomorrow :: String
      , returns :: String -> String
      }
  }

words :: Words
words = pick { pt, en }

pt :: Words
pt =
  { loading: "Carregando..."
  , waiting: "Os cartões novos de hoje acabaram, mas tem mais esperando."
  , rest: \amount -> "Continuar com o resto (" <> show amount <> ")"
  , learnMore: \amount -> "Aprender mais " <> show amount
  , partDone: "Esta parte acabou"
  , nothing: "Nada para revisar hoje"
  , allDone: "Revisão de hoje concluída"
  , score: \right answered -> "Você lembrou " <> show right <> " de " <> show answered <> "."
  , tomorrow: case _ of
      0 -> " Amanhã nenhum volta."
      1 -> " Amanhã volta 1."
      amount -> " Amanhã voltam " <> show amount <> "."
  , grades: { again: "Errei", hard: "Difícil", good: "Bom", easy: "Fácil" }
  , reread: "Vale reler"
  , remind:
      { title: "Lembrete para revisar"
      , hint: "Um aviso por dia no calendário do celular, mesmo com o app fechado."
      , hour: "Horário"
      , at: \h -> show h <> "h"
      , add: "Adicionar ao calendário"
      , set: \h -> "Lembrete diário às " <> show h <> "h. Se o calendário não abriu sozinho, abra o arquivo baixado."
      , event: "Revisar no lainbit"
      , eventText: "Seus cartões estão esperando."
      , file: "lembrete-lainbit.ics"
      }
  , firstCard: "Crie seu primeiro cartão"
  , moreCards: "Crie mais cartões"
  , question: { name: "Pergunta", command: "/cartão", how: "A resposta vai dentro, na linha de baixo.", example: "O que é um gene?" }
  , blank: { name: "Lacuna", command: "/lacuna", how: "Depois selecione a palavra e toque em Lacuna.", example: "A {{?}} respira" }
  , choice: { name: "Questão", command: "/questão", how: "Alternativas, com uma certa.", example: "Caatinga" }
  , typing: "Digite "
  , journal: "Escrever no diário"
  , undoHint: "Desfazer a última resposta (Z)"
  , undo: "Desfazer"
  , topicDone: "Assunto terminado"
  , tried: "Já tentei, conferir"
  , showAnswer: "Mostrar resposta"
  , space: "espaço"
  , aloud: "Explique cada ponto em voz alta, sem olhar."
  , noNotes: "Você ainda não tem notas deste assunto. "
  , notebook: "Escreveu no caderno? Anexe uma foto da folha nas notas do assunto com /foto e ela aparece aqui na próxima vez."
  , lectures: "Conferir nas aulas"
  , stubborn: \lapses -> "Você já esqueceu este " <> show lapses <> " vezes. Reescrever mais curto costuma resolver."
  , againSoon: "Ver de novo daqui a pouco"
  , outOf: \done total -> show done <> " de " <> show total
  , what: "O que revisar agora"
  , everything: "Tudo"
  , finish:
      { finished: \title -> "Terminou " <> title
      , how: "Como foi? Isso decide quando ele volta em Revisar."
      , hard: "Foi difícil"
      , good: "Foi bem"
      , easy: "Já sabia"
      , never: "Não voltar"
      , next: \title -> "Próximo: " <> title
      , kept: "Guardada em Revisar"
      , keptNote: "A lista virou um cartão."
      , listDone: "Lista terminada"
      , items: \amount -> show amount <> " itens feitos"
      , see: "Ver"
      , later: "Revisar depois"
      , close: "Fechar"
      , out: "Fora da revisão. "
      , again: "Voltar a revisar"
      , due: "Está na hora de revisar"
      , tomorrow: "Volta em Revisar amanhã"
      , returns: \wait -> "Volta em Revisar em " <> wait
      }
  }

en :: Words
en =
  { loading: "Loading..."
  , waiting: "That's all of today's new cards, but more are waiting."
  , rest: \amount -> "Keep going with the rest (" <> show amount <> ")"
  , learnMore: \amount -> "Learn " <> show amount <> " more"
  , partDone: "That's it for this part"
  , nothing: "Nothing to review today"
  , allDone: "Today's review is done"
  , score: \right answered -> "You remembered " <> show right <> " of " <> show answered <> "."
  , tomorrow: case _ of
      0 -> " None come back tomorrow."
      1 -> " 1 comes back tomorrow."
      amount -> " " <> show amount <> " come back tomorrow."
  , grades: { again: "Forgot", hard: "Hard", good: "Good", easy: "Easy" }
  , reread: "Worth rereading"
  , remind:
      { title: "Review reminder"
      , hint: "One alert a day in your phone calendar, even with the app closed."
      , hour: "Time"
      , at: \h -> show h <> ":00"
      , add: "Add to calendar"
      , set: \h -> "Daily reminder at " <> show h <> ":00. If your calendar did not open, open the downloaded file."
      , event: "Review on lainbit"
      , eventText: "Your cards are waiting."
      , file: "lainbit-reminder.ics"
      }
  , firstCard: "Make your first card"
  , moreCards: "Make more cards"
  , question: { name: "Question", command: "/card", how: "The answer goes inside, on the line below.", example: "What is a gene?" }
  , blank: { name: "Blank", command: "/cloze", how: "Then select the word you want to hide.", example: "The {{?}} breathes" }
  , choice: { name: "Multiple choice", command: "/quiz", how: "Options, with one right answer.", example: "Photosynthesis" }
  , typing: "Type "
  , journal: "Write in the journal"
  , undoHint: "Undo the last answer (Z)"
  , undo: "Undo"
  , topicDone: "Finished topic"
  , tried: "I tried, check it"
  , showAnswer: "Show answer"
  , space: "space"
  , aloud: "Explain each point out loud, without looking."
  , noNotes: "You don't have notes on this topic yet. "
  , notebook: "Wrote it on paper? Attach a photo of the page to the topic notes with /photo and it shows up here next time."
  , lectures: "Check the lectures"
  , stubborn: \lapses -> "You've forgotten this one " <> show lapses <> " times. Rewriting it shorter usually helps."
  , againSoon: "See it again in a bit"
  , outOf: \done total -> show done <> " of " <> show total
  , what: "What to review now"
  , everything: "Everything"
  , finish:
      { finished: \title -> "You finished " <> title
      , how: "How did it go? This decides when it comes back in Review."
      , hard: "It was hard"
      , good: "It went well"
      , easy: "I already knew it"
      , never: "Don't bring it back"
      , next: \title -> "Next: " <> title
      , kept: "Saved to Review"
      , keptNote: "The list is now a card."
      , listDone: "List done"
      , items: \amount -> show amount <> (if amount == 1 then " item" else " items") <> " done"
      , see: "View"
      , later: "Review later"
      , close: "Close"
      , out: "Not in review. "
      , again: "Review it again"
      , due: "Time to review it"
      , tomorrow: "Back in Review tomorrow"
      , returns: \wait -> "Back in Review in " <> wait
      }
  }
