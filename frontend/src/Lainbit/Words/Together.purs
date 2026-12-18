module Lainbit.Words.Together (Words, words) where

import Prelude

import Lainbit.Language (pick)

type Words =
  { place :: String
  , title :: String
  , joinTitle :: String
  , chooseBear :: String
  , bearNamed :: String -> String
  , people :: Int -> String
  , nameLabel :: String
  , namePlaceholder :: String
  , create :: String
  , join :: String
  , full :: String
  , unsupported :: String
  , failed :: String
  , already :: String
  , inviteText :: String -> String
  , copy :: String
  , whatsApp :: String
  , invite :: String
  , invited :: String
  , leave :: String
  , looking :: String
  , offline :: String
  , you :: String
  , wave :: String
  , answered :: String
  , doing :: String
  , doingHint :: String
  , ready :: String
  , focusing :: String
  , focusHint :: Int -> String
  , resting :: String
  , paused :: String
  , pausedHint :: String
  , feynman :: String
  , feynmanAlone :: String
  , feynmanMine :: String -> String
  , feynmanTheirs :: String -> String -> String
  , doneToday :: Int -> String
  , start :: String
  , resume :: String
  , pause :: String
  , toRest :: String
  , toFocus :: String
  , swapPace :: Int -> String
  , toTree :: String
  , talk :: String
  , stickers :: { go :: String, lost :: String, done :: String, time :: String, sleepy :: String, thanks :: String }
  , quiet :: String
  , talkHint :: String
  , showTalk :: String
  , hideTalk :: String
  , arrived :: String -> String
  , departed :: String -> String
  , said :: String -> String -> String
  , send :: String
  }

words :: Words
words = pick { pt, en }

pt :: Words
pt =
  { place: "Estudar junto"
  , title: "Estude com a turma"
  , joinTitle: "Guardaram um lugar para você"
  , chooseBear: "Escolha seu urso"
  , bearNamed: \tone -> "Urso " <> bearColour tone
  , people: \amount -> if amount == 1 then "só você na sala" else show amount <> " pessoas na sala"
  , nameLabel: "Seu nome na sala"
  , namePlaceholder: "Seu nome"
  , create: "Abrir sala"
  , join: "Sentar com a turma"
  , full: "Essa sala já está cheia. Cabem 6 pessoas."
  , unsupported: "Este navegador não faz conexão direta, então a sala não funciona aqui."
  , failed: "Não deu para abrir a sala. Tente de novo."
  , already: "Você já está em outra sala. Ao entrar nesta, você sai da outra."
  , inviteText: \link -> "Bora estudar junto? Entra na minha sala " <> link
  , copy: "Copiar convite"
  , whatsApp: "Chamar no WhatsApp"
  , invite: "Convidar"
  , invited: "Link copiado"
  , leave: "Sair da sala"
  , looking: "Abrindo a sala…"
  , offline: "A internet oscilou e ninguém novo consegue entrar por enquanto."
  , you: "Você"
  , wave: "Acenar para a sala"
  , answered: "já respondeu"
  , doing: "O que você está estudando"
  , doingHint: "assunto?"
  , ready: "Prontos?"
  , focusing: "Foco"
  , focusHint: \left -> if left <= 1 then "Falta um minuto para a cerejeira ficar toda florida." else "Faltam " <> show left <> " minutos para a cerejeira ficar toda florida."
  , resting: "Pausa"
  , paused: "Parado"
  , pausedHint: "A árvore espera vocês voltarem."
  , feynman: "Técnica Feynman"
  , feynmanAlone: "Explique em voz alta o que você acabou de estudar, como se fosse para uma criança. Onde você travar é o que falta entender."
  , feynmanMine: \doing -> "É a sua vez. Explique para a turma " <> subject doing <> " sem usar palavra difícil. Onde você travar é o que falta entender."
  , feynmanTheirs: \name doing -> "É a vez de " <> name <> " explicar " <> subject doing <> " sem usar palavra difícil. Faça as perguntas que uma criança faria."
  , doneToday: \amount -> if amount == 1 then "Já foi uma florada." else "Já foram " <> show amount <> " floradas."
  , start: "Começar"
  , resume: "Continuar"
  , pause: "Parar um pouco"
  , toRest: "Ir para a pausa"
  , toFocus: "Voltar ao foco"
  , swapPace: \minutes -> "Fazer " <> show minutes <> " min"
  , toTree: "Voltar para a árvore"
  , talk: "Conversa"
  , stickers: { go: "Bora!", lost: "Não entendi", done: "Terminei!", time: "Tá na hora", sleepy: "Que sono", thanks: "Valeu!" }
  , quiet: "Ninguém falou nada ainda. Puxe assunto."
  , talkHint: "Fale com a turma"
  , showTalk: "Ver conversa"
  , hideTalk: "Esconder conversa"
  , arrived: \name -> name <> " chegou"
  , departed: \name -> name <> " saiu"
  , said: \name text -> name <> " disse “" <> text <> "”"
  , send: "Enviar"
  }

en :: Words
en =
  { place: "Study together"
  , title: "Study with your crew"
  , joinTitle: "They saved you a seat"
  , chooseBear: "Pick your bear"
  , bearNamed: \tone -> tone <> " bear"
  , people: \amount -> if amount == 1 then "just you in the room" else show amount <> " people in the room"
  , nameLabel: "Your name in the room"
  , namePlaceholder: "Your name"
  , create: "Open room"
  , join: "Take a seat"
  , full: "This room is full. It fits 6 people."
  , unsupported: "This browser can't connect directly to others, so rooms don't work here."
  , failed: "Couldn't open the room. Try again."
  , already: "You're already in another room. Joining this one leaves that one."
  , inviteText: \link -> "Want to study together? Join my room " <> link
  , copy: "Copy invite"
  , whatsApp: "Invite on WhatsApp"
  , invite: "Invite"
  , invited: "Link copied"
  , leave: "Leave room"
  , looking: "Opening the room…"
  , offline: "The connection wobbled and nobody new can join for now."
  , you: "You"
  , wave: "Wave to the room"
  , answered: "has answered"
  , doing: "What you're studying"
  , doingHint: "topic?"
  , ready: "Ready?"
  , focusing: "Focus"
  , focusHint: \left -> if left <= 1 then "One minute until the cherry tree is in full bloom." else show left <> " minutes until the cherry tree is in full bloom."
  , resting: "Break"
  , paused: "Paused"
  , pausedHint: "The tree waits for you."
  , feynman: "The Feynman technique"
  , feynmanAlone: "Explain out loud what you just studied, as if to a child. Wherever you get stuck is what you still need to learn."
  , feynmanMine: \doing -> "Your turn. Explain " <> (if doing == "" then "what you studied" else doing) <> " to the group without fancy words. Wherever you get stuck is what you still need to learn."
  , feynmanTheirs: \name doing -> "It's time for " <> name <> " to explain " <> (if doing == "" then "what they studied" else doing) <> " without fancy words. Ask what a child would ask."
  , doneToday: \amount -> if amount == 1 then "One bloom so far." else show amount <> " blooms so far."
  , start: "Start"
  , resume: "Resume"
  , pause: "Pause"
  , toRest: "Go to the break"
  , toFocus: "Back to focus"
  , swapPace: \minutes -> "Switch to " <> show minutes <> " min"
  , toTree: "Back to the tree"
  , talk: "Chat"
  , stickers: { go: "Let's go!", lost: "I'm lost", done: "Done!", time: "It's time", sleepy: "So sleepy", thanks: "Thanks!" }
  , quiet: "Nobody has said anything yet. Break the ice."
  , talkHint: "Say something"
  , showTalk: "Show chat"
  , hideTalk: "Hide chat"
  , arrived: \name -> name <> " joined"
  , departed: \name -> name <> " left"
  , said: \name text -> name <> " said “" <> text <> "”"
  , send: "Send"
  }

subject :: String -> String
subject doing = if doing == "" then "o que estudou" else "“" <> doing <> "”"

bearColour :: String -> String
bearColour = case _ of
  "green" -> "verde"
  "blue" -> "azul"
  "yellow" -> "amarelo"
  "coral" -> "vermelho"
  "purple" -> "roxo"
  _ -> "laranja"
