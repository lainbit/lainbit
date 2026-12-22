module Lainbit.Words.Together (Words, words) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String (joinWith)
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
  , rooms :: String
  , withFriends :: Array String -> String
  , forget :: String -> String
  , roomName :: String
  , roomHint :: String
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
  , knocking :: String
  , askedHost :: String
  , nobodyInside :: String
  , giveUp :: String
  , wantsIn :: String -> String
  , letIn :: String
  , notNow :: String
  , guarded :: String
  , looking :: String
  , offline :: String
  , blocked :: String
  , you :: String
  , wave :: String
  , answered :: String
  , doing :: String
  , doingHint :: String
  , ready :: String
  , focusing :: String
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
  , speak :: String
  , mute :: String
  , camera :: String
  , closeCamera :: String
  , cameraDenied :: String
  , showScreen :: String
  , hideScreen :: String
  , record :: String
  , endRecord :: String
  , voiceDenied :: String
  , showingMine :: String
  , question :: String
  , answer :: String
  , results :: String
  , resizeTalk :: String
  , close :: String
  , screenOf :: String -> String
  , enlarge :: String
  , recordedBy :: Array String -> String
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
  , rooms: "Suas salas"
  , withFriends: \names -> "Com " <> listed " e " names
  , forget: \room -> "Tirar " <> room <> " da lista"
  , roomName: "Nome da sala"
  , roomHint: "Dê um nome à sala"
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
  , knocking: "Toc, toc"
  , askedHost: "Seu pedido apareceu na sala. Alguém de dentro precisa aceitar."
  , nobodyInside: "Ninguém de dentro está na sala agora. Seu pedido aparece assim que alguém chegar."
  , giveUp: "Desistir"
  , wantsIn: \name -> (if name == "" then "Alguém" else name) <> " quer entrar"
  , letIn: "Deixar entrar"
  , notNow: "Agora não"
  , guarded: "Conversa cifrada, só entra quem vocês aceitarem."
  , looking: "Abrindo a sala…"
  , blocked: "A rede de um de vocês está bloqueando a conexão. Continuo tentando, mas trocar o Wi-Fi pelo 4G costuma resolver."
  , offline: "A internet oscilou e ninguém novo consegue entrar por enquanto."
  , you: "Você"
  , wave: "Acenar para a sala"
  , answered: "já respondeu"
  , doing: "O que você está estudando"
  , doingHint: "assunto?"
  , ready: "Prontos?"
  , focusing: "Foco"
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
  , speak: "Falar"
  , mute: "Silenciar"
  , camera: "Câmera"
  , closeCamera: "Fechar câmera"
  , cameraDenied: "Não consegui abrir a câmera. Libere no cadeado ao lado do endereço, feche outros programas que estejam usando ela e tente de novo."
  , showScreen: "Mostrar tela"
  , hideScreen: "Parar tela"
  , record: "Gravar"
  , endRecord: "Salvar"
  , voiceDenied: "O navegador bloqueou o microfone. Libere no cadeado ao lado do endereço e toque em Falar de novo."
  , showingMine: "Sua tela está aparecendo para a turma"
  , question: "Questão"
  , answer: "Responder"
  , results: "Resultado"
  , resizeTalk: "Arraste para mudar a largura do chat"
  , close: "Fechar"
  , screenOf: \name -> name <> " está mostrando a tela"
  , enlarge: "Tela cheia"
  , recordedBy: \names -> joinWith " e " names <> if Array.length names == 1 then " está gravando a sala" else " estão gravando a sala"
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
  , rooms: "Your rooms"
  , withFriends: \names -> "With " <> listed " and " names
  , forget: \room -> "Remove " <> room <> " from the list"
  , roomName: "Room name"
  , roomHint: "Name this room"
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
  , knocking: "Knock, knock"
  , askedHost: "Your request showed up in the room. Someone inside needs to accept it."
  , nobodyInside: "Nobody from the room is here right now. Your request shows up as soon as someone arrives."
  , giveUp: "Give up"
  , wantsIn: \name -> (if name == "" then "Someone" else name) <> " wants to join"
  , letIn: "Let in"
  , notNow: "Not now"
  , guarded: "Encrypted chat, only people you accept get in."
  , looking: "Opening the room…"
  , blocked: "The network on one side is blocking the connection. I keep trying, but switching from Wi-Fi to mobile data usually fixes it."
  , offline: "The connection wobbled and nobody new can join for now."
  , you: "You"
  , wave: "Wave to the room"
  , answered: "has answered"
  , doing: "What you're studying"
  , doingHint: "topic?"
  , ready: "Ready?"
  , focusing: "Focus"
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
  , speak: "Talk"
  , mute: "Mute"
  , camera: "Camera"
  , closeCamera: "Close camera"
  , cameraDenied: "The camera did not open. Allow it from the lock next to the address, close other programs using it and try again."
  , showScreen: "Share screen"
  , hideScreen: "Stop sharing"
  , record: "Record"
  , endRecord: "Save"
  , voiceDenied: "The browser blocked the microphone. Allow it from the lock next to the address and press Talk again."
  , showingMine: "Your screen is showing to the group"
  , question: "Question"
  , answer: "Answer"
  , results: "Results"
  , resizeTalk: "Drag to change the chat width"
  , close: "Close"
  , screenOf: \name -> name <> " is sharing the screen"
  , enlarge: "Full screen"
  , recordedBy: \names -> joinWith " and " names <> if Array.length names == 1 then " is recording the room" else " are recording the room"
  }

listed :: String -> Array String -> String
listed and names = case Array.unsnoc names of
  Just { init, last } | not (Array.null init) -> joinWith ", " init <> and <> last
  _ -> joinWith "" names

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
