module Lainbit.Words.Look (Words, words, aliases) where

import Lainbit.Language (pick)

type Words =
  { greetings ::
      { late :: String
      , morning :: String
      , afternoon :: String
      , evening :: String
      }
  , colors ::
      { azul :: String
      , amarelo :: String
      , roxo :: String
      , coral :: String
      , verde :: String
      , laranja :: String
      , rosa :: String
      , lima :: String
      , areia :: String
      }
  , scenes ::
      { sheet :: String
      , book :: String
      , pencil :: String
      , notebook :: String
      , setSquare :: String
      , chart :: String
      , window :: String
      , lambda :: String
      , steps :: String
      , server :: String
      , blocks :: String
      , code :: String
      , tape :: String
      , network :: String
      , padlock :: String
      , tables :: String
      , backpack :: String
      , pendulum :: String
      , flask :: String
      , plant :: String
      , temple :: String
      , globe :: String
      , chat :: String
      , calendar :: String
      , cards :: String
      , flame :: String
      , sleeping :: String
      }
  }

words :: Words
words = pick { pt, en }

aliases :: Words
aliases = pick { pt: en, en: pt }

pt :: Words
pt =
  { greetings:
      { late: "Ainda por aqui?"
      , morning: "Bom dia!"
      , afternoon: "Boa tarde!"
      , evening: "Boa noite!"
      }
  , colors:
      { azul: "azul"
      , amarelo: "amarelo"
      , roxo: "roxo"
      , coral: "coral"
      , verde: "verde"
      , laranja: "laranja"
      , rosa: "rosa"
      , lima: "lima"
      , areia: "areia"
      }
  , scenes:
      { sheet: "Folha"
      , book: "Livro"
      , pencil: "Lápis"
      , notebook: "Notebook"
      , setSquare: "Esquadro"
      , chart: "Gráfico"
      , window: "Janela"
      , lambda: "Lambda"
      , steps: "Degraus"
      , server: "Servidor"
      , blocks: "Blocos"
      , code: "Código"
      , tape: "Fita"
      , network: "Rede"
      , padlock: "Cadeado"
      , tables: "Tabelas"
      , backpack: "Mochila"
      , pendulum: "Pêndulo"
      , flask: "Frasco"
      , plant: "Planta"
      , temple: "Templo"
      , globe: "Globo"
      , chat: "Conversa"
      , calendar: "Calendário"
      , cards: "Cartões"
      , flame: "Fogo"
      , sleeping: "Dormindo"
      }
  }

en :: Words
en =
  { greetings:
      { late: "Still up?"
      , morning: "Good morning!"
      , afternoon: "Good afternoon!"
      , evening: "Good evening!"
      }
  , colors:
      { azul: "blue"
      , amarelo: "yellow"
      , roxo: "purple"
      , coral: "coral"
      , verde: "green"
      , laranja: "orange"
      , rosa: "pink"
      , lima: "lime"
      , areia: "sand"
      }
  , scenes:
      { sheet: "Sheet"
      , book: "Book"
      , pencil: "Pencil"
      , notebook: "Laptop"
      , setSquare: "Set square"
      , chart: "Chart"
      , window: "Window"
      , lambda: "Lambda"
      , steps: "Steps"
      , server: "Server"
      , blocks: "Blocks"
      , code: "Code"
      , tape: "Tape"
      , network: "Network"
      , padlock: "Padlock"
      , tables: "Tables"
      , backpack: "Backpack"
      , pendulum: "Pendulum"
      , flask: "Flask"
      , plant: "Plant"
      , temple: "Temple"
      , globe: "Globe"
      , chat: "Chat"
      , calendar: "Calendar"
      , cards: "Cards"
      , flame: "Flame"
      , sleeping: "Sleeping"
      }
  }
