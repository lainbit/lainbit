module Lainbit.Words.Settings (Words, words) where

import Lainbit.Language (pick)

type Words =
  { customize :: String
  , tagline :: String
  , close :: String
  , reset :: String
  , ownNotes :: String
  , sections ::
      { colors :: String
      , text :: String
      , page :: String
      , journal :: String
      }
  , theme :: String
  , themes ::
      { noite :: String
      , preto :: String
      , grafite :: String
      , oceano :: String
      , floresta :: String
      , vinho :: String
      , claro :: String
      , papel :: String
      }
  , accent :: String
  , accents ::
      { amarelo :: String
      , azul :: String
      , roxo :: String
      , coral :: String
      , verde :: String
      , laranja :: String
      , rosa :: String
      , lima :: String
      , areia :: String
      }
  , language :: String
  , titles :: String
  , body :: String
  , size :: String
  , sizes :: { small :: String, medium :: String, large :: String, huge :: String }
  , spacing :: String
  , spacings :: { tight :: String, normal :: String, loose :: String }
  , width :: String
  , widths :: { narrow :: String, normal :: String, full :: String }
  , corners :: String
  , cornerShapes :: { round :: String, soft :: String, square :: String }
  , bullets :: String
  , bulletShapes :: { none :: String, dot :: String, dash :: String }
  , guides :: String
  , dock :: String
  , focus :: String
  , focusChoices :: { exam :: String, computing :: String, both :: String, civilService :: String }
  , start :: String
  , startChoices :: { journal :: String, pages :: String, computing :: String, exam :: String }
  , week :: String
  , today :: String
  , streak :: String
  , art :: String
  , show :: String
  , hide :: String
  , hints ::
      { theme :: String
      , accent :: String
      , language :: String
      , body :: String
      , size :: String
      , spacing :: String
      , width :: String
      , guides :: String
      , dock :: String
      , focus :: String
      , start :: String
      , week :: String
      , today :: String
      , streak :: String
      , art :: String
      }
  , presetsTitle :: String
  , presets ::
      { easyReading :: { name :: String, hint :: String }
      , fullFocus :: { name :: String, hint :: String }
      , lateNight :: { name :: String, hint :: String }
      , paper :: { name :: String, hint :: String }
      }
  , preview ::
      { title :: String
      , before :: String
      , marked :: String
      , after :: String
      , first :: String
      , second :: String
      , card :: String
      }
  , ownStyle :: String
  }

words :: Words
words = pick { pt, en }

pt :: Words
pt =
  { customize: "Personalizar"
  , tagline: "Deixe o lainbit com a sua cara"
  , close: "Fechar (Esc)"
  , reset: "Voltar tudo ao padrão"
  , ownNotes: "Notas"
  , sections: { colors: "Cores", text: "Texto", page: "Página", journal: "Diário" }
  , theme: "Tema"
  , themes: { noite: "Noite", preto: "Preto", grafite: "Grafite", oceano: "Oceano", floresta: "Floresta", vinho: "Vinho", claro: "Claro", papel: "Papel" }
  , accent: "Cor principal"
  , accents: { amarelo: "Amarelo", azul: "Azul", roxo: "Roxo", coral: "Coral", verde: "Verde", laranja: "Laranja", rosa: "Rosa", lima: "Lima", areia: "Areia" }
  , language: "Idioma"
  , titles: "Títulos"
  , body: "Texto"
  , size: "Tamanho"
  , sizes: { small: "Pequeno", medium: "Médio", large: "Grande", huge: "Enorme" }
  , spacing: "Espaço entre linhas"
  , spacings: { tight: "Junto", normal: "Normal", loose: "Solto" }
  , width: "Largura"
  , widths: { narrow: "Estreita", normal: "Normal", full: "Tela cheia" }
  , corners: "Cantos"
  , cornerShapes: { round: "Redondos", soft: "Suaves", square: "Retos" }
  , bullets: "Marcador das linhas"
  , bulletShapes: { none: "Nenhum", dot: "Ponto", dash: "Traço" }
  , guides: "Linhas de nível"
  , dock: "Barra fixa de escrita"
  , focus: "O que você estuda"
  , focusChoices: { exam: "Vestibular", computing: "Computação", both: "Vestibular e Computação", civilService: "Concursos" }
  , start: "Abrir o app em"
  , startChoices: { journal: "Diário", pages: "Páginas", computing: "Computação", exam: "Vestibular" }
  , week: "Semana"
  , today: "Sugestão de estudo"
  , streak: "Dias seguidos"
  , art: "Urso"
  , show: "Mostrar"
  , hide: "Esconder"
  , hints:
      { theme: "O fundo e as cores de tudo."
      , accent: "A cor dos botões, destaques e do dia de hoje."
      , language: "O app recarrega no idioma escolhido."
      , body: "Lexend foi feita para facilitar a leitura."
      , size: "Letra maior cansa menos a vista em sessões longas."
      , spacing: "Mais espaço deixa um texto denso mais leve de ler."
      , width: "Linhas mais curtas ajudam a não se perder no texto."
      , guides: "Liga os itens de uma lista aos itens de dentro."
      , dock: "Barra de formatação fixa embaixo, também no computador."
      , focus: "O app mostra só o que você estuda. Dá para trocar na barra lateral."
      , start: "A primeira tela quando você abre o lainbit."
      , week: "Os últimos 7 dias no topo do Diário."
      , today: "O próximo assunto para estudar."
      , streak: "Quantos dias seguidos você estudou."
      , art: "O ursinho da capa."
      }
  , presetsTitle: "Modos prontos"
  , presets:
      { easyReading: { name: "Leitura fácil", hint: "Lexend, letra grande, mais espaço" }
      , fullFocus: { name: "Foco total", hint: "Página estreita, sem distrações" }
      , lateNight: { name: "Madrugada", hint: "Fundo preto, cansa menos no escuro" }
      , paper: { name: "Papel", hint: "Claro e quentinho, como caderno" }
      }
  , preview:
      { title: "Leis de Mendel"
      , before: "Cada característica vem de "
      , marked: "dois fatores"
      , after: ", um do pai e outro da mãe."
      , first: "F1: 100% Aa"
      , second: "F2: 3 dominantes para 1 recessivo"
      , card: "Cartão para hoje"
      }
  , ownStyle: "CSS próprio"
  }

en :: Words
en =
  { customize: "Customize"
  , tagline: "Make lainbit feel like yours"
  , close: "Close (Esc)"
  , reset: "Reset everything"
  , ownNotes: "Notes"
  , sections: { colors: "Colors", text: "Text", page: "Page", journal: "Journal" }
  , theme: "Theme"
  , themes: { noite: "Night", preto: "Black", grafite: "Graphite", oceano: "Ocean", floresta: "Forest", vinho: "Wine", claro: "Light", papel: "Paper" }
  , accent: "Accent color"
  , accents: { amarelo: "Yellow", azul: "Blue", roxo: "Purple", coral: "Coral", verde: "Green", laranja: "Orange", rosa: "Pink", lima: "Lime", areia: "Sand" }
  , language: "Language"
  , titles: "Headings"
  , body: "Text"
  , size: "Size"
  , sizes: { small: "Small", medium: "Medium", large: "Large", huge: "Huge" }
  , spacing: "Line spacing"
  , spacings: { tight: "Tight", normal: "Normal", loose: "Loose" }
  , width: "Width"
  , widths: { narrow: "Narrow", normal: "Normal", full: "Full screen" }
  , corners: "Corners"
  , cornerShapes: { round: "Round", soft: "Soft", square: "Square" }
  , bullets: "Line markers"
  , bulletShapes: { none: "None", dot: "Dot", dash: "Dash" }
  , guides: "Indent guides"
  , dock: "Pinned writing bar"
  , focus: "What you study"
  , focusChoices: { exam: "Entrance exam", computing: "Computing", both: "Entrance exam and Computing", civilService: "Civil service exams" }
  , start: "Open the app on"
  , startChoices: { journal: "Journal", pages: "Pages", computing: "Computing", exam: "Entrance exam" }
  , week: "Week"
  , today: "Study suggestion"
  , streak: "Streak"
  , art: "Bear"
  , show: "Show"
  , hide: "Hide"
  , hints:
      { theme: "The background and colors of everything."
      , accent: "The color of buttons, highlights and today."
      , language: "The app reloads in the language you pick."
      , body: "Lexend was designed to make reading easier."
      , size: "Bigger letters tire your eyes less in long sessions."
      , spacing: "More space makes dense text lighter to read."
      , width: "Shorter lines help you keep your place."
      , guides: "Connects list items to the items inside them."
      , dock: "Formatting bar pinned to the bottom, on desktop too."
      , focus: "The app shows only what you study. You can switch it in the sidebar."
      , start: "The first screen when you open lainbit."
      , week: "The last 7 days at the top of the Journal."
      , today: "The next topic to study."
      , streak: "How many days in a row you studied."
      , art: "The little bear on the cover."
      }
  , presetsTitle: "Presets"
  , presets:
      { easyReading: { name: "Easy reading", hint: "Lexend, large text, more space" }
      , fullFocus: { name: "Deep focus", hint: "Narrow page, no distractions" }
      , lateNight: { name: "Late night", hint: "Black background, easier in the dark" }
      , paper: { name: "Paper", hint: "Light and warm, like a notebook" }
      }
  , preview:
      { title: "Mendel's laws"
      , before: "Each trait comes from "
      , marked: "two factors"
      , after: ", one from each parent."
      , first: "F1: 100% Aa"
      , second: "F2: 3 dominant to 1 recessive"
      , card: "Card for today"
      }
  , ownStyle: "Custom CSS"
  }
