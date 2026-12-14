module Lainbit.Emoji (Emoji, emojis) where

type Emoji = { symbol :: String, name :: String, words :: String }

emojis :: Array Emoji
emojis =
  [ { symbol: "💡", name: "Ideia", words: "lampada dica" }
  , { symbol: "⭐", name: "Estrela", words: "importante favorito" }
  , { symbol: "🔥", name: "Fogo", words: "quente sequencia" }
  , { symbol: "⚠️", name: "Atenção", words: "cuidado aviso perigo" }
  , { symbol: "❗", name: "Importante", words: "exclamacao" }
  , { symbol: "❓", name: "Dúvida", words: "pergunta interrogacao" }
  , { symbol: "✅", name: "Certo", words: "feito ok correto check" }
  , { symbol: "❌", name: "Errado", words: "erro nao x" }
  , { symbol: "📌", name: "Fixado", words: "alfinete lembrar" }
  , { symbol: "🎯", name: "Meta", words: "alvo objetivo" }
  , { symbol: "📚", name: "Livros", words: "estudo leitura" }
  , { symbol: "📖", name: "Livro aberto", words: "ler leitura" }
  , { symbol: "📝", name: "Anotação", words: "nota redacao escrever" }
  , { symbol: "✏️", name: "Lápis", words: "escrever exercicio" }
  , { symbol: "📅", name: "Calendário", words: "data dia prazo" }
  , { symbol: "⏰", name: "Despertador", words: "hora relogio tempo" }
  , { symbol: "⏳", name: "Ampulheta", words: "tempo espera" }
  , { symbol: "🧠", name: "Cérebro", words: "memoria mente" }
  , { symbol: "💻", name: "Computador", words: "programar codigo" }
  , { symbol: "🧮", name: "Ábaco", words: "matematica conta" }
  , { symbol: "📐", name: "Esquadro", words: "geometria matematica" }
  , { symbol: "📊", name: "Gráfico", words: "dados estatistica" }
  , { symbol: "🔬", name: "Microscópio", words: "biologia ciencia" }
  , { symbol: "🧪", name: "Tubo de ensaio", words: "quimica ciencia" }
  , { symbol: "🧬", name: "DNA", words: "genetica biologia" }
  , { symbol: "⚛️", name: "Átomo", words: "fisica quimica" }
  , { symbol: "🧲", name: "Ímã", words: "fisica magnetismo" }
  , { symbol: "⚡", name: "Raio", words: "energia eletricidade rapido" }
  , { symbol: "🌱", name: "Planta", words: "broto ecologia" }
  , { symbol: "🌎", name: "Terra", words: "mundo geografia planeta" }
  , { symbol: "🏛️", name: "Templo", words: "historia grecia roma" }
  , { symbol: "⚖️", name: "Balança", words: "justica direito lei" }
  , { symbol: "🎨", name: "Arte", words: "pintura cor" }
  , { symbol: "🎵", name: "Música", words: "nota som" }
  , { symbol: "💬", name: "Conversa", words: "fala balao" }
  , { symbol: "🚀", name: "Foguete", words: "lancar espaco" }
  , { symbol: "🎉", name: "Festa", words: "parabens comemorar" }
  , { symbol: "👏", name: "Palmas", words: "parabens aplauso" }
  , { symbol: "👍", name: "Joinha", words: "legal positivo" }
  , { symbol: "👀", name: "Olhos", words: "ver olhar" }
  , { symbol: "🙂", name: "Sorriso", words: "feliz contente" }
  , { symbol: "😅", name: "Alívio", words: "suor riso" }
  , { symbol: "😭", name: "Choro", words: "triste chorar" }
  , { symbol: "🤔", name: "Pensando", words: "duvida hum" }
  , { symbol: "🐻", name: "Urso", words: "ursinho" }
  , { symbol: "❤️", name: "Coração", words: "amor" }
  , { symbol: "☕", name: "Café", words: "pausa" }
  , { symbol: "🏆", name: "Troféu", words: "vitoria premio" }
  ]
