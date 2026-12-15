module Lainbit.Words.Emoji (Name, Words, words, aliases) where

import Lainbit.Language (pick)

type Name = { name :: String, words :: String }

type Words =
  { idea :: Name
  , star :: Name
  , fire :: Name
  , warning :: Name
  , important :: Name
  , question :: Name
  , right :: Name
  , wrong :: Name
  , pin :: Name
  , goal :: Name
  , books :: Name
  , openBook :: Name
  , note :: Name
  , pencil :: Name
  , calendar :: Name
  , alarm :: Name
  , hourglass :: Name
  , brain :: Name
  , computer :: Name
  , abacus :: Name
  , setSquare :: Name
  , chart :: Name
  , microscope :: Name
  , testTube :: Name
  , dna :: Name
  , atom :: Name
  , magnet :: Name
  , lightning :: Name
  , plant :: Name
  , earth :: Name
  , temple :: Name
  , scale :: Name
  , art :: Name
  , music :: Name
  , talk :: Name
  , rocket :: Name
  , party :: Name
  , clap :: Name
  , thumbsUp :: Name
  , eyes :: Name
  , smile :: Name
  , relief :: Name
  , crying :: Name
  , thinking :: Name
  , bear :: Name
  , heart :: Name
  , coffee :: Name
  , trophy :: Name
  }

words :: Words
words = pick { pt, en }

aliases :: Words
aliases = pick { pt: en, en: pt }

pt :: Words
pt =
  { idea: { name: "Ideia", words: "lampada dica" }
  , star: { name: "Estrela", words: "importante favorito" }
  , fire: { name: "Fogo", words: "quente sequencia" }
  , warning: { name: "Atenção", words: "cuidado aviso perigo" }
  , important: { name: "Importante", words: "exclamacao" }
  , question: { name: "Dúvida", words: "pergunta interrogacao" }
  , right: { name: "Certo", words: "feito ok correto check" }
  , wrong: { name: "Errado", words: "erro nao x" }
  , pin: { name: "Fixado", words: "alfinete lembrar" }
  , goal: { name: "Meta", words: "alvo objetivo" }
  , books: { name: "Livros", words: "estudo leitura" }
  , openBook: { name: "Livro aberto", words: "ler leitura" }
  , note: { name: "Anotação", words: "nota redacao escrever" }
  , pencil: { name: "Lápis", words: "escrever exercicio" }
  , calendar: { name: "Calendário", words: "data dia prazo" }
  , alarm: { name: "Despertador", words: "hora relogio tempo" }
  , hourglass: { name: "Ampulheta", words: "tempo espera" }
  , brain: { name: "Cérebro", words: "memoria mente" }
  , computer: { name: "Computador", words: "programar codigo" }
  , abacus: { name: "Ábaco", words: "matematica conta" }
  , setSquare: { name: "Esquadro", words: "geometria matematica" }
  , chart: { name: "Gráfico", words: "dados estatistica" }
  , microscope: { name: "Microscópio", words: "biologia ciencia" }
  , testTube: { name: "Tubo de ensaio", words: "quimica ciencia" }
  , dna: { name: "DNA", words: "genetica biologia" }
  , atom: { name: "Átomo", words: "fisica quimica" }
  , magnet: { name: "Ímã", words: "fisica magnetismo" }
  , lightning: { name: "Raio", words: "energia eletricidade rapido" }
  , plant: { name: "Planta", words: "broto ecologia" }
  , earth: { name: "Terra", words: "mundo geografia planeta" }
  , temple: { name: "Templo", words: "historia grecia roma" }
  , scale: { name: "Balança", words: "justica direito lei" }
  , art: { name: "Arte", words: "pintura cor" }
  , music: { name: "Música", words: "nota som" }
  , talk: { name: "Conversa", words: "fala balao" }
  , rocket: { name: "Foguete", words: "lancar espaco" }
  , party: { name: "Festa", words: "parabens comemorar" }
  , clap: { name: "Palmas", words: "parabens aplauso" }
  , thumbsUp: { name: "Joinha", words: "legal positivo" }
  , eyes: { name: "Olhos", words: "ver olhar" }
  , smile: { name: "Sorriso", words: "feliz contente" }
  , relief: { name: "Alívio", words: "suor riso" }
  , crying: { name: "Choro", words: "triste chorar" }
  , thinking: { name: "Pensando", words: "duvida hum" }
  , bear: { name: "Urso", words: "ursinho" }
  , heart: { name: "Coração", words: "amor" }
  , coffee: { name: "Café", words: "pausa" }
  , trophy: { name: "Troféu", words: "vitoria premio" }
  }

en :: Words
en =
  { idea: { name: "Idea", words: "light bulb tip" }
  , star: { name: "Star", words: "important favorite" }
  , fire: { name: "Fire", words: "hot streak flame" }
  , warning: { name: "Warning", words: "careful caution danger" }
  , important: { name: "Important", words: "exclamation" }
  , question: { name: "Question", words: "ask doubt unsure" }
  , right: { name: "Correct", words: "done ok right check" }
  , wrong: { name: "Wrong", words: "error no x" }
  , pin: { name: "Pinned", words: "pin remember" }
  , goal: { name: "Goal", words: "target aim" }
  , books: { name: "Books", words: "study reading" }
  , openBook: { name: "Open book", words: "read reading" }
  , note: { name: "Note", words: "memo essay write" }
  , pencil: { name: "Pencil", words: "write exercise" }
  , calendar: { name: "Calendar", words: "date day deadline" }
  , alarm: { name: "Alarm clock", words: "hour clock time" }
  , hourglass: { name: "Hourglass", words: "time wait" }
  , brain: { name: "Brain", words: "memory mind" }
  , computer: { name: "Computer", words: "laptop programming code" }
  , abacus: { name: "Abacus", words: "math count" }
  , setSquare: { name: "Set square", words: "triangle ruler geometry math" }
  , chart: { name: "Chart", words: "graph data statistics" }
  , microscope: { name: "Microscope", words: "biology science" }
  , testTube: { name: "Test tube", words: "chemistry science" }
  , dna: { name: "DNA", words: "genetics biology" }
  , atom: { name: "Atom", words: "physics chemistry" }
  , magnet: { name: "Magnet", words: "physics magnetism" }
  , lightning: { name: "Lightning", words: "energy electricity fast" }
  , plant: { name: "Plant", words: "sprout seedling ecology" }
  , earth: { name: "Earth", words: "world geography planet globe" }
  , temple: { name: "Temple", words: "history greece rome" }
  , scale: { name: "Scales", words: "justice law" }
  , art: { name: "Art", words: "painting color palette" }
  , music: { name: "Music", words: "note sound song" }
  , talk: { name: "Chat", words: "speech bubble talk" }
  , rocket: { name: "Rocket", words: "launch space" }
  , party: { name: "Party", words: "congrats celebrate" }
  , clap: { name: "Clapping", words: "congrats applause" }
  , thumbsUp: { name: "Thumbs up", words: "like nice yes" }
  , eyes: { name: "Eyes", words: "see look watch" }
  , smile: { name: "Smile", words: "happy glad" }
  , relief: { name: "Relief", words: "sweat phew laugh" }
  , crying: { name: "Crying", words: "sad cry tears" }
  , thinking: { name: "Thinking", words: "hmm wonder" }
  , bear: { name: "Bear", words: "teddy" }
  , heart: { name: "Heart", words: "love" }
  , coffee: { name: "Coffee", words: "break" }
  , trophy: { name: "Trophy", words: "win prize award" }
  }
