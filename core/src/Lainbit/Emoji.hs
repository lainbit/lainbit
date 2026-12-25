module Lainbit.Emoji
  ( Emoji (..)
  , emojis
  ) where

import Data.Text (Text)

data Emoji = Emoji
  { symbol :: Text
  , name :: Text
  , aliases :: Text
  }
  deriving stock (Show, Eq)

emojis :: [Emoji]
emojis =
  [ Emoji "💡" "Ideia" "lampada dica idea light bulb tip"
  , Emoji "⭐" "Estrela" "importante favorito star important favorite"
  , Emoji "🔥" "Fogo" "quente sequencia fire hot streak flame"
  , Emoji "⚠️" "Atenção" "cuidado aviso perigo warning careful caution danger"
  , Emoji "❗" "Importante" "exclamacao important exclamation"
  , Emoji "❓" "Dúvida" "pergunta interrogacao question ask doubt unsure"
  , Emoji "✅" "Certo" "feito ok correto check correct done ok right check"
  , Emoji "❌" "Errado" "erro nao x wrong error no x"
  , Emoji "📌" "Fixado" "alfinete lembrar pinned pin remember"
  , Emoji "🎯" "Meta" "alvo objetivo goal target aim"
  , Emoji "📚" "Livros" "estudo leitura books study reading"
  , Emoji "📖" "Livro aberto" "ler leitura open book read reading"
  , Emoji "📝" "Anotação" "nota redacao escrever note memo essay write"
  , Emoji "✏️" "Lápis" "escrever exercicio pencil write exercise"
  , Emoji "📅" "Calendário" "data dia prazo calendar date day deadline"
  , Emoji "⏰" "Despertador" "hora relogio tempo alarm clock hour clock time"
  , Emoji "⏳" "Ampulheta" "tempo espera hourglass time wait"
  , Emoji "🧠" "Cérebro" "memoria mente brain memory mind"
  , Emoji "💻" "Computador" "programar codigo computer laptop programming code"
  , Emoji "🧮" "Ábaco" "matematica conta abacus math count"
  , Emoji "📐" "Esquadro" "geometria matematica set square triangle ruler geometry math"
  , Emoji "📊" "Gráfico" "dados estatistica chart graph data statistics"
  , Emoji "🔬" "Microscópio" "biologia ciencia microscope biology science"
  , Emoji "🧪" "Tubo de ensaio" "quimica ciencia test tube chemistry science"
  , Emoji "🧬" "DNA" "genetica biologia dna genetics biology"
  , Emoji "⚛️" "Átomo" "fisica quimica atom physics chemistry"
  , Emoji "🧲" "Ímã" "fisica magnetismo magnet physics magnetism"
  , Emoji "⚡" "Raio" "energia eletricidade rapido lightning energy electricity fast"
  , Emoji "🌱" "Planta" "broto ecologia plant sprout seedling ecology"
  , Emoji "🌎" "Terra" "mundo geografia planeta earth world geography planet globe"
  , Emoji "🏛️" "Templo" "historia grecia roma temple history greece rome"
  , Emoji "⚖️" "Balança" "justica direito lei scales justice law"
  , Emoji "🎨" "Arte" "pintura cor art painting color palette"
  , Emoji "🎵" "Música" "nota som music note sound song"
  , Emoji "💬" "Conversa" "fala balao chat speech bubble talk"
  , Emoji "🚀" "Foguete" "lancar espaco rocket launch space"
  , Emoji "🎉" "Festa" "parabens comemorar party congrats celebrate"
  , Emoji "👏" "Palmas" "parabens aplauso clapping congrats applause"
  , Emoji "👍" "Joinha" "legal positivo thumbs up like nice yes"
  , Emoji "👀" "Olhos" "ver olhar eyes see look watch"
  , Emoji "🙂" "Sorriso" "feliz contente smile happy glad"
  , Emoji "😅" "Alívio" "suor riso relief sweat phew laugh"
  , Emoji "😭" "Choro" "triste chorar crying sad cry tears"
  , Emoji "🤔" "Pensando" "duvida hum thinking hmm wonder"
  , Emoji "🐻" "Urso" "ursinho bear teddy"
  , Emoji "❤️" "Coração" "amor heart love"
  , Emoji "☕" "Café" "pausa coffee break"
  , Emoji "🏆" "Troféu" "vitoria premio trophy win prize award"
  ]
