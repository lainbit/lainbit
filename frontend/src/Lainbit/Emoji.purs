module Lainbit.Emoji (Emoji, emojis) where

import Prelude

import Lainbit.Words.Emoji (Name, Words, aliases, words)

type Emoji = { symbol :: String, name :: String, words :: String }

emojis :: Array Emoji
emojis =
  [ emoji "💡" _.idea
  , emoji "⭐" _.star
  , emoji "🔥" _.fire
  , emoji "⚠️" _.warning
  , emoji "❗" _.important
  , emoji "❓" _.question
  , emoji "✅" _.right
  , emoji "❌" _.wrong
  , emoji "📌" _.pin
  , emoji "🎯" _.goal
  , emoji "📚" _.books
  , emoji "📖" _.openBook
  , emoji "📝" _.note
  , emoji "✏️" _.pencil
  , emoji "📅" _.calendar
  , emoji "⏰" _.alarm
  , emoji "⏳" _.hourglass
  , emoji "🧠" _.brain
  , emoji "💻" _.computer
  , emoji "🧮" _.abacus
  , emoji "📐" _.setSquare
  , emoji "📊" _.chart
  , emoji "🔬" _.microscope
  , emoji "🧪" _.testTube
  , emoji "🧬" _.dna
  , emoji "⚛️" _.atom
  , emoji "🧲" _.magnet
  , emoji "⚡" _.lightning
  , emoji "🌱" _.plant
  , emoji "🌎" _.earth
  , emoji "🏛️" _.temple
  , emoji "⚖️" _.scale
  , emoji "🎨" _.art
  , emoji "🎵" _.music
  , emoji "💬" _.talk
  , emoji "🚀" _.rocket
  , emoji "🎉" _.party
  , emoji "👏" _.clap
  , emoji "👍" _.thumbsUp
  , emoji "👀" _.eyes
  , emoji "🙂" _.smile
  , emoji "😅" _.relief
  , emoji "😭" _.crying
  , emoji "🤔" _.thinking
  , emoji "🐻" _.bear
  , emoji "❤️" _.heart
  , emoji "☕" _.coffee
  , emoji "🏆" _.trophy
  ]

emoji :: String -> (Words -> Name) -> Emoji
emoji symbol nameOf =
  { symbol
  , name: shown.name
  , words: shown.words <> " " <> alias.name <> " " <> alias.words
  }
  where
  shown = nameOf words
  alias = nameOf aliases
