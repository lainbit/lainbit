module Lainbit.Mobile.Settings
  ( Settings (..)
  , Theme (..)
  , Font (..)
  , Size (..)
  , Spacing (..)
  , Corners (..)
  , Bullets (..)
  , Start (..)
  , Preset (..)
  , standard
  , presets
  , wearing
  , toggled
  , textSize
  , blockGap
  ) where

import Data.Text (Text)

data Theme = Night | Black | Graphite | Ocean | Forest | Wine | Light | Paper
  deriving stock (Show, Read, Eq, Enum, Bounded)

data Font = Gabarito | Figtree | Onest | Manrope | Nunito | Lexend | Grotesk | Mono
  deriving stock (Show, Read, Eq, Enum, Bounded)

data Size = Small | Medium | Large | Huge
  deriving stock (Show, Read, Eq, Enum, Bounded)

data Spacing = Tight | Normal | Loose
  deriving stock (Show, Read, Eq, Enum, Bounded)

data Corners = Round | Soft | Square
  deriving stock (Show, Read, Eq, Enum, Bounded)

data Bullets = Hidden | Dots | Dashes
  deriving stock (Show, Read, Eq, Enum, Bounded)

data Start = OnJournal | OnPages | OnCourse | OnExam
  deriving stock (Show, Read, Eq, Enum, Bounded)

data Settings = Settings
  { theme :: Theme
  , accent :: Text
  , titles :: Font
  , prose :: Font
  , size :: Size
  , spacing :: Spacing
  , corners :: Corners
  , bullets :: Bullets
  , guides :: Bool
  , start :: Start
  , suggestion :: Bool
  , streak :: Bool
  , friend :: Bool
  }
  deriving stock (Show, Read, Eq)

standard :: Settings
standard =
  Settings
    { theme = Night
    , accent = "amarelo"
    , titles = Gabarito
    , prose = Onest
    , size = Medium
    , spacing = Normal
    , corners = Round
    , bullets = Hidden
    , guides = True
    , start = OnJournal
    , suggestion = True
    , streak = True
    , friend = True
    }

data Preset = Preset
  { name :: Text
  , hint :: Text
  , ideal :: Settings
  , copy :: Settings -> Settings -> Settings
  }

presets :: [Preset]
presets =
  [ Preset
      { name = "Leitura fácil"
      , hint = "Lexend, letra grande, mais espaço"
      , ideal = standard {titles = Lexend, prose = Lexend, size = Large, spacing = Loose}
      , copy = \from to -> to {titles = from.titles, prose = from.prose, size = from.size, spacing = from.spacing}
      }
  , Preset
      { name = "Foco total"
      , hint = "Diário limpo, sem distrações"
      , ideal = standard {suggestion = False, streak = False, friend = False}
      , copy = \from to -> to {suggestion = from.suggestion, streak = from.streak, friend = from.friend}
      }
  , Preset
      { name = "Madrugada"
      , hint = "Fundo preto, cansa menos no escuro"
      , ideal = standard {theme = Black, accent = "azul"}
      , copy = \from to -> to {theme = from.theme, accent = from.accent}
      }
  , Preset
      { name = "Papel"
      , hint = "Claro e quentinho, como caderno"
      , ideal = standard {theme = Paper, titles = Nunito, prose = Figtree}
      , copy = \from to -> to {theme = from.theme, titles = from.titles, prose = from.prose}
      }
  ]

wearing :: Settings -> Preset -> Bool
wearing settings preset = preset.copy preset.ideal settings == settings

toggled :: Preset -> Settings -> Settings
toggled preset settings = preset.copy (if wearing settings preset then standard else preset.ideal) settings

textSize :: Settings -> Double
textSize settings = case settings.size of
  Small -> 16
  Medium -> 18
  Large -> 20
  Huge -> 23

blockGap :: Settings -> Double
blockGap settings = case settings.spacing of
  Tight -> 0
  Normal -> 3
  Loose -> 8
