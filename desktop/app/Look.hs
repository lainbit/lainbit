module Look
  ( Tone (..)
  , Look (..)
  , SkyLook (..)
  , Shades (..)
  , palette
  , scenes
  , toneNamed
  , tone
  , lookOf
  , trackLook
  , skyLook
  , shadesOf
  , themeWith
  , background
  , deep
  , raised
  , line
  , text
  , muted
  , accent
  , ink
  , paper
  , danger
  ) where

import Data.Char (ord)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Calendar (Sky (..))
import Lainbit.Notes (PageName, isJournal)
import Lainbit.Properties (Properties)
import Lainbit.Roadmap (Topic (..), Track (..))
import NanoUI (Color, Style (..), Theme (..), colorHex, defaultTheme, lerpColor, withAlpha)

data Tone = Tone
  { file :: Text
  , color :: Color
  , air :: Color
  , front :: Color
  , ground :: Color
  , mood :: Color
  }
  deriving stock (Show, Eq)

data Look = Look
  { tone :: Tone
  , art :: Maybe Text
  }
  deriving stock (Show, Eq)

data SkyLook = SkyLook
  { land :: Text
  , friend :: Text
  , air :: Color
  , front :: Color
  , petal :: Color
  , mood :: Color
  }
  deriving stock (Show, Eq)

data Shades = Shades
  { background :: Color
  , deep :: Color
  , panel :: Color
  , raised :: Color
  , line :: Color
  }
  deriving stock (Show, Eq)

background, deep, raised, line, text, muted, accent, ink, paper, danger :: Color
background = colorHex 0x14111a
deep = colorHex 0x0e0c13
raised = colorHex 0x2a2535
line = colorHex 0x3a3448
text = colorHex 0xfbf7ef
muted = colorHex 0xb7b0c4
accent = colorHex 0xffd04f
ink = colorHex 0x17141f
paper = colorHex 0xfff8ea
danger = colorHex 0xff8468

blue, yellow, purple, coral, green, orange, pink, lime, sand :: Tone
blue = Tone "blue" (colorHex 0x8cc8ff) (colorHex 0x95cdf8) ink (colorHex 0x234a88) (colorHex 0x1d4a8c)
yellow = Tone "yellow" accent (colorHex 0xffd479) ink (colorHex 0x8a4a22) (colorHex 0x8a4a1c)
purple =
  Tone "purple" (colorHex 0xbba4ff) (colorHex 0x2a2262) paper (colorHex 0x2b2463) (colorHex 0x33298a)
coral = Tone "coral" danger (colorHex 0xffa78b) ink (colorHex 0x6e2a5a) (colorHex 0x86264f)
green = Tone "green" (colorHex 0x84dfb8) (colorHex 0x92dcbd) ink (colorHex 0x185248) (colorHex 0x0f6152)
orange = Tone "orange" (colorHex 0xffa653) (colorHex 0xffb771) ink (colorHex 0x7a2d3a) (colorHex 0x8c3426)
pink = Tone "pink" (colorHex 0xffa6d3) (colorHex 0xffb0cf) ink (colorHex 0x6d2b64) (colorHex 0x82306f)
lime = Tone "lime" (colorHex 0xcfe96b) (colorHex 0xcbe883) ink (colorHex 0x265a36) (colorHex 0x256a36)
sand = Tone "sand" (colorHex 0xead3a4) (colorHex 0xecd09a) ink (colorHex 0x60402f) (colorHex 0x6e4a2c)

palette :: [(Text, Tone)]
palette =
  [ ("azul", blue)
  , ("amarelo", yellow)
  , ("roxo", purple)
  , ("coral", coral)
  , ("verde", green)
  , ("laranja", orange)
  , ("rosa", pink)
  , ("lima", lime)
  , ("areia", sand)
  ]

scenes :: [(Text, Text)]
scenes =
  [ ("sheet", "Folha")
  , ("Portuguese", "Livro")
  , ("Writing", "Lápis")
  , ("Foundations", "Notebook")
  , ("Mathematics", "Esquadro")
  , ("SchoolMath", "Gráfico")
  , ("Interfaces", "Janela")
  , ("Functional", "Lambda")
  , ("Algorithms", "Degraus")
  , ("Systems", "Servidor")
  , ("Software", "Blocos")
  , ("Languages", "Código")
  , ("Theory", "Fita")
  , ("Intelligence", "Rede")
  , ("Networks", "Cadeado")
  , ("Databases", "Tabelas")
  , ("Career", "Mochila")
  , ("Physics", "Pêndulo")
  , ("Chemistry", "Frasco")
  , ("Biology", "Planta")
  , ("History", "Templo")
  , ("Geography", "Globo")
  , ("Society", "Conversa")
  , ("journal", "Calendário")
  , ("cards", "Cartões")
  , ("flame", "Fogo")
  , ("sleep", "Dormindo")
  ]

toneNamed :: Text -> Maybe Tone
toneNamed name = lookup name palette

tone :: Text -> Tone
tone = fromMaybe purple . toneNamed

lookOf :: Maybe Topic -> PageName -> Properties -> Look
lookOf topic name properties =
  Look
    { tone = fromMaybe natural.tone (Map.lookup "cor" properties >>= toneNamed)
    , art = case Map.lookup "capa" properties of
        Just "nenhuma" -> Nothing
        Just scene -> Just scene
        Nothing -> natural.art
    }
  where
    natural = case topic of
      Just subject -> trackLook subject.track
      Nothing
        | isJournal name -> Look purple (Just "journal")
        | otherwise -> Look (toneFor name) (Just "sheet")

toneFor :: PageName -> Tone
toneFor name = maybe purple snd (lookup (hash name `mod` length palette) (zip [0 ..] palette))

hash :: Text -> Int
hash = T.foldl' (\total c -> (total * 31 + ord c) `mod` 9973) 7

trackLook :: Track -> Look
trackLook track = Look chosen (Just (T.pack (show track)))
  where
    chosen = case track of
      Foundations -> blue
      Mathematics -> yellow
      Interfaces -> purple
      Algorithms -> coral
      Systems -> green
      Networks -> pink
      Databases -> orange
      Software -> sand
      Intelligence -> lime
      Languages -> orange
      Theory -> pink
      Functional -> purple
      Career -> yellow
      Writing -> coral
      Portuguese -> yellow
      SchoolMath -> blue
      Physics -> purple
      Chemistry -> green
      Biology -> lime
      History -> orange
      Geography -> sand
      Society -> pink

skyLook :: Sky -> SkyLook
skyLook = \case
  Morning ->
    SkyLook
      "morning"
      "morning"
      (colorHex 0xcbe7f4)
      (colorHex 0x2b2233)
      (colorHex 0xf58bab)
      (colorHex 0x14566a)
  Evening -> SkyLook "evening" "evening" (colorHex 0x55306f) paper (colorHex 0xffd3c0) (colorHex 0x6a2a72)
  Night -> nightly "night"
  Late -> nightly "late"
  where
    nightly bear = SkyLook "night" bear (colorHex 0x2a2262) paper (colorHex 0xf7b4d6) (colorHex 0x33298a)

shadesOf :: Color -> Shades
shadesOf mood =
  Shades
    { background = washed background
    , deep = washed deep
    , panel = washed (colorHex 0x1e1a27)
    , raised = washed raised
    , line = washed line
    }
  where
    washed shade = lerpColor shade mood 0.24

themeWith :: Shades -> Theme
themeWith shades =
  defaultTheme
    { themeWindow = shades.background
    , themePanel = surface shades.panel
    , themeFloatingWindow = surface shades.raised
    , themePopup = surface shades.raised
    , themeButton = (surface shades.raised) {styleHoverBg = shades.line, styleActiveBg = shades.panel}
    , themeInput = (surface shades.deep) {styleHoverBg = shades.deep, styleActiveBg = shades.deep}
    , themeSeparator = shades.line
    , themeAccent = accent
    , themeMuted = muted
    , themeOnAccent = ink
    , themeSelection = withAlpha accent 0.3
    , themeFocusRing = accent
    , themeLink = blue.color
    }

surface :: Color -> Style
surface color =
  (themePanel defaultTheme)
    { styleBg = color
    , styleFg = text
    , styleBorder = line
    , styleBorderWidth = 0
    , styleCornerRadius = 18
    , styleHoverBg = color
    , styleActiveBg = color
    }
