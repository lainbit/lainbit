module Lainbit.Mobile.Look
  ( Tone (..)
  , toneOf
  , Paint (..)
  , paintOf
  , pageLook
  , palette
  , scenes
  , blue
  , coral
  , green
  , lime
  , orange
  , pink
  , purple
  , sand
  , yellow
  , art
  , drawing
  , icon
  , mask
  , prose
  , Piece (..)
  , number
  , thousands
  , several
  ) where

import Data.Char (ord)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import Lainbit.Mobile.Tokens (paper)
import Lainbit.Notes (PageName, isJournal)
import Lainbit.Properties (Properties)
import Lainbit.Roadmap (Topic (..), Track (..))
import Lainbit.Study qualified as Study
import Native.View

data Tone = Tone
  { tone :: Color
  , air :: Color
  , front :: Color
  , ground :: Color
  , scene :: Text
  , dark :: Bool
  }

toneOf :: Track -> Tone
toneOf = \case
  Foundations -> blue
  Mathematics -> yellow
  Algorithms -> coral
  Systems -> green
  Networks -> pink
  Databases -> orange
  Intelligence -> lime
  Software -> sand
  Interfaces -> purple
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
  Core -> blue
  Courts -> sand
  Police -> purple
  Revenue -> green
  Banking -> yellow
  SocialSecurity -> coral
  Education -> pink

blue, yellow, purple, coral, green, orange, pink, lime, sand :: Tone
blue = light 0x8cc8ff 0x95cdf8 0x0b2a55 0x234a88 "blue"
yellow = light 0xffd04f 0xffd479 0x4a2600 0x8a4a22 "yellow"
purple =
  Tone
    { tone = rgb 0xbba4ff
    , air = rgb 0x2a2262
    , front = paper
    , ground = rgb 0x2b2463
    , scene = "purple"
    , dark = True
    }
coral = light 0xff8468 0xffa78b 0x560f22 0x6e2a5a "coral"
green = light 0x84dfb8 0x92dcbd 0x063d33 0x185248 "green"
orange = light 0xffa653 0xffb771 0x55220a 0x7a2d3a "orange"
pink = light 0xffa6d3 0xffb0cf 0x5c1240 0x6d2b64 "pink"
lime = light 0xcfe96b 0xcbe883 0x27400a 0x265a36 "lime"
sand = light 0xead3a4 0xecd09a 0x44300f 0x60402f "sand"

pageLook :: PageName -> Properties -> (Tone, Maybe Text)
pageLook name properties = (fromMaybe natural painted, picture)
  where
    painted = Map.lookup "cor" properties >>= (`lookup` palette)
    picture = case Map.lookup "capa" properties of
      Just "nenhuma" -> Nothing
      Just scene -> Just (drawing scene)
      Nothing -> Just usual
    (natural, usual) = case Study.topicNamed name of
      Just topic -> (toneOf topic.track, art topic.track)
      Nothing
        | isJournal name -> (purple, drawing "journal")
        | otherwise -> (snd (palette !! (hash `mod` length palette)), drawing "sheet")
    hash = T.foldl' (\total c -> (total * 31 + ord c) `mod` 9973) 7 name

data Paint = Bare | Inked Color | Filled Color
  deriving stock (Show, Eq)

paintOf :: Text -> Paint
paintOf name = case T.stripPrefix "texto " name of
  Just hue -> painted Inked hue
  Nothing -> painted Filled name
  where
    painted way color = maybe Bare (way . (.tone)) (lookup color palette)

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

light :: Word32 -> Word32 -> Word32 -> Word32 -> Text -> Tone
light hue sky deep soil name =
  Tone
    { tone = rgb hue
    , air = rgb sky
    , front = rgb deep
    , ground = rgb soil
    , scene = name
    , dark = False
    }

art :: Track -> Text
art = drawing . T.pack . show

drawing :: Text -> Text
drawing name = "art/" <> name <> ".webp"

icon :: Text -> Double -> Color -> [Attr msg] -> View msg
icon name side color attrs =
  image
    ( [ width side
      , height side
      , contain
      , tint color
      ]
        <> attrs
    )
    ("icons/" <> name <> ".png")

mask :: Text -> Double -> Color -> [Attr msg] -> View msg
mask name side color attrs =
  image
    ( [ width side
      , height side
      , contain
      , tint color
      ]
        <> attrs
    )
    (name <> ".png")

data Piece msg = Words [Attr msg] Text | Chip (View msg)

prose :: [Attr msg] -> Double -> [Piece msg] -> View msg
prose attrs spacing pieces = flow attrs (zipWith spaced tokens (drop 1 (map fst tokens) <> [Nothing]))
  where
    tokens = concatMap split pieces
    split = \case
      Words style content -> [(Just word, label style word) | word <- T.words content]
      Chip chip -> [(Nothing, chip)]
    spaced (_, item) next =
      let glued = maybe False (\w -> T.take 1 w `elem` [",", ".", ";", ":"]) next
       in item {props = item.props <> [Margin 0 (if glued then 0 else spacing) 0 0]}

number :: Int -> Text
number = T.pack . show

thousands :: Int -> Text
thousands amount
  | amount < 1000 = number amount
  | otherwise = thousands (amount `div` 1000) <> "." <> T.drop 1 (number (1000 + amount `mod` 1000))

several :: Int -> Text -> Text -> Text
several amount one many = thousands amount <> " " <> (if amount == 1 then one else many)
