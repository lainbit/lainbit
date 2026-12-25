module Lainbit.Mobile.Dress
  ( dress
  , isLight
  , fontFile
  ) where

import Data.Bifunctor (first)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Word (Word32)
import Lainbit.Mobile.Look (Tone (..), palette)
import Lainbit.Mobile.Settings
import Native.View

dress :: Settings -> View msg -> View msg
dress settings = go
  where
    go view =
      view
        { props = map (worn (heightOf view.props)) view.props
        , children = map go (filter (not . banished) view.children)
        }
    banished view = not settings.friend && view.widget == Image && view.key `elem` [Just "art", Just "friend"]
    heightOf props = listToMaybe (reverse [extent | Height extent <- props])
    colors = colorsOf settings
    dyed = recolored (`Map.lookup` colors)
    worn room = \case
      Ink color -> Ink (dyed color)
      Fill color -> Fill (dyed color)
      Tint color -> Tint (dyed color)
      Display exhibit -> Display exhibit {backdrop = dyed exhibit.backdrop}
      Stroke thickness color -> Stroke thickness (dyed color)
      Dashed thickness color -> Dashed thickness (dyed color)
      Sweep done rest share -> Sweep (dyed done) (dyed rest) share
      Fade from to -> Fade (dyed from) (dyed to)
      Runs runs -> Runs (map dyedRun runs)
      Face family weight -> Face (cut family) weight
      Corner radius -> Corner (shaped settings.corners room radius)
      prop -> prop
    dyedRun run =
      run
        { color = dyed <$> run.color
        , ground = dyed <$> run.ground
        , typeface = first cut <$> run.typeface
        }
        :: Run
    cut = \case
      "display" -> fontFile settings.titles
      "body" -> fontFile settings.prose
      family -> family

shaped :: Corners -> Maybe Extent -> Double -> Double
shaped corners room radius
  | maybe False isRoundEnded room = radius
  | otherwise = case corners of
      Round -> radius
      Soft -> min 16 radius
      Square -> min 3 radius
  where
    isRoundEnded = \case
      Exactly points -> points <= 2 * radius
      _ -> True

fontFile :: Font -> Text
fontFile = \case
  Gabarito -> "gabarito"
  Figtree -> "figtree"
  Onest -> "onest"
  Manrope -> "manrope"
  Nunito -> "nunito"
  Lexend -> "lexend"
  Grotesk -> "space"
  Mono -> "mono"

isLight :: Theme -> Bool
isLight = (`elem` [Light, Paper])

colorsOf :: Settings -> Map Text Word32
colorsOf settings =
  Map.fromList
    ( highlight
        <> wash
        <> cards
        <> zip
          [ "bg"
          , "deep"
          , "panel"
          , "raised"
          , "line"
          , "text"
          , "muted"
          ]
          shades
    )
  where
    opaque = argb . rgb
    shades = map opaque (shadesOf settings.theme)
    highlight = [("accent", argb hue.tone) | Just hue <- [lookup settings.accent palette]]
    cards = case shades of
      [bg, _, panel, _, _, letters, _]
        | settings.theme /= Night ->
            [ ("lifted", panel)
            , ("lifted-button", argb (Over (Faded 0.09 (Solid letters)) (Solid panel)))
            , ("lifted-detail", argb (Over (Faded 0.72 (Solid letters)) (Solid bg)))
            ]
      _ -> []
    wash =
      [ ("wash", argb (Faded 0.55 (Solid letters)))
      | isLight settings.theme
      , letters <- take 1 (drop 5 shades)
      ]

shadesOf :: Theme -> [Word32]
shadesOf = \case
  Night -> [0x14111a, 0x0e0c13, 0x1e1a27, 0x2a2535, 0x3a3448, 0xfbf7ef, 0xb7b0c4]
  Black -> [0x000000, 0x0b0b0d, 0x131316, 0x202024, 0x333338, 0xf7f7f8, 0xadadb5]
  Graphite -> [0x191a1c, 0x121314, 0x232427, 0x303236, 0x424449, 0xf4f4f2, 0xb3b5ba]
  Ocean -> [0x0b1620, 0x071018, 0x12222f, 0x1c3243, 0x2b465a, 0xf0f7fb, 0xa3bac9]
  Forest -> [0x0f1712, 0x0a100c, 0x18241c, 0x243429, 0x35493b, 0xf3f8ef, 0xaabfae]
  Wine -> [0x1b0f15, 0x130a0f, 0x281720, 0x38222e, 0x4e3140, 0xfdf3f3, 0xc9adb8]
  Light -> [0xffffff, 0xf4f3f7, 0xf4f3f7, 0xe7e5ed, 0xd3d0dc, 0x1b1822, 0x605a6d]
  Paper -> [0xf8f1e3, 0xefe6d3, 0xf0e7d5, 0xe4d9c3, 0xcfc2a8, 0x2a2319, 0x6a5f4c]
