module Lainbit.Mobile.Screen.Customize
  ( customize
  ) where

import Data.List (partition)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Mobile.Dress (dress, fontFile)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces (covering, gridOf)
import Lainbit.Mobile.Screen.Copies (ownNotes)
import Lainbit.Mobile.Settings
import Lainbit.Mobile.Tokens
import Native.Runtime (Window (..))
import Native.View

customize :: Model -> Section -> [View Msg]
customize model shown =
  [ column [keyed "outside", wide, tall, onTap Close] []
  , column
      [ keyed "customize"
      , wide
      , height (sheet + covering)
      , place Start End
      , corner 28
      , fill panel
      , padding 0 0 covering 0
      , motion
          [ Tween
              { axis = Down
              , values = [sheet, 0]
              , seconds = 0.46
              , elapsed = 0
              , curve = Curve 0.16 1 0.3 1
              , cycle = Once
              }
          ]
      ]
      ( [ banner settings
        , row
            [ keyed "tabs"
            , margin 14 16 0 16
            , pad 4
            , gap 2
            , corner radius.card
            , fill bg
            ]
            (map tab [minBound .. maxBound])
        , scroll
            [keyed (title shown), grow]
            ( column
                [ keyed "body"
                , padding 22 20 32 20
                ]
                (if shown == Own then ownNotes model else section settings shown)
            )
        ]
          <> [reset | settings /= standard, shown /= Own]
      )
  ]
  where
    settings = model.settings
    sheet = model.window.down * 0.74
    tab each =
      let active = each == shown
       in column
            ( [ keyed (title each)
              , grow
              , centered
              , padding 8 8 7 8
              , gap 3
              , corner radius.control
              ]
                <> if active then [fill raised] else [onTap (Choose (Customization each))]
            )
            [ icon
                (symbol each)
                19
                (if active then accent else muted)
                [ keyed "icon"
                , place Middle Start
                ]
            , label
                ( [ keyed "title"
                  , hug
                  , place Middle Start
                  , ink (if active then foreground else muted)
                  , single
                  ]
                    <> body 600 12.5
                    <> [leading 19.4]
                )
                (title each)
            ]
    reset =
      row
        [ keyed "reset"
        , height 47.3
        , margin 0 16 16 16
        , corner radius.block
        , gap 8
        , centered
        , fill bg
        , onTap (Adjust standard)
        ]
        [ icon "undo" 20 muted [keyed "icon"]
        , label ([keyed "text", ink muted] <> entryText) "Voltar tudo ao padrão"
        ]

title, symbol :: Section -> Text
title = \case
  Colors -> "Cores"
  Lettering -> "Texto"
  Paging -> "Página"
  Diary -> "Diário"
  Own -> "Notas"
symbol = \case
  Colors -> "paint"
  Lettering -> "text"
  Paging -> "page"
  Diary -> "day"
  Own -> "down"

banner :: Settings -> View Msg
banner settings =
  stack
    [keyed "banner", wide, height 118]
    [ image
        [ keyed "land"
        , wide
        , tall
        , filledAt 0.5 0.62
        ]
        ("scenery/" <> maybe "yellow" (.scene) (lookup settings.accent palette) <> "-small.webp")
    , column
        [ keyed "dusk"
        , wide
        , height 41
        , place Start End
        , margin 0 0 65 0
        , fade (clear shade) (faded shade 0.3)
        ]
        []
    , column
        [ keyed "dark"
        , wide
        , height 65
        , place Start End
        , fade (faded shade 0.3) (faded shade 0.78)
        ]
        []
    , column
        [ keyed "handle"
        , width 40
        , height 5
        , corner 2.5
        , place Middle Start
        , margin 8 0 0 0
        , fill (rgba 0xffffff 0.7)
        ]
        []
    , image
        [ keyed "bit"
        , width 70
        , height 66
        , filledAt 0.5 0
        , place End End
        , margin 0 56 0 0
        ]
        "art/bit.webp"
    , column
        [keyed "words", hug, place Start End, margin 0 0 18 22, gap 2]
        [ label
            ( [ keyed "title"
              , ink paper
              , leading 29.9
              , tracking (-0.01)
              ]
                <> display 700 26
            )
            "Personalizar"
        , label
            ([keyed "tagline", ink paper] <> body 600 14.5 <> [leading 22.5])
            "Deixe o lainbit com a sua cara"
        ]
    , stack
        [ keyed "close"
        , width 36
        , height 36
        , corner radius.control
        , place End Start
        , margin 12 12 0 0
        , fill (faded shade 0.5)
        , onTap Close
        ]
        [icon "close" 20 paper [keyed "icon", place Middle Middle]]
    ]

favoured :: [(Text, Tone)]
favoured = usual <> others
  where
    (usual, others) = partition ((== standard.accent) . fst) palette

section :: Settings -> Section -> [View Msg]
section settings = \case
  Colors ->
    [ setting "Modos prontos" Nothing (gridOf 2 8 8 (map (mode settings) presets))
    , setting
        "Tema"
        (Just "O fundo e as cores de tudo.")
        ( tiles
            [ tile (themeName theme) (settings.theme == theme) settings {theme} (miniature settings {theme})
            | theme <- [minBound .. maxBound]
            ]
        )
    , setting
        "Cor principal"
        (Just "A cor dos botões, destaques e do dia de hoje.")
        ( gridOf
            (length palette)
            8
            8
            [swatch (settings.accent == name) settings {accent = name} hue.tone | (name, hue) <- favoured]
        )
    ]
  Lettering ->
    [ sample settings
    , setting
        "Títulos"
        Nothing
        ( tiles
            [ tile (fontName font) (settings.titles == font) settings {titles = font} (letters font)
            | font <- [minBound .. maxBound]
            ]
        )
    , setting
        "Texto"
        (Just "Lexend foi feita para facilitar a leitura.")
        ( tiles
            [ tile (fontName font) (settings.prose == font) settings {prose = font} (letters font)
            | font <- [minBound .. maxBound]
            ]
        )
    , setting "Tamanho" (Just "Letra maior cansa menos a vista em sessões longas.") $
        segmented
          4
          settings.size
          (\points -> settings {size = points})
          [ (Small, "Pequeno")
          , (Medium, "Médio")
          , (Large, "Grande")
          , (Huge, "Enorme")
          ]
    , setting "Espaço entre linhas" (Just "Mais espaço deixa um texto denso mais leve de ler.") $
        segmented
          3
          settings.spacing
          (\spacing -> settings {spacing})
          [ (Tight, "Junto")
          , (Normal, "Normal")
          , (Loose, "Solto")
          ]
    ]
  Paging ->
    [ sample settings
    , setting "Cantos" Nothing $
        segmented
          3
          settings.corners
          (\corners -> settings {corners})
          [ (Round, "Redondos")
          , (Soft, "Suaves")
          , (Square, "Retos")
          ]
    , setting "Marcador das linhas" Nothing $
        segmented
          3
          settings.bullets
          (\bullets -> settings {bullets})
          [ (Hidden, "Nenhum")
          , (Dots, "Ponto")
          , (Dashes, "Traço")
          ]
    , switch
        "Linhas de nível"
        "Liga os itens de uma lista aos itens de dentro. Aparecem junto com o marcador."
        settings.guides
        settings {guides = not settings.guides}
    ]
  Diary ->
    [ setting "Abrir o app em" (Just "A primeira tela quando você abre o lainbit.") $
        segmented
          2
          settings.start
          (\start -> settings {start})
          [ (OnJournal, "Diário")
          , (OnPages, "Páginas")
          , (OnExam, "Prova")
          , (OnCourse, "Computação")
          ]
    , switch
        "Sugestão de estudo"
        "O próximo assunto para estudar."
        settings.suggestion
        settings {suggestion = not settings.suggestion}
    , switch
        "Dias seguidos"
        "Quantos dias seguidos você estudou."
        settings.streak
        settings {streak = not settings.streak}
    , switch "Urso" "O ursinho da capa." settings.friend settings {friend = not settings.friend}
    ]
  Own -> []

setting :: Text -> Maybe Text -> View Msg -> View Msg
setting name explained control =
  column
    [keyed name, margin 0 0 28 0, unclip]
    ( [label ([keyed "name", ink foreground] <> actionText <> [leading 20.8]) name]
        <> [ label
               ( [ keyed "hint"
                 , ink muted
                 , margin 2 0 0 0
                 ]
                   <> body 400 13.5
                   <> [leading 18.9]
               )
               hinted
           | Just hinted <- [explained]
           ]
        <> [column [keyed "control", margin 12 0 0 0, unclip] [control]]
    )

mode :: Settings -> Preset -> View Msg
mode settings preset =
  column
    ( [ keyed preset.name
      , grow
      , height 80
      , padding 11 12 11 12
      , gap 3
      , corner radius.control
      , onTap (Adjust (toggled preset settings))
      ]
        <> if wearing settings preset
          then
            [ fill (mix accent raised 0.16)
            , stroke 2 accent
            ]
          else [fill raised]
    )
    [ label ([keyed "name", ink foreground] <> body 650 14.5 <> [leading 22.5]) preset.name
    , label ([keyed "hint", ink muted] <> body 600 12.5 <> [leading 16.25]) preset.hint
    ]

tiles :: [View Msg] -> View Msg
tiles cells = column [keyed "tiles", margin (-5) (-5) 0 (-5)] [gridOf 4 0 9 cells]

tile :: Text -> Bool -> Settings -> View Msg -> View Msg
tile name active chosen picture =
  column
    [keyed name, grow, onTap (Adjust chosen)]
    [ column ([keyed "ring", pad 5, corner 19] <> [stroke 3 accent | active]) [picture]
    , label
        ( [ keyed "name"
          , centered
          , single
          , margin 2 0 0 0
          , ink (if active then foreground else muted)
          ]
            <> body (if active then 600 else 500) 14
        )
        name
    ]

miniature :: Settings -> View Msg
miniature settings =
  dress settings $
    stack
      [keyed "miniature", wide, height 78, corner radius.block, fill bg]
      [ image [keyed "cover", wide, height 30, filledAt 0.6 0.85] "scenery/purple-thumb.webp"
      , bar "title" 38 39 4 foreground
      , bar "line" 47 56 4 line
      , bar "button" 56 22 9 accent
      , column [keyed "edge", wide, tall, corner radius.block, stroke 1 line] []
      ]
  where
    bar name top across down color =
      column
        [ keyed name
        , width across
        , height down
        , corner (down / 2)
        , margin top 0 0 10
        , fill color
        ]
        []

letters :: Font -> View Msg
letters font =
  stack
    [keyed "letters", wide, height 58, corner radius.block, fill bg]
    [ label
        [ keyed "sample"
        , place Middle Middle
        , ink foreground
        , leading 26
        , face (fontFile font) 600
        , size 26
        ]
        "Aa"
    ]

swatch :: Bool -> Settings -> Color -> View Msg
swatch active chosen color =
  stack
    [keyed chosen.accent, grow, height 42, margin (-5) (-4) (-5) (-4), onTap (Adjust chosen)]
    ( [column (circle 42 <> [keyed "ring", stroke 3 foreground, place Middle Middle]) [] | active]
        <> [ stack
               ( circle 32
                   <> [ keyed "dot"
                      , fill color
                      , place Middle Middle
                      ]
               )
               [icon "check-bold" 19 darkInk [keyed "check", place Middle Middle] | active]
           ]
    )

segmented :: Eq a => Int -> a -> (a -> Settings) -> [(a, Text)] -> View Msg
segmented across current chosen options =
  column
    [ keyed "segmented"
    , pad 4
    , corner radius.card
    , fill bg
    ]
    [gridOf across 4 4 (map option options)]
  where
    option (value, name) =
      let active = value == current
       in label
            ( [ keyed name
              , grow
              , centered
              , single
              , padding 8 4 8 4
              , corner radius.control
              , ink (if active then foreground else muted)
              , onTap (Adjust (chosen value))
              ]
                <> body (if active then 600 else 500) 15
                <> if active then [fill raised, stroke 1 line] else []
            )
            name

switch :: Text -> Text -> Bool -> Settings -> View Msg
switch name explained on chosen =
  column
    [keyed name, onTap (Adjust chosen)]
    [ column [keyed "rule", height 1, fill line] []
    , row
        [keyed "line", padding 12 0 12 0, gap 16]
        [ column
            [keyed "text", grow, gap 3]
            [ label ([keyed "name", ink foreground] <> body 500 16 <> [leading 20.8]) name
            , label ([keyed "hint", ink muted] <> body 400 13.5 <> [leading 18.2]) explained
            ]
        , stack
            ( [ keyed "track"
              , width 46
              , height 28
              , corner radius.block
              ]
                <> if on then [fill accent] else [fill raised, stroke 1 line]
            )
            [ column
                ( circle 20
                    <> [ keyed "knob"
                       , place Start Middle
                       , margin 0 0 0 (if on then 22 else 4)
                       , fill (if on then darkInk else muted)
                       ]
                )
                []
            ]
        ]
    ]

sample :: Settings -> View Msg
sample settings =
  column
    [ keyed "sample"
    , margin 0 0 22 0
    , padding 16 18 16 18
    , gap 6
    , corner radius.card
    , fill bg
    , stroke 1 line
    ]
    [ label
        ( [ keyed "title"
          , ink foreground
          , leading (points * 1.56)
          , tracking (-0.01)
          ]
            <> display 700 (points * 1.3)
        )
        "Leis de Mendel"
    , rich
        ([keyed "text"] <> lettering)
        [ bare "Cada característica vem de "
        , backed (faded accent 0.3) (bare "dois fatores")
        , bare ", um do pai e outro da mãe."
        ]
    , column
        [ keyed "list"
        , gap (blockGap settings + 2)
        ]
        (map item ["F1: 100% Aa", "F2: 3 dominantes para 1 recessivo"])
    , row
        [ keyed "card"
        , hug
        , margin 4 0 0 0
        , padding 3 8 3 6
        , gap 5
        , corner radius.tag
        , fill (faded accent 0.16)
        ]
        [ icon "card" 14 carded [keyed "icon"]
        , label ([keyed "name", ink carded] <> tinyText <> [leading 18]) "Cartão para hoje"
        ]
    ]
  where
    points = textSize settings * 0.86
    lettering = [ink foreground] <> body 400 points <> [leading (points * 1.5)]
    carded = mix accent foreground 0.55
    item content =
      row
        [keyed content]
        [ stack
            [ keyed "gutter"
            , width (points * 1.2)
            , height (points * 1.5)
            , place Start Start
            ]
            [bulletOf settings.bullets]
        , label ([keyed "text", grow] <> lettering) content
        ]
    bulletOf = \case
      Hidden -> stack [keyed "bullet"] []
      Dots -> column (circle 6 <> [keyed "bullet", fill bulletColor, place Start Middle]) []
      Dashes ->
        column
          [ keyed "bullet"
          , width 10
          , height 2
          , corner 1
          , fill bulletColor
          , place Start Middle
          ]
          []

themeName :: Theme -> Text
themeName = \case
  Night -> "Noite"
  Black -> "Preto"
  Graphite -> "Grafite"
  Ocean -> "Oceano"
  Forest -> "Floresta"
  Wine -> "Vinho"
  Light -> "Claro"
  Paper -> "Papel"

fontName :: Font -> Text
fontName = \case
  Grotesk -> "Grotesk"
  font -> T.pack (show font)
