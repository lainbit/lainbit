module Lainbit.Mobile.Screen.Exam.Anatomy.Pieces
  ( Paints (..)
  , paintsOf
  , heading
  , told
  , counted
  , tag
  , pressable
  , scored
  , verdict
  , recap
  ) where

import Data.Text (Text)
import Lainbit.Hunt
import Lainbit.Mobile.Dress (isLight)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Settings (Settings (..))
import Lainbit.Mobile.Tokens
import Native.View

data Paints = Paints
  { hide :: Color
  , flesh :: Color
  , near :: Color
  , glow :: Color
  , certain :: Color
  , mistaken :: Color
  , onVerdict :: Color
  }

paintsOf :: Model -> Paints
paintsOf model
  | isLight model.settings.theme =
      Paints
        (rgb 0xddd5d8)
        (rgb 0xb58f96)
        (rgb 0xf6cdb9)
        (rgb 0xf0602a)
        (rgb 0x17804a)
        (rgb 0xcc2f39)
        (rgb 0xffffff)
  | otherwise =
      Paints
        (rgb 0x393347)
        (rgb 0x75677f)
        (rgb 0x5a3b36)
        (rgb 0xff7a45)
        (rgb 0x52d68f)
        (rgb 0xff7278)
        (rgb 0x17151f)

heading, told, counted :: Text -> View Msg
heading =
  label ([keyed "heading", balance, ink foreground, tracking (-0.01), leading 30] <> display 700 26)
told content = label ([keyed content, ink foreground] <> body 400 16 <> [leading 24.8]) content
counted = label ([keyed "count", ink muted] <> body 400 14)

tag :: Text -> [Attr Msg] -> Color -> [Attr Msg] -> View Msg
tag name attrs color look =
  label
    ([keyed name, hug, padding 6 11 6 11, corner 16, ink color] <> attrs <> look <> body 500 14)
    name

scored :: Hunt -> View Msg
scored hunt =
  counted
    ("Acertos: " <> number hunt.right <> " de " <> number hunt.total <> ", rodada de " <> number rounds)

verdict :: Paints -> Bool -> Text -> View Msg
verdict paints isRight why =
  column
    [ keyed "verdict"
    , padding 14 16 14 16
    , gap 2
    , corner radius.card
    , fill (if isRight then paints.certain else paints.mistaken)
    ]
    [ label
        ([keyed "title", ink paints.onVerdict] <> display 700 22)
        (if isRight then "Certo!" else "Não foi dessa vez")
    , label ([keyed "why", ink paints.onVerdict] <> body 500 15 <> [leading 22]) why
    ]

recap :: Hunt -> [(Text, Msg)] -> Msg -> Msg -> [View Msg]
recap done missed again leave =
  [ counted "Fim da rodada"
  , heading (number done.right <> " de " <> number done.total <> " certas")
  ]
    <> ( if null missed
           then [told "Nenhum erro. Boa!"]
           else
             [ told
                 "Toque para rever na figura. O que você errou volta mais vezes no treino e entra no Revisar."
             , flow
                 [keyed "missed", margin 0 (-6) (-6) 0, gap 6]
                 [tag name [onTap msg] foreground [stroke 2 line] | (name, msg) <- missed]
             ]
       )
    <> [ row
           [keyed "actions", gap 8]
           [ pressable "again" "Outra rodada" accent darkInk again
           , pressable "close" "Fechar" raised foreground leave
           ]
       ]

pressable :: Text -> Text -> Color -> Color -> Msg -> View Msg
pressable name content ground front msg =
  button
    ( [keyed name, hug, padding 11 18 11 18, corner radius.card, fill ground, ink front, onTap msg]
        <> actionText
    )
    content
