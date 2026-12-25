module Lainbit.Mobile.Screen.Copies
  ( ownNotes
  , copyReminder
  , copyFoot
  , reviewReminder
  , hourMenu
  ) where

import Data.Text (Text)
import Data.Time.Calendar (Day, diffDays)
import Lainbit.Mobile.Copying
import Lainbit.Mobile.Look
import Lainbit.Mobile.Menu
import Lainbit.Mobile.Model
import Lainbit.Mobile.Tokens
import Native.View

ownNotes :: Model -> [View Msg]
ownNotes model =
  [ column
      [keyed "scene", margin 0 0 18 0, padding 14 18 16 18, gap 12, corner radius.sheet, fill raised]
      [ image [keyed "parcel", width 176, height 118, filledAt 0.5 1, place Middle Start] "art/parcel.webp"
      , rich ([keyed "when", centered, ink muted] <> body 400 15 <> [leading 21.8]) status
      ]
  , button
      ( [ keyed "save"
        , padding 13 20 13 20
        , corner radius.card
        , fill accent
        , ink darkInk
        , onTap (Copy Save)
        ]
          <> actionText
      )
      "Salvar minhas notas"
  , button
      ( [ keyed "bring"
        , margin 10 0 0 0
        , padding 13 20 13 20
        , corner radius.card
        , fill raised
        , ink foreground
        , onTap (Copy Bring)
        ]
          <> actionText
      )
      "Trazer de uma cópia"
  , label
      ([keyed "hint", margin 10 0 0 0, ink muted] <> body 400 14 <> [leading 21])
      "Nada do que já está aqui é apagado."
  ]
  where
    strong content = (bare content) {color = Just foreground, typeface = Just ("body", 600)}
    status = case (model.copies.outcome, model.copies.latest) of
      (Just (Saved name), _) -> [strong "Pronto!", bare " Procure ", strong name, bare " onde você guardou."]
      (Just Brought, _) -> [strong "Pronto!", bare " Suas notas estão aqui."]
      (Just Unsaved, _) -> [bare "Não deu para salvar a cópia. Tente em outra pasta."]
      (Just (Refused reason), _) -> [bare reason]
      (Nothing, Just (day, time))
        | day >= model.today -> [bare "Última cópia ", strong ("hoje, às " <> time)]
        | otherwise -> [bare "Última cópia ", strong (since model.today day)]
      (Nothing, Nothing) -> [bare "Você ainda não salvou nenhuma cópia"]

since :: Day -> Day -> Text
since today day
  | days <= 0 = "hoje"
  | days == 1 = "ontem"
  | days < 60 = "há " <> number days <> " dias"
  | otherwise = "há " <> number (days `div` 30) <> " meses"
  where
    days = fromIntegral (diffDays today day) :: Int

copyReminder :: Due -> View Msg
copyReminder wanted =
  stack
    [keyed "copy-reminder", wide, place Middle End, margin 0 12 88 12, corner 28, fill raised]
    [ row
        [keyed "inside", wide, padding 18 22 18 18, gap 14]
        [ stack
            [keyed "art", width 84, height 84]
            [ column (circle 76 <> [keyed "disc", fill bg, place Middle Middle]) []
            , image [keyed "parcel", width 84, height 84, contain, place Middle Middle] "art/parcel.webp"
            ]
        , column
            [keyed "words", grow, gap 6]
            [ label ([keyed "badge", ink accent] <> body 600 13) badge
            , label
                ([keyed "title", balance, ink foreground, padding 0 20 0 0, leading 22] <> display 650 18)
                title
            , label
                ([keyed "why", ink muted] <> body 400 14 <> [leading 20])
                "Seus dados ficam só neste celular. Uma cópia guardada em outro lugar evita perder tudo."
            , button
                ( [ keyed "save"
                  , hug
                  , margin 6 0 0 0
                  , padding 10 16 10 16
                  , corner radius.card
                  , fill accent
                  , ink darkInk
                  , onTap (Copy Save)
                  ]
                    <> controlText
                )
                "Salvar meus dados"
            ]
        ]
    , stack
        [keyed "close", width 40, height 40, place End Start, margin 6 6 0 0, onTap (Copy Later)]
        [icon "close" 16 muted [keyed "icon", place Middle Middle]]
    ]
  where
    (badge, title) = case wanted of
      Overdue days -> (number days <> " dias sem cópia", "Faz tempo que você não salva o seu progresso")
      Never -> ("Nenhuma cópia ainda", "Você ainda não salvou o seu progresso")

copyFoot :: Model -> View Msg
copyFoot model =
  column
    [keyed "copies", margin 22 0 0 0]
    [ column
        [keyed "local", margin 0 10 10 10, gap 2]
        [ label ([keyed "title", ink foreground] <> body 600 14) "Dados só neste celular"
        , label
            ([keyed "detail", ink muted] <> body 400 13 <> [leading 18])
            "Desinstalar o app ou trocar de aparelho apaga tudo."
        ]
    , row
        [ keyed "save"
        , height 42
        , padding 0 10 0 8
        , gap 9
        , corner radius.control
        , onTap (Choose (Customization Own))
        ]
        ( [ image [keyed "mark", width 26, height 26, contain] "art/parcel.webp"
          , label ([keyed "name", grow, single, ink muted] <> body 400 16) "Salvar notas"
          ]
            <> [ label ([keyed "when", ink muted] <> body 400 13) (since model.today day)
               | Just (day, _) <- [model.copies.latest]
               ]
        )
    ]

reviewReminder :: Model -> View Msg
reviewReminder model = case model.copies.reminder of
  Just hour ->
    column
      [keyed "reminder", margin 20 0 0 0, padding 14 20 14 20, gap 2, corner 22, fill raised]
      [ label
          ([keyed "set", ink muted] <> body 400 15 <> [leading 21])
          ("Lembrete diário às " <> number hour <> "h.")
      , label
          ([keyed "again", hug, padding 6 0 6 0, ink foreground, underline, onTap (Copy Forget)] <> body 500 15)
          "Não apareceu no calendário? Adicionar de novo"
      ]
  Nothing ->
    column
      [keyed "reminder", margin 20 0 0 0, padding 18 20 18 20, gap 14, corner 22, fill raised]
      [ column
          [keyed "words", gap 4]
          [ label ([keyed "title", ink foreground] <> display 650 18) "Lembrete para revisar"
          , label
              ([keyed "hint", ink muted] <> body 400 14.5 <> [leading 21])
              "Um aviso por dia no calendário do celular, mesmo com o app fechado."
          ]
      , row
          [keyed "actions", gap 8]
          [ trigger
              "hour"
              foreground
              [fill bg]
              (number model.copies.hour <> "h")
              (Choose . HourChoice)
          , button
              ( [ keyed "add"
                , padding 10 16 10 16
                , corner radius.card
                , fill accent
                , ink darkInk
                , onTap (Copy Remind)
                ]
                  <> controlText
              )
              "Adicionar ao calendário"
          ]
      ]

hourMenu :: Model -> Contact -> [View Msg]
hourMenu model at = menu model Start 140 at (map entry [6, 7, 8, 9, 12, 14, 16, 18, 19, 20, 21, 22])
  where
    entry hour =
      Entry
        { key = number hour
        , name = number hour <> "h"
        , count = Nothing
        , chosen = hour == model.copies.hour
        , msg = Copy (At hour)
        }
