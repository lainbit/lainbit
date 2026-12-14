module Lainbit.View.Copies (Props, copies) where

import Prelude

import Data.Maybe (Maybe(..))
import Effect (Effect)
import Lainbit.Art (art)
import Lainbit.Copy (Latest)
import Lainbit.Exam.Days as Days
import Lainbit.View.Icon as Icon
import React.Basic (JSX)
import React.Basic.DOM as R
import React.Basic.Events (handler_)

type Props =
  { today :: Int
  , latest :: Maybe Latest
  , file :: Maybe String
  , save :: Effect Unit
  , bring :: Effect Unit
  }

copies :: Props -> JSX
copies { today, latest, file, save, bring } = R.div
  { className: "own-notes"
  , children:
      [ R.div
          { className: "own-notes-scene"
          , children:
              [ art "parcel"
              , R.p { className: "own-notes-when", role: "status", children: [ status ] }
              ]
          }
      , R.p_ [ R.text "Suas notas ficam só neste navegador. Se ele for limpo ou o aparelho trocar, elas somem. Guarde uma cópia de vez em quando." ]
      , R.button { type: "button", className: "primary", onClick: handler_ save, children: [ Icon.down, R.text "Baixar minhas notas" ] }
      , R.p { className: "own-notes-hint", children: [ R.text "Vem um .zip com um arquivo para cada página, que abre em qualquer computador. No celular, mande o .zip para você por e-mail ou WhatsApp." ] }
      , R.button { type: "button", onClick: handler_ bring, children: [ R.text "Trazer de uma cópia" ] }
      , R.p { className: "own-notes-hint", children: [ R.text "Escolha o .zip que você baixou. Nada do que já está aqui é apagado." ] }
      ]
  }
  where
  status = case file, latest of
    Just name, _ -> R.span_ [ R.strong_ [ R.text "Pronto!" ], R.text " Procure ", R.b_ [ R.text name ], R.text " nos seus downloads." ]
    _, Just at -> R.span_ [ R.text "Última cópia ", R.strong_ [ R.text (since today at.day <> (if since today at.day == "hoje" then ", às " <> at.time else "")) ] ]
    _, Nothing -> R.text "Você ainda não baixou nenhuma cópia"

since :: Int -> String -> String
since today day = case Days.fromIso day of
  Nothing -> ""
  Just then_
    | today - then_ <= 0 -> "hoje"
    | today - then_ == 1 -> "ontem"
    | today - then_ < 60 -> "há " <> show (today - then_) <> " dias"
    | otherwise -> "há " <> show ((today - then_) / 30) <> " meses"
