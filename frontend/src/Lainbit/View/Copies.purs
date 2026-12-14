module Lainbit.View.Copies (Props, copies, copyRow) where

import Prelude

import Data.Maybe (Maybe(..), maybe)
import Effect (Effect)
import Lainbit.Art (art)
import Lainbit.Copy.Save (Latest)
import Lainbit.Exam.Days as Days
import Lainbit.View.Icon as Icon
import React.Basic (JSX, empty)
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
      , R.p_
          [ R.text "Suas notas ficam só neste navegador. "
          , R.text "Se ele for limpo ou o aparelho trocar, elas somem. "
          , R.text "Guarde uma cópia de vez em quando."
          ]
      , R.button
          { type: "button"
          , className: "primary"
          , onClick: handler_ save
          , children: [ Icon.down, R.text "Baixar minhas notas" ]
          }
      , hint
          [ "Vem um .zip com um arquivo para cada página, que abre em qualquer computador. "
          , "No celular, mande o .zip para você por e-mail ou WhatsApp."
          ]
      , R.button { type: "button", onClick: handler_ bring, children: [ R.text "Trazer de uma cópia" ] }
      , hint [ "Escolha o .zip que você baixou. Nada do que já está aqui é apagado." ]
      ]
  }
  where
  hint sentences = R.p { className: "own-notes-hint", children: map R.text sentences }

  status = case file, latest of
    Just name, _ -> R.span_
      [ R.strong_ [ R.text "Pronto!" ]
      , R.text " Procure "
      , R.b_ [ R.text name ]
      , R.text " nos seus downloads."
      ]
    _, Just at -> R.span_ [ R.text "Última cópia ", R.strong_ [ R.text (moment at) ] ]
    _, Nothing -> R.text "Você ainda não baixou nenhuma cópia"

  moment { day, time } = case since today day of
    "hoje" -> "hoje, às " <> time
    other -> other

copyRow :: Props -> JSX
copyRow { today, latest, file, save } = R.button
  { type: "button"
  , className: "copy-row"
  , title: "Baixar um arquivo com todas as suas notas"
  , onClick: handler_ save
  , children:
      [ R.span { className: "exam-mark is-parcel" }
      , R.span { className: "tree-name", children: [ R.text "Baixar notas" ] }
      , case file of
          Just _ -> fresh
          Nothing -> maybe empty age latest
      ]
  }
  where
  fresh = R.span
    { className: "copy-when is-fresh"
    , role: "status"
    , children: [ Icon.check, R.text "baixei" ]
    }
  age { day } = R.span { className: "copy-when", children: [ R.text (since today day) ] }

since :: Int -> String -> String
since today = maybe "" (ago <<< (today - _)) <<< Days.fromIso
  where
  ago days
    | days <= 0 = "hoje"
    | days == 1 = "ontem"
    | days < 60 = "há " <> show days <> " dias"
    | otherwise = "há " <> show (days / 30) <> " meses"
