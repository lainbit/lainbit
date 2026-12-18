module Lainbit.View.Exam.Essay (mkEssay) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_, sum)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), joinWith, split, trim)
import Foreign.Object as Object
import Lainbit.Art (art, edge)
import Lainbit.Dom (onEdit)
import Lainbit.Exam (isMarked)
import Lainbit.Exam.Clock as Clock
import Lainbit.Exam.Days (toIso)
import Lainbit.Exam.Themes (skills, steps)
import Lainbit.Global (copyText)
import Lainbit.Route (Corner(..), Route(..), href, navigate)
import Lainbit.Stage as Stage
import Lainbit.View.Exam.Desk (Desk)
import Lainbit.View.Icon as Icon
import Lainbit.View.Select (Align(..), select)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useState', (/\))
import React.Basic.Hooks as React

mkEssay :: Component { timer :: JSX, desk :: Desk, id :: String }
mkEssay = component "ExamEssay" \{ timer, desk, id } -> React.do
  shown /\ setShown <- useState' (Nothing :: Maybe Int)
  copied /\ setCopied <- useState' false
  removing /\ setRemoving <- useState' false

  pure case Array.find (\essay -> essay.id == id) desk.plan.essays of
    Nothing -> R.div { className: "exam", children: [ R.p { className: "exam-foot", children: [ R.a { href: href (Exam Essays), children: [ R.text "Essa redação não existe mais. Ver as outras" ] } ] } ] }
    Just essay ->
      let
        asked = steps essay.exam
        answerAt index = fromMaybe "" (Array.index essay.answers index)
        isAnswered index = trim (answerAt index) /= ""
        writing = Array.length asked
        firstEmpty = fromMaybe writing (Array.find (not <<< isAnswered) (Array.range 0 (writing - 1)))
        current = fromMaybe (if essay.finished == Nothing then firstEmpty else writing) shown

        revise change = desk.revise \plan -> plan { essays = map (\other -> if other.id == id then change other else other) plan.essays }

        answer index text = do
          setShown (Just index)
          revise \now -> now { answers = map (\n -> if n == index then text else fromMaybe "" (Array.index now.answers n)) (Array.range 0 (writing - 1)) }

        words = Array.length (Array.filter (_ /= "") (split (Pattern " ") (joinWith " " (split (Pattern "\n") essay.text))))

        stopView index step = R.li
          { key: show index
          , className: "essay-stop" <> (if index == current then " is-here" else "") <> (if isAnswered index then " is-answered" else "")
          , children:
              [ R.button
                  { type: "button"
                  , className: "essay-question"
                  , _aria: Object.singleton "expanded" (if index == current then "true" else "false")
                  , onClick: handler_ (setShown (Just index))
                  , children:
                      [ R.span { className: "essay-mark", children: [ if isAnswered index then Icon.check else empty ] }
                      , R.span_ ([ R.strong_ [ R.text step.title ] ] <> if index /= current && isAnswered index then [ R.span { className: "essay-said", children: [ R.text (answerAt index) ] } ] else [])
                      ]
                  }
              , if index /= current then empty
                else R.div
                  { className: "essay-answer"
                  , children:
                      [ R.p { className: "muted", children: [ R.text step.hint ] }
                      , R.textarea { value: answerAt index, rows: 3, title: step.title, onChange: onEdit (answer index <<< _.value) }
                      , R.button { type: "button", disabled: not (isAnswered index), onClick: handler_ (setShown (Just (index + 1))), children: [ R.text "Próxima" ] }
                      ]
                  }
              ]
          }

        textView = R.li
          { className: "essay-stop is-last" <> (if current >= writing then " is-here" else "") <> (if essay.finished /= Nothing then " is-answered" else "")
          , children:
              [ R.button
                  { type: "button"
                  , className: "essay-question"
                  , onClick: handler_ (setShown (Just writing))
                  , children:
                      [ R.span { className: "essay-mark", children: [ if essay.finished /= Nothing then Icon.check else empty ] }
                      , R.strong_ [ R.text "Agora o texto" ]
                      ]
                  }
              , R.div
                  { className: "essay-answer"
                  , children:
                      [ R.textarea
                          { className: "essay-text"
                          , value: essay.text
                          , rows: 14
                          , title: "Texto da redação"
                          , placeholder: "Escreva aqui, ou no papel como na prova e marque como pronta."
                          , onChange: onEdit \edit -> do
                              setShown (Just writing)
                              setCopied false
                              revise _ { text = edit.value }
                          }
                      , R.div
                          { className: "essay-tools"
                          , children:
                              [ if essay.finished == Nothing then R.button
                                  { type: "button"
                                  , className: "primary"
                                  , onClick: handler_ (Stage.petalsFrom *> desk.touch *> revise _ { finished = Just (toIso desk.day) })
                                  , children: [ R.text "Terminei" ]
                                  }
                                else R.button { type: "button", onClick: handler_ (revise _ { finished = Nothing }), children: [ R.text "Voltar para rascunho" ] }
                              , if essay.text == "" then empty
                                else R.button
                                  { type: "button"
                                  , onClick: handler_ (copyText (essay.theme <> "\n\n" <> essay.text) *> setCopied true)
                                  , children: [ Icon.copy, R.text (if copied then "Copiada" else "Copiar para enviar") ]
                                  }
                              , if words == 0 then empty else R.span { className: "muted", children: [ R.text (show words <> if words == 1 then " palavra" else " palavras") ] }
                              ]
                          }
                      ]
                  }
              ]
          }

        markAt index = fromMaybe (-1) (Array.index essay.marks index)

        mark index value = revise \now -> now { marks = map (\n -> if n == index then value else fromMaybe (-1) (Array.index now.marks n)) (Array.range 0 (Array.length skills - 1)) }

        skillRow index skill = R.li
          { key: skill.code
          , children:
              [ R.strong_ [ R.text skill.code ]
              , R.span_ [ R.text skill.name ]
              , select
                  { id: ""
                  , className: "mark-choice"
                  , label: "Nota da " <> skill.code
                  , align: End
                  , value: if markAt index < 0 then "" else show (markAt index)
                  , options: (if markAt index < 0 then [ { value: "", label: "Sem nota", hint: "" } ] else []) <> map (\value -> { value: show value, label: show value, hint: "" }) levels
                  , onChange: \value -> for_ (Array.find (\level -> show level == value) levels) (mark index)
                  }
              ]
          }

        levels = [ 0, 40, 80, 120, 160, 200 ]

        marking
          | essay.exam /= "enem" || essay.finished == Nothing = empty
          | otherwise = R.section
              { className: "marking"
              , children:
                  [ R.h2_ [ R.text (if not (isMarked essay) then "A nota" else "Nota " <> show (sum essay.marks)) ]
                  , R.p { className: "muted", children: [ R.text "Peça para alguém corrigir e anote cada competência." ] }
                  , R.ul_ (Array.mapWithIndex skillRow skills)
                  ]
              }
      in
        R.div
          { className: "exam"
          , children:
              [ R.header
                  { className: "cover tone-coral essay-cover"
                  , children:
                      [ edge
                      , art "Writing"
                      , if essay.source == "" then empty else R.p { className: "greeting", children: [ R.text essay.source ] }
                      , R.h1_ [ R.text essay.theme ]
                      , if essay.finished /= Nothing then empty
                        else R.div
                          { className: "actions"
                          , children: [ R.button { className: "primary", type: "button", onClick: handler_ (Clock.start "Redação" (href (Exam (EssayOn id))) 60), children: [ R.text "Marcar 1 hora" ] } ]
                          }
                      ]
                  }
              , R.div
                  { className: "sheet tone-coral"
                  , children:
                      [ timer
                      , R.ol { className: "essay-path", children: Array.mapWithIndex stopView asked <> [ textView ] }
                      , marking
                      , R.p
                          { className: "essay-remove"
                          , children:
                              [ if removing then R.button
                                  { type: "button"
                                  , className: "quiet"
                                  , onClick: handler_ do
                                      navigate (Exam Essays)
                                      desk.revise \plan -> plan { essays = Array.filter (\other -> other.id /= id) plan.essays }
                                  , children: [ R.text "Apagar de vez" ]
                                  }
                                else R.button { type: "button", className: "quiet", onClick: handler_ (setRemoving true), children: [ Icon.trash, R.text "Apagar esta redação" ] }
                              ]
                          }
                      ]
                  }
              ]
          }
