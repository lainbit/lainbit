module Lainbit.Mobile.Screen.Exam.Essays
  ( essays
  ) where

import Data.Foldable (fold)
import Data.List (sortOn)
import Data.Maybe (isJust, maybeToList)
import Data.Ord qualified as Ord
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Calendar (briefDateOf)
import Lainbit.Essay
import Lainbit.Exam (Board (..), Chosen (..), Plan (..))
import Lainbit.Mobile.Drafting
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Screen.Exam.Desk
import Lainbit.Mobile.Tokens
import Native.View

essays :: Model -> View Msg
essays model =
  column
    [keyed "exam-essays", padding 0 0 120 0]
    [ opening coral (drawing "Writing") Nothing "Redação" "Uma por semana já cria o costume." []
    , strip Essays
    , column
        [keyed "sheet", margin 0 20 0 20, gap 40]
        ( [section "yours" "As suas" [list (map essayRow written)] | not (null written)]
            <> [ section
                   "themes"
                   "Escolha um tema"
                   [ proposing model.drafting.proposal
                   , label ([keyed "past", ink muted] <> copyText) "Ou um que já caiu na prova"
                   , list (map themeRow (themesFor boards))
                   ]
               ]
            <> [ label
                   ([keyed "guide", ink (legible accent), onTap (Visit guide.address)] <> copyText)
                   guide.name
               | Inep `elem` boards
               ]
        )
    ]
  where
    boards = map (.board) model.exam.exams
    written = sortOn (Ord.Down . (.day)) (reverse model.exam.essays)
    list = column [keyed "list", gap 2, margin 10 0 0 0]
    section key title content =
      column
        [keyed key]
        (label ([keyed "heading", ink foreground, margin 0 0 12 0] <> headingText) title : content)

proposing :: Text -> View Msg
proposing proposal =
  row
    [keyed "own", gap 8, margin 0 0 26 0]
    ( field
        ( [ keyed "field"
          , grow
          , corner 14
          , padding 11 16 11 16
          , fill panel
          , ink foreground
          , tint accent
          , hint (if T.null proposal then "Escreva o tema que o professor passou" else "")
          , onType (const . Propose)
          ]
            <> copyText
        )
        proposal
        : [ button
              ( [ keyed "begin"
                , padding 11 18 11 18
                , corner radius.card
                , fill accent
                , ink darkInk
                , onTap (BeginEssay theme)
                ]
                  <> actionText
              )
              "Começar"
          | theme <- maybeToList (ownTheme [] proposal)
          ]
    )

themeRow :: Theme -> View Msg
themeRow theme = entry (T.unwords [source, theme.title]) source "" theme.title (BeginEssay theme)
  where
    source = fold theme.source

essayRow :: Essay -> View Msg
essayRow essay =
  entry
    (number essay.number)
    (briefDateOf essay.day)
    state
    essay.theme.title
    (Go (Vestibular (Composing essay.number)))
  where
    state
      | Just grade <- gradeOf essay = number grade
      | isJust essay.finished = "pronta"
      | otherwise = "rascunho"

entry :: Text -> Text -> Text -> Text -> Msg -> View Msg
entry key source state title msg =
  column
    [keyed key, padding 11 0 11 0, gap 4, onTap msg]
    [ row
        [keyed "top"]
        ( label ([keyed "source", grow, ink (legible coral.tone)] <> body 600 15) source
            : [label ([keyed "state", ink muted] <> body 600 15) state | not (T.null state)]
        )
    , label ([keyed "title", ink foreground] <> body 550 17 <> [leading 23.8]) title
    ]
