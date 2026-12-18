module Lainbit.Mobile.Screen.Review.Answer
  ( answer
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Time.Calendar (Day, diffDays)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces (lookOf)
import Lainbit.Mobile.Rich (runs)
import Lainbit.Mobile.Screen.Review.Flashcard (filledFront)
import Lainbit.Mobile.Screen.Review.Grade (GradeLook (..), gradeLook)
import Lainbit.Mobile.Session
import Lainbit.Mobile.Tokens
import Lainbit.Notes (Card (..))
import Lainbit.Outline (Block (..))
import Lainbit.Progress (Progress (..))
import Lainbit.Srs (CardState (..), Grade (..))
import Lainbit.Srs qualified as Srs
import Native.View

bottomRoom :: Double
bottomRoom = 112

stubbornAfter :: Int
stubbornAfter = 4

answer :: Model -> Card -> View Msg
answer model card =
  column
    [ keyed ("answer-" <> number (length model.session.past))
    , padding 16 0 bottomRoom 0
    , reveal
    ]
    [ if null told && null advice
        then grades 0
        else
          panelled ([column [keyed "lines"] (map written told) | not (null told)] <> advice <> [grades 20])
    ]
  where
    panelled = column [keyed "back", pad 20, corner radius.sheet, fill panel]
    told = maybe id (const (drop 1)) (filledFront card) card.back
    written block =
      rich
        ( [ ink foreground
          , padding 7 0 7 (fromIntegral block.indent * 26)
          ]
            <> body 400 20
            <> [leading 32]
        )
        (runs "body" links block.text)
    links = (fst (lookOf model card.page)).tone
    state = Map.lookup card.cardId model.progress.cards
    advice = [stubborn times | let times = maybe 0 (.lapses) state, times >= stubbornAfter]
    grades above
      | missed model.session = askAgain above
      | otherwise =
          row
            [ keyed "grades"
            , gap 6
            , margin above 0 0 0
            ]
            (map (gradeButton model.today state) offered)
    offered = [grade | grade <- [minBound .. maxBound], grade /= Again || isNothing card.options]

stubborn :: Int -> View msg
stubborn times =
  label
    ([keyed "stubborn", ink muted, margin 20 0 0 0] <> copyText)
    ("Você já esqueceu este " <> number times <> " vezes. Reescrever mais curto costuma resolver.")

askAgain :: Double -> View Msg
askAgain above =
  row
    [ keyed "again"
    , margin above 0 0 0
    , pad 18
    , corner radius.card
    , gap 10
    , fill danger
    , centered
    , onTap (Answer Again)
    ]
    [ icon "back" 22 darkInk [keyed "icon"]
    , label ([keyed "name", ink darkInk, single] <> gradeText) "Ver de novo daqui a pouco"
    ]

gradeButton :: Day -> Maybe CardState -> Grade -> View Msg
gradeButton today state grade =
  column
    [ keyed look.name
    , grow
    , padding 12 2 12 2
    , corner radius.card
    , gap 2
    , fill look.color
    , onTap (Answer grade)
    ]
    [ icon look.bear 38 darkInk [keyed "face", place Middle Start, margin 0 0 4 0]
    , label ([keyed "name", centered, ink darkInk, single] <> gradeText) look.name
    , label
        ([keyed "wait", centered, ink darkInk, alpha 0.78, single] <> body 500 14 <> [leading 22.4])
        (wait (fromIntegral (diffDays (Srs.review today grade state).due today)))
    ]
  where
    look = gradeLook grade

gradeText :: [Attr msg]
gradeText = actionText <> [leading 25.6]

wait :: Int -> Text
wait days
  | days <= 0 = "hoje"
  | days == 1 = "amanhã"
  | days < 31 = number days <> " dias"
  | days < 365 = several (per 30.4) "mês" "meses"
  | otherwise = several (per 365) "ano" "anos"
  where
    per :: Double -> Int
    per unit = round (fromIntegral days / unit)
    several amount one many = number amount <> " " <> if amount == 1 then one else many
