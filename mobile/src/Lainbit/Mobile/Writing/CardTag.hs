module Lainbit.Mobile.Writing.CardTag
  ( cardTag
  ) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Editor (Line (..), Msg (Break, Focus), Range (..))
import Lainbit.Flashcard (Flashcard (..), hidden)
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model (Model (..))
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Tokens
import Lainbit.Mobile.Writing.Block
import Lainbit.Mobile.Writing.Lettering (rowHeight)
import Lainbit.Notes (cardPrefix)
import Lainbit.Progress (Progress (..))
import Lainbit.Srs (isDue)
import Native.View

data State = Unanswered | Due | Saved
  deriving stock (Eq)

cardTag :: Block -> View Model.Msg
cardTag block =
  row
    [keyed "tag", height (rowHeight model.settings), padding 0 6 0 4, gap 4, onTap act]
    ( image [keyed "icon", width 19.4, height 19.4, contain] ("icons/" <> drawn <> ".png")
        : [column ([keyed "dot", fill green.tone, margin 0 0 0 1] <> circle 6) [] | state == Due]
          <> [ rich
                 ( [ keyed "name"
                   , ink (faded muted strength)
                   ]
                     <> body 500 14.4
                 )
                 [(bare shown) {slanted = state == Unanswered}]
             ]
    )
  where
    model = block.model
    state = stateOf block
    kind = kindOf block.line.cards
    end = T.length block.line.source
    (drawn, shown, strength, act) = case state of
      Unanswered ->
        ( "flashcard-empty"
        , "sem resposta"
        , 0.6
        , write
            block
            [ Focus block.line.key end
            , Break (Range end end)
            ]
        )
      Due -> ("flashcard-due", kind <> " para hoje", 0.8, Model.Tab Model.Review)
      Saved -> ("flashcard", kind, 0.8, Model.Tab Model.Review)

stateOf :: Block -> State
stateOf block
  | null block.line.cards = Unanswered
  | any dueToday block.line.cards = Due
  | otherwise = Saved
  where
    today = block.model.today
    dueToday card =
      maybe
        True
        (isDue today)
        (Map.lookup (cardPrefix block.page <> card.front) block.model.progress.cards)

kindOf :: [Flashcard] -> Text
kindOf = \case
  [Flashcard {options = Just _}] -> "Questão"
  cards | any ((hidden `T.isInfixOf`) . (.front)) cards -> "Lacuna"
  _ -> "Cartão"
