module Lainbit.Mobile.Session
  ( Session (..)
  , Answered (..)
  , Subject (..)
  , begin
  , facing
  , selected
  , subjects
  , cardsOf
  , narrowed
  , revealing
  , choosing
  , missed
  , graded
  , undone
  , remembered
  ) where

import Data.List (nub)
import Data.Maybe (listToMaybe)
import Data.Time.Calendar (Day)
import Lainbit.Flashcard (Option (..))
import Lainbit.Notes (Card (..), PageName)
import Lainbit.Roadmap (Topic (..), Track)
import Lainbit.Srs (CardState, Grade (..))
import Lainbit.Study (requeue, topicNamed)

data Session = Session
  { queue :: [Card]
  , past :: [Answered]
  , revealed :: Bool
  , chosen :: Maybe Int
  , only :: Maybe Subject
  }

data Subject = OfTrack Track | OfPage PageName
  deriving stock (Show, Eq)

data Answered = Answered
  { card :: Card
  , grade :: Grade
  , before :: Maybe CardState
  , day :: Day
  }

begin :: [Card] -> Session
begin queue = Session {queue, past = [], revealed = False, chosen = Nothing, only = Nothing}

facing :: Session -> Maybe Card
facing = listToMaybe . selected

selected :: Session -> [Card]
selected session = cardsOf session.only session.queue

cardsOf :: Maybe Subject -> [Card] -> [Card]
cardsOf = maybe id (filter . belongs)

belongs :: Subject -> Card -> Bool
belongs subject card = case subject of
  OfTrack track -> trackOf card == Just track
  OfPage page -> card.page == page

trackOf :: Card -> Maybe Track
trackOf card = (.track) <$> topicNamed card.page

subjects :: Session -> [Subject]
subjects session =
  [OfTrack track | track <- [minBound .. maxBound], Just track `elem` map trackOf session.queue]
    <> map OfPage (nub (map (.page) session.queue))

narrowed :: Maybe Subject -> Session -> Session
narrowed only session = session {only, revealed = False, chosen = Nothing}

revealing :: Session -> Session
revealing session = session {revealed = True}

choosing :: Int -> Session -> Session
choosing index session
  | session.revealed = session
  | otherwise = session {revealed = True, chosen = Just index}

missed :: Session -> Bool
missed session = case (facing session, session.chosen) of
  (Just Card {options = Just options}, Just index) -> not (any (.right) (take 1 (drop index options)))
  _ -> False

graded :: Day -> Grade -> Maybe CardState -> Session -> Session
graded day grade before session = case facing session of
  Nothing -> session
  Just card ->
    session
      { queue = requeue grade (card : without card session.queue)
      , past = Answered {card, grade, before, day} : session.past
      , revealed = False
      , chosen = Nothing
      }

undone :: Session -> Maybe (Answered, Session)
undone session = case session.past of
  [] -> Nothing
  answer : earlier ->
    Just
      ( answer
      , session
          { queue = answer.card : without answer.card session.queue
          , past = earlier
          , revealed = False
          , chosen = Nothing
          }
      )

without :: Card -> [Card] -> [Card]
without card = filter ((/= card.cardId) . (.cardId))

remembered :: Session -> Int
remembered session = length (filter ((/= Again) . (.grade)) session.past)
