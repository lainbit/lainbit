module Lainbit.Mobile.Session
  ( Session (..)
  , Prompt (..)
  , Answered (..)
  , Revert (..)
  , Subject (..)
  , begin
  , awaiting
  , facing
  , selected
  , subjects
  , promptsOf
  , pageOf
  , promptKey
  , optionsOf
  , narrowed
  , revealing
  , choosing
  , missed
  , graded
  , undone
  , remembered
  ) where

import Data.List (nub)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Lainbit.Body (Region (..), regionNamed)
import Lainbit.Exam (Kept)
import Lainbit.Exam qualified as Exam
import Lainbit.Flashcard (Option (..))
import Lainbit.Hunt (Book, dueIn)
import Lainbit.Notes (Card (..), Page, PageName)
import Lainbit.Progress (Progress)
import Lainbit.Roadmap (Slug, Topic (..), Track)
import Lainbit.Srs (CardState, Grade (..))
import Lainbit.Study (requeue, topicNamed)
import Lainbit.Study qualified as Study

data Session = Session
  { queue :: [Prompt]
  , past :: [Answered]
  , revealed :: Bool
  , chosen :: Maybe Int
  , only :: Maybe Subject
  }

data Prompt = Flash Card | Recollect Topic | Locate Region

data Subject = OfTrack Track | OfPage PageName
  deriving stock (Show, Eq)

data Answered = Answered
  { prompt :: Prompt
  , grade :: Grade
  , revert :: Revert
  }

data Revert = Relearn Day Text (Maybe CardState) | Restore Slug Kept | Relocate Book

begin :: [Prompt] -> Session
begin queue = Session {queue, past = [], revealed = False, chosen = Nothing, only = Nothing}

awaiting :: Day -> Progress -> Exam.Plan -> Book -> [Page] -> Session
awaiting today progress exam book pages =
  begin
    ( map Recollect (Exam.dueTopics today progress exam)
        <> map Flash (Study.planFor today progress pages).queue
        <> map Locate (mapMaybe regionNamed (dueIn today book))
    )

facing :: Session -> Maybe Prompt
facing = listToMaybe . selected

selected :: Session -> [Prompt]
selected session = promptsOf session.only session.queue

promptsOf :: Maybe Subject -> [Prompt] -> [Prompt]
promptsOf = maybe id (filter . belongs)

belongs :: Subject -> Prompt -> Bool
belongs subject prompt = case subject of
  OfTrack track -> trackOf prompt == Just track
  OfPage page -> pageOf prompt == page

pageOf, promptKey :: Prompt -> Text
pageOf = \case
  Flash card -> card.page
  Recollect topic -> topic.title
  Locate _ -> "Corpo humano"
promptKey = \case
  Flash card -> card.cardId
  Recollect topic -> "topic/" <> topic.slug
  Locate region -> "body/" <> region.key

optionsOf :: Prompt -> Maybe [Option]
optionsOf = \case
  Flash card -> card.options
  Recollect _ -> Nothing
  Locate _ -> Nothing

trackOf :: Prompt -> Maybe Track
trackOf prompt = (.track) <$> topicNamed (pageOf prompt)

subjects :: Session -> [Subject]
subjects session =
  [OfTrack track | track <- [minBound .. maxBound], Just track `elem` map trackOf session.queue]
    <> map OfPage (nub (map pageOf session.queue))

narrowed :: Maybe Subject -> Session -> Session
narrowed only session = session {only, revealed = False, chosen = Nothing}

revealing :: Session -> Session
revealing session = session {revealed = True}

choosing :: Int -> Session -> Session
choosing index session
  | session.revealed = session
  | otherwise = session {revealed = True, chosen = Just index}

missed :: Session -> Bool
missed session = case (facing session >>= optionsOf, session.chosen) of
  (Just options, Just index) -> not (any (.right) (take 1 (drop index options)))
  _ -> False

graded :: Grade -> Revert -> Session -> Session
graded grade revert session = case facing session of
  Nothing -> session
  Just prompt ->
    session
      { queue = case prompt of
          Recollect _ -> others prompt
          _ -> requeue grade (prompt : others prompt)
      , past = Answered {prompt, grade, revert} : session.past
      , revealed = False
      , chosen = Nothing
      }
  where
    others prompt = without prompt session.queue

undone :: Session -> Maybe (Answered, Session)
undone session = case session.past of
  [] -> Nothing
  answer : earlier ->
    Just
      ( answer
      , session
          { queue = answer.prompt : without answer.prompt session.queue
          , past = earlier
          , revealed = False
          , chosen = Nothing
          }
      )

without :: Prompt -> [Prompt] -> [Prompt]
without prompt = filter ((/= promptKey prompt) . promptKey)

remembered :: Session -> Int
remembered session = length (filter ((/= Again) . (.grade)) session.past)
