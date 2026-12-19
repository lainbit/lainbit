module Lainbit.Mobile.Screen.Review.Deck
  ( deckChoice
  , deckOptions
  ) where

import Data.Text (Text)
import Lainbit.Calendar (titleOf)
import Lainbit.Mobile.Menu
import Lainbit.Mobile.Model
import Lainbit.Mobile.Session
import Lainbit.Mobile.Tokens
import Lainbit.Roadmap (trackName)
import Native.View

deckChoice :: Model -> View Msg
deckChoice model =
  trigger "deck-choice" foreground [fill raised] (deckName model.session.only) (Choose . DeckChoice)

deckOptions :: Model -> Contact -> [View Msg]
deckOptions model at = menu model Start 280 at (map entry (Nothing : map Just (subjects session)))
  where
    session = model.session
    entry deck =
      Entry
        { key = deckKey deck
        , name = deckName deck
        , count = Just (length (promptsOf deck session.queue))
        , chosen = deck == session.only
        , msg = Focus deck
        }

deckName :: Maybe Subject -> Text
deckName = \case
  Nothing -> "Tudo"
  Just (OfTrack track) -> trackName track
  Just (OfPage page) -> titleOf page

deckKey :: Maybe Subject -> Text
deckKey = \case
  Nothing -> "everything"
  Just (OfTrack track) -> "track-" <> trackName track
  Just (OfPage page) -> "page-" <> page
