module Lainbit.Mobile.Drafting
  ( Drafting (..)
  , Edit (..)
  , undrafted
  , edited
  , following
  ) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Lainbit.Essay

data Drafting = Drafting
  { proposal :: Text
  , stop :: Maybe Int
  , isCopied :: Bool
  , isRemoving :: Bool
  }
  deriving stock (Show, Eq)

data Edit
  = Reply Int Text
  | Rewrite Text
  | Finish
  | Reopen
  | Grade Skill Int
  deriving stock (Show, Eq)

undrafted :: Drafting
undrafted = Drafting {proposal = "", stop = Nothing, isCopied = False, isRemoving = False}

following :: Edit -> Essay -> Drafting -> Drafting
following edit essay drafting = case edit of
  Reply index _ -> drafting {stop = Just index}
  Rewrite _ -> drafting {stop = Just (finalStop essay), isCopied = False}
  _ -> drafting

edited :: Day -> Edit -> Essay -> Essay
edited today edit essay = case edit of
  Reply index answer -> answering index answer essay
  Rewrite text -> essay {text}
  Finish -> essay {finished = Just today}
  Reopen -> essay {finished = Nothing}
  Grade skill mark -> essay {marks = Map.insert skill mark essay.marks}
