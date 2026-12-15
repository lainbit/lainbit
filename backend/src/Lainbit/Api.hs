{-# LANGUAGE DataKinds #-}

module Lainbit.Api
  ( Api
  , Routes
  , TopicView (..)
  , GoalView (..)
  , TrackView (..)
  , RoadmapView (..)
  , PageView (..)
  , RenameRequest (..)
  , ReviewRequest (..)
  , StatsView (..)
  , DayCount (..)
  , Suggestion (..)
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import GHC.Generics (Generic)
import Lainbit.Notes (Backlink, Card, PageInfo, PageName)
import Lainbit.Outline (Block)
import Lainbit.Parts (Part)
import Lainbit.Progress (TopicProgress)
import Lainbit.Roadmap (Book, Course, Lesson, Resource, Slug, Stage, Status, Track)
import Lainbit.Srs (Grade)
import Servant.API

type Api = "api" :> Routes :<|> Raw

type Routes =
  "roadmap" :> Get '[JSON] RoadmapView
    :<|> "topics" :> Capture "slug" Slug :> ReqBody '[JSON] TopicProgress :> Put '[JSON] RoadmapView
    :<|> "pages" :> Get '[JSON] [PageInfo]
    :<|> "pages" :> Capture "name" PageName :> Get '[JSON] PageView
    :<|> "pages" :> Capture "name" PageName :> ReqBody '[JSON] [Block] :> Put '[JSON] PageInfo
    :<|> "pages"
      :> Capture "name" PageName
      :> "rename"
      :> ReqBody '[JSON] RenameRequest
      :> Post '[JSON] [PageInfo]
    :<|> "pages" :> Capture "name" PageName :> Delete '[JSON] [PageInfo]
    :<|> "review" :> Get '[JSON] [Card]
    :<|> "review" :> ReqBody '[JSON] ReviewRequest :> Post '[JSON] Int
    :<|> "stats" :> Get '[JSON] StatsView

data GoalView = GoalView
  { text :: Text
  , done :: Bool
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON)

data TopicView = TopicView
  { slug :: Slug
  , title :: Text
  , track :: Track
  , prereqs :: [Slug]
  , summary :: Text
  , goals :: [GoalView]
  , parts :: [Part]
  , resources :: [Resource]
  , lessons :: [Lesson]
  , books :: [Book]
  , project :: Text
  , step :: Maybe Int
  , stage :: Maybe Int
  , status :: Status
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON)

data TrackView = TrackView
  { track :: Track
  , name :: Text
  , course :: Course
  , learned :: Int
  , total :: Int
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON)

data RoadmapView = RoadmapView
  { topics :: [TopicView]
  , tracks :: [TrackView]
  , stages :: [Stage]
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON)

data PageView = PageView
  { name :: PageName
  , blocks :: [Block]
  , backlinks :: [Backlink]
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON)

newtype RenameRequest = RenameRequest
  { to :: PageName
  }
  deriving stock (Show, Generic)
  deriving anyclass (FromJSON)

data ReviewRequest = ReviewRequest
  { cardId :: Text
  , grade :: Grade
  }
  deriving stock (Show, Generic)
  deriving anyclass (FromJSON)

data DayCount = DayCount
  { day :: Day
  , count :: Int
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON)

data Suggestion = Suggestion
  { slug :: Slug
  , title :: Text
  , summary :: Text
  , status :: Status
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON)

data StatsView = StatsView
  { streak :: Int
  , xp :: Int
  , level :: Int
  , levelStart :: Int
  , levelEnd :: Int
  , dueCards :: Int
  , reviews :: Int
  , available :: Int
  , learning :: Int
  , learned :: Int
  , heatmap :: [DayCount]
  , next :: [Suggestion]
  , tracks :: [TrackView]
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON)
