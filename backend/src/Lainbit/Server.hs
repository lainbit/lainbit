module Lainbit.Server
  ( application
  ) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString.Lazy qualified as LBS
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Calendar (Day)
import Data.Time.LocalTime (getZonedTime, localDay, zonedTimeToLocalTime)
import Lainbit.Api
import Lainbit.Books (booksOf)
import Lainbit.Curriculum (curriculum, stageOf, stages, stepOf)
import Lainbit.Lessons (lessonsOf)
import Lainbit.Notes (Card (..), Page (..), PageInfo, PageName, allCards, pageInfo)
import Lainbit.Notes qualified as Notes
import Lainbit.Outline (Block)
import Lainbit.Parts (partsOf)
import Lainbit.Progress (Progress (..), TopicProgress)
import Lainbit.Progress qualified as Progress
import Lainbit.Records (renameNote, reviseProgress, saveNote)
import Lainbit.Roadmap (Slug, Topic (..), trackCourse, trackName)
import Lainbit.Roadmap qualified as Roadmap
import Lainbit.Store
import Lainbit.Study (Tally (..))
import Lainbit.Study qualified as Study
import Network.Wai.Application.Static (defaultFileServerSettings, ssListing)
import Servant

application :: Store -> FilePath -> Application
application store static = serve (Proxy :: Proxy Api) (routes store :<|> files)
  where
    files = serveDirectoryWith (defaultFileServerSettings static) {ssListing = Nothing}

routes :: Store -> Server Routes
routes store =
  getRoadmap store
    :<|> putTopic store
    :<|> getPages store
    :<|> getPage store
    :<|> putPage store
    :<|> postRename store
    :<|> deletePage store
    :<|> getReview store
    :<|> postReview store
    :<|> getStats store

getRoadmap :: Store -> Handler RoadmapView
getRoadmap store = locked store (roadmapView <$> loadProgress store)

putTopic :: Store -> Slug -> TopicProgress -> Handler RoadmapView
putTopic store slug update =
  case Study.topicAt slug of
    Nothing -> failWith err404 "Esse tópico não existe."
    Just topic -> locked store $ do
      today <- currentDay
      roadmapView <$> reviseProgress store (Study.changeTopic today topic update)

roadmapView :: Progress -> RoadmapView
roadmapView progress =
  RoadmapView {topics = map topicView curriculum, tracks = trackViews progress, stages = stages}
  where
    topicStatus = Study.statusIn progress

    topicView :: Topic -> TopicView
    topicView t =
      let goalsDone = Study.goalsDone progress t
       in TopicView
            { slug = t.slug
            , title = t.title
            , track = t.track
            , prereqs = t.prereqs
            , summary = t.summary
            , goals = [GoalView {text = g, done = g `Set.member` goalsDone} | g <- t.goals]
            , parts = partsOf t.slug
            , resources = t.resources
            , lessons = lessonsOf t.slug
            , books = booksOf t.slug
            , project = t.project
            , step = stepOf t.slug
            , stage = stageOf t.slug
            , status = topicStatus t
            }

trackViews :: Progress -> [TrackView]
trackViews progress = map view (Study.tallies progress)
  where
    view :: Tally -> TrackView
    view tally =
      TrackView
        { track = tally.track
        , name = trackName tally.track
        , course = trackCourse tally.track
        , learned = tally.learned
        , total = tally.total
        }

getPages :: Store -> Handler [PageInfo]
getPages store = locked store (map pageInfo <$> loadPages store)

getPage :: Store -> PageName -> Handler PageView
getPage store requested = do
  checkName requested
  locked store $ do
    page <- loadPage store requested
    links <- Notes.backlinks page.name <$> loadPages store
    pure PageView {name = page.name, blocks = page.blocks, backlinks = links}

putPage :: Store -> PageName -> [Block] -> Handler PageInfo
putPage store requested blocks = do
  checkName requested
  locked store $ do
    today <- currentDay
    (saved, _) <- saveNote store today requested blocks
    pure (pageInfo saved)

postRename :: Store -> PageName -> RenameRequest -> Handler [PageInfo]
postRename store old request = do
  checkName request.to
  renamed <- locked store $ do
    progress <- renameNote store old request.to
    traverse (const (map pageInfo <$> loadPages store)) progress
  maybe (failWith err409 "Já existe uma nota com esse nome.") pure renamed

deletePage :: Store -> PageName -> Handler [PageInfo]
deletePage store name = locked store $ do
  trashPage store name
  map pageInfo <$> loadPages store

checkName :: PageName -> Handler ()
checkName name =
  unless (validName name) $
    failWith err400 "Nome de página inválido: vazio, longo demais ou com espaço nas pontas."

getReview :: Store -> Handler [Card]
getReview store = locked store $ do
  today <- currentDay
  Study.dueOn today <$> loadProgress store <*> loadPages store

postReview :: Store -> ReviewRequest -> Handler Int
postReview store request = do
  result <- locked store $ do
    today <- currentDay
    pages <- loadPages store
    if any ((== request.cardId) . (.cardId)) (allCards pages)
      then do
        progress <- reviseProgress store (Progress.recordReview today request.cardId request.grade)
        pure (Just (length (Study.dueOn today progress pages)))
      else pure Nothing
  maybe (failWith err404 "Esse cartão não existe mais nas suas notas.") pure result

getStats :: Store -> Handler StatsView
getStats store = locked store $ do
  today <- currentDay
  progress <- loadProgress store
  pages <- loadPages store
  let points = Progress.xp progress
      currentLevel = Progress.levelFor points
      learnedSet = Progress.learnedTopics progress
      startedSet = Progress.topicsInProgress progress
      countOf s = length (filter ((== s) . Study.statusIn progress) curriculum)
      suggestion :: Topic -> Suggestion
      suggestion t =
        Suggestion
          { slug = t.slug
          , title = t.title
          , summary = t.summary
          , status = Study.statusIn progress t
          }
  pure
    StatsView
      { streak = Progress.currentStreak today progress
      , xp = points
      , level = currentLevel
      , levelStart = Progress.levelStart currentLevel
      , levelEnd = Progress.levelStart (currentLevel + 1)
      , dueCards = length (Study.dueOn today progress pages)
      , reviews = progress.reviews
      , available = countOf Roadmap.Available
      , learning = countOf Roadmap.Learning
      , learned = countOf Roadmap.Learned
      , heatmap =
          [ DayCount {day = d, count = Study.activityOn progress d}
          | d <- Study.heatmapDays today
          ]
      , next = map suggestion (take 4 (Roadmap.suggestions learnedSet startedSet curriculum))
      , tracks = trackViews progress
      }

locked :: Store -> IO a -> Handler a
locked store = liftIO . exclusively store

currentDay :: IO Day
currentDay = localDay . zonedTimeToLocalTime <$> getZonedTime

failWith :: ServerError -> Text -> Handler a
failWith status message =
  throwError
    status
      { errBody = LBS.fromStrict (encodeUtf8 message)
      , errHeaders = [("Content-Type", "text/plain; charset=utf-8")]
      }
