module ExamSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time.Calendar (Day, addDays, fromGregorian)
import Lainbit.Exam
import Lainbit.Progress (Mark (..), Progress (..), TopicProgress (..), emptyProgress)
import Lainbit.Roadmap (Track (..))
import Lainbit.Srs (CardState (..))
import Lainbit.Study qualified as Study
import Test.Hspec hiding (pending)

monday :: Day
monday = fromGregorian 2026 3 2

begun :: Plan
begun = revised monday emptyProgress Begin blank

learned :: Progress
learned =
  emptyProgress {topics = Map.fromList [("redacao-dissertacao", TopicProgress (Just Done) Set.empty)]}

spec :: Spec
spec = describe "Exam" $ do
  it "opens the day with work that fits the time" $ do
    let items = itemsOf begun
    items `shouldSatisfy` (not . null)
    sum (map (.minutes) items) `shouldSatisfy` (<= 90)
    pending monday emptyProgress begun `shouldBe` items
    itemsOf blank `shouldBe` []

  it "keeps today's work until the day changes" $ do
    wake monday emptyProgress begun `shouldBe` begun
    fmap (.day) (wake (succ monday) emptyProgress begun).current `shouldBe` Just (succ monday)

  it "rests on a free day, on the eve without reviews and on the exam day" $ do
    let sunday = addDays 6 monday
        examIn days = revised monday emptyProgress (Schedule Inep (Just (addDays days monday))) blank
    agenda sunday emptyProgress begun `shouldBe` []
    agenda monday emptyProgress (examIn 1) `shouldBe` []
    agenda monday emptyProgress (examIn 0) `shouldBe` []

  it "checks and unchecks the goals of a study item" $ case itemsOf begun of
    one@Item {task = Study _ _ goals} : _ -> do
      let apply progress = case studied monday one begun progress of
            Just (topic, new) -> Study.changeTopic monday topic new progress
            Nothing -> progress
          done = apply emptyProgress
      isDone monday emptyProgress begun one `shouldBe` False
      isDone monday done begun one `shouldBe` True
      sum (map (Set.size . (.doneGoals)) (Map.elems done.topics)) `shouldBe` length goals
      isDone monday (apply done) begun one `shouldBe` False
    other -> expectationFailure (show other)

  it "brings a learned topic back and undoes the answer" $ do
    let plan = revised monday learned Begin blank
        wait = waitFor monday "redacao-dissertacao" plan
        later = maybe monday (\days -> addDays (fromIntegral days) monday) wait
        opened = wake later learned plan
        index = length (takeWhile (not . isReview) (itemsOf opened))
        isReview one = case one.task of Recall {} -> True; _ -> False
        remembered = revised later learned (Tick index) opened
        forgotten = revised later learned (Forget "redacao-dissertacao") opened
        stability plan' = (.state.stability) <$> Map.lookup "redacao-dissertacao" plan'.kept
    wait `shouldSatisfy` maybe False (> 0)
    filter isReview (itemsOf opened) `shouldSatisfy` (not . null)
    waitFor later "redacao-dissertacao" remembered `shouldSatisfy` maybe False (> 0)
    stability forgotten `shouldSatisfy` (< stability remembered)
    revised later learned (Tick index) remembered `shouldBe` opened

  it "replans today when its time or a subject changes" $ do
    let rested = revised monday emptyProgress (Spend 0 0) begun
        other = revised monday emptyProgress (Spend 3 0) begun
        without = revised monday emptyProgress (Weigh Writing Excluded) begun
        tracks plan = [track | Study track _ _ <- map (.task) (itemsOf plan)]
    itemsOf rested `shouldBe` []
    itemsOf other `shouldBe` itemsOf begun
    tracks begun `shouldContain` [Writing]
    tracks without `shouldNotContain` [Writing]

  it "never leaves the plan without an exam" $ do
    let boards plan = map (.board) plan.exams
        change = revised monday emptyProgress . Enrol
    boards (change Inep blank) `shouldBe` [Inep]
    boards (change Fuvest blank) `shouldBe` [Inep, Fuvest]
    boards (change Inep (change Fuvest blank)) `shouldBe` [Fuvest]

  it "marks and unmarks the weekly essay" $ do
    let saturday = addDays 5 monday
        plan = wake saturday emptyProgress begun
        index = length (takeWhile ((/= Compose) . (.task)) (itemsOf plan))
        written = revised saturday emptyProgress (Tick index) plan
    map (.task) (itemsOf plan) `shouldContain` [Compose]
    written.written `shouldBe` Set.singleton saturday
    revised saturday emptyProgress (Tick index) written `shouldBe` plan

  it "survives being saved" $ do
    let plan =
          foldr
            (revised monday learned)
            blank
            [Begin, Weigh Physics Priority, Schedule Inep (Just (addDays 90 monday)), Enrol Unicamp]
    Aeson.decode (Aeson.encode plan) `shouldBe` Just plan
