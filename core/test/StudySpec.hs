module StudySpec (spec) where

import Data.Aeson qualified as Aeson
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day, DayOfWeek (Monday), addDays, dayOfWeek, fromGregorian)
import Lainbit.Calendar (Sky (..), lastDays, nameOf, shortWeekdayOf, skyAt, titleOf)
import Lainbit.Memory (Deck (..), deckOf)
import Lainbit.Notes (Card (..), Page (Page), PageInfo (..), allCards, isJournal)
import Lainbit.Outline (Block (Block))
import Lainbit.Progress
  ( Mark (..)
  , Progress (..)
  , TopicProgress (..)
  , emptyProgress
  , recordReview
  , undoReview
  )
import Lainbit.Roadmap (Lesson (..), Status (..), Topic (..))
import Lainbit.Srs (Grade (..))
import Lainbit.Study qualified as Study
import Lainbit.Tree (Family (..), Placement (..), Steps (..), Target (..))
import Lainbit.Tree qualified as Tree
import Test.Hspec

today :: Day
today = fromGregorian 2026 12 14

info :: Text -> [(Text, Text)] -> PageInfo
info name properties =
  PageInfo
    { name = name
    , journal = isJournal name
    , preview = ""
    , links = []
    , properties = Map.fromList properties
    }

family :: [PageInfo]
family =
  [ info "Faculdade" [("ordem", "1")]
  , info "Cálculo" [("dentro", "[[Faculdade]]"), ("ordem", "1")]
  , info "Álgebra" [("dentro", "[[faculdade]]"), ("ordem", "0")]
  , info "Compras" [("ordem", "0")]
  , info "2026-12-14" []
  ]

names :: [PageInfo] -> [Text]
names = map (.name)

spec :: Spec
spec = do
  describe "Calendar" $ do
    it "writes journal names as dates and keeps the others" $ do
      titleOf "2026-12-14" `shouldBe` "Segunda-feira, 14 de dezembro"
      titleOf "2026-12-13" `shouldBe` "Domingo, 13 de dezembro"
      titleOf "Haskell" `shouldBe` "Haskell"

    it "ends the week today" $ do
      map nameOf (lastDays 3 today) `shouldBe` ["2026-12-12", "2026-12-13", "2026-12-14"]
      shortWeekdayOf today `shouldBe` "seg"

    it "changes the sky with the hour" $
      map skyAt [3, 8, 15, 20, 23] `shouldBe` [Late, Morning, Evening, Night, Late]

  describe "Tree" $ do
    it "lists roots and children in order, without journals" $ do
      names (Tree.roots family) `shouldBe` ["Compras", "Faculdade"]
      names (Tree.childrenOf family "Faculdade") `shouldBe` ["Álgebra", "Cálculo"]

    it "agrees with the children it groups at once" $
      fmap names (Map.lookup "Faculdade" (Tree.family family).within)
        `shouldBe` Just ["Álgebra", "Cálculo"]

    it "finds the way up" $
      names (Tree.ancestors family "Cálculo") `shouldBe` ["Faculdade"]

    it "survives pages that contain each other" $ do
      let loop = [info "A" [("dentro", "[[B]]")], info "B" [("dentro", "[[A]]")]]
      names (Tree.ancestors loop "A") `shouldBe` ["B"]
      sort (names (Tree.roots loop)) `shouldBe` ["A", "B"]

    it "never moves a page into its own child" $ do
      Tree.place family "Faculdade" (Within "Cálculo") `shouldBe` Nothing
      Tree.place family "Cálculo" (Above "Álgebra")
        `shouldBe` Just (Placement "Cálculo" (Just "Faculdade") ["Cálculo", "Álgebra"])

    it "offers only the steps that exist" $
      map (Tree.steps family) (filter ((== "Álgebra") . (.name)) family)
        `shouldBe` [ Steps
                       { up = Nothing
                       , down = Just (Below "Cálculo")
                       , inward = Nothing
                       , outward = Just (Below "Faculdade")
                       }
                   ]

    it "names blank pages without repeating" $ do
      Tree.untitled [] `shouldBe` "Sem título"
      Tree.untitled [info "sem titulo" []] `shouldBe` "Sem título 2"

  describe "Study" $ do
    let topics = mapMaybe Study.topicAt ["terminal-git"]
        reach :: Progress -> [Status]
        reach progress = map (Study.statusIn progress) topics

    it "starts a topic when its first goal is checked" $ do
      let begun =
            foldr
              (\topic -> Study.changeTopic today topic (Study.toggled (firstGoal topic) topic emptyProgress))
              emptyProgress
              topics
      reach emptyProgress `shouldBe` [Available]
      reach begun `shouldBe` [Learning]

    it "ignores goals the topic does not have" $ do
      let forged = TopicProgress {mark = Just Done, doneGoals = Set.singleton "inventado"}
          changed = foldr (\topic -> Study.changeTopic today topic forged) emptyProgress topics
      map (Study.goalsDone changed) topics `shouldBe` [Set.empty]

    it "brings a forgotten card back at the end" $ do
      let cards =
            Study.dueOn
              today
              emptyProgress
              [Page "P" [Block 0 "a #card", Block 1 "x", Block 0 "b #card", Block 1 "y"]]
      map (.front) (Study.requeue Again cards) `shouldBe` ["b", "a"]
      map (.front) (Study.requeue Good cards) `shouldBe` ["b"]

    it "leaves a remembered card for another day" $ do
      let pages = [Page "P" [Block 0 "a #card", Block 1 "x"]]
          reviewed =
            foldr
              (\card -> recordReview today card.cardId Good)
              emptyProgress
              (Study.dueOn today emptyProgress pages)
      map (.front) (Study.dueOn today reviewed pages) `shouldBe` []

    it "offers fifteen new cards a day and ten more when asked" $ do
      let deck =
            [Page "P" (concat [[Block 0 (T.pack (show n) <> " #card"), Block 1 "x"] | n <- [1 .. 40 :: Int]])]
          counts progress = let plan = Study.planFor today progress deck in (length plan.queue, plan.waiting)
          answerAll progress =
            foldr
              (\card -> recordReview today card.cardId Good)
              progress
              (Study.planFor today progress deck).queue
          studied = answerAll emptyProgress
          further = Study.learnMore today studied
      counts emptyProgress `shouldBe` (15, 25)
      counts studied `shouldBe` (0, 25)
      counts further `shouldBe` (10, 15)
      counts (Study.learnMore today further) `shouldBe` (20, 5)
      let tomorrow = Study.planFor (succ today) further deck
      tomorrow.waiting `shouldBe` 10

    it "reads progress saved before extra cards existed" $ do
      let old = "{\"topics\":{},\"cards\":{},\"activity\":{},\"reviews\":0}"
      Aeson.decode old `shouldBe` Just emptyProgress
      let more = Study.learnMore today emptyProgress
      Aeson.decode (Aeson.encode more) `shouldBe` Just more

    it "undoes a review as if it never happened" $ do
      let once = recordReview today "p::a" Good emptyProgress
          twice = recordReview today "p::a" Again once
      undoReview today "p::a" Nothing once `shouldBe` emptyProgress
      undoReview today "p::a" (Map.lookup "p::a" once.cards) twice `shouldBe` once

    it "sums up what the memory holds" $ do
      let deck = [Page "P" (concat [[Block 0 (name <> " #card"), Block 1 "x"] | name <- ["a", "b", "c"]])]
          reviewed = take 2 (allCards deck)
          once = foldr (\card -> recordReview today card.cardId Good) emptyProgress reviewed
          held = deckOf (addDays 1 today) once deck
      deckOf today emptyProgress [] `shouldBe` Deck 0 0 0 0 Nothing 0 (replicate 14 0)
      (held.total, held.unseen, held.young, held.mature) `shouldBe` (3, 1, 2, 0)
      sum held.forecast `shouldBe` 2
      held.retention `shouldSatisfy` maybe False (\percent -> percent > 50 && percent < 100)

    it "starts the heatmap on a Monday and ends it today" $ do
      let days = Study.heatmapDays today
      map dayOfWeek (take 1 days) `shouldBe` [Monday]
      drop (length days - 1) days `shouldBe` [today]

    it "puts the favourite teacher first" $ do
      let lessons = [Lesson "Ana" "1" "u1" 5, Lesson "Bia" "2" "u2" 5, Lesson "Ana" "3" "u3" 5]
      map (.title) (Study.arranged (Just "Bia") lessons) `shouldBe` ["2", "1", "3"]
      map (.title) (Study.arranged Nothing lessons) `shouldBe` ["1", "2", "3"]

    it "writes durations in hours" $
      map Study.duration [45, 60, 95] `shouldBe` ["45 min", "1 h", "1 h 35"]

firstGoal :: Topic -> Text
firstGoal topic = case topic.goals of
  goal : _ -> goal
  [] -> ""
