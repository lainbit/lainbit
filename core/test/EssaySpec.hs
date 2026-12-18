module EssaySpec
  ( spec
  ) where

import Data.Aeson (decode, encode)
import Data.Map.Strict qualified as Map
import Data.Time.Calendar (addDays, fromGregorian)
import Lainbit.Board
import Lainbit.Essay
import Lainbit.Exam (Plan (..), Task (..), blank, isDone)
import Lainbit.Exam qualified as Exam
import Lainbit.Progress (emptyProgress)
import Test.Hspec

spec :: Spec
spec = describe "essays" $ do
  let day = fromGregorian 2026 3 2
      essay = begun day (Theme Inep Nothing "Tema") []
  it "offers the themes of the chosen exams, or all of them" $ do
    map (.board) (themesFor [Fuvest]) `shouldSatisfy` all (== Fuvest)
    themesFor [Unicamp] `shouldBe` themes
  it "keeps a theme of one's own for the ENEM when it is chosen" $ do
    fmap (.board) (ownTheme [Fuvest, Inep] " Tema ") `shouldBe` Just Inep
    fmap (.title) (ownTheme [Fuvest] " Tema ") `shouldBe` Just "Tema"
    fmap (.board) (ownTheme [] "Tema") `shouldBe` Just Other
    ownTheme [Inep] "  " `shouldBe` Nothing
  it "never repeats a number" $
    map (.number) [essay, begun day essay.theme [essay {number = 4}]] `shouldBe` [1, 5]
  it "asks for a proposal only in the ENEM" $
    map (length . steps) [Inep, Fuvest] `shouldBe` [5, 4]
  it "stops at the first question without an answer" $ do
    let answered = answering 2 "c" (answering 0 "a" essay)
    map (`answerAt` answered) [0 .. 4] `shouldBe` ["a", "", "c", "", ""]
    firstEmpty answered `shouldBe` Just 1
    firstEmpty (foldr (`answering` "x") essay [0 .. 4]) `shouldBe` Nothing
  it "adds up the marks only when all five are there" $ do
    gradeOf essay {marks = Map.singleton Cohesion 120} `shouldBe` Nothing
    gradeOf essay {marks = Map.fromList [(skill, 160) | skill <- [minBound ..]]} `shouldBe` Just 800
  it "counts words across lines" $
    wordsIn essay {text = " um  dois\ntrês "} `shouldBe` 3
  it "ticks the essay of the week on the day it is finished" $ do
    let plan = blank {essays = [essay {finished = Just day}]}
        item = Exam.Item {task = Compose, minutes = 60, ticked = False}
    isDone day emptyProgress plan item `shouldBe` True
    isDone (addDays 1 day) emptyProgress plan item `shouldBe` False
    isDone day emptyProgress blank {essays = [essay]} item `shouldBe` False
  it "survives being saved" $
    decode (encode blank {essays = [answering 1 "b" essay {marks = Map.singleton Proposal 40}]})
      `shouldBe` Just blank {essays = [answering 1 "b" essay {marks = Map.singleton Proposal 40}]}
