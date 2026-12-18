module DatesSpec (spec) where

import Data.Time.Calendar (Day, addDays, fromGregorian)
import Lainbit.Board (Board (..))
import Lainbit.Dates
import Test.Hspec

today :: Day
today = fromGregorian 2026 3 2

inDays :: Integer -> Day
inDays days = addDays days today

marked :: Int -> Stage -> Integer -> Int -> Deadline
marked number stage days warning =
  Deadline {number, board = Inep, label = "ENEM", stage, day = inDays days, warning}

enem :: Chosen
enem = Chosen {board = Inep, label = "ENEM", date = Just (inDays 5)}

spec :: Spec
spec = describe "Dates" $ do
  it "puts the exam day among the other dates" $
    map (.slot) (upcoming today [enem] [marked 1 Results 30 7, marked 2 Signup 1 7])
      `shouldBe` [Dated 2, Tested Inep, Dated 1]

  it "warns only while the day is near" $
    map
      (.slot)
      ( alerts
          today
          [enem]
          [marked 1 Signup (-1) 7, marked 2 Waiver 0 0, marked 3 Results 8 7, marked 4 Call 8 14]
      )
      `shouldBe` [Dated 2, Tested Inep, Dated 4]

  it "says how long is left" $
    map whenLeft [-1, 0, 1, 12] `shouldBe` ["já passou", "é hoje", "é amanhã", "em 12 dias"]

  it "shows every step of a planned exam and another call when asked" $ do
    let rows opened = rowsOf today [enem] [marked 1 Call 60 7] opened enem
    map (.slot) (rows Nothing)
      `shouldBe` [ Blank Inep Waiver
                 , Blank Inep Signup
                 , Tested Inep
                 , Blank Inep SecondRound
                 , Blank Inep Results
                 , Dated 1
                 ]
    map (.slot) (drop 5 (rows (Just (Blank Inep Call)))) `shouldBe` [Dated 1, Blank Inep Call]

  it "keeps the dates of an exam that left the plan" $ do
    let fuvest = Chosen {board = Fuvest, label = "Fuvest", date = Nothing}
        left = undated [fuvest] [marked 1 Signup 3 7, marked 2 Call 9 7]
    map (.board) left `shouldBe` [Inep]
    map
      (.slot)
      (concatMap (rowsOf today [fuvest] [marked 1 Signup 3 7, marked 2 Call 9 7] Nothing) left)
      `shouldBe` [Dated 1, Dated 2]
