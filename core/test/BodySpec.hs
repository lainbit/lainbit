module BodySpec (spec) where

import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Time.Calendar (Day, fromGregorian)
import Lainbit.Body
import Lainbit.Hunt
import Lainbit.Srs (Grade (Good))
import Test.Hspec

today :: Day
today = fromGregorian 2026 7 1

spec :: Spec
spec = do
  describe "the body" $ do
    let square = [0, 0, 10, 0, 10, 10, 0, 10]
        inner = [2, 2, 6, 2, 6, 6, 2, 6]
        figure = Figure {areas = [("chest", square)], muscles = [("Deltoide", inner), ("Ancôneo", inner)]}
    it "names every region once" $ length (nub (map (.key) regions)) `shouldBe` length regions
    it "tells what was touched" $ do
      placeAt True True figure (4, 4) `shouldBe` Just (OnMuscle "Deltoide")
      placeAt True False figure (4, 4) `shouldBe` Just (OnMuscle "Ancôneo")
      placeAt False True figure (4, 4) `shouldBe` Just (OnRegion "chest")
      placeAt True True figure (8, 8) `shouldBe` Just (OnRegion "chest")
      placeAt True True figure (12, 8) `shouldBe` Nothing
    it "finds a region by one of its muscles, without accents" $
      map (.key) (filter (matching "biceps bra") regions) `shouldBe` ["arm_front"]
    it "offers fewer names when only the essential matters" $
      fmap (musclesOf True) (regionNamed "arm_front") `shouldBe` Just ["Bíceps braquial"]

  describe "finding regions" $ do
    let keys = ["a", "b", "c"]
        hunt = Hunt {asked = "a", answer = Nothing, right = 0, total = 0, missed = []}
    it "asks another one each time" $
      [(next seed today Map.empty keys hunt).asked | seed <- [0 .. 3]] `shouldBe` ["b", "c", "b", "c"]
    it "keeps what was missed for later, and only that" $ do
      let (wrong, book) = guessed today "b" hunt Map.empty
          (right, clean) = guessed today "a" hunt Map.empty
      (wrong.right, wrong.total, wrong.missed) `shouldBe` (0, 1, ["a"])
      Map.keys book `shouldBe` ["a"]
      (right.right, right.total, right.missed) `shouldBe` (1, 1, [])
      clean `shouldBe` Map.empty
    it "counts only the first answer" $ do
      let (once, book) = guessed today "b" hunt Map.empty
      guessed today "a" once book `shouldBe` (once, book)
    it "brings back more often what is due" $ do
      let (_, book) = guessed today "b" hunt Map.empty
          asks = [fmap (.asked) (begun seed today book keys) | seed <- [0 .. 7]]
      length (filter (== Just "a") asks) `shouldBe` 6
      dueIn today book `shouldBe` ["a"]
      dueIn today (recalled today "a" Good book) `shouldBe` []
