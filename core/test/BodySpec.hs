module BodySpec (spec) where

import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Time.Calendar (Day, fromGregorian)
import Lainbit.Body
import Lainbit.Dissection
  ( Dissection (..)
  , Look (..)
  , Quiz (..)
  , Sight (..)
  , dissected
  , sightOf
  , untouched
  )
import Lainbit.Dissection qualified as Dissection
import Lainbit.Hunt
import Lainbit.Organs (Part (..), partKey, spotOf)
import Lainbit.Organs qualified as Organs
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

  describe "the systems" $ do
    let part kind name quiz =
          Part
            { Organs.id = name
            , Organs.kind = kind
            , Organs.name = name
            , quiz
            , low = (0, 0, 0)
            , step = (1, 1, 1)
            , positions = 0
            , vertices = 0
            , indices = 0
            , triangles = 0
            }
        organs = [part name name True | name <- ["stomach", "liver", "pancreas", "mouth", "esophagus"]]
        bones = [part "bone" "Fêmur direito" True, part "bone" "Osso nasal" True]
        opened = untouched {manifest = Map.fromList [("digestive", organs), ("skeletal", bones)]}
        through = foldl (flip (dissected 0 today True)) (opened, Map.empty)
        looks now = [(seen.id, look) | (_, seen, look) <- (sightOf True 1 now).parts]
    it "takes both sides of the body for one name" $
      map partKey bones `shouldBe` ["part:bone:Fêmur", "part:bone:Osso nasal"]
    it "shows only the bones that matter" $
      map fst (looks (fst (through [Dissection.Toggle "digestive", Dissection.Toggle "skeletal"])))
        `shouldBe` ["Fêmur direito"]
    it "lights what was touched and fades the rest" $
      lookup "liver" (looks (fst (through [Dissection.Point "liver"]))) `shouldBe` Just Lit
    it "shows a part alone" $
      looks (fst (through [Dissection.Point "liver", Dissection.Alone])) `shouldBe` [("liver", Plain)]
    it "asks with four different names, one of them right" $ do
      let asking seed = (fst (dissected seed today True Dissection.Ask (opened, Map.empty))).trial
      sequence_
        [ do
            length (nub quiz.options) `shouldBe` 4
            fmap (.name) (spotOf quiz.chase.asked) `shouldSatisfy` maybe False (`elem` quiz.options)
        | seed <- [0 .. 60]
        , Just quiz <- [asking seed]
        ]
    it "keeps a wrong name to be reviewed" $ do
      let (asked, _) = through [Dissection.Ask]
          wanted = [quiz.chase.asked | Just quiz <- [asked.trial]]
          known = [fmap (.name) (spotOf key) | key <- wanted]
          wrong = [name | Just quiz <- [asked.trial], name <- quiz.options, Just name `notElem` known]
          (judged, book) = dissected 0 today True (Dissection.Reply (head' wrong)) (asked, Map.empty)
          head' = foldr const ""
      dueIn today book `shouldBe` wanted
      length (filter ((== Wrong) . snd) (looks judged)) `shouldBe` 1
