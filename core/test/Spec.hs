module Main (main) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time.Calendar (Day, addDays, fromGregorian)
import EditorSpec qualified
import Lainbit.Curriculum (curriculum, essentials, stepOf)
import Lainbit.Notes (Backlink (..), Page (..), backlinks)
import Lainbit.Outline
import Lainbit.Progress
import Lainbit.Roadmap (Status (..), Topic (..), statusOf, suggestions, validate)
import Lainbit.Srs (CardState (..), Grade (..), newCard, review)
import StudySpec qualified
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck
import TextSpec qualified

newtype Outline = Outline [Block]
  deriving stock (Show)

instance Arbitrary Outline where
  arbitrary = Outline . normalize <$> listOf block
    where
      block = Block <$> choose (0, 5) <*> (T.pack <$> listOf (elements "ab -\\\n\t#[]é"))

today :: Day
today = fromGregorian 2026 12 13

main :: IO ()
main = hspec $ do
  EditorSpec.spec
  StudySpec.spec
  TextSpec.spec

  describe "Outline" $ do
    prop "parse . render == id" $ \(Outline blocks) ->
      parse (render blocks) === blocks

    it "accepts 4-space indentation without nesting siblings" $
      parse "- a\n    - b\n    - c\n"
        `shouldBe` [Block 0 "a", Block 1 "b", Block 1 "c"]

    it "keeps text written before the first bullet" $
      parse "solto\n- a" `shouldBe` [Block 0 "solto", Block 0 "a"]

    it "finds links and ignores an unclosed bracket" $
      pageLinks "ver [[Haskell]] e [[Mônadas]] mas não [[isso"
        `shouldBe` ["Haskell", "Mônadas"]

    it "renames only the links of the given page" $
      renameLinks (== "A") "B" "ver [[A]] e [[C]] e [[aberto"
        `shouldBe` "ver [[B]] e [[C]] e [[aberto"

    it "separates properties from text" $ do
      pageProperties [Block 0 "cor:: rosa\nicone:: 🌱"]
        `shouldBe` Map.fromList [("cor", "rosa"), ("icone", "🌱")]
      pageProperties [Block 0 "dentro:: [[Faculdade]]"]
        `shouldBe` Map.fromList [("dentro", "[[Faculdade]]")]
      pageProperties [Block 0 "double:: Int"] `shouldBe` Map.empty
      withoutProperties "pergunta #card\ncor:: azul" `shouldBe` "pergunta #card"

    it "uses the children of a #card block as its answer" $
      flashcards [Block 0 "O que é um functor? #card", Block 1 "fmap", Block 2 "leis", Block 0 "fora"]
        `shouldBe` [Flashcard "O que é um functor?" [Block 0 "fmap", Block 1 "leis"]]

  describe "Notes" $
    it "backlinks ignore case and the page itself" $
      backlinks
        "Haskell"
        [ Page "Haskell" [Block 0 "eu: [[Haskell]]"]
        , Page "Tipos" [Block 0 "visto em [[haskell]]", Block 0 "nada"]
        ]
        `shouldBe` [Backlink "Tipos" "visto em [[haskell]]"]

  describe "Roadmap" $ do
    it "the curriculum is a DAG without broken references" $
      validate curriculum `shouldBe` []

    it "prerequisites come first within each track" $ do
      let order = Map.fromList (zip (map (.slug) curriculum) [0 :: Int ..])
          trackOf = Map.fromList [(t.slug, t.track) | t <- curriculum]
          place s = Map.lookup s order
      sequence_
        [ place p `shouldSatisfy` (< place t.slug)
        | t <- curriculum
        , p <- t.prereqs
        , Map.lookup p trackOf == Just t.track
        ]

    it "the essential path visits every prerequisite before it is needed" $
      sequence_
        [ stepOf p `shouldSatisfy` maybe False (\place -> Just place < stepOf t.slug)
        | t <- curriculum
        , t.slug `elem` essentials
        , p <- t.prereqs
        ]

    it "the essential path visits known topics once" $ do
      Set.size (Set.fromList essentials) `shouldBe` length essentials
      Set.fromList essentials `shouldSatisfy` (`Set.isSubsetOf` Set.fromList (map (.slug) curriculum))

    it "suggests only available topics to a beginner" $ do
      let next = suggestions Set.empty Set.empty curriculum
      next `shouldNotBe` []
      map (statusOf Set.empty Set.empty) next `shouldSatisfy` all (== Available)

  describe "Srs" $ do
    prop "a correct answer always grows the interval" $
      forAll (elements [Hard, Good, Easy]) $ \grade ->
        forAll (listOf (elements [minBound .. maxBound])) $ \history ->
          let card = foldl (flip (review today)) (newCard today) (take 10 history)
              reviewed = review today grade card
           in reviewed.interval > card.interval || reviewed.interval == 3650

    it "a wrong answer brings the card back today" $
      (review today Again (newCard today)).due `shouldBe` today

  describe "Progress" $ do
    it "toggling a goal does not farm XP" $ do
      let on = updateTopic today "x" (TopicProgress (Just Done) (Set.singleton "g"))
          off = updateTopic today "x" (TopicProgress Nothing Set.empty)
      xp (on emptyProgress) `shouldBe` 110
      xp ((on . off . on) emptyProgress) `shouldBe` 110
      xp ((off . on) emptyProgress) `shouldBe` 0

    it "the streak lasts until the end of the next day" $ do
      let studied = foldr recordNote emptyProgress [addDays (-2) today, addDays (-1) today]
      currentStreak today studied `shouldBe` 2
      currentStreak (addDays 1 today) studied `shouldBe` 0

    it "levels start at 0, 100 and 400 XP" $
      map levelFor [0, 99, 100, 399, 400] `shouldBe` [1, 1, 2, 2, 3 :: Int]
