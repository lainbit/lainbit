module TextSpec (spec) where

import Data.Functor.Identity (Identity (Identity, runIdentity))
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Editor (Range (Range))
import Lainbit.Entry (Entry (..), Motion (..))
import Lainbit.Entry qualified as Entry
import Lainbit.Wrap (Measure, Piece (..), Row (..))
import Lainbit.Wrap qualified as Wrap
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (Gen, choose, elements, forAll, listOf)

spec :: Spec
spec = do
  describe "Entry" $ do
    it "inserts over the selection" $
      Entry.insert "oi" (Entry "abcd" 3 1) `shouldBe` Entry "aoid" 3 3

    it "normalizes line endings" $
      (Entry.insert "a\r\nb\rc" (Entry.start "" 0)).text `shouldBe` "a\nb\nc"

    it "erases one character or the selection" $ do
      Entry.erase Previous (Entry.start "abc" 2) `shouldBe` Entry.start "ac" 1
      Entry.erase Next (Entry.start "abc" 2) `shouldBe` Entry.start "ab" 2
      Entry.erase Previous (Entry "abc" 0 2) `shouldBe` Entry.start "c" 0
      Entry.erase Previous (Entry.start "abc" 0) `shouldBe` Entry.start "abc" 0

    it "never splits a letter from its accent" $ do
      Entry.erase Previous (Entry.start "cafe\x0301" 5) `shouldBe` Entry.start "caf" 3
      Entry.move False Next (Entry.start "e\x0301x" 0) `shouldBe` Entry.start "e\x0301x" 2

    it "jumps over words" $ do
      (Entry.move False PreviousWord (Entry.start "bom dia, lain" 9)).caret `shouldBe` 4
      (Entry.move False NextWord (Entry.start "bom dia, lain" 3)).caret `shouldBe` 7

    it "collapses the selection toward the arrow" $ do
      Entry.move False Previous (Entry "abcd" 1 3) `shouldBe` Entry.start "abcd" 1
      Entry.move False Next (Entry "abcd" 1 3) `shouldBe` Entry.start "abcd" 3

    it "extends the selection from the anchor" $
      Entry.range (Entry.move True (At 0) (Entry.start "abcd" 3)) `shouldBe` Range 0 3

    it "selects the word under the caret" $
      Entry.selected (Entry.selectWord (Entry.start "bom dia" 5)) `shouldBe` "dia"

  describe "Wrap" $ do
    it "breaks at spaces and leaves them hanging" $
      lined 5 "hello brave world" `shouldBe` ["hello ", "brave ", "world"]

    it "breaks a word longer than the line" $
      lined 4 "abcdefghij" `shouldBe` ["abcd", "efgh", "ij"]

    it "keeps empty lines" $
      lined 10 "a\n\nb\n" `shouldBe` ["a", "", "b", ""]

    it "moves between visual rows" $ do
      let rows = wrapped 5 "hello brave world"
      runIdentity (Wrap.vertical width rows 1 2 2) `shouldBe` Just 8
      runIdentity (Wrap.vertical width rows (-1) 2 2) `shouldBe` Nothing
      runIdentity (Wrap.vertical width rows 1 2 14) `shouldBe` Nothing

    prop "keeps every character exactly once" $
      forAll source $ \text -> forAll (choose (1, 12)) $ \limit ->
        T.concat (lined limit text) == T.filter (/= '\n') text

    prop "gives every offset a row and finds it back by position" $
      forAll source $ \text -> forAll (choose (1, 12)) $ \limit ->
        let rows = wrapped limit text
            back offset = do
              row <- Identity (rows !! Wrap.rowOf rows offset)
              x <- Wrap.edgeOf width row offset
              Wrap.offsetAt width row x
         in map (runIdentity . back) [0 .. T.length text] == [0 .. T.length text]

wrapped :: Int -> Text -> [Row ()]
wrapped limit text = runIdentity (Wrap.wrap width (fromIntegral limit) [((), text)])

lined :: Int -> Text -> [Text]
lined limit text = [T.concat (map (.text) row.pieces) | row <- wrapped limit text]

width :: Measure Identity ()
width _ = Identity . fromIntegral . T.length

source :: Gen Text
source = T.pack <$> listOf (elements "ab c\n")
