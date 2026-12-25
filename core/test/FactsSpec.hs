module FactsSpec (spec) where

import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time.Calendar (Day, addDays, fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Lainbit.Facts
import Lainbit.Round
import Lainbit.Srs (CardState (..))
import Lainbit.Tips (samples, tipFor)
import Test.Hspec

today :: Day
today = fromGregorian 2026 12 14

deskAt :: Int -> [Fact] -> Desk
deskAt seconds pool =
  Desk {now = addUTCTime (fromIntegral seconds) (UTCTime today 0), today, seed = 7 + seconds, pool}

every :: [Fact]
every = concat [factsOf operation (rowsOf operation) | operation <- [minBound .. maxBound]]

answering :: Int -> Round -> Progress -> (Turn, Progress)
answering at now = entered (deskAt at every) (T.pack (show (answerOf now.fact))) now

begun :: Maybe Round -> IO Round
begun = maybe (fail "nothing to ask") pure

going :: (Turn, Progress) -> IO (Round, Progress)
going = \case
  (Going next, progress) -> pure (next, progress)
  _ -> fail "the round ended"

played :: Int -> Round -> Progress -> (Round, Progress)
played at now progress = case answering at now progress of
  (Going next, kept) -> played (at + 1) next kept
  (Over done, kept) -> (done, kept)

spec :: Spec
spec = describe "Facts" $ do
  it "asks and solves every kind" $ do
    let written operation row step = solved Fact {operation, row, step}
    written Multiply 7 8 `shouldBe` "7 × 8 = 56"
    written Subtract 8 7 `shouldBe` "15 − 8 = 7"
    written Divide 6 7 `shouldBe` "42 ÷ 6 = 7"
    written Squares 2 3 `shouldBe` "13² = 169"
    written Roots 2 2 `shouldBe` "√144 = 12"
    written Powers 30 4 `shouldBe` "3⁴ = 81"
    written Complements 100 6 `shouldBe` "62 + 38 = 100"
    written Halves 3 7 `shouldBe` "metade de 74 = 37"
    written Percents 25 5 `shouldBe` "25% de 48 = 12"
    rowLabel Roots 2 `shouldBe` "√121–√400"
    rowLabel Halves 1 `shouldBe` "22–40"

  it "keeps every answer whole and short" $ do
    every `shouldSatisfy` all (\fact -> answerOf fact >= 0 && answerOf fact <= 9999)
    let shares = factsOf Percents (rowsOf Percents)
    shares `shouldSatisfy` all (\fact -> uncurry (*) (numbersOf fact) `mod` 100 == 0)

  it "ends every tip on what it teaches" $ do
    every `shouldSatisfy` all (\fact -> T.takeEnd 1 (tipFor fact) == ".")
    tipFor (Fact Multiply 9 7) `shouldBe` "Vezes 9 é vezes 10 menos uma vez. 70 − 7 = 63."
    tipFor (Fact Halves 3 7) `shouldBe` "Quebre em 60 e 14, que são fáceis de dividir. 30 + 7 = 37."
    tipFor (Fact Complements 100 6)
      `shouldBe` "Vá até a próxima dezena e depois até 100. 62 + 8 = 70, e 70 + 30 = 100. Total 38."
    concatMap samples [minBound .. maxBound] `shouldSatisfy` all (`elem` every)

  it "teaches ten new facts a day and brings them back later" $ do
    let pool = factsOf Multiply (chosenRows Multiply Map.empty)
    first <- begun (daily (deskAt 0 pool) Map.empty)
    let (done, progress) = played 1 first Map.empty
    first.total `shouldBe` 10
    length done.results `shouldBe` 10
    best done.results `shouldBe` 10
    sort (map (.fact) done.results) `shouldBe` sort (take 10 pool)
    daily (deskAt 90 pool) progress `shouldBe` Nothing
    dueBy (addDays 60 today) progress `shouldBe` 10
    map (levelOf progress) (take 1 pool) `shouldBe` [Growing]

  it "asks a missed fact again and waits for the right answer" $ do
    first <- begun (free (deskAt 0 every) Map.empty)
    (fixing, progress) <- going (entered (deskAt 1 every) "9999" first Map.empty)
    (still, _) <- going (entered (deskAt 2 every) "0" fixing progress)
    (fixing.fixing, fixing.typed, fixing.fact) `shouldBe` (True, "", first.fact)
    levelOf progress first.fact `shouldBe` Shaky
    still.fixing `shouldBe` True
    (second, _) <- going (answering 3 fixing progress)
    (third, _) <- going (answering 4 second progress)
    (fourth, _) <- going (answering 5 third progress)
    fourth.fact `shouldBe` first.fact
    combo second.results `shouldBe` 0
    let (done, kept) = played 6 fourth progress
    length done.results `shouldBe` size
    ((.state.due) <$> Map.lookup first.fact kept) `shouldBe` Just (addDays 1 today)

  it "judges a short answer only when it is sent" $ do
    let fact = Fact Multiply 7 8
    now <- begun (free (deskAt 0 [fact]) Map.empty)
    fst (entered (deskAt 1 [fact]) "5" now Map.empty) `shouldBe` Going now {typed = "5"}
    (judged, _) <- going (entered (deskAt 1 [fact]) "5\n" now Map.empty)
    judged.fixing `shouldBe` True

  it "keeps the chosen rows in order" $ do
    let without = toggledRow Multiply 5 Map.empty
    chosenRows Multiply without `shouldBe` [2, 3, 4, 6, 7, 8, 9]
    chosenRows Multiply (toggledRow Multiply 1 without) `shouldBe` [1, 2, 3, 4, 6, 7, 8, 9]

  it "counts the days in a row" $ do
    let days = Set.fromList [addDays (negate ago) today | ago <- [1, 2, 4]]
    streakOf today days `shouldBe` 2
    streakOf today (Set.insert today days) `shouldBe` 3
    streakOf today Set.empty `shouldBe` 0
