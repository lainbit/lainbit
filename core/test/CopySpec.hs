module CopySpec (spec) where

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..))
import Lainbit.Archive
import Lainbit.Board (Board (..))
import Lainbit.Essay (Essay (..), Theme (..))
import Lainbit.Essay qualified as Essay
import Lainbit.Exam qualified as Exam
import Lainbit.Notes (Page (..))
import Lainbit.Outline (Block (..))
import Lainbit.Progress
import Lainbit.Readable
import Lainbit.Reunion
import Test.Hspec

today :: Day
today = fromGregorian 2026 7 1

essay :: Essay
essay =
  Essay
    { number = 1
    , day = today
    , theme = Theme {board = Inep, source = Nothing, title = "Água"}
    , answers = []
    , text = "O país"
    , marks = Map.empty
    , finished = Nothing
    }

spec :: Spec
spec = do
  describe "archives" $ do
    let entries = [Entry "Páginas/Água.md" "# \195\129gua\n", Entry "vazio.txt" ""]
        packed = LBS.toStrict (pack (LocalTime today (TimeOfDay 10 20 30)) entries)
    it "have the usual checksum" $ checksum "123456789" `shouldBe` 0xcbf43926
    it "open into what was packed" $
      unpack packed `shouldBe` Just [(one.path, Right one.content) | one <- entries]
    it "are told by their first letters" $ map isArchive [packed, "{}"] `shouldBe` [True, False]
    it "tell a damaged entry" $ do
      let (start, rest) = BS.breakSubstring "gua\n" packed
      fmap (take 1) (unpack (start <> "gui\n" <> BS.drop 4 rest))
        `shouldBe` Just [("Páginas/Água.md", Left Broken)]
    it "are nothing when cut short" $ unpack (BS.take 40 packed) `shouldBe` Nothing

  describe "readable notes" $ do
    let shown = document id "Notas"
    it "are plain markdown" $
      shown [Block 0 "Oi", Block 1 "TODO ler", Block 2 "tudo", Block 0 "", Block 0 "Fim\ncor:: azul"]
        `shouldBe` "# Notas\n\nOi\n\n- [ ] ler\n    - tudo\n\nFim\n"
    it "mark what cards hide, outside code" $
      shown [Block 0 "A {{célula}} e `{{x}}`"] `shouldBe` "# Notas\n\nA ==célula== e `{{x}}`\n"
    it "live inside the pages above them" $
      map
        fst
        (readable [Page "Bio" [], Page "Célula" [Block 0 "dentro:: [[Bio]]"], Page "2026-07-01" []] [])
        `shouldBe` ["Páginas/Bio.md", "Páginas/Bio/Célula.md", "Diário/2026-07-01.md"]
    it "have names any computer accepts" $
      placed [Wanted ["P"] "a: b?", Wanted ["P"] "A- b", Wanted ["P"] "con", Wanted ["P"] "..."]
        `shouldBe` ["P/a- b.md", "P/A- b (2).md", "P/_con.md", "P/Sem nome.md"]
    it "bring the essays along" $
      readable [] [essay]
        `shouldBe` [("Redações/2026-07-01 Água.md", "# Água\n\nRascunho de 1 de julho de 2026\n\nO país\n")]

  describe "a copy brought back" $ do
    it "never undoes what was learned" $ do
      let mine =
            emptyProgress
              { topics = Map.fromList [("a", TopicProgress (Just Done) (Set.fromList ["x"]))]
              , reviews = 3
              }
          theirs =
            emptyProgress
              { topics = Map.fromList [("a", TopicProgress (Just Studying) (Set.fromList ["y"]))]
              , reviews = 1
              }
          both = progressOf mine theirs
      both.topics `shouldBe` Map.fromList [("a", TopicProgress (Just Done) (Set.fromList ["x", "y"]))]
      both.reviews `shouldBe` 3
    it "brings a mark that was missing here" $ do
      let theirs = emptyProgress {topics = Map.fromList [("a", TopicProgress (Just Studying) Set.empty)]}
      progressOf emptyProgress theirs `shouldBe` theirs
    it "keeps the longer of two drafts" $ do
      let plan text = Exam.blank {Exam.essays = [essay {Essay.text = text}]}
          texts own copy = [one.text | one <- (planOf (plan own) (plan copy)).essays]
      texts "O país" "O país seco" `shouldBe` ["O país seco"]
      texts "O país seco" "O país" `shouldBe` ["O país seco"]
      texts "Outro" "O país" `shouldBe` ["Outro", "O país"]
    it "changes nothing the second time" $ do
      let own = Exam.blank {Exam.started = Just today, Exam.essays = [essay]}
          copy = Exam.blank {Exam.essays = [essay {Essay.text = "Outro"}]}
      planOf (planOf own copy) copy `shouldBe` planOf own copy
