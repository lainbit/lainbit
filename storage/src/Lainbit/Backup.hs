module Lainbit.Backup
  ( snapshot
  , bringBack
  , Trouble (..)
  ) where

import Control.Monad (foldM_, forM, unless)
import Data.Aeson
  ( FromJSON (..)
  , Value (Null)
  , eitherDecodeStrict
  , encode
  , object
  , withObject
  , (.!=)
  , (.:)
  , (.:?)
  , (.=)
  )
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Calendar (Day)
import Data.Time.LocalTime (LocalTime (..))
import Lainbit.Archive (Entry (..), Flaw, isArchive, pack, unpack)
import Lainbit.Archive qualified as Archive
import Lainbit.Exam (Plan (..), blank)
import Lainbit.Notes (Page (..), PageName, nameKey)
import Lainbit.Outline (Block (..), normalize)
import Lainbit.Progress (Progress, emptyProgress)
import Lainbit.Questions (Answers)
import Lainbit.Readable (datedIn, readable)
import Lainbit.Reunion qualified as Reunion
import Lainbit.Store
import Text.Read (readMaybe)

data Trouble = Foreign | Damaged Flaw
  deriving stock (Show, Eq)

data Copy = Copy
  { pages :: [Page]
  , progress :: Progress
  , exam :: Plan
  , answers :: Answers
  , keeps :: Map FilePath Text
  }

instance FromJSON Copy where
  parseJSON = withObject "Copy" $ \saved -> do
    format <- saved .: "format"
    unless (format == formatName) (fail "another format")
    pages <- saved .: "pages" >>= mapM pageOf
    progress <- saved .:? "progress" .!= emptyProgress
    phone <- saved .:? "phone" .!= mempty
    exam <- phone .:? "exam" .!= blank
    answers <- phone .:? "answers" .!= Map.empty
    keeps <- phone .:? "keeps" .!= Map.empty
    pure Copy {pages, progress, exam, answers, keeps}
    where
      pageOf = withObject "Page" $ \page -> Page <$> page .: "name" <*> page .: "blocks"

formatName :: Text
formatName = "lainbit-1"

fullCopy :: Text
fullCopy = "copia-completa.json"

snapshot :: Store -> LocalTime -> IO LBS.ByteString
snapshot store now = do
  pages <- loadPages store
  progress <- loadProgress store
  exam <- loadExam store
  answers <- loadAnswers store
  names <- filter (`notElem` passing) <$> keepsakes store
  keeps <- Map.fromList <$> forM names (\name -> (name,) <$> loadKeepsake store name)
  media <- concat <$> mapM (mediaIn store) [minBound .. maxBound]
  let whole =
        object
          [ "format" .= formatName
          , "pages" .= [object ["name" .= page.name, "blocks" .= page.blocks] | page <- pages]
          , "progress" .= progress
          , "exam" .= Null
          , "lessons" .= object []
          , "answers" .= object []
          , "phone" .= object ["exam" .= exam, "answers" .= answers, "keeps" .= keeps]
          ]
  pure . pack now $
    [Entry "LEIA-ME.txt" (encodeUtf8 (guide (localDay now)))]
      <> [Entry path (encodeUtf8 text) | (path, text) <- readable pages exam.essays]
      <> media
      <> [Entry fullCopy (LBS.toStrict (encode whole))]

passing :: [FilePath]
passing = ["clock.txt", "copy.txt", "greeted.txt"]

mediaIn :: Store -> Media -> IO [Entry]
mediaIn store media = do
  names <- mediaNames store media
  forM names $ \name ->
    Entry (prefixOf media <> name <> endingOf media) <$> BS.readFile (mediaPath store media name)

prefixOf :: Media -> Text
prefixOf = \case
  Pictures -> "Fotos/"
  Sounds -> "Gravações/"

endingOf :: Media -> Text
endingOf = \case
  Pictures -> ".webp"
  Sounds -> ".m4a"

bringBack :: Store -> ByteString -> IO (Either Trouble ())
bringBack store file = traverse restore (opened file)
  where
    restore (copy, media) = exclusively store $ do
      names <- pageNames store
      foldM_ (bringPage store) (Map.fromList [(nameKey name, name) | name <- names]) copy.pages
      loadProgress store >>= saveProgress store . (`Reunion.progressOf` copy.progress)
      loadExam store >>= saveExam store . (`Reunion.planOf` copy.exam)
      loadAnswers store >>= saveAnswers store . (`Reunion.answersOf` copy.answers)
      own <- keepsakes store
      mapM_ (uncurry (bringKeep store own)) (Map.toList copy.keeps)
      mapM_ (bringMedia store) media

opened :: ByteString -> Either Trouble (Copy, [(Text, ByteString)])
opened file
  | isArchive file = do
      entries <- maybe (Left (Damaged Archive.Broken)) Right (unpack file)
      (_, found) <- maybe (Left Foreign) Right (find ((== fullCopy) . leafOf . fst) entries)
      content <- first Damaged found
      copy <- decoded content
      pure (copy, [(path, one) | (path, Right one) <- entries])
  | otherwise = (,[]) <$> decoded file
  where
    decoded = first (const Foreign) . eitherDecodeStrict
    leafOf = last . T.splitOn "/"

bringPage :: Store -> Map Text PageName -> Page -> IO (Map Text PageName)
bringPage store names page = beside (page.name : [copyName number | number <- [1 :: Int ..]])
  where
    blocks = normalize page.blocks
    copyName number = page.name <> " (da cópia" <> (if number == 1 then "" else " " <> T.pack (show number)) <> ")"
    beside = \case
      candidate : others -> do
        let name = fitting candidate
        case Map.lookup (nameKey name) names of
          Nothing -> written name
          Just taken -> do
            own <- loadPage store taken
            if own.blocks == blocks
              then pure names
              else
                if all (T.null . T.strip . (.text)) own.blocks
                  then written taken
                  else beside others
      [] -> pure names
    written name = Map.insert (nameKey name) name names <$ savePage store name blocks

fitting :: PageName -> PageName
fitting name =
  fromMaybe
    "Sem nome"
    (find validName (takeWhile (not . T.null) (iterate (T.dropEnd 1) (T.strip name))))

bringKeep :: Store -> [FilePath] -> FilePath -> Text -> IO ()
bringKeep store own name content
  | name `notElem` known = pure ()
  | name `notElem` own = saveKeepsake store name content
  | name `elem` lists = do
      mine <- loadKeepsake store name
      mapM_ (saveKeepsake store name) (joined mine content)
  | otherwise = pure ()
  where
    joined mine theirs = do
      here <- readMaybe (T.unpack mine) :: Maybe (Map Text Double)
      there <- readMaybe (T.unpack theirs)
      pure (T.pack (show (Map.union here there)))
    lists = ["sounds.txt"]
    known =
      lists
        <> [ "body.txt"
           , "careers.txt"
           , "facts.txt"
           , "language.txt"
           , "lectures.txt"
           , "mobile.txt"
           , "pages.txt"
           , "practice.txt"
           , "settings.txt"
           , "studies.txt"
           , "tip.txt"
           ]

bringMedia :: Store -> (Text, ByteString) -> IO ()
bringMedia store (path, content) =
  mapM_ keep $
    listToMaybe
      [ mediaPath store media name
      | media <- [minBound .. maxBound]
      , Just name <- [T.stripPrefix (prefixOf media) path >>= T.stripSuffix (endingOf media)]
      , T.all (`elem` (['0' .. '9'] <> ['a' .. 'z'])) name
      , not (T.null name)
      ]
  where
    keep place = do
      isThere <- isSaved place
      unless isThere (BS.writeFile place content)

guide :: Day -> Text
guide day =
  "\xfeff"
    <> T.intercalate
      "\r\n"
      [ "SUAS NOTAS DO LAINBIT"
      , "Cópia salva em " <> datedIn day <> "."
      , ""
      , "O QUE TEM AQUI"
      , "Páginas: suas páginas, uma em cada arquivo."
      , "Diário: um arquivo para cada dia."
      , "Redações: seus textos, se você escreveu algum."
      , "Fotos e Gravações: o que você guardou nas notas."
      , fullCopy <> ": tudo junto, para trazer de volta ao lainbit."
      , ""
      , "PARA LER"
      , "Os arquivos terminados em .md são texto comum. Abra com o Bloco de Notas ou outro editor de texto."
      , "Eles também abrem no Obsidian e no Logseq: escolha esta pasta lá dentro."
      , ""
      , "PARA TRAZER DE VOLTA"
      , "1. Abra o lainbit."
      , "2. Toque em Personalizar e depois em Notas."
      , "3. Escolha Trazer de uma cópia e aponte para este arquivo .zip."
      , "Nada do que já estiver lá é apagado."
      , ""
      , "Mudar um arquivo .md aqui não muda o que está no lainbit."
      , "Guarde esta cópia em mais de um lugar, como um pendrive ou seu e-mail."
      , ""
      ]
