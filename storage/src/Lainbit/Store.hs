module Lainbit.Store
  ( Store
  , openStore
  , exclusively
  , validName
  , pageNames
  , loadPage
  , loadPages
  , savePage
  , renamePage
  , trashPage
  , loadProgress
  , saveProgress
  , loadExam
  , saveExam
  , loadAnswers
  , saveAnswers
  , Media (..)
  , mediaNames
  , mediaPath
  , isSaved
  , keepsakes
  , loadKeepsake
  , saveKeepsake
  ) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Monad (when)
import Data.Aeson (FromJSON, eitherDecodeStrict, encode)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Char (chr, digitToInt, isAlphaNum, isHexDigit, ord)
import Data.List (find, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Lainbit.Exam (Plan, blank)
import Lainbit.Notes (Page (..), PageName, isJournal, nameKey, sameName)
import Lainbit.Outline (Block, parse, render)
import Lainbit.Progress (Progress, emptyProgress)
import Lainbit.Questions (Answers)
import Numeric (showHex)
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , getFileSize
  , listDirectory
  , renameFile
  )
import System.FilePath (dropExtension, takeDirectory, takeExtension, takeFileName, (<.>), (</>))

data Store = Store
  { root :: FilePath
  , lock :: MVar ()
  }

openStore :: FilePath -> IO Store
openStore path = do
  mapM_
    (createDirectoryIfMissing True . (path </>))
    ["pages", "journals", "trash", "pictures", "sounds"]
  Store path <$> newMVar ()

exclusively :: Store -> IO a -> IO a
exclusively store = withMVar store.lock . const

validName :: PageName -> Bool
validName name =
  not (T.null (T.strip name))
    && T.strip name == name
    && BS.length (encodeUtf8 (T.pack (encodeName name))) <= 240

pageNames :: Store -> IO [PageName]
pageNames store = sortOn nameKey . concat <$> mapM names ["journals", "pages"]
  where
    names dir = do
      files <- listDirectory (store.root </> dir)
      pure [decodeName (dropExtension f) | f <- files, takeExtension f == ".md"]

loadPage :: Store -> PageName -> IO Page
loadPage store requested = existingName store requested >>= readPage store

loadPages :: Store -> IO [Page]
loadPages store = pageNames store >>= mapM (readPage store)

readPage :: Store -> PageName -> IO Page
readPage store name = do
  exists <- doesFileExist path
  content <- if exists then parse . decodeUtf8With lenientDecode <$> BS.readFile path else pure []
  pure Page {name = name, blocks = content}
  where
    path = pagePath store name

savePage :: Store -> PageName -> [Block] -> IO PageName
savePage store requested blocks = do
  name <- existingName store requested
  writeAtomically (pagePath store name) (encodeUtf8 (render blocks))
  pure name

renamePage :: Store -> PageName -> PageName -> IO ()
renamePage store old new = renameFile (pagePath store old) (pagePath store new)

trashPage :: Store -> PageName -> IO ()
trashPage store requested = do
  name <- existingName store requested
  exists <- doesFileExist (pagePath store name)
  when exists $ do
    stamp <- formatTime defaultTimeLocale "%Y%m%d%H%M%S%q" <$> getCurrentTime
    renameFile
      (pagePath store name)
      (store.root </> "trash" </> stamp <> "-" <> takeFileName (pagePath store name))

existingName :: Store -> PageName -> IO PageName
existingName store requested =
  fromMaybe requested . find (sameName requested) <$> pageNames store

pagePath :: Store -> PageName -> FilePath
pagePath store name = store.root </> dir </> encodeName name <.> "md"
  where
    dir = if isJournal name then "journals" else "pages"

encodeName :: PageName -> FilePath
encodeName = concatMap encodeChar . T.unpack
  where
    encodeChar c
      | isAlphaNum c || c `elem` (" -_" :: String) || ord c > 0xff = [c]
      | otherwise = '%' : pad (showHex (ord c) "")
    pad hex = replicate (2 - length hex) '0' <> hex

decodeName :: FilePath -> PageName
decodeName = T.pack . go
  where
    go ('%' : a : b : rest)
      | isHexDigit a && isHexDigit b = chr (16 * digitToInt a + digitToInt b) : go rest
    go (c : rest) = c : go rest
    go [] = []

loadProgress :: Store -> IO Progress
loadProgress store = do
  exists <- doesFileExist path
  if exists
    then either corrupted pure . eitherDecodeStrict =<< BS.readFile path
    else pure emptyProgress
  where
    path = progressPath store
    corrupted e = ioError (userError (path <> " não pôde ser lido: " <> e))

saveProgress :: Store -> Progress -> IO ()
saveProgress store progress = do
  keepEaseProgress store
  writeAtomically (progressPath store) (LBS.toStrict (encode progress))

loadExam :: Store -> IO Plan
loadExam = salvaged blank . examPath

saveExam :: Store -> Plan -> IO ()
saveExam store = writeAtomically (examPath store) . LBS.toStrict . encode

loadAnswers :: Store -> IO Answers
loadAnswers = salvaged Map.empty . answersPath

saveAnswers :: Store -> Answers -> IO ()
saveAnswers store = writeAtomically (answersPath store) . LBS.toStrict . encode

answersPath :: Store -> FilePath
answersPath store = store.root </> "answers.json"

data Media = Pictures | Sounds
  deriving stock (Show, Eq, Enum, Bounded)

mediaNames :: Store -> Media -> IO [Text]
mediaNames store media = do
  files <- listDirectory (takeDirectory (mediaPath store media ""))
  pure [T.pack (dropExtension file) | file <- files, takeExtension file == "." <> extensionOf media]

mediaPath :: Store -> Media -> Text -> FilePath
mediaPath store media name = store.root </> folder </> T.unpack name <.> extensionOf media
  where
    folder = case media of
      Pictures -> "pictures"
      Sounds -> "sounds"

extensionOf :: Media -> String
extensionOf = \case
  Pictures -> "webp"
  Sounds -> "m4a"

keepsakes :: Store -> IO [FilePath]
keepsakes store = filter ((== ".txt") . takeExtension) <$> listDirectory store.root

loadKeepsake :: Store -> FilePath -> IO Text
loadKeepsake store name = decodeUtf8With lenientDecode <$> BS.readFile (store.root </> name)

saveKeepsake :: Store -> FilePath -> Text -> IO ()
saveKeepsake store name = writeAtomically (store.root </> name) . encodeUtf8

isSaved :: FilePath -> IO Bool
isSaved path = do
  exists <- doesFileExist path
  if exists then (> 0) <$> getFileSize path else pure False

salvaged :: FromJSON a => a -> FilePath -> IO a
salvaged usual path = do
  exists <- doesFileExist path
  if exists
    then
      either (const (usual <$ renameFile path (path <> ".unread"))) pure . eitherDecodeStrict
        =<< BS.readFile path
    else pure usual

examPath :: Store -> FilePath
examPath store = store.root </> "exam.json"

keepEaseProgress :: Store -> IO ()
keepEaseProgress store = do
  exists <- doesFileExist path
  when exists $ do
    saved <- BS.readFile path
    when ("\"ease\"" `BS.isInfixOf` saved) $
      BS.writeFile (store.root </> "progress-before-fsrs.json") saved
  where
    path = progressPath store

progressPath :: Store -> FilePath
progressPath store = store.root </> "progress.json"

writeAtomically :: FilePath -> BS.ByteString -> IO ()
writeAtomically path content = do
  BS.writeFile temporary content
  renameFile temporary path
  where
    temporary = path <> ".tmp"
