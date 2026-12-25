module Lainbit.Mobile.Keeper
  ( copying
  , landed
  ) where

import Control.Exception (IOException, try)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Time.LocalTime
  ( LocalTime (..)
  , TimeOfDay (..)
  , ZonedTime (..)
  , getZonedTime
  , zonedTimeToUTC
  )
import Lainbit.Archive (Flaw (..))
import Lainbit.Backup (Trouble (..), bringBack, snapshot)
import Lainbit.Calendar (nameOf)
import Lainbit.Mobile.Copying
import Lainbit.Mobile.Copying qualified as Copying
import Lainbit.Mobile.Footsteps (keepCopying, load)
import Lainbit.Mobile.Model
import Lainbit.Store (exclusively)
import Native.Runtime (Device (bring, export, remind))
import System.Directory (removeFile)

copying :: Device -> Step -> Model -> IO Model
copying device step model = case step of
  Save -> case model.store of
    Nothing -> pure model
    Just store -> do
      now <- zonedTimeToLocalTime <$> getZonedTime
      written <- try (exclusively store (snapshot store now) >>= LBS.writeFile (leaving model))
      case written of
        Left (_ :: IOException) -> telling Unsaved
        Right () -> model <$ device.export (leaving model) (nameOn (localDay now))
  Bring -> model <$ device.bring (coming model)
  Later -> keepCopying model {copies = snoozed model.today model.copies}
  At hour -> pure model {copies = model.copies {Copying.hour = hour}, choosing = Nothing}
  Forget -> keepCopying model {copies = model.copies {reminder = Nothing}}
  Remind -> do
    now <- getZonedTime
    let start = now {zonedTimeToLocalTime = LocalTime model.today (TimeOfDay model.copies.hour 0 0)}
    isAdded <-
      device.remind
        "Revisar no lainbit"
        "Seus cartões estão esperando."
        (round (utcTimeToPOSIXSeconds (zonedTimeToUTC start) * 1000))
    if isAdded
      then keepCopying model {copies = model.copies {reminder = Just model.copies.hour}}
      else pure model
  where
    telling outcome = pure model {copies = model.copies {outcome = Just outcome}}

landed :: Device -> FilePath -> Bool -> Model -> IO Model
landed device path isWhole model
  | path == leaving model = do
      discard
      now <- zonedTimeToLocalTime <$> getZonedTime
      let time = T.pack (formatTime defaultTimeLocale "%H:%M" now)
          name = nameOn (localDay now)
      if isWhole
        then
          keepCopying
            model {copies = model.copies {latest = Just (localDay now, time), outcome = Just (Saved name)}}
        else told Unsaved model
  | path == coming model
  , Just store <- model.store = do
      brought <-
        if isWhole then BS.readFile path >>= bringBack store else pure (Left (Damaged Broken))
      discard
      case brought of
        Left trouble -> told (Refused (explained trouble)) model
        Right () -> do
          loaded <- load device
          told Brought loaded {window = model.window, choosing = Just (Customization Own)}
  | otherwise = pure model
  where
    told outcome now = pure now {copies = now.copies {outcome = Just outcome}}
    discard = try (removeFile path) >>= either (\(_ :: IOException) -> pure ()) pure

leaving, coming :: Model -> FilePath
leaving model = model.folder <> "/copia.zip"
coming model = model.folder <> "/trazida.zip"

nameOn :: Day -> Text
nameOn day = "lainbit-" <> nameOf day <> ".zip"

explained :: Trouble -> Text
explained = \case
  Foreign -> "Esse arquivo não é uma cópia do lainbit."
  Damaged Broken ->
    "Esse arquivo veio incompleto ou estragado. Suas notas daqui continuam como estavam."
  Damaged Locked ->
    "Esse .zip tem senha. Abra você e escolha o arquivo copia-completa.json que está dentro dele."
  Damaged Compressed ->
    "Não deu para abrir esse .zip. Abra você e escolha o arquivo copia-completa.json que está dentro dele."
