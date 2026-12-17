module Lainbit.Copy.Save (Latest, latest, save, snapshot) where

import Prelude

import Control.Monad.Error.Class (throwError)
import Data.Argonaut.Core (Json, fromObject, fromString, stringify, toObject)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, parseJson)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Either (hush)
import Data.Int as Int
import Data.JSDate as JSDate
import Data.Maybe (Maybe, maybe)
import Data.String (joinWith)
import Data.Traversable (for)
import Effect (Effect)
import Effect.Exception (error, try)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Copy.Bytes as Copy
import Lainbit.Copy.Files (File, Note, files)
import Lainbit.Copy.Keeps as Keeps
import Lainbit.Copy.Storage as Storage
import Lainbit.Copy.Zip (Stamp)
import Lainbit.Copy.Zip as Zip
import Lainbit.Device as Device
import Lainbit.Dom.Bytes as Bytes
import Lainbit.Dom.Files (download)
import Web.File.Blob (Blob)
import Lainbit.Storage (Key)
import Lainbit.Storage as Store
import Lainbit.Exam (Plan)
import Lainbit.Words.Copy (words)

type Latest = { day :: String, time :: String }

latest :: Effect (Maybe Latest)
latest = Store.read storageKey

save :: Effect { file :: String, at :: Latest }
save = do
  stamp <- now
  let
    at = { day: dayOf stamp, time: padded stamp.hour <> ":" <> padded stamp.minute }
    file = "lainbit-" <> at.day <> ".zip"
  zip <- packed stamp =<< snapshot at.day
  download file zip
  void (try (Store.write storageKey at))
  pure { file, at }

snapshot :: String -> Effect (Array File)
snapshot day = do
  kept <- Keeps.pick <$> Storage.contents
  text <- Device.backup
  source <- orFail (hush (parseJson text))
  notes <- orFail (read "pages" source :: Maybe (Array Note))
  let
    essays = maybe [] _.essays (read "exam" source :: Maybe Plan)
    backup = withKeeps kept source
  pure (files day { notes, essays, backup })
  where
  orFail :: forall a. Maybe a -> Effect a
  orFail = maybe (throwError unreadable) pure

  unreadable = error words.unreadable

withKeeps :: Object String -> Json -> String
withKeeps keeps source = stringify (maybe source (fromObject <<< withField) (toObject source))
  where
  withField = Object.insert Storage.keepsKey (encodeJson (map fromString keeps))

read :: forall a. DecodeJson a => String -> Json -> Maybe a
read key source = toObject source >>= Object.lookup key >>= decodeJson >>> hush

packed :: Stamp -> Array File -> Effect Blob
packed stamp all = do
  parts <- for all \{ path, text } -> do
    content <- Bytes.encode text
    size <- Bytes.size content
    crc <- Copy.checksum content
    let entry = { path, size, crc }
    opening <- Bytes.fromNumbers (Zip.header stamp entry)
    pure { entry, pieces: [ opening, content ] }
  closing <- Bytes.fromNumbers (Zip.closing stamp (map _.entry parts))
  let pieces = Array.concatMap _.pieces parts <> [ closing ]
  Bytes.toBlob "application/zip" pieces

now :: Effect Stamp
now = do
  moment <- JSDate.now
  let field part = Int.floor <$> part moment
  year <- field JSDate.getFullYear
  month <- field JSDate.getMonth
  day <- field JSDate.getDate
  hour <- field JSDate.getHours
  minute <- field JSDate.getMinutes
  second <- field JSDate.getSeconds
  pure { year, month: month + 1, day, hour, minute, second }

dayOf :: Stamp -> String
dayOf { year, month, day } = joinWith "-" [ show year, padded month, padded day ]

padded :: Int -> String
padded number = if number < 10 then "0" <> show number else show number

storageKey :: Key Latest
storageKey = Store.key "lainbit.copied"
