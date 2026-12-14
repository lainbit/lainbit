module Lainbit.Copy.Save (Latest, latest, save) where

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
import Effect.Timer (setTimeout)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Browser (Thing, call, get, make, page, run, set, thing)
import Lainbit.Copy.Bytes as Bytes
import Lainbit.Copy.Files (File, Note, files)
import Lainbit.Copy.Keeps as Keeps
import Lainbit.Copy.Storage as Storage
import Lainbit.Copy.Zip (Stamp)
import Lainbit.Copy.Zip as Zip
import Lainbit.Device as Device
import Lainbit.Dom (store, stored)
import Lainbit.Exam (Plan)

type Latest = { day :: String, time :: String }

latest :: Effect (Maybe Latest)
latest = do
  saved <- stored storageKey
  pure (saved >>= \text -> hush (parseJson text >>= decodeJson))

save :: Effect { file :: String, at :: Latest }
save = do
  stamp <- now
  kept <- Keeps.pick <$> Storage.contents
  text <- Device.backup
  source <- orFail (hush (parseJson text))
  notes <- orFail (read "pages" source :: Maybe (Array Note))
  let
    at = { day: dayOf stamp, time: padded stamp.hour <> ":" <> padded stamp.minute }
    file = "lainbit-" <> at.day <> ".zip"
    essays = maybe [] _.essays (read "exam" source :: Maybe Plan)
    backup = withKeeps kept source
  zip <- packed stamp (files at.day { notes, essays, backup })
  download file zip
  void (try (store storageKey (stringify (encodeJson at))))
  pure { file, at }
  where
  orFail :: forall a. Maybe a -> Effect a
  orFail = maybe (throwError unreadable) pure

  unreadable = error "Não deu para montar a cópia. Recarregue a página e tente de novo."

withKeeps :: Object String -> Json -> String
withKeeps keeps source = stringify (maybe source (fromObject <<< withField) (toObject source))
  where
  withField = Object.insert Storage.keepsKey (encodeJson (map fromString keeps))

read :: forall a. DecodeJson a => String -> Json -> Maybe a
read key source = toObject source >>= Object.lookup key >>= decodeJson >>> hush

packed :: Stamp -> Array File -> Effect Thing
packed stamp all = do
  encoder <- make "TextEncoder" []
  parts <- for all \{ path, text } -> do
    content <- call "encode" [ thing text ] encoder
    size <- get "length" content
    crc <- Bytes.checksum content
    let entry = { path, size, crc }
    opening <- Bytes.fromNumbers (Zip.header stamp entry)
    pure { entry, pieces: [ opening, content ] }
  closing <- Bytes.fromNumbers (Zip.closing stamp (map _.entry parts))
  let pieces = Array.concatMap _.pieces parts <> [ closing ]
  make "Blob" [ thing pieces, thing { type: "application/zip" } ]

download :: String -> Thing -> Effect Unit
download name content = do
  addresses <- get "URL" page
  address <- call "createObjectURL" [ content ] addresses
  link <- get "document" page >>= call "createElement" [ thing "a" ]
  set "href" (address :: String) link
  set "download" name link
  run "click" [] link
  void (setTimeout 60000 (run "revokeObjectURL" [ thing address ] addresses))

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

storageKey :: String
storageKey = "lainbit.copied"
