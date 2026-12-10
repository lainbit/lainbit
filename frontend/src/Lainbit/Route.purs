module Lainbit.Route
  ( Route(..)
  , Corner(..)
  , parse
  , href
  , opening
  , navigate
  , listen
  , onShiftOpen
  , encodeSegment
  , todayIso
  ) where

import Prelude

import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), split)
import Effect (Effect)
import Lainbit.Types (Course(..))

data Route
  = Journal
  | Library
  | Graph
  | Trail Course
  | Topic String
  | Progress
  | Review
  | Page String
  | Exam Corner

derive instance Eq Route

data Corner = Today | Week | Subjects | Essays | EssayOn String | Mocks | Setup

derive instance Eq Corner

foreign import encodeSegment :: String -> String
foreign import decodeSegment :: String -> String
foreign import currentHash :: Effect String
foreign import setHash :: String -> Effect Unit
foreign import onHashChange :: Effect Unit -> Effect (Effect Unit)
foreign import onShiftClick :: (String -> Effect Unit) -> Effect (Effect Unit)

foreign import todayIso :: Effect String

parse :: String -> Route
parse hash = case split (Pattern "/") hash of
  [ "#", "notas" ] -> Library
  [ "#", "mapa" ] -> Graph
  [ "#", "trilha", "enem" ] -> Trail Enem
  [ "#", "trilha", _ ] -> Trail Computing
  [ "#", "assunto", slug ] -> Topic (decodeSegment slug)
  [ "#", "revisao" ] -> Review
  [ "#", "progresso" ] -> Progress
  [ "#", "pagina", name ] | name /= "" -> Page (decodeSegment name)
  [ "#", "vestibular" ] -> Exam Today
  [ "#", "vestibular", "semana" ] -> Exam Week
  [ "#", "vestibular", "materias" ] -> Exam Subjects
  [ "#", "vestibular", "redacao" ] -> Exam Essays
  [ "#", "vestibular", "redacao", id ] -> Exam (EssayOn (decodeSegment id))
  [ "#", "vestibular", "simulados" ] -> Exam Mocks
  [ "#", "vestibular", "ajustes" ] -> Exam Setup
  _ -> Journal

href :: Route -> String
href = case _ of
  Journal -> "#/"
  Library -> "#/notas"
  Graph -> "#/mapa"
  Trail Computing -> "#/trilha/computacao"
  Trail Enem -> "#/trilha/enem"
  Topic slug -> "#/assunto/" <> encodeSegment slug
  Review -> "#/revisao"
  Progress -> "#/progresso"
  Page name -> "#/pagina/" <> encodeSegment name
  Exam corner -> "#/vestibular" <> case corner of
    Today -> ""
    Week -> "/semana"
    Subjects -> "/materias"
    Essays -> "/redacao"
    EssayOn id -> "/redacao/" <> encodeSegment id
    Mocks -> "/simulados"
    Setup -> "/ajustes"

current :: Effect Route
current = parse <$> currentHash

opening :: Route -> Effect Route
opening start = do
  hash <- currentHash
  if hash == "" then navigate start $> start else current

navigate :: Route -> Effect Unit
navigate = setHash <<< href

listen :: (Route -> Effect Unit) -> Effect (Effect Unit)
listen onRoute = onHashChange (current >>= onRoute)

onShiftOpen :: (String -> Effect Unit) -> Effect (Effect Unit)
onShiftOpen open = onShiftClick \hash -> for_ (pageOf (parse hash)) open
  where
  pageOf = case _ of
    Page name -> Just name
    _ -> Nothing
