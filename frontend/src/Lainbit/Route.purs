module Lainbit.Route
  ( Route(..)
  , Corner(..)
  , parse
  , href
  , addressOf
  , opening
  , navigate
  , setHash
  , listen
  , onHashChange
  , onShiftOpen
  , encodeSegment
  , decodeSegment
  , todayIso
  ) where

import Prelude

import Data.Foldable (for_)
import Data.Int as Int
import Data.JSDate as JSDate
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), joinWith, length, split)
import Effect (Effect)
import Lainbit.Dom.Element (nearest)
import Lainbit.Dom.Event (isShifted, onWindow, onWindowFirst, prevent, stop, target)
import Lainbit.Global (decodeComponent, encodeComponent)
import Lainbit.Language (isBrazilian)
import Web.DOM.Element as Element
import Web.HTML (window)
import Web.HTML.Location as Location
import Web.HTML.Window as Window

data Route
  = Journal
  | Library
  | Graph
  | Path
  | Trail String
  | Careers String
  | Drills String
  | Projects
  | Topic String
  | Room { slug :: String, video :: String }
  | Overview
  | Welcome
  | Review
  | Page String
  | Shared String
  | Exam Corner
  | Facts
  | Together String

derive instance Eq Route

data Corner = Today | Week | Subjects | Essays | EssayOn String | Mocks | Sitting String | Sisu | Dates | Anatomy | Questions String | Setup

derive instance Eq Corner

encodeSegment :: String -> String
encodeSegment = encodeComponent

decodeSegment :: String -> String
decodeSegment = decodeComponent

currentHash :: Effect String
currentHash = window >>= Window.location >>= Location.hash

setHash :: String -> Effect Unit
setHash hash = window >>= Window.location >>= Location.setHash hash

onHashChange :: Effect Unit -> Effect (Effect Unit)
onHashChange effect = onWindow "hashchange" (const effect)

onShiftClick :: (String -> Effect Unit) -> Effect (Effect Unit)
onShiftClick open = onWindowFirst "click" \event -> do
  shifted <- isShifted event
  clicked <- target event
  when shifted $ for_ clicked \element -> do
    link <- nearest "a[href^=\"#/pagina/\"]" element
    for_ link \found -> do
      prevent event
      stop event
      address <- Element.getAttribute "href" found
      for_ address open

todayIso :: Effect String
todayIso = do
  today <- JSDate.now
  year <- JSDate.getFullYear today
  month <- JSDate.getMonth today
  day <- JSDate.getDate today
  pure (joinWith "-" (map padded [ year, month + 1.0, day ]))
  where
  padded number = let text = show (Int.floor number) in if length text == 1 then "0" <> text else text

parse :: String -> Route
parse hash = case split (Pattern "/") hash of
  [ "#", "notas" ] -> Library
  [ "#", "mapa" ] -> Graph
  [ "#", "trilha", "enem" ] -> Exam Subjects
  [ "#", "computacao" ] -> Path
  [ "#", "computacao", "projetos" ] -> Projects
  [ "#", "trilha" ] -> Trail ""
  [ "#", "trilha", track ] -> Trail track
  [ "#", "concursos" ] -> Careers ""
  [ "#", "concursos", "questoes" ] -> Drills ""
  [ "#", "concursos", "questoes", slug ] -> Drills (decodeSegment slug)
  [ "#", "concursos", track ] -> Careers track
  [ "#", "assunto", slug ] -> Topic (decodeSegment slug)
  [ "#", "aula", video ] -> Room { slug: "", video: decodeSegment video }
  [ "#", "aula", slug, video ] -> Room { slug: decodeSegment slug, video: decodeSegment video }
  [ "#", "revisao" ] -> Review
  [ "#", "contas" ] -> Facts
  [ "#", "grupo" ] -> Together ""
  [ "#", "grupo", code ] -> Together (decodeSegment code)
  [ "#", "comecar" ] -> Welcome
  [ "#", "panorama" ] -> Overview
  [ "#", "progresso" ] -> Overview
  [ "#", "pagina", name ] | name /= "" -> Page (decodeSegment name)
  [ "#", "compartilhada", code ] | code /= "" -> Shared code
  [ "#", "vestibular" ] -> Exam Today
  [ "#", "vestibular", "semana" ] -> Exam Week
  [ "#", "vestibular", "materias" ] -> Exam Subjects
  [ "#", "vestibular", "redacao" ] -> Exam Essays
  [ "#", "vestibular", "redacao", id ] -> Exam (EssayOn (decodeSegment id))
  [ "#", "vestibular", "simulados" ] -> Exam Mocks
  [ "#", "vestibular", "prova" ] -> Exam (Sitting "")
  [ "#", "vestibular", "prova", id ] -> Exam (Sitting (decodeSegment id))
  [ "#", "vestibular", "sisu" ] -> Exam Sisu
  [ "#", "vestibular", "anatomia" ] -> Exam Anatomy
  [ "#", "vestibular", "datas" ] -> Exam Dates
  [ "#", "vestibular", "questoes" ] -> Exam (Questions "")
  [ "#", "vestibular", "questoes", slug ] -> Exam (Questions (decodeSegment slug))
  [ "#", "vestibular", "ajustes" ] -> Exam Setup
  _ -> Journal

href :: Route -> String
href = case _ of
  Journal -> "#/"
  Library -> "#/notas"
  Graph -> "#/mapa"
  Path -> "#/computacao"
  Projects -> "#/computacao/projetos"
  Trail "" -> "#/trilha"
  Trail track -> "#/trilha/" <> track
  Careers "" -> "#/concursos"
  Drills "" -> "#/concursos/questoes"
  Drills slug -> "#/concursos/questoes/" <> encodeSegment slug
  Careers track -> "#/concursos/" <> track
  Topic slug -> "#/assunto/" <> encodeSegment slug
  Room { slug: "", video } -> "#/aula/" <> encodeSegment video
  Room { slug, video } -> "#/aula/" <> encodeSegment slug <> "/" <> encodeSegment video
  Review -> "#/revisao"
  Facts -> "#/contas"
  Together "" -> "#/grupo"
  Together code -> "#/grupo/" <> encodeSegment code
  Overview -> "#/panorama"
  Welcome -> "#/comecar"
  Page name -> "#/pagina/" <> encodeSegment name
  Shared code -> "#/compartilhada/" <> code
  Exam corner -> "#/vestibular" <> case corner of
    Today -> ""
    Week -> "/semana"
    Subjects -> "/materias"
    Essays -> "/redacao"
    EssayOn id -> "/redacao/" <> encodeSegment id
    Mocks -> "/simulados"
    Sitting "" -> "/prova"
    Sitting id -> "/prova/" <> encodeSegment id
    Sisu -> "/sisu"
    Anatomy -> "/anatomia"
    Dates -> "/datas"
    Questions "" -> "/questoes"
    Questions slug -> "/questoes/" <> encodeSegment slug
    Setup -> "/ajustes"

addressOf :: Route -> Effect String
addressOf route = do
  location <- window >>= Window.location
  origin <- Location.origin location
  path <- Location.pathname location
  pure (origin <> path <> href route)

current :: Effect Route
current = reachable <<< parse <$> currentHash
  where
  reachable = case _ of
    Exam _ | not isBrazilian -> Journal
    Welcome | not isBrazilian -> Journal
    route -> route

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
