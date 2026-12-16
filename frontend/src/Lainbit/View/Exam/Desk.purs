module Lainbit.View.Exam.Desk
  ( Desk
  , Face
  , faceOf
  , tick
  , counted
  , hourChoice
  , strip
  , topicNamed
  , trackName
  , pending
  , waitOf
  , andList
  , answeredDrill
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (joinWith)
import Effect (Effect)
import Lainbit.Art (art)
import Lainbit.Exam (Item, Kind(..), Origin(..), Plan, drill, duration, isDone, isFinished, remember, takeBack)
import Lainbit.Exam.Days (Day, fromIso, toIso, weekdayName)
import Lainbit.Exam.Questions (Question)
import Lainbit.Look as Look
import Lainbit.Memory as Memory
import Lainbit.Route (Corner(..), Route(..), href)
import Lainbit.Stage as Stage
import Lainbit.Focus (Focus)
import Lainbit.Types (Topic, TopicUpdate, Track)
import Lainbit.View.Select (Align(..), select)
import Foreign.Object as Object
import React.Basic (JSX)
import React.Basic.DOM as R

type Desk =
  { plan :: Plan
  , day :: Day
  , topics :: Array Topic
  , catalog :: Array Topic
  , tracks :: Array Track
  , due :: Int
  , revise :: (Plan -> Plan) -> Effect Unit
  , update :: String -> TopicUpdate -> Effect Unit
  , touch :: Effect Unit
  , onError :: String -> Effect Unit
  , onSaved :: Effect Unit
  , focus :: Focus
  , setFocus :: Focus -> Effect Unit
  }

type Face = { look :: Look.Look, title :: String, label :: String, lines :: Array String, target :: Route, act :: String }

topicNamed :: Desk -> String -> Maybe Topic
topicNamed desk slug = Array.find (\topic -> topic.slug == slug) desk.topics

trackName :: Desk -> String -> String
trackName desk track = maybe "" _.name (Array.find (\t -> t.track == track) desk.tracks)

faceOf :: Desk -> Item -> Face
faceOf desk item = case item.kind of
  Study -> { look: Look.track item.track, title: named, label: trackName desk item.track, lines: item.goals, target: Topic item.slug, act: "Começar" }
  Recall -> { look: Look.track item.track, title: named, label: "Revisão", lines: [ recallLine ], target: Topic item.slug, act: "Revisar" }
  Writing -> { look: { tone: "tone-coral", art: art "Writing" }, title: "Redação da semana", label: "Redação", lines: [ "Um tema, uma hora, sem parar." ], target: Exam Essays, act: "Escolher o tema" }
  Rehearsal -> { look: { tone: "tone-orange", art: art "flame" }, title: "Uma prova antiga", label: "Simulado", lines: [ "Com tempo marcado e sem consulta. Depois anote os acertos." ], target: Exam Mocks, act: "Escolher a prova" }
  Practice -> { look: Look.track item.track, title: "Questões de " <> trackName desk item.track, label: "Treino", lines: [ "De provas antigas, refazendo as que errar." ], target: Exam (Questions ""), act: "Achar questões" }
  where
  named = maybe item.slug _.title (topicNamed desk item.slug)
  recallLine = case maybe 0 _.times (Object.lookup item.slug desk.plan.kept) of
    0 -> "Conte o que lembra sem olhar e faça 5 questões fáceis."
    1 -> "Explique em voz alta e faça 5 questões de prova."
    _ -> "Faça 5 questões de prova, misturadas com outro assunto."

answeredDrill :: Desk -> Question -> String -> Plan -> Plan
answeredDrill desk question letter = case Array.find (\topic -> Array.elem topic.slug question.topics) desk.catalog of
  Nothing -> identity
  Just topic -> drill { day: toIso desk.day, track: topic.track, topic: topic.slug, done: 1, right: if letter == question.answer then 1 else 0, origin: Bank }

waitOf :: Desk -> String -> Maybe String
waitOf desk slug = do
  kept <- Object.lookup slug desk.plan.kept
  due <- fromIso kept.due
  pure (if due <= desk.day then "volta hoje" else if due == desk.day + 1 then "volta amanhã" else "volta em " <> Memory.wait (due - desk.day))

pending :: Desk -> Array Item
pending desk = Array.filter (not <<< isDone desk.day desk.plan desk.topics) (maybe [] _.items desk.plan.today)

tick :: Desk -> Int -> Item -> Effect Unit
tick desk index item = do
  unless done (if Array.length (pending desk) == 1 then Stage.shower else Stage.petalsFrom)
  unless (done || item.kind == Study) desk.touch
  case item.kind of
    Study -> maybe (pure unit) study (topicNamed desk item.slug)
    Recall -> desk.revise (if done then takeBack item.slug else remember desk.day item.slug)
    _ -> desk.revise \plan -> plan { today = plan.today <#> \today -> today { items = fromMaybe today.items (Array.modifyAt index (_ { ticked = not done }) today.items) } }
  where
  done = isDone desk.day desk.plan desk.topics item

  study topic =
    let
      marked = map _.text (Array.filter _.done topic.goals)
      without = Array.difference marked item.goals
      after = Array.nub (marked <> item.goals)
      isWhole = Array.length after == Array.length topic.goals || isFinished topic
    in
      desk.update topic.slug
        if done then { mark: if Array.null without then Nothing else Just "Studying", doneGoals: without }
        else { mark: Just (if isWhole then "Done" else "Studying"), doneGoals: after }

counted :: Int -> String -> String -> String
counted count one many = if count == 1 then "1 " <> one else show count <> " " <> many

andList :: Array String -> String
andList names = case Array.unsnoc names of
  Nothing -> ""
  Just { init: [], last } -> last
  Just { init, last } -> joinWith ", " init <> " e " <> last

hourChoice :: Desk -> Int -> (Int -> Effect Unit) -> JSX
hourChoice desk weekday choose = select
  { id: ""
  , className: "hour-choice"
  , label: "Tempo de estudo, " <> weekdayName weekday
  , align: End
  , value: show minutes
  , options: map option (Array.sort (Array.nub (Array.snoc [ 0, 15, 30, 45, 60, 90, 120, 150, 180, 240, 300, 360, 480 ] minutes)))
  , onChange: \value -> maybe (pure unit) choose (Array.find (\other -> show other == value) (Array.range 0 600))
  }
  where
  minutes = fromMaybe 0 (Array.index desk.plan.minutes weekday)
  option value = { value: show value, label: if value == 0 then "Folga" else duration value, hint: "" }

strip :: Corner -> JSX
strip here = R.nav
  { className: "exam-strip"
  , children: map link
      [ { corner: Today, label: "Hoje" }
      , { corner: Week, label: "Semana" }
      , { corner: Subjects, label: "Matérias" }
      , { corner: Essays, label: "Redação" }
      , { corner: Mocks, label: "Simulados" }
      , { corner: Questions "", label: "Questões" }
      , { corner: Sisu, label: "Sisu" }
      , { corner: Dates, label: "Datas" }
      ]
  }
  where
  isHere corner = case corner, here of
    Questions _, Questions _ -> true
    Mocks, Sitting _ -> true
    _, _ -> corner == here

  link { corner, label } = R.a
    { key: label
    , className: if isHere corner then "is-active" else ""
    , href: href (Exam corner)
    , children: [ R.text label ]
    }
