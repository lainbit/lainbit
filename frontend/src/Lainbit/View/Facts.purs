module Lainbit.View.Facts (mkFacts) where

import Prelude

import Data.Array as Array
import Data.DateTime.Instant (fromDateTime, unInstant)
import Data.Foldable (for_, sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Lainbit.Exam.Days (Day)
import Lainbit.Exam.Days as Days
import Lainbit.Route as Route
import Data.Newtype (unwrap)
import Data.String as String
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Effect (Effect)
import Effect.Now (nowDateTime)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Art (art, edge)
import Lainbit.Dom (focusAt, onEdit)
import Lainbit.Facts (Drill(..), Fact, Level(..), Progress)
import Lainbit.Facts as Facts
import Lainbit.Stage as Stage
import Lainbit.View.Icon as Icon
import Effect.Timer (clearInterval, setInterval)
import Lainbit.Words.Facts (words)
import Lainbit.Words.Tips as Tips
import React.Basic (JSX, empty, fragment, keyed)
import React.Basic.DOM as R
import React.Basic.DOM.Events (key)
import React.Basic.Events (handler, handler_)
import React.Basic.Hooks (Component, component, useEffect, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React

type Result = { fact :: Fact, correct :: Boolean, millis :: Int }

type Round =
  { fact :: Fact
  , typed :: String
  , fixing :: Boolean
  , asked :: Int
  , total :: Int
  , daily :: Boolean
  , queue :: Array Fact
  , results :: Array Result
  , started :: Number
  , comeback :: Maybe { fact :: Fact, at :: Int }
  }

data Stage = Choosing | Playing Round | Finished { results :: Array Result, daily :: Boolean }

type Props = { onPracticed :: Effect Unit }

roundSize :: Int
roundSize = 20

answerId :: String
answerId = "facts-answer"

now :: Effect Number
now = nowDateTime <#> \at -> unwrap (unInstant (fromDateTime at))

currentDay :: Effect Day
currentDay = fromMaybe 0 <<< Days.fromIso <$> Route.todayIso

mkFacts :: Component Props
mkFacts = do
  savedProgress <- Facts.load
  savedChoice <- Facts.loadChoice
  savedDays <- Facts.loadDays
  firstDay <- currentDay
  clock <- mkClock
  component "Facts" \{ onPracticed } -> React.do
    progress /\ setProgress <- useState' savedProgress
    choice /\ setChoice <- useState' savedChoice
    stage /\ setStage <- useState' Choosing
    days /\ setDays <- useState' savedDays
    today /\ setToday <- useState' firstDay

    let
      chosen = Facts.rowsChosen choice

      pool = Facts.factsOf choice.drill chosen

      dueNow = Facts.dueFacts today progress

      freshNow = Facts.freshFacts today progress pool

      choose new = do
        setChoice new
        Facts.saveChoice new

      keepRows rows = choose choice { rows = Object.insert (Facts.drillName choice.drill) rows choice.rows }

      toggleRow row = keepRows
        if Array.elem row chosen then Array.delete row chosen
        else Array.filter (\one -> one == row || Array.elem one chosen) (Facts.rowsOf choice.drill)

      everyRow = keepRows (Facts.rowsOf choice.drill)

      pickDrill drill = choose choice { drill = drill }

      open { fact, queue, total, daily } = do
        at <- now
        setStage (Playing { fact, typed: "", fixing: false, asked: 0, total, daily, queue, results: [], started: at, comeback: Nothing })

      begin = do
        first <- Facts.pick progress [] pool
        for_ first \fact -> open { fact, queue: [], total: roundSize, daily: false }

      beginToday = do
        day <- currentDay
        setToday day
        reviews <- Facts.shuffle (Facts.dueFacts day progress)
        let fresh = Facts.freshFacts day progress pool
        mixed <- Facts.shuffle (reviews <> fresh)
        for_ (Array.uncons mixed) \{ head, tail } -> open { fact: head, queue: tail, total: Array.length mixed, daily: true }

      finish round = do
        Stage.shower
        when round.daily do
          day <- currentDay
          Facts.practiced day >>= setDays
          onPracticed
        setStage (Finished { results: round.results, daily: round.daily })

      advance kept round = do
        let
          asked = round.asked + 1
          returning = case round.comeback of
            Just back | back.at <= asked || (round.daily && Array.null round.queue) -> Just back.fact
            _ -> Nothing
          recent = Array.takeEnd 3 (map _.fact round.results)
        if asked >= round.total then finish round
        else do
          next <- case returning of
            Just fact -> pure (Just { fact, queue: round.queue })
            Nothing
              | round.daily -> pure ((\{ head, tail } -> { fact: head, queue: tail }) <$> Array.uncons round.queue)
              | otherwise -> map (\fact -> { fact, queue: [] }) <$> Facts.pick kept recent pool
          at <- now
          case next of
            Nothing -> finish round
            Just found -> setStage
              ( Playing round
                  { fact = found.fact
                  , queue = found.queue
                  , typed = ""
                  , fixing = false
                  , asked = asked
                  , started = at
                  , comeback = if isJust returning then Nothing else round.comeback
                  }
              )

      judge round typed = do
        at <- now
        day <- currentDay
        let
          millis = Int.round (at - round.started)
          correct = typed == show (Facts.answer round.fact)
          kept = Facts.record day round.fact { correct, millis } progress
          results = Array.snoc round.results { fact: round.fact, correct, millis }
        setProgress kept
        Facts.save kept
        when (correct && combo results > 0 && combo results `mod` 5 == 0) Stage.petalsFrom
        if correct then advance kept round { results = results }
        else setStage
          ( Playing round
              { typed = ""
              , fixing = true
              , results = results
              , total = if round.daily then round.total + 1 else round.total
              , comeback = Just { fact: round.fact, at: round.asked + 3 }
              }
          )

      typeIn round value = do
        let
          typed = digits value
          wanted = show (Facts.answer round.fact)
        if round.fixing then
          if typed == wanted then advance progress round else setStage (Playing round { typed = typed })
        else if String.length typed >= String.length wanted then judge round typed
        else setStage (Playing round { typed = typed })

      submit round = unless (round.fixing || round.typed == "") (judge round round.typed)

      todayCard = todayPanel
        { reviews: Array.length dueNow
        , fresh: Array.length freshNow
        , streak: Facts.streakOf today days
        , tomorrow: Facts.dueOn (today + 1) progress
        , week: map (\day -> { day, done: Array.elem day days, isToday: day == today }) (Array.range (today - 6) today)
        , begin: beginToday
        }

    useEffect (playingAt stage) do
      case stage of
        Playing _ -> focusAt answerId 0
        _ -> pure unit
      pure (pure unit)

    pure $ R.div
      { className: "course-page facts-page tone-yellow"
      , children:
          [ R.header
              { className: "cover tone-yellow"
              , children:
                  [ edge
                  , art "Mathematics"
                  , R.h1_ [ R.text words.title ]
                  , R.p_ [ R.text words.lead ]
                  ]
              }
          , case stage of
              Choosing -> fragment
                [ todayCard
                , setup { drill: choice.drill, chosen, pickDrill, toggleRow, everyRow, begin, ready: not (Array.null pool) }
                , tips choice.drill
                ]
              Playing round -> play { clock: \started -> keyed (show started) (clock { started }), round, typeIn: typeIn round, submit: submit round, stop: setStage Choosing }
              Finished { results, daily: true } -> fragment
                [ finished { results, again: Nothing, change: setStage Choosing }
                , todayCard
                ]
              Finished { results } -> finished { results, again: Just begin, change: setStage Choosing }
          , case stage of
              Playing _ -> empty
              _ -> board { progress, drill: choice.drill, chosen }
          ]
      }

mkClock :: Component { started :: Number }
mkClock = component "FactsClock" \{ started } -> React.do
  elapsed /\ setElapsed <- useState' 0
  useEffectOnce do
    timer <- setInterval 100 do
      at <- now
      setElapsed (Int.round (at - started))
    pure (clearInterval timer)
  pure $ R.div
    { className: "facts-timer" <> if elapsed > Facts.quick then " is-late" else ""
    , role: "timer"
    , children:
        [ R.span { className: "facts-timer-bar", style: R.css { animationDuration: show Facts.quick <> "ms" } }
        , R.span { className: "facts-timer-count", children: [ R.text (words.seconds elapsed) ] }
        ]
    }

tips :: Drill -> JSX
tips drill = R.section
  { className: "facts-tips"
  , children:
      [ R.h2_ [ R.text (words.tipsTitle (drillLabel drill)) ]
      , R.ul_ (map tipCard (Tips.samples drill))
      ]
  }
  where
  tipCard fact = R.li
    { key: Facts.factKey fact
    , children:
        [ R.strong_ [ R.text (solved fact) ]
        , R.span_ [ R.text (Tips.tip fact) ]
        ]
    }

type Daily =
  { reviews :: Int
  , fresh :: Int
  , streak :: Int
  , tomorrow :: Int
  , week :: Array { day :: Day, done :: Boolean, isToday :: Boolean }
  , begin :: Effect Unit
  }

todayPanel :: Daily -> JSX
todayPanel { reviews, fresh, streak, tomorrow, week, begin } = R.section
  { className: "facts-today" <> if waiting then "" else " is-done"
  , children:
      [ R.div
          { className: "facts-today-text"
          , children:
              [ R.span { className: "facts-kicker", children: [ R.text words.todayTitle ] }
              , R.h2_ [ R.text (if waiting then words.todayLead reviews fresh else words.todayDone) ]
              , if waiting then R.button
                  { type: "button"
                  , className: "primary"
                  , onClick: handler_ begin
                  , children: [ R.text words.todayStart ]
                  }
                else R.p_ [ R.text (words.tomorrow tomorrow) ]
              , R.ol
                  { className: "facts-week"
                  , children: map dayMark week
                  }
              ]
          }
      , R.div
          { className: "facts-streak"
          , children:
              [ art (if waiting then "flame" else "sleep")
              , R.span
                  { className: "facts-streak-count"
                  , children: [ R.strong_ [ R.text (show streak) ], R.text (" " <> words.streak streak) ]
                  }
              ]
          }
      ]
  }
  where
  waiting = reviews + fresh > 0

  dayMark { day, done, isToday } = R.li
    { key: show day
    , className: (if done then "is-practiced" else "") <> (if isToday then " is-today" else "")
    , title: Days.spoken day
    , children:
        [ R.span { className: "facts-day-dot", children: [ if done then Icon.check else empty ] }
        , R.span { className: "facts-day-name", children: [ R.text (words.weekday (Days.weekdayOf day)) ] }
        ]
    }

playingAt :: Stage -> Int
playingAt = case _ of
  Playing round -> round.asked * 2 + if round.fixing then 1 else 0
  _ -> -1

digits :: String -> String
digits = fromCharArray <<< Array.take 4 <<< Array.filter (\c -> c >= '0' && c <= '9') <<< toCharArray

drillLabel :: Drill -> String
drillLabel = case _ of
  Add -> words.drills.add
  Subtract -> words.drills.subtract
  Multiply -> words.drills.multiply
  Divide -> words.drills.divide
  Squares -> words.drills.squares
  Roots -> words.drills.roots
  Powers -> words.drills.powers
  Complements -> words.drills.complements
  Doubles -> words.drills.doubles
  Halves -> words.drills.halves
  Percents -> words.drills.percents

drillHint :: Drill -> String
drillHint = case _ of
  Add -> words.hints.add
  Subtract -> words.hints.subtract
  Multiply -> words.hints.multiply
  Divide -> words.hints.divide
  Squares -> words.hints.squares
  Roots -> words.hints.roots
  Powers -> words.hints.powers
  Complements -> words.hints.complements
  Doubles -> words.hints.doubles
  Halves -> words.hints.halves
  Percents -> words.hints.percents

drillSymbol :: Drill -> String
drillSymbol = case _ of
  Add -> "+"
  Subtract -> "−"
  Multiply -> "×"
  Divide -> "÷"
  Squares -> "x²"
  Roots -> "√"
  Powers -> "xⁿ"
  Complements -> "?"
  Doubles -> "2×"
  Halves -> "½"
  Percents -> "%"

prompt :: Fact -> { before :: String, after :: String }
prompt fact = case fact.drill of
  Add -> plain (show left <> " + " <> show right)
  Subtract -> plain (show left <> " − " <> show right)
  Multiply -> plain (show left <> " × " <> show right)
  Divide -> plain (show left <> " ÷ " <> show right)
  Squares -> plain (show left <> Facts.superscript right)
  Roots -> plain ("√" <> show left)
  Powers -> plain (show left <> Facts.superscript right)
  Complements -> { before: show left <> " +", after: "= " <> show right }
  Doubles -> plain (words.double <> " " <> show left)
  Halves -> plain (words.half <> " " <> show left)
  Percents -> plain (show left <> "% " <> words.percentOf <> " " <> show right)
  where
  { left, right } = Facts.numbers fact
  plain text = { before: text <> " =", after: "" }

solved :: Fact -> String
solved fact = String.joinWith " " (Array.filter (_ /= "") [ before, show (Facts.answer fact), after ])
  where
  { before, after } = prompt fact

type Setup =
  { drill :: Drill
  , chosen :: Array Int
  , pickDrill :: Drill -> Effect Unit
  , toggleRow :: Int -> Effect Unit
  , everyRow :: Effect Unit
  , begin :: Effect Unit
  , ready :: Boolean
  }

setup :: Setup -> JSX
setup { drill, chosen, pickDrill, toggleRow, everyRow, begin, ready } = R.section
  { className: "facts-setup facts-panel"
  , children:
      [ R.h2_ [ R.text words.freeTitle ]
      , R.p { className: "muted facts-free-hint", children: [ R.text words.freeHint ] }
      , drillGroup words.tablesGroup Facts.tableDrills
      , drillGroup words.othersGroup Facts.otherDrills
      , R.h3_ [ R.text (if Facts.isTable drill then words.tables else words.groups) ]
      , R.div
          { className: "facts-tables"
          , children:
              map rowChip (Facts.rowsOf drill)
                <>
                  [ R.button
                      { type: "button"
                      , className: "facts-table is-every"
                      , onClick: handler_ everyRow
                      , children: [ R.text words.everyTable ]
                      }
                  ]
          }
      , R.div
          { className: "facts-begin"
          , children:
              [ R.button
                  { type: "button"
                  , className: "primary"
                  , disabled: not ready
                  , onClick: handler_ begin
                  , children: [ R.text words.start ]
                  }
              , R.span { className: "muted", children: [ R.text (words.round roundSize) ] }
              ]
          }
      ]
  }
  where
  drillGroup title group = R.div
    { className: "facts-drills"
    , children:
        [ R.h3_ [ R.text title ]
        , R.div
            { className: "facts-drill-list"
            , role: "radiogroup"
            , _aria: ariaLabel title
            , children: map drillChip group
            }
        ]
    }

  drillChip one = R.button
    { key: Facts.drillName one
    , type: "button"
    , role: "radio"
    , _aria: ariaChecked (drill == one)
    , className: "facts-drill" <> if drill == one then " is-active" else ""
    , onClick: handler_ (pickDrill one)
    , children:
        [ R.span { className: "facts-symbol " <> drillTone one, children: [ R.text (drillSymbol one) ] }
        , R.span
            { className: "facts-drill-text"
            , children: [ R.strong_ [ R.text (drillLabel one) ], R.small_ [ R.text (drillHint one) ] ]
            }
        ]
    }

  rowChip row = R.button
    { key: show row
    , type: "button"
    , title: if Facts.isTable drill then words.tableOf row else Facts.rowLabel drill row
    , _aria: ariaPressed (Array.elem row chosen)
    , className: "facts-table" <> (if Array.elem row chosen then " is-on" else "") <> (if Facts.isTable drill then "" else " is-wide")
    , onClick: handler_ (toggleRow row)
    , children: [ R.text (Facts.rowLabel drill row) ]
    }

type Play =
  { clock :: Number -> JSX
  , round :: Round
  , typeIn :: String -> Effect Unit
  , submit :: Effect Unit
  , stop :: Effect Unit
  }

play :: Play -> JSX
play { clock, round, typeIn, submit, stop } = R.section
  { className: "facts-play"
  , children:
      [ R.div
          { className: "review-progress"
          , children:
              [ R.div
                  { className: "review-track"
                  , children: [ R.span { className: "is-filled", style: R.css { width: show (round.asked * 100 / max 1 round.total) <> "%" } } ]
                  }
              , R.span { className: "review-count", children: [ R.text (words.outOf (round.asked + 1) round.total) ] }
              , R.button { type: "button", className: "quiet", onClick: handler_ stop, children: [ R.text words.stop ] }
              ]
          }
      , R.div
          { key: show round.asked
          , className: "facts-card" <> (if round.fixing then " is-fixing" else if lastRight then " is-after-right" else "")
          , children:
              [ R.span
                  { className: "facts-bear"
                  , children: [ if round.fixing then Icon.bearLost else if streak >= 5 then Icon.bearHappy else Icon.bearCalm ]
                  }
              , if round.fixing then empty else clock round.started
              , if streak >= 2 then R.span
                  { key: show streak
                  , className: "facts-combo"
                  , children: [ R.strong_ [ R.text (show streak) ], R.text (" " <> words.combo) ]
                  }
                else empty
              , R.div
                  { className: "facts-question" <> if String.length shownPrompt.before > 9 then " is-long" else ""
                  , children:
                      [ R.span_ [ R.text shownPrompt.before ]
                      , R.input
                          { id: answerId
                          , type: "text"
                          , inputMode: "numeric"
                          , autoComplete: "off"
                          , autoFocus: true
                          , className: "facts-answer"
                          , _aria: ariaLabel words.answerLabel
                          , value: round.typed
                          , placeholder: if round.fixing then show (Facts.answer round.fact) else "?"
                          , onChange: onEdit \{ value } -> typeIn value
                          , onKeyDown: handler key \pressed -> when (pressed == Just "Enter") submit
                          }
                      , if shownPrompt.after == "" then empty else R.span_ [ R.text shownPrompt.after ]
                      ]
                  }
              , if round.fixing then R.p
                  { className: "facts-fix"
                  , role: "status"
                  , children:
                      [ R.strong_ [ R.text (solved round.fact) ]
                      , R.span { className: "facts-tip", children: [ R.small_ [ R.text words.tipLabel ], R.text (Tips.tip round.fact) ] }
                      , R.span_ [ R.text words.typeIt ]
                      ]
                  }
                else empty
              ]
          }
      ]
  }

  where
  shownPrompt = prompt round.fact
  streak = combo round.results
  lastRight = maybe false _.correct (Array.last round.results)

combo :: Array Result -> Int
combo results = Array.length (Array.takeWhile _.correct (Array.reverse results))

best :: Array Result -> Int
best = _.top <<< Array.foldl step { run: 0, top: 0 }
  where
  step { run, top } result = let next = if result.correct then run + 1 else 0 in { run: next, top: max top next }

type Finish = { results :: Array Result, again :: Maybe (Effect Unit), change :: Effect Unit }

finished :: Finish -> JSX
finished { results, again, change } = R.section
  { className: "facts-done facts-panel"
  , children:
      [ R.div
          { className: "facts-done-top"
          , children:
              [ art (if share >= 90 then "flame" else "bit")
              , R.div_
                  [ R.h2_ [ R.text (words.cheer share) ]
                  , R.p { className: "muted", children: [ R.text (words.cheerLead share) ] }
                  ]
              ]
          }
      , R.ul
          { className: "facts-stats"
          , children:
              [ stat "is-green" (show right <> "/" <> show total) words.statRight
              , stat "is-blue" (words.seconds average) words.statTime
              , stat "is-coral" (show (best results)) words.statCombo
              ]
          }
      , factList "is-missed" words.missed (map (\result -> solved result.fact) missed)
      , factList "is-slow" words.slowest (map (\result -> solved result.fact <> ", " <> words.seconds result.millis) slowest)
      , R.div
          { className: "facts-begin"
          , children:
              [ maybe empty (\run -> R.button { type: "button", className: "primary", onClick: handler_ run, children: [ R.text words.again ] }) again
              , R.button { type: "button", className: if isJust again then "quiet" else "primary", onClick: handler_ change, children: [ R.text words.change ] }
              ]
          }
      ]
  }
  where
  total = Array.length results
  right = Array.length (Array.filter _.correct results)
  share = if total == 0 then 0 else right * 100 / total
  firstTries = Array.filter _.correct results
  average = if Array.null firstTries then 0 else sum (map _.millis firstTries) / Array.length firstTries
  missed = Array.nubByEq (\a b -> Facts.factKey a.fact == Facts.factKey b.fact) (Array.filter (not <<< _.correct) results)
  slowest = Array.take 3 (Array.filter (\result -> result.millis > Facts.quick) (Array.reverse (Array.sortWith _.millis firstTries)))

  stat tone value label = R.li
    { key: label
    , className: tone
    , children: [ R.strong_ [ R.text value ], R.span_ [ R.text label ] ]
    }

factList :: String -> String -> Array String -> JSX
factList tone title items
  | Array.null items = empty
  | otherwise = R.div
      { className: "facts-list " <> tone
      , children:
          [ R.h3_ [ R.text title ]
          , R.ul_ (map (\item -> R.li { key: item, children: [ R.text item ] }) items)
          ]
      }

type Board =
  { progress :: Progress
  , drill :: Drill
  , chosen :: Array Int
  }

board :: Board -> JSX
board { progress, drill, chosen } = R.section
  { className: "facts-board facts-panel"
  , children:
      [ R.div
          { className: "facts-board-top"
          , children:
              [ R.h2_ [ R.text words.board ]
              , R.span { className: "facts-board-count", children: [ R.text (words.known (count Known) (Array.length every)) ] }
              ]
          }
      , R.div
          { className: "facts-bar"
          , role: "img"
          , _aria: ariaLabel (words.known (count Known) (Array.length every))
          , children: map segment [ Known, Growing, Shaky ]
          }
      , R.div
          { className: "facts-grid" <> if Facts.isTable drill then "" else " is-wide"
          , role: "table"
          , children: map row (Facts.rowsOf drill)
          }
      , R.ul
          { className: "facts-legend"
          , children: map legend [ Unseen, Shaky, Growing, Known ]
          }
      , R.p { className: "muted facts-board-hint", children: [ R.text words.boardHint ] }
      ]
  }
  where
  every = Facts.factsOf drill (Facts.rowsOf drill)
  count level = Array.length (Array.filter (\fact -> Facts.levelOf progress fact == level) every)

  segment level = R.span
    { key: levelClass level
    , className: "facts-bar-part " <> levelClass level
    , style: R.css { width: show (count level * 100 / max 1 (Array.length every)) <> "%" }
    }

  row one = R.div
    { key: show one
    , className: "facts-row" <> if Array.elem one chosen then " is-on" else ""
    , role: "row"
    , children:
        [ R.span
            { className: "facts-head"
            , role: "rowheader"
            , title: if Facts.isTable drill then words.tableOf one else Facts.rowLabel drill one
            , children: [ R.text (Facts.rowLabel drill one) ]
            }
        ]
          <> map cell (Facts.factsOf drill [ one ])
    }

  cell fact = R.span
    { key: Facts.factKey fact
    , role: "cell"
    , className: "facts-cell " <> levelClass (Facts.levelOf progress fact)
    , title: solved fact <> ", " <> levelLabel (Facts.levelOf progress fact)
    , children: [ R.text (show (Facts.answer fact)) ]
    }

  legend level = R.li
    { key: levelClass level
    , children: [ R.span { className: "facts-cell " <> levelClass level }, R.text (levelLabel level) ]
    }

drillTone :: Drill -> String
drillTone = case _ of
  Multiply -> "tone-coral"
  Add -> "tone-green"
  Subtract -> "tone-blue"
  Divide -> "tone-purple"
  Squares -> "tone-orange"
  Roots -> "tone-pink"
  Powers -> "tone-lime"
  Complements -> "tone-sand"
  Doubles -> "tone-blue"
  Halves -> "tone-green"
  Percents -> "tone-coral"

levelClass :: Level -> String
levelClass = case _ of
  Unseen -> "is-unseen"
  Shaky -> "is-shaky"
  Growing -> "is-growing"
  Known -> "is-known"

levelLabel :: Level -> String
levelLabel = case _ of
  Unseen -> words.levels.unseen
  Shaky -> words.levels.shaky
  Growing -> words.levels.growing
  Known -> words.levels.known

ariaPressed :: Boolean -> Object String
ariaPressed on = Object.singleton "pressed" (if on then "true" else "false")

ariaChecked :: Boolean -> Object String
ariaChecked on = Object.singleton "checked" (if on then "true" else "false")

ariaLabel :: String -> Object String
ariaLabel = Object.singleton "label"
