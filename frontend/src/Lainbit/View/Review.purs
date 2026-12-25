module Lainbit.View.Review (mkReview) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), contains, stripPrefix)
import Data.Traversable (for_, traverse)
import Data.String.CodeUnits (indexOf, singleton)
import Data.String.CodeUnits as String
import Effect (Effect)
import Effect.Aff (Aff)
import Foreign.Object as Object
import Lainbit.Anatomy.Practice as Practice
import Lainbit.Api as Api
import Lainbit.Art (art)
import Lainbit.Device as Device
import Lainbit.Dom (blur, onWindowKey, pageTitle, reveal)
import Lainbit.Exam (Kept, recordRecall, restore, waitFor)
import Lainbit.Exam.Days (fromIso)
import Lainbit.Format (body)
import Lainbit.Look as Look
import Lainbit.Markup as Markup
import Lainbit.Memory as Memory
import Lainbit.Outline as Outline
import Lainbit.Route (Corner(..), Route(..), href)
import Lainbit.Stage as Stage
import Lainbit.Types (Ahead, Card, Grade(..), Option, Roadmap, Topic)
import Lainbit.View.Finish (Schedule)
import Lainbit.View.Icon as Icon
import Lainbit.View.Parts (itemPage)
import Lainbit.View.Picture (mkSheet)
import Lainbit.Picture (Picture)
import Lainbit.Sound (Sound)
import Lainbit.View.Sound (mkSound)
import Lainbit.View.Remind (remind)
import Lainbit.View.Select (Align(..), select)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useEffectOnce, useState', (/\))
import React.Basic.Hooks as React
import Lainbit.Words.Review (words)

type Props =
  { onError :: String -> Effect Unit
  , plan :: Roadmap
  , onAnswered :: Effect Unit
  , recalls :: Array Topic
  , schedule :: Schedule
  , touch :: Effect Unit
  }

type Answered = { card :: Card, grade :: Grade, before :: Maybe Kept }

type Session =
  { queue :: Array Card
  , past :: Array Answered
  , revealed :: Boolean
  , chosen :: Maybe Int
  , sending :: Boolean
  , only :: String
  }

type Actions =
  { reveal :: Effect Unit
  , choose :: Int -> Effect Unit
  , answer :: Grade -> Effect Unit
  , undo :: Maybe (Effect Unit)
  , filter :: String -> Effect Unit
  }

mkReview :: Component Props
mkReview = mkSheet >>= \sheetView -> mkSound >>= \soundView -> component "Review" \{ onError, plan, onAnswered, recalls, schedule, touch } -> React.do
  loaded /\ setLoaded <- useState' Nothing
  ahead /\ setAhead <- useState' Nothing

  let begin queue = setLoaded (Just { queue, past: [], revealed: false, chosen: Nothing, sending: false, only: "" })

  useEffectOnce do
    book <- Practice.load
    day <- Practice.today
    Api.run onError (append <$> (Api.pages >>= \written -> traverse (recallCard schedule (map _.name written)) recalls) <*> Api.dueCards) (begin <<< (_ <> Practice.cards day book))
    pure (pure unit)

  let
    current session = Array.head (selected plan session)
    topicsTomorrow = Array.length (Array.filter (\topic -> waitFor schedule.day topic.slug schedule.plan == Just 1) plan.topics)
    isFinished = maybe false (\session -> not (isJust (current session))) loaded

    attempt :: forall a. Session -> (Session -> (a -> Effect Unit) -> Effect Unit) -> (a -> Effect Unit) -> Effect Unit
    attempt session send next = do
      setLoaded (Just (session { sending = true }))
      send session next

    failed session message = do
      setLoaded (Just (session { sending = false }))
      onError message

    sendAnswer grade card session next = case card.topic of
      Just slug -> schedule.revise (recordRecall grade schedule.day slug) *> touch *> next 0
      Nothing
        | Practice.isCard card -> Practice.grade grade card *> touch *> next 0
        | otherwise -> Api.run (failed session) (Api.review card.cardId grade) next

    sendBack { card, before } session next = case card.topic of
      Just slug -> for_ before (schedule.revise <<< restore slug) *> next 0
      Nothing
        | Practice.isCard card -> Practice.restore card *> next 0
        | otherwise -> Api.run (failed session) (Api.takeBack card.cardId) next

    actionsFor session card =
      { reveal: setLoaded (Just (session { revealed = true }))
      , choose: \index -> do
          when (maybe false _.right (Array.index (fromMaybe [] card.options) index)) Stage.petalsFrom
          setLoaded (Just (session { revealed = true, chosen = Just index }))
      , answer: \grade -> attempt session (sendAnswer grade card) \_ -> do
          Stage.deal (throwFor grade) $ setLoaded $ Just session
            { queue = advance grade card session.queue
            , past = Array.cons { card, grade, before: card.topic >>= \slug -> Object.lookup slug schedule.plan.kept } session.past
            , revealed = false
            , chosen = Nothing
            , sending = false
            }
          onAnswered
      , undo: undoIn session
      , filter: \only -> setLoaded (Just (session { only = only, revealed = false, chosen = Nothing }))
      }

    undoIn session = Array.uncons session.past <#> \{ head, tail } ->
      attempt session (sendBack head) \_ -> do
        Stage.deal Stage.Back $ setLoaded $ Just session
          { queue = Array.cons head.card (without head.card session.queue)
          , past = tail
          , revealed = false
          , chosen = Nothing
          , sending = false
          }
        onAnswered

    onKey key = do
      session <- loaded
      if session.sending then Nothing
      else if key == "z" && Device.active then undoIn session
      else do
        card <- current session
        let actions = actionsFor session card
        case card.options of
          Just options
            | not session.revealed -> actions.choose <$> optionForKey (Array.length options) key
            | not (choseRight session options) -> if Array.elem key [ " ", "Enter", "1" ] then Just (actions.answer Again) else Nothing
          _
            | session.revealed -> actions.answer <$> gradeForKey key
            | key == " " -> Just actions.reveal
            | otherwise -> Nothing

  useEffect (map (\s -> { past: Array.length s.past, left: Array.length s.queue, revealed: s.revealed, sending: s.sending, chosen: s.chosen, only: s.only }) loaded) do
    onWindowKey onKey

  useEffect (map _.revealed loaded) do
    reveal (if maybe false _.revealed loaded then "card-back" else "review-progress")
    pure (pure unit)

  useEffect isFinished do
    when isFinished (reveal "review-end")
    when (isFinished && Device.active) (Api.run onError Api.ahead (setAhead <<< Just))
    pure (pure unit)

  pure case loaded of
    Nothing -> R.p { className: "muted", children: [ R.text words.loading ] }
    Just session -> case current session of
      Nothing -> finished
        { past: session.past
        , ahead: if Device.active then map (\a -> a { tomorrow = a.tomorrow + topicsTomorrow }) ahead else Nothing
        , others: Array.length session.queue
        , undo: if Device.active then undoIn session else Nothing
        , everything: setLoaded (Just (session { only = "" }))
        , more: Api.run onError Api.more \queue -> do
            begin queue
            setAhead Nothing
            onAnswered
        }
      Just card -> cardView { picture: sheetView, sound: \sound -> soundView { sound, edit: Nothing } } plan schedule session card (actionsFor session card)

selected :: Roadmap -> Session -> Array Card
selected plan session
  | session.only == "" = session.queue
  | otherwise = Array.filter (\card -> Array.elem session.only [ pageKey card, trackKey plan card ]) session.queue

pageKey :: Card -> String
pageKey card = "page:" <> card.page

trackKey :: Roadmap -> Card -> String
trackKey plan card = maybe "" (\topic -> "track:" <> topic.track) (Array.find (\t -> t.title == card.page) plan.topics)

without :: Card -> Array Card -> Array Card
without card = Array.filter (\other -> other.cardId /= card.cardId)

advance :: Grade -> Card -> Array Card -> Array Card
advance grade card queue = case grade of
  Again | isJust card.topic -> without card queue
  Again -> Array.snoc (without card queue) (card { memory = Just (Memory.review Again (elapsedOf card) card.memory).memory, elapsed = Just 0 })
  _ -> without card queue

recallCard :: Schedule -> Array String -> Topic -> Aff Card
recallCard { plan, day } written topic = do
  notes <- Api.page topic.title
  items <- traverse itemNotes (Array.filter (\item -> Array.elem (itemPage topic item) written) (map _.text topic.goals))
  let
    kept = Object.lookup topic.slug plan.kept
  pure
    { cardId: "topic/" <> topic.slug
    , page: topic.title
    , front: topic.title
    , back: bare (Outline.fromBlocks notes.blocks) <> Array.concat items
    , options: Nothing
    , memory: map _.memory kept
    , elapsed: kept >>= \k -> (day - _) <$> fromIso k.last
    , topic: Just topic.slug
    }

  where
  bare doc = if Outline.isBlank doc then [] else Outline.toBlocks (doc { properties = Object.empty })

  itemNotes item = do
    notes <- Api.page (itemPage topic item)
    let blocks = bare (Outline.fromBlocks notes.blocks)
    pure (if Array.null blocks then [] else Array.cons { indent: 0, text: "### " <> item } blocks)

elapsedOf :: Card -> Int
elapsedOf card = fromMaybe 0 card.elapsed

isRight :: Answered -> Boolean
isRight { grade } = grade /= Again

bearOf :: Grade -> JSX
bearOf = case _ of
  Again -> Icon.bearLost
  Hard -> Icon.bearUnsure
  Good -> Icon.bearCalm
  Easy -> Icon.bearHappy

choseRight :: Session -> Array Option -> Boolean
choseRight session options = maybe false _.right (session.chosen >>= Array.index options)

throwFor :: Grade -> Stage.Throw
throwFor = case _ of
  Again -> Stage.Back
  _ -> Stage.Away

gradeForKey :: String -> Maybe Grade
gradeForKey = case _ of
  "1" -> Just Again
  "2" -> Just Hard
  "3" -> Just Good
  "4" -> Just Easy
  " " -> Just Good
  _ -> Nothing

optionForKey :: Int -> String -> Maybe Int
optionForKey count key = do
  guarded <- if String.length key == 1 then Just key else Nothing
  index <- case indexOf (Pattern guarded) "abcdefghij" of
    Just letter -> Just letter
    Nothing -> indexOf (Pattern guarded) "123456789"
  if index < count then Just index else Nothing

letterOf :: Int -> String
letterOf index = maybe "" singleton (String.charAt index "ABCDEFGHIJ")

type Finish =
  { past :: Array Answered
  , ahead :: Maybe Ahead
  , others :: Int
  , undo :: Maybe (Effect Unit)
  , everything :: Effect Unit
  , more :: Effect Unit
  }

finished :: Finish -> JSX
finished { past, ahead, others, undo, everything, more } = R.div
  { className: "review"
  , children:
      [ R.div
          { id: "review-end"
          , className: "flashcard is-done tone-green" <> if answered == 0 then " is-compact" else ""
          , children:
              [ art (if answered == 0 then "sleep" else "flame")
              , R.h1_ [ R.text title ]
              , if answered > 0 then R.p_ [ R.text (score <> tomorrow) ] else empty
              , if answered > 0 then tally past else empty
              , if waiting > 0 && answered == 0 then R.p_ [ R.text words.waiting ] else empty
              , R.div
                  { className: "done-actions"
                  , children:
                      [ if others > 0 then R.button { className: "primary", type: "button", onClick: handler_ everything, children: [ R.text (words.rest others) ] } else empty
                      , if others == 0 && waiting > 0 then R.button { className: "primary", type: "button", onClick: handler_ more, children: [ R.text (words.learnMore (min 10 waiting)) ] } else empty
                      , maybe empty undoButton undo
                      ]
                  }
              ]
          }
      , remind
      , if Array.null missed then empty else missedList missed
      , if answered == 0 && others == 0 && waiting == 0 then recipes (maybe 0 _.cards ahead) else empty
      ]
  }
  where
  answered = Array.length past
  right = Array.length (Array.filter isRight past)
  missed = Array.nubByEq (\a b -> a.cardId == b.cardId) (map _.card (Array.filter (not <<< isRight) (Array.reverse past)))
  waiting = maybe 0 _.waiting ahead
  title
    | others > 0 = words.partDone
    | answered == 0 = words.nothing
    | otherwise = words.allDone
  score = words.score right answered
  tomorrow = maybe "" (words.tomorrow <<< _.tomorrow) ahead

tally :: Array Answered -> JSX
tally past = R.ul { className: "tally", children: Array.mapMaybe count grades }
  where
  grades =
    [ { grade: Again, kind: "again", label: words.grades.again }
    , { grade: Hard, kind: "hard", label: words.grades.hard }
    , { grade: Good, kind: "good", label: words.grades.good }
    , { grade: Easy, kind: "easy", label: words.grades.easy }
    ]

  count { grade, kind, label } = case Array.length (Array.filter (\answer -> answer.grade == grade) past) of
    0 -> Nothing
    total -> Just $ R.li
      { key: kind
      , className: "is-" <> kind
      , title: label
      , children: [ bearOf grade, R.strong_ [ R.text (show total) ], R.span_ [ R.text label ] ]
      }

missedList :: Array Card -> JSX
missedList cards = R.section
  { className: "missed"
  , children:
      [ R.h2_ [ R.text words.reread ]
      , R.ul_ (map missed cards)
      ]
  }
  where
  missed card = R.li
    { key: card.cardId
    , children:
        [ R.div_ (Markup.render (body card.front))
        , R.a { href: href (if Practice.isCard card then Exam Anatomy else maybe (Page card.page) Topic card.topic), children: [ R.text (pageTitle card.page), Icon.arrow ] }
        ]
    }

recipes :: Int -> JSX
recipes cards = R.section
  { className: "recipes"
  , children:
      [ R.h2_ [ R.text (if cards == 0 then words.firstCard else words.moreCards) ]
      , R.div
          { className: "recipe-list"
          , children:
              [ recipe Icon.card words.question "tone-yellow"
                  [ R.text words.question.example ]
              , recipe Icon.blank words.blank "tone-green"
                  (Markup.render words.blank.example)
              , recipe Icon.choices words.choice "tone-pink"
                  [ R.span { className: "option-letter", children: [ Icon.check ] }, R.text words.choice.example ]
              ]
          }
      , R.a { className: "button", href: href Journal, children: [ Icon.pencil, R.text words.journal ] }
      ]
  }
  where
  recipe icon { name, command, how } tone example = R.article
    { className: "recipe " <> tone
    , children:
        [ R.div { className: "recipe-example", children: example }
        , R.h3_ [ icon, R.text name ]
        , R.p_ [ R.text words.typing, R.code_ [ R.text command ], R.text (". " <> how) ]
        ]
    }

undoButton :: Effect Unit -> JSX
undoButton undo = R.button
  { className: "quiet", type: "button", title: words.undoHint, onClick: handler_ undo, children: [ Icon.undo, R.text words.undo ] }

cardView :: { picture :: Picture -> JSX, sound :: Sound -> JSX } -> Roadmap -> Schedule -> Session -> Card -> Actions -> JSX
cardView views plan schedule session card actions = R.div
  { className: "review " <> look.tone
  , children:
      [ progressBar answered (answered + left)
      , R.div
          { className: "review-tools"
          , children:
              [ subjectChoice plan session actions.filter
              , if Device.active then maybe empty undoButton actions.undo else empty
              ]
          }
      , R.div
          { className: "flashcard" <> (if session.revealed || isJust card.options then " is-compact" else "")
          , children:
              [ look.art
              , R.a
                  { className: "card-source"
                  , href: href (if Practice.isCard card then Exam Anatomy else maybe (Page card.page) (Topic <<< _.slug) topic)
                  , children: [ Icon.page, R.text (maybe (pageTitle card.page) (const words.topicDone) topic) ]
                  }
              , R.div { className: if String.length shownFront > 90 then "card-front is-long" else "card-front", children: Markup.render (body shownFront) }
              , maybe empty recallGoals topic
              ]
          }
      , maybe empty (optionList session actions.choose) card.options
      , if session.revealed then back
        else if isJust card.options then empty
        else R.button
          { className: "primary"
          , type: "button"
          , onClick: handler_ actions.reveal
          , children: [ R.text (if isJust topic then words.tried else words.showAnswer), R.kbd_ [ R.text words.space ] ]
          }
      ]
  }
  where
  isBlank = contains (Pattern "{{?}}") card.front
  filled = if isBlank then Array.head card.back else Nothing
  shownFront = if session.revealed then maybe card.front _.text filled else card.front
  answerLines = if isJust filled then Array.drop 1 card.back else card.back
  look = Look.page (Array.find (\t -> t.title == card.page) plan.topics) card.page Object.empty
  left = Array.length (selected plan session)
  answered = Array.length (Array.filter isRight session.past)
  missed = maybe false (not <<< choseRight session) card.options
  lapses = maybe 0 _.lapses card.memory
  topic = card.topic >>= \slug -> Array.find (\t -> t.slug == slug) plan.topics
  days = case card.topic of
    Nothing -> Memory.intervals (elapsedOf card) card.memory
    Just slug -> { hard: topicWait Hard slug, good: topicWait Good slug, easy: topicWait Easy slug }

  topicWait grade slug = fromMaybe 1 (waitFor schedule.day slug (recordRecall grade schedule.day slug schedule.plan))

  recallGoals t = React.fragment
    [ R.p_ [ R.text words.aloud ]
    , R.ul { className: "recall-goals", children: map (\goal -> R.li { key: goal.text, children: [ R.text goal.text ] }) t.goals }
    ]

  withoutNotes t = React.fragment
    [ R.p
        { className: "muted"
        , children:
            [ R.text words.noNotes
            , R.a { href: href (Topic t.slug), children: [ R.text words.lectures ] }
            ]
        }
    , R.p { className: "muted review-notebook", children: [ R.text words.notebook ] }
    ]

  back = R.div
    { id: "card-back"
    , className: "card-back"
    , children:
        [ if Array.null card.back then maybe empty withoutNotes topic
          else if Array.null answerLines then empty
          else Markup.renderOutline views answerLines
        , if lapses < 4 then empty else R.p { className: "stubborn", children: [ R.text (words.stubborn lapses) ] }
        , R.div { className: if missed then "grades is-single" else "grades", children: grades }
        ]
    }

  grades
    | missed = [ gradeButton "again" Icon.back words.againSoon "1" Again 0 ]
    | otherwise =
        (if isJust card.options then [] else [ gradeButton "again" (bearOf Again) words.grades.again "1" Again (maybe 0 (topicWait Again) card.topic) ]) <>
          [ gradeButton "hard" (bearOf Hard) words.grades.hard "2" Hard days.hard
          , gradeButton "good" (bearOf Good) words.grades.good "3" Good days.good
          , gradeButton "easy" (bearOf Easy) words.grades.easy "4" Easy days.easy
          ]

  gradeButton kind icon label key grade wait = R.button
    { className: "grade is-" <> kind
    , type: "button"
    , disabled: session.sending
    , onClick: handler_ (actions.answer grade)
    , children:
        [ icon
        , R.span_ [ R.text label ]
        , R.kbd_ [ R.text key ]
        , if Device.active && not missed then R.small_ [ R.text (Memory.wait wait) ] else empty
        ]
    }

optionList :: Session -> (Int -> Effect Unit) -> Array Option -> JSX
optionList session choose options = R.div { className: "options-list", children: Array.mapWithIndex option options }
  where
  option index { text, right } = R.button
    { key: show index
    , className: "option" <> verdict index right
    , type: "button"
    , disabled: session.revealed
    , onClick: handler_ (choose index)
    , children:
        [ R.span { className: "option-letter", children: [ if session.revealed && right then Icon.check else if chosen index then Icon.close else R.text (letterOf index) ] }
        , R.span_ (Markup.render text)
        ]
    }

  chosen index = session.chosen == Just index

  verdict index right
    | not session.revealed = ""
    | right = " is-right"
    | chosen index = " is-wrong"
    | otherwise = " is-faded"

progressBar :: Int -> Int -> JSX
progressBar done total = R.div
  { id: "review-progress"
  , className: "review-progress"
  , role: "img"
  , title: words.outOf done total
  , children:
      [ R.span
          { className: "review-track"
          , children: [ R.span { className: "is-filled", style: R.css { width: show (if total == 0 then 100 else done * 100 / total) <> "%" } } ]
          }
      , R.span { className: "review-count", children: [ R.text (words.outOf (min total (done + 1)) total) ] }
      ]
  }

subjectChoice :: Roadmap -> Session -> (String -> Effect Unit) -> JSX
subjectChoice plan session choose =
  if Array.length pages < 2 && session.only == "" then empty
  else select
    { id: "deck-choice"
    , className: "deck-choice"
    , label: words.what
    , align: Start
    , value: session.only
    , options: [ choice "" words.everything (Array.length session.queue) ] <> map subjectOption tracks <> map pageOption pages
    , onChange: \value -> choose value *> blur "deck-choice"
    }
  where
  pages = Array.nub (map _.page session.queue)
  tracks = Array.filter (\track -> countOf (trackKey plan) track > 0) (map (\t -> "track:" <> t.track) plan.tracks)
  countOf key value = Array.length (Array.filter (\card -> key card == value) session.queue)

  subjectOption key = choice key (maybe "" _.name (stripPrefix (Pattern "track:") key >>= \track -> Array.find (\t -> t.track == track) plan.tracks)) (countOf (trackKey plan) key)
  pageOption name = choice ("page:" <> name) (pageTitle name) (countOf _.page name)

  choice value label count = { value, label, hint: show count }
