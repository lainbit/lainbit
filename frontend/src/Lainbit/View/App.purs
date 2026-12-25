module Lainbit.View.App (Loaders, mkApp) where

import Prelude

import Control.Alt ((<|>))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (fold, for_, traverse_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Effect (Effect)
import Effect.Timer (setTimeout)
import Effect.Exception (message, try)
import Foreign.Object as Object
import Lainbit.Anatomy.Practice as Practice
import Lainbit.Api as Api
import Lainbit.Global (copyText)
import Lainbit.Preferences as Preferences
import Lainbit.Dom.Day (fullDate)
import Lainbit.Dom (awaitWriting, hour, isNarrow, journalDay, onAltShortcut, onShortcut, pageTitle, startWriting)
import Lainbit.Copy.Bring (bring)
import Lainbit.Copy.Reminder as Reminder
import Lainbit.Copy.Save as Copy
import Lainbit.Device as Device
import Lainbit.Exam as Exam
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window as Window
import Lainbit.Exam.Days as Days
import Lainbit.Facts as Facts
import Lainbit.Exam.Questions as Bank
import Lainbit.Exam.Store as ExamStore
import Lainbit.Language (isBrazilian)
import Lainbit.Lessons as Lessons
import Lainbit.Look as Look
import Lainbit.Moment as Moment
import Lainbit.Route (Corner(..), Route(..))
import Lainbit.Route as Route
import Control.Promise (Promise)
import Lainbit.View.Exam.Desk (Desk)
import Lainbit.Outline as Outline
import Lainbit.Properties as Properties
import Lainbit.Focus as Focus
import Lainbit.Settings as Settings
import Lainbit.Stage as Stage
import Lainbit.Teachers as Teachers
import Lainbit.Together.Session as Together
import Lainbit.Tree as Tree
import Lainbit.Types (Course(..), PageInfo, Roadmap, Stats, Status(..))
import Lainbit.View.Areas (Corner(..), mkAreas)
import Lainbit.View.Career (mkCareer)
import Lainbit.View.Careers (mkCareers)
import Lainbit.View.Drills (mkDrills)
import Lainbit.View.Later (later)
import Lainbit.View.Folder (folderNote, folderSection, isSaving, useFolders)
import Lainbit.View.Copies (copies, copyRow)
import Lainbit.View.Reminder (reminder)
import Lainbit.View.Cover (mkCover)
import Lainbit.View.Customize (mkCustomize)
import Lainbit.View.Drawer as Drawer
import Lainbit.View.Exam.Group (mkGroup)
import Lainbit.View.Finish (returning, topicFinish)
import Lainbit.View.Icon as Icon
import Lainbit.View.Journal (mkJournal)
import Lainbit.View.Library (mkLibrary)
import Lainbit.View.Outliner (mkOutliner)
import Lainbit.View.Outliner.Paste (snap, speak)
import Lainbit.Editor.Rows (continued)
import Lainbit.View.Places (mkFocusSwitch, places)
import Lainbit.View.Page (beside, page, roomNotes, itemNotes, topicNotes)
import Lainbit.View.Palette (mkPalette)
import Lainbit.View.Parts (goalsDone, itemPage, notePages, mkPartList)
import Lainbit.View.Overview (mkOverview)
import Lainbit.View.Start (start)
import Lainbit.View.Review (mkReview)
import Lainbit.View.Facts (mkFacts)
import Lainbit.View.Room (lostRoom, mkRoom)
import Lainbit.View.Shared (mkShared)
import Lainbit.View.Sidebar (mkSidebar)
import Lainbit.View.Together (mkTogether)
import Lainbit.View.Together.Badge (mkTogetherBadge)
import Lainbit.View.Topic (courseTopics, topicPage)
import Lainbit.View.Trail (mkTrail)
import Lainbit.View.Path (nextOnPath, path)
import Lainbit.View.Projects (projects)
import Lainbit.Words.App (words)
import Lainbit.Words.Pages as PageWords
import Lainbit.Share as Share
import React.Basic (JSX, empty, keyed)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, useEffect, useEffectOnce, readRef, useRef, useState, useState', (/\))
import React.Basic.Hooks as React

type Loaders =
  { exam :: Effect (Promise (Effect (Route.Corner -> Desk -> JSX)))
  }

mkApp :: Loaders -> Component Unit
mkApp loaders = do
  journal <- mkJournal
  library <- mkLibrary
  review <- mkReview
  facts <- mkFacts
  outliner <- mkOutliner
  overview <- mkOverview
  palette <- mkPalette
  cover <- mkCover
  customize <- mkCustomize
  sidebar <- mkSidebar
  trail <- mkTrail
  partList <- mkPartList
  room <- mkRoom
  examView <- later "ExamLater" (R.div { className: "later" }) (\show { corner, desk } -> show corner desk) loaders.exam
  sharedPage <- mkShared
  examGroup <- mkGroup
  focusSwitch <- mkFocusSwitch
  areas <- mkAreas
  career <- mkCareer
  careers <- mkCareers
  drills <- mkDrills
  together <- mkTogether
  togetherBadge <- mkTogetherBadge
  savedExam <- ExamStore.load
  savedRecent <- Preferences.loadRecent
  savedHidden <- Preferences.loadSidebarHidden
  savedOpen <- Preferences.loadOpen
  savedTipHidden <- Preferences.loadTipHidden
  narrow <- isNarrow
  savedSettings <- Settings.load
  savedTeachers <- Teachers.load
  savedVisits <- Lessons.load
  today <- Route.todayIso
  sky <- Look.skyAt <$> hour
  savedCourse <- Preferences.loadCourse
  savedCopy <- Copy.latest
  savedReminder <- Reminder.load today
  let
    firstCourse
      | isBrazilian = fromMaybe Enem savedCourse
      | otherwise = Computing
  initial <- Route.opening case Settings.start savedSettings of
    Just Settings.StartPages -> Library
    Just Settings.StartExam | isBrazilian -> Exam Today
    Just Settings.StartPath -> Path
    _
      | isBrazilian && isNothing (Settings.focus savedSettings) && isNothing savedCourse -> Welcome
      | otherwise -> Journal
  component "App" \_ -> React.do
    route /\ setRoute <- useState' initial
    course /\ setCourse <- useState' firstCourse
    settings /\ setSettings <- useState' savedSettings
    teachers /\ setTeachers <- useState' savedTeachers
    visits /\ setVisits <- useState' savedVisits
    customizing /\ setCustomizing <- useState false
    pages /\ setPages <- useState' []
    plan /\ setPlan <- useState' { topics: [], tracks: [], stages: [] }
    stats /\ setStats <- useState' Nothing
    side /\ setSide <- useState' Nothing
    searching /\ setSearching <- useState' false
    problem /\ setProblem <- useState' Nothing
    finishedTopic /\ setFinishedTopic <- useState' Nothing
    examPlan /\ setExamPlan <- useState' savedExam
    examDay /\ setExamDay <- useState' (dayOf today)
    drilled /\ setDrilled <- useState' 0
    copied /\ setCopied <- useState' { file: Nothing, latest: savedCopy }
    copyReminder /\ setCopyReminder <- useState' savedReminder
    shelves /\ setShelves <- useState' []
    notice /\ setNotice <- useState' Nothing
    factsLeft /\ setFactsLeft <- useState' 0

    let
      onError = setProblem <<< Just
      refreshPages = Api.run onError Api.pages setPages
      refreshStats = do
        Practice.due <$> Practice.today <*> Practice.load >>= (setDrilled <<< Array.length)
        Api.run onError Api.stats (setStats <<< Just)
      refreshFacts = do
        day <- Route.todayIso
        Facts.leftToday (fromMaybe 0 (Days.fromIso day)) >>= setFactsLeft
      updateTopic slug change = Api.run onError (Api.updateTopic slug change) \new -> do
        let finishedIn roadmap = Array.any (\t -> t.slug == slug && Exam.isFinished t) roadmap.topics
        setPlan new
        if finishedIn new then unless (finishedIn plan) (setFinishedTopic (Just slug))
        else setFinishedTopic Nothing
      keepCourse chosen = do
        setCourse chosen
        Preferences.keepCourse chosen
      examTopics = Array.filter (Exam.isCharged examPlan) (courseTopics Enem plan)
      reviseExam change = ExamStore.revise change >>= setExamPlan
      wakeExam = do
        day <- dayOf <$> Route.todayIso
        setExamDay day
        reviseExam (Exam.wake day plan.topics examTopics)

    recent /\ setRecent <- useState savedRecent
    open /\ setOpen <- useState savedOpen
    hidden /\ setHidden <- useState (narrow || savedHidden)
    openItems /\ setOpenItems <- useState []
    tipHidden /\ setTipHidden <- useState savedTipHidden
    live <- useRef Object.empty
    folders <- useFolders Device.active onError

    let
      blankPage parent = case parent of
        Nothing -> [ { indent: 0, text: "" } ]
        Just name -> [ { indent: 0, text: Properties.toText (Properties.singleton Properties.Parent (Tree.inside name)) } ]

      createNamed parent name = Api.run onError (Api.savePage name (blankPage parent)) \_ -> do
        refreshPages
        Route.navigate (Page name)

      create parent = createNamed parent (Tree.untitled pages)

      newPageIn parent insert = do
        let name = Tree.untitled pages
        insert name
        createNamed (Just parent) name

      arrange { page: moved, parent, siblings } = do
        opened <- readRef live
        let
          orderOf name = Array.find (\p -> p.name == name) pages >>= \p -> Properties.lookup Properties.Order p.properties
          reorder index = Outline.setProperty Properties.Order (Just (show index))
          step index name
            | name == moved = [ { name, edit: reorder index <<< Outline.setProperty Properties.Parent (map Tree.inside parent) } ]
            | orderOf name == Just (show index) = []
            | otherwise = [ { name, edit: reorder index } ]
          steps = Array.concat (Array.mapWithIndex step siblings)
        for_ steps \{ name, edit } -> for_ (Object.lookup name opened) \note -> note.edit edit
        Api.run onError (traverse_ rewrite (Array.filter (\s -> not (Object.member s.name opened)) steps)) \_ -> refreshPages

      rewrite { name, edit } = do
        found <- Api.page name
        Api.savePage name (Outline.toBlocks (edit (Outline.fromBlocks found.blocks)))

      toggleSidebar = Stage.fold (setHidden not)

      hideTip = do
        Preferences.hideTip
        setTipHidden (const true)

      search = do
        setCustomizing \_ -> false
        setSearching true

      toggleCustomize = do
        setSearching false
        setCustomizing not

      settle = readRef live >>= traverse_ _.settle

      saveCopy = do
        settle
        try Copy.save >>= case _ of
          Left failure -> onError (message failure)
          Right { file, at } -> setCopied { file: Just file, latest: Just at }

      ownCopies =
        { today: examDay
        , latest: copied.latest
        , file: copied.file
        , save: saveCopy
        , bring: bring settle onError
        }

      copyCommands =
        [ { words: words.commands.save.words
          , choice: { label: words.commands.save.label, hint: words.commands.save.hint, run: ownCopies.save }
          }
        , { words: words.commands.bring.words
          , choice: { label: words.commands.bring.label, hint: words.commands.bring.hint, run: ownCopies.bring }
          }
        ]

    useEffectOnce do
      refreshPages
      Api.run onError Api.roadmap setPlan
      Route.listen (Stage.travel <<< setRoute)

    useEffect (needsShelves route) do
      when (needsShelves route && Array.null shelves) (Api.run (const (pure unit)) Bank.shelves setShelves)
      pure (pure unit)

    useEffect (map (\t -> { slug: t.slug, finished: Exam.isFinished t }) plan.topics) do
      wakeExam
      ExamStore.onReturn wakeExam

    useEffect pages (onAltShortcut "KeyN" (create Nothing))
    useEffectOnce (onShortcut "\\" toggleSidebar)

    useEffect open do
      Preferences.keepOpen open
      pure (pure unit)

    useEffect hidden do
      small <- isNarrow
      unless small (Preferences.keepSidebarHidden hidden)
      pure (pure unit)

    useEffectOnce (onShortcut "k" search)
    useEffectOnce (Drawer.onToggleKey "," toggleCustomize)
    useEffectOnce (Route.onShiftOpen (setSide <<< Just))
    useEffectOnce Stage.follow

    let tellDoing slug = for_ (Array.find (\t -> t.slug == slug) plan.topics) (Together.setDoing <<< _.title)

    useEffect route do
      refreshStats
      refreshFacts
      Lessons.load >>= setVisits
      setFinishedTopic Nothing
      case route of
        Trail _ -> keepCourse Computing
        Careers _ -> keepCourse CivilService
        Drills _ -> keepCourse CivilService
        Path -> keepCourse Computing
        Projects -> keepCourse Computing
        Exam _ -> keepCourse Enem
        Topic slug -> tellDoing slug
        Room { slug } -> tellDoing slug
        Page name -> do
          let names = Array.take 30 (Array.cons name (Array.delete name recent))
          setRecent \_ -> names
          Preferences.keepRecent names
        _ -> pure unit
      small <- isNarrow
      when small (setHidden \_ -> true)
      pure (pure unit)

    let
      onRenamed { from, to } = do
        let follow name = if name == from then to else name
        setRecent (map follow)
        setOpen (map follow)
        setSide (map follow side)
        opened <- readRef live
        for_ (Object.delete from opened) \note -> note.edit (Outline.renameLinks from to)
        refreshPages
        when (route == Page from) (Route.navigate (Page to))

      onRemoved name = do
        when (side == Just name) (setSide Nothing)
        refreshPages
        when (route == Page name || map (Topic <<< _.slug) (Array.find (\t -> t.title == name) plan.topics) == Just route) (Route.navigate Library)

      onNote name whenOpen otherwise = do
        opened <- readRef live
        maybe otherwise whenOpen (Object.lookup name opened)

      speakIn topic caption = onNote topic.title (\note -> speak caption note.insert) (pure unit)

      speakToday insert = Route.todayIso >>= \day -> speak (words.spokenOn (fullDate day)) insert

      topicJotting topic = { write: startWriting "topic-notes", snap: snap insert, speak: speakToday insert, paper: topicNotes workspace topic }
        where
        insert step = onNote topic.title (\note -> note.insert step) (pure unit)

      noteIn topic item =
        { isOpen: Array.elem name openItems
        , hasNote: Array.any (\p -> p.name == name && p.preview /= "") pages
        , toggle: setOpenItems \names -> if Array.elem name names then Array.delete name names else Array.snoc names name
        , jotting: { write, snap: snap insert, speak: speakToday insert, paper: itemNotes workspace topic item write }
        }
        where
        name = itemPage topic item
        insert step = onNote name (\note -> note.insert step) (startWith \doc -> (step Nothing doc).doc)
        write = onNote name (\note -> note.insert (const continued)) (awaitWriting name *> startWith identity)
        startWith change = Api.run onError (home *> rewrite { name, edit: Outline.setProperty Properties.Parent (Just (Tree.inside topic.title)) <<< change }) \_ -> refreshPages
        home = unless (Array.any (\p -> p.name == topic.title) pages) (void (rewrite { name: topic.title, edit: identity }))

      setProperty name key value = do
        let edit = Outline.setProperty key value
        onNote name (\note -> note.edit edit) (Api.run onError (rewrite { name, edit }) \_ -> refreshPages)

      rename from to = onNote from (\note -> note.rename to)
        (Api.run onError (Api.renamePage from to) \_ -> onRenamed { from, to })

      remove name = onNote name _.remove (Api.run onError (Api.removePage name) \_ -> onRemoved name)

      share name = do
        let
          bare = Outline.setProperty Properties.Pinned Nothing <<< Outline.setProperty Properties.Order Nothing
          packed = do
            found <- Api.page name
            Share.pack { name, blocks: Outline.toBlocks (bare (Outline.fromBlocks found.blocks)) }
        Api.run onError packed \code -> do
          link <- Share.linkTo code
          copyText link
          setNotice (Just PageWords.words.linkCopied)
          void (setTimeout 7000 (setNotice Nothing))

      duplicate name = do
        let
          copy = Tree.fresh (words.copyOf name) pages
          bare = Outline.setProperty Properties.Pinned Nothing <<< Outline.setProperty Properties.Order Nothing
          save = do
            found <- Api.page name
            Api.savePage copy (Outline.toBlocks (bare (Outline.fromBlocks found.blocks)))
        Api.run onError save \_ -> do
          refreshPages
          Route.navigate (Page copy)

      workspace =
        { outliner
        , cover
        , pages
        , plan
        , newPageIn
        , create
        , live
        , onError
        , onSaved: refreshPages
        , onRenamed
        , onRemoved
        }

      prefer track teacher = do
        let new = Teachers.prefer track teacher teachers
        setTeachers new
        Teachers.save new

      changeSettings new = do
        setSettings new
        Settings.save new

      desk =
        { plan: examPlan
        , day: examDay
        , topics: examTopics
        , catalog: plan.topics
        , tracks: Array.filter (\t -> t.course == Enem) plan.tracks
        , due: maybe 0 _.dueCards stats
        , revise: reviseExam
        , update: updateTopic
        , touch
        , onError
        , onSaved: refreshPages
        , focus
        , setFocus
        }

      touch = when Device.active (Api.run onError Api.touch \_ -> refreshStats)
      schedule = { plan: examPlan, day: examDay, revise: reviseExam }
      recalls = Exam.dueTopics examDay examPlan plan.topics
      waiting = map (\s -> s { dueCards = s.dueCards + Array.length recalls + drilled }) stats

      classroom =
        { visits
        , mark: \topic lesson mark -> do
            Lessons.revise (Lessons.marked (Lessons.videoOf lesson) mark) >>= setVisits
            when (isJust mark) do
              touch
              unless (topic.status == Learning || topic.status == Learned)
                (updateTopic topic.slug { mark: Just "Studying", doneGoals: goalsDone topic })
        }

      lessonRoom { slug, video } = fromMaybe (if Array.null plan.topics then empty else lostRoom studied video) do
        let shows = \t -> Array.any (\l -> Lessons.videoOf l == video) t.lessons
        topic <- Array.find (\t -> t.slug == slug && shows t) plan.topics <|> Array.find shows plan.topics
        lesson <- Array.find (\l -> Lessons.videoOf l == video) topic.lessons
        pure $ keyed topic.slug $ room
          { topic
          , lesson
          , classroom
          , update: updateTopic
          , favourite: Teachers.preferred teachers topic.track
          , prefer: prefer topic.track
          , jot: \moment -> onNote topic.title (\note -> note.insert (Moment.jot moment)) (pure unit)
          , notes: roomNotes workspace topic
          , speak: speakIn topic lesson.title
          , noteOf: noteIn topic
          }

      longtimeComputing = savedCourse == Just Computing
      newcomerFocus = if longtimeComputing then Focus.toggle Computing (Focus.only Enem) else Focus.only Enem
      focus = if isBrazilian then fromMaybe newcomerFocus (Settings.focus settings) else Focus.only Computing
      studies = Focus.studies focus
      studied = if studies course then course else fromMaybe course (Array.head (Focus.courses focus))
      setFocus chosen = changeSettings (Settings.withFocus chosen settings)

      inExam = case route of
        Exam _ -> true
        _ -> false

      shownCourse = case route of
        Exam _ -> Just Enem
        Trail _ -> Just Computing
        Careers _ -> Just CivilService
        Drills _ -> Just CivilService
        Path -> Just Computing
        Projects -> Just Computing
        Topic slug -> courseOf (\t -> t.slug == slug)
        Room { slug, video } -> courseOf (\t -> t.slug == slug) <|> courseOf (\t -> Array.any (\l -> Lessons.videoOf l == video) t.lessons)
        _ -> Nothing

      courseOf matches = do
        topic <- Array.find matches plan.topics
        _.course <$> Array.find (\t -> t.track == topic.track) plan.tracks

      frame = case route of
        Room _ -> "room"
        Trail _ -> "trail"
        Careers _ -> "careers"
        Path -> "path"
        Projects -> "projects"
        Together _ -> "together"
        _ -> Route.href route

      isDrill = case route of
        Drills _ -> true
        _ -> false

      careerTrack = case route of
        Careers track -> track
        Topic slug -> maybe "" _.track (Array.find (\t -> t.slug == slug) plan.topics)
        Room { slug } -> maybe "" _.track (Array.find (\t -> t.slug == slug) plan.topics)
        _ -> ""

      computingCorner = case route of
        Path -> Just OnPath
        Trail _ -> Just InAreas
        Projects -> Just InProjects
        Topic slug | shownCourse == Just Computing -> Just (if Array.any (\t -> t.slug == slug && isJust t.step) plan.topics then OnPath else InAreas)
        _ -> Nothing

      nextAfter topic = case route of
        Exam _ -> Nothing
        _ | isJust topic.step -> nextOnPath plan
        _ -> Array.head (Array.filter isFree (Array.filter (\t -> Array.elem topic.slug t.prereqs) plan.topics <> Array.filter (\t -> t.track == topic.track) plan.topics))

      isFree topic = topic.status == Available || topic.status == Learning

      screen = case route of
        Exam corner -> examView { corner, desk }
        Journal -> journal { today, sky, course: studied, stats: waiting, workspace, visits, ready: examPlan.ready, desk }
        Welcome -> start { focus, setFocus, ready: examPlan.ready }
        Library -> library { pages, topics: plan.topics, asGraph: false, onNew: create Nothing }
        Graph -> library { pages, topics: plan.topics, asGraph: true, onNew: create Nothing }
        Trail track -> trail { track, plan, teachers, prefer, update: updateTopic, classroom }
        Careers track -> career { track, plan, teachers, prefer, questionsFor: \slug -> Bank.countFor slug shelves }
        Drills slug -> drills { topic: slug, found: shelves, catalog: plan.topics, today: Days.toIso examDay, onError, onSaved: refreshPages, touch }
        Path -> path { plan, visits, today, pace: Settings.pace settings, setPace: \hours -> changeSettings (Settings.withPace hours settings) }
        Projects -> projects plan
        Room lesson -> lessonRoom lesson
        Topic slug -> maybe empty topicScreen (Array.find (\t -> t.slug == slug) plan.topics)
        Review -> keyed (if Array.null plan.topics then "review" else "review-ready") (review { onError, plan, onAnswered: refreshStats, recalls, schedule, touch })
        Together code -> together { code, topics: studyTopics, today: Days.toIso examDay, touch }
        Facts -> facts { onPracticed: refreshFacts }
        Overview -> keyed "overview" (overview { onError, studies, exam: examPlan, topics: plan.topics, examTopics, day: examDay })
        Page name -> maybe (page workspace name) topicScreen (topicNamed name)
        Shared code -> sharedPage { code, pages, onError, onKept: refreshPages }

      studyTopics = Array.filter (\topic -> Array.any (\t -> t.track == topic.track && t.course /= Computing && studies t.course) plan.tracks) plan.topics

      topicNamed name = Array.find (\t -> t.title == name) plan.topics

      topicScreen topic = topicPage
        { plan, update: updateTopic, teachers, classroom, returning: returning schedule, noteOf: noteIn topic, jots: topicJotting topic, tipHidden, hideTip, questions: Bank.countFor topic.slug shelves, partList }
        topic

      isOpen name = case route of
        Topic slug -> maybe false (\topic -> Array.elem name (notePages topic)) (Array.find (\t -> t.slug == slug) plan.topics)
        Room { video } -> Array.any (\t -> Array.elem name (notePages t) && Array.any (\l -> Lessons.videoOf l == video) t.lessons) plan.topics
        Journal -> Array.any (\p -> p.name == name && p.journal) pages
        Page current -> current == name
        _ -> false

      sidePage = case side of
        Just name | not (isOpen name) -> beside workspace (setSide Nothing) name
        _ -> empty

    let dueNow = maybe 0 _.dueCards waiting

    useEffect dueNow do
      window >>= Window.document >>= HTMLDocument.setTitle (if dueNow > 0 then "(" <> show dueNow <> ") lainbit" else "lainbit")
      pure (pure unit)

    let welcoming = route == Welcome

    pure $ R.div
      { className: "app" <> (if hidden || welcoming then " is-wide" else "") <> (if welcoming then " is-welcoming" else "") <> (if customizing then " is-customizing" else "")
      , children:
          [ topBar
              { route
              , shownCourse
              , studies
              , stats: waiting
              , hidden
              , onSidebar: toggleSidebar
              , onSearch: search
              , customizing
              , onCustomize: toggleCustomize
              }
          , if welcoming then empty else R.div { className: "peek" }
          , if welcoming then empty
            else sidebar
              { route
              , pages
              , topics: plan.topics
              , open
              , setOpen
              , onCreate: create
              , onArrange: arrange
              , onSet: setProperty
              , onRename: rename
              , onDuplicate: duplicate
              , onShare: share
              , onRemove: remove
              , onBeside: setSide <<< Just
              , fixed: fold
                  [ if isBrazilian then focusSwitch { focus, choose: setFocus } else empty
                  , places { route, stats: waiting, facts: factsLeft }
                  , togetherBadge { route, title: if dueNow > 0 then "(" <> show dueNow <> ") lainbit" else "lainbit" }
                  , if studies Enem then examGroup { desk, route: if shownCourse == Just Enem && not inExam then Exam Subjects else route } else empty
                  , if studies CivilService || shownCourse == Just CivilService then careers { here: careerTrack, drilling: isDrill, inside: shownCourse == Just CivilService, tracks: plan.tracks } else empty
                  , if not (studies Computing) then empty else areas { here: computingCorner, learned: Array.length (Array.filter (\t -> isJust t.step && t.status == Learned) plan.topics), total: Array.length (Array.filter (isJust <<< _.step) plan.topics) }
                  ]
              , foot: if Device.active then copyRow (folderNote folders) ownCopies else empty
              }
          , if hidden || welcoming then empty else R.div { className: "drawer-veil", onClick: handler_ toggleSidebar }
          , keyed frame (R.main_ [ breadcrumbs pages plan (fromMaybe studied shownCourse) route, screen ])
          , sidePage
          , customize
              { settings
              , change: changeSettings
              , isOpen: customizing
              , opener: customizeButton
              , close: setCustomizing \_ -> false
              , copies: if Device.active then Just (copies (folderSection folders) ownCopies) else Nothing
              }
          , if searching then palette
              { pages
              , topics: if isBrazilian then plan.topics else courseTopics Computing plan
              , recent: case route of
                  Page name -> Array.delete name recent
                  _ -> recent
              , onCreate: createNamed Nothing
              , onCustomize: setCustomizing \_ -> true
              , commands: if Device.active then copyCommands else []
              , onClose: setSearching false
              }
            else empty
          , maybe empty (\topic -> keyed topic.slug (topicFinish { schedule, next: nextAfter topic, close: setFinishedTopic Nothing } topic))
              (finishedTopic >>= \slug -> Array.find (\t -> t.slug == slug) plan.topics)
          , case Device.active && not (isSaving folders), copied.file, problem, notice, Reminder.due examDay copied.latest copyReminder of
              true, Nothing, Nothing, Nothing, Just overdue -> reminder
                { due: overdue
                , save: saveCopy
                , later: Reminder.snooze examDay copyReminder >>= setCopyReminder
                }
              _, _, _, _, _ -> empty
          , errorBar problem (setProblem Nothing)
          , noticeBar notice (setNotice Nothing)
          ]
      }

dayOf :: String -> Int
dayOf = fromMaybe 0 <<< Days.fromIso

customizeButton :: String
customizeButton = "open-customize"

type TopBar =
  { route :: Route
  , shownCourse :: Maybe Course
  , studies :: Course -> Boolean
  , stats :: Maybe Stats
  , hidden :: Boolean
  , onSidebar :: Effect Unit
  , onSearch :: Effect Unit
  , customizing :: Boolean
  , onCustomize :: Effect Unit
  }

topBar :: TopBar -> JSX
topBar { route, shownCourse, studies, stats, hidden, onSidebar, onSearch, customizing, onCustomize } = R.header
  { className: "top-bar"
  , children:
      [ R.a { className: "brand", href: Route.href Journal, title: words.journal, children: [ R.img { src: "logo.svg", alt: "lainbit" } ] }
      , R.button
          { type: "button"
          , className: "sidebar-toggle"
          , title: (if hidden then words.showPages else words.hidePages) <> " (Ctrl+\\)"
          , onClick: handler_ onSidebar
          , children: [ Icon.panel ]
          }
      , R.nav
          { className: "tabs"
          , children:
              [ tab (route == Journal) Journal words.journal empty
              , tab inPages Library words.pages empty
              , tab (route == Review) Review words.review (due stats)
              , if not (studies Enem) then empty
                else R.a
                  { className: if shownCourse == Just Enem then "tab is-active" else "tab"
                  , href: Route.href (Exam Today)
                  , children: [ R.text "Prova" ]
                  }
              , if not (studies Computing) then empty
                else R.a
                  { className: if shownCourse == Just Computing then "tab is-active" else "tab"
                  , href: Route.href Path
                  , children: [ R.text words.computing ]
                  }
              , if not (studies CivilService) then empty
                else R.a
                  { className: if shownCourse == Just CivilService then "tab is-active" else "tab"
                  , href: Route.href (Careers "")
                  , children: [ R.text "Concursos" ]
                  }
              ]
          }
      , R.button { className: "search-button", type: "button", title: words.search <> " (Ctrl+K)", onClick: handler_ onSearch, children: [ Icon.search ] }
      , R.button
          { id: customizeButton
          , type: "button"
          , title: words.customize <> " (Ctrl+,)"
          , _aria: Object.fromHomogeneous { haspopup: "dialog", expanded: if customizing then "true" else "false" }
          , onClick: handler_ onCustomize
          , children: [ Icon.sliders ]
          }
      ]
  }
  where
  tab active target label extra = R.a
    { className: if active then "tab is-active" else "tab"
    , href: Route.href target
    , children: [ R.text label, extra ]
    }

  inPages = case route of
    Library -> true
    Graph -> true
    Page _ -> true
    _ -> false

due :: Maybe Stats -> JSX
due = case _ of
  Just s | s.dueCards > 0 -> R.span { className: "due", children: [ R.text (show s.dueCards) ] }
  _ -> empty

breadcrumbs :: Array PageInfo -> Roadmap -> Course -> Route -> JSX
breadcrumbs pages plan course = case _ of
  Page name
    | isJust (journalDay name) -> trailTo [ { label: words.journal, target: Journal } ] (pageTitle name)
    | otherwise -> trailTo ([ library ] <> map ancestor (Tree.ancestors pages name)) (pageTitle name)
  Exam (EssayOn _) -> trailTo [ { label: "Redação", target: Exam Essays } ] "Texto"
  Topic slug -> crumbs case course of
    Enem -> [ { label: "Matérias", target: Exam Subjects } ]
    CivilService -> [ { label: "Concursos", target: Careers "" } ] <> trackOf slug Careers
    Computing -> [ { label: words.computing, target: Path } ] <> trackOf slug Trail
  _ -> empty
  where
  library = { label: words.pages, target: Library }
  ancestor p = { label: pageTitle p.name, target: Page p.name }
  trackOf slug target = Array.fromFoldable do
    topic <- Array.find (\t -> t.slug == slug) plan.topics
    track <- Array.find (\t -> t.track == topic.track) plan.tracks
    pure { label: track.name, target: target track.track }
  trailTo path here = R.nav { className: "breadcrumbs", children: map crumb path <> [ R.span_ [ R.text here ] ] }
  crumbs path = R.nav { className: "breadcrumbs", children: map crumb path }
  crumb { label, target } = R.a { key: label, href: Route.href target, children: [ R.text label ] }

needsShelves :: Route -> Boolean
needsShelves = case _ of
  Careers _ -> true
  Drills _ -> true
  other -> onTopic other

onTopic :: Route -> Boolean
onTopic = case _ of
  Topic _ -> true
  Page _ -> true
  _ -> false

noticeBar :: Maybe String -> Effect Unit -> JSX
noticeBar notice dismiss = case notice of
  Nothing -> empty
  Just text -> R.div
    { className: "error-bar is-calm"
    , role: "status"
    , children:
        [ R.span_ [ R.text text ]
        , R.button { type: "button", onClick: handler_ dismiss, children: [ R.text words.dismiss ] }
        ]
    }

errorBar :: Maybe String -> Effect Unit -> JSX
errorBar problem dismiss = case problem of
  Nothing -> empty
  Just text -> R.div
    { className: "error-bar"
    , role: "alert"
    , children:
        [ R.span_ [ R.text text ]
        , R.button { type: "button", onClick: handler_ dismiss, children: [ R.text words.dismiss ] }
        ]
    }
