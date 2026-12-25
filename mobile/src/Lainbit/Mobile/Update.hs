module Lainbit.Mobile.Update
  ( update
  , retreating
  ) where

import Control.Monad (foldM, when, (<=<))
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (getCurrentTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Lainbit.Body (regionNamed)
import Lainbit.Calendar (nameOf)
import Lainbit.Completion (Lens (..))
import Lainbit.Dissection (Step (Find))
import Lainbit.Drills (Stream (picked))
import Lainbit.Drills qualified as Drills
import Lainbit.Editor qualified as Editor
import Lainbit.Essay (Essay (..), Theme (..))
import Lainbit.Essay qualified as Essay
import Lainbit.Exam qualified as Exam
import Lainbit.Hunt (Book)
import Lainbit.Hunt qualified as Hunt
import Lainbit.Mobile.Admission (applied, decided, relisted)
import Lainbit.Mobile.Album (Shot (..), sourceAt)
import Lainbit.Mobile.Atlas (chart)
import Lainbit.Mobile.Clock qualified as Clock
import Lainbit.Mobile.Copying (Copying (outcome))
import Lainbit.Mobile.Drafting (Drafting (..), undrafted)
import Lainbit.Mobile.Drafting qualified as Drafting
import Lainbit.Mobile.Drilling (Drilling (..))
import Lainbit.Mobile.Drilling qualified as Drilling
import Lainbit.Mobile.Examiner (preparing, rehearse)
import Lainbit.Mobile.Exploring (Exploring (..), Step (Area, Dissect), explored, judgedIn)
import Lainbit.Mobile.Footsteps
import Lainbit.Mobile.Keeper (copying, landed)
import Lainbit.Mobile.Lessons
import Lainbit.Mobile.Milestones (Milestones (..), dated, unopened, walked)
import Lainbit.Mobile.Model
import Lainbit.Mobile.Notebook (Notebook (..))
import Lainbit.Mobile.Notebook qualified as Notebook
import Lainbit.Mobile.Pieces (leadingTo)
import Lainbit.Mobile.Planning (arranged, noticed, unplanned)
import Lainbit.Mobile.Practice
  ( Practice (..)
  , Training (Carding, Focusing, Reply)
  , trained
  , unfocused
  )
import Lainbit.Mobile.Practice qualified as Practice
import Lainbit.Mobile.Reckoning qualified as Reckoning
import Lainbit.Mobile.Recorder (ceased, hushed, listened, operate, rolling)
import Lainbit.Mobile.Rehearsal (rested)
import Lainbit.Mobile.Session
import Lainbit.Mobile.Studies (Studies (..), toggled)
import Lainbit.Mobile.Syllabus (Syllabus (..), turned)
import Lainbit.Mobile.Syllabus qualified as Syllabus
import Lainbit.Mobile.Tape (Step (Discard))
import Lainbit.Mobile.Theater (Step (..), Theater (..), following, isRolling, placed, seated)
import Lainbit.Moment (Moment (..))
import Lainbit.Moment qualified as Moment
import Lainbit.Notes
  ( Card (..)
  , Page (..)
  , PageInfo (..)
  , PageName
  , isJournal
  , pageInfo
  , relink
  , sameName
  )
import Lainbit.Organs (Spot (key))
import Lainbit.Outline (Block (..))
import Lainbit.Picture (Picture (..))
import Lainbit.Picture qualified as Picture
import Lainbit.Progress (Mark (..), Progress (..), TopicProgress (..))
import Lainbit.Progress qualified as Progress
import Lainbit.Properties qualified as Properties
import Lainbit.Questions qualified as Questions
import Lainbit.Records (renameNote, reviseProgress, saveNote)
import Lainbit.Roadmap (Lesson (..), Status (..), Topic (..))
import Lainbit.Store (Media (..), exclusively, loadPages, trashPage, validName)
import Lainbit.Study qualified as Study
import Lainbit.Tree qualified as Tree
import Native.Runtime (Device (browse, copy, pick, play, snap, steer), Steering (..), Window (..))
import Native.View (Playback (Ended, Playing))

retreating :: Model -> Maybe Msg
retreating model
  | isJust model.notebook.front || isJust model.naming = Just Rest
  | isJust model.choosing = Just Close
  | isJust model.concluded = Just Dismiss
  | Just slug <- model.unfolded = Just (Unfold slug)
  | length model.screens > 1 = Just Back
  | otherwise = Nothing

update :: Device -> Msg -> Model -> IO Model
update device msg model = case msg of
  Go screen -> leave model >>= remember . seating . charting . visiting screen >>= entering
  Tab screen -> leave model >>= \left -> freshen left {screens = [screen]} >>= entering . seating . charting
  ShowAnswer -> pure model {session = revealing model.session}
  Pick index -> pure model {session = choosing index model.session}
  Answer grade -> case facing model.session of
    Nothing -> pure model
    Just (Flash card) -> do
      (today, _) <- moment
      let before = Relearn today card.cardId (Map.lookup card.cardId model.progress.cards)
      revise
        model {session = graded grade before model.session}
        (Progress.recordReview today card.cardId grade)
    Just (Recollect topic) -> case Map.lookup topic.slug model.exam.kept of
      Nothing -> pure model
      Just kept -> do
        (today, _) <- moment
        recalled <-
          replanning
            (Exam.recall grade today topic.slug)
            model {session = graded grade (Restore topic.slug kept) model.session}
        revise recalled (Progress.recordNote today)
    Just (Locate spot) -> do
      (today, _) <- moment
      let book = model.exploring.book
      kept <- keepExploring (withBook (Hunt.recalled today spot.key grade book) model)
      revise kept {session = graded grade (Relocate book) model.session} (Progress.recordNote today)
  Undo -> case undone model.session of
    Nothing -> pure model
    Just (answer, session) -> case answer.revert of
      Relearn day card before -> revise model {session} (Progress.undoReview day card before)
      Restore slug kept -> replanning (Exam.restore slug kept) model {session}
      Relocate book -> keepExploring (withBook book model {session})
  LearnMore -> do
    (today, _) <- moment
    revise model (Study.learnMore today) >>= freshen
  Focus deck -> pure model {session = narrowed deck model.session, choosing = Nothing}
  Settle topic grade -> do
    (today, _) <- moment
    replanning (Exam.settleAs grade today topic.slug) model
  Dismiss -> pure model {concluded = Nothing}
  Know topic -> reviseWith model topic (Exam.known topic model.progress)
  Replan change -> do
    (today, _) <- moment
    let item = case change of
          Exam.Tick index -> listToMaybe (drop index (Exam.itemsOf model.exam))
          _ -> Nothing
        isNew one = not (Exam.isDone today model.progress model.exam one)
        answers = case change of
          Exam.Forget _ -> True
          _ -> maybe False isNew item
    replanned <-
      replanning
        (Exam.revised today model.progress change)
        model {choosing = Nothing, planning = noticed model.exam change model.planning}
    case item >>= \one -> Exam.studied today one model.exam model.progress of
      Just (topic, reached) -> reviseWith replanned topic reached
      Nothing
        | answers -> revise replanned (Progress.recordNote today)
        | Exam.Begin <- change -> pure replanned {screens = [Vestibular Today]}
        | otherwise -> pure replanned
  Practise focus -> do
    left <- leave model
    training
      (Focusing focus)
      (visiting (Vestibular Questions) left {practice = unfocused left.practice})
  Train (Reply index)
    | Just now <- model.practice.ongoing
    , Just question <- Practice.asking now
    , Nothing <- Practice.repliedTo now question -> do
        (today, _) <- moment
        answered <-
          keepAnswers
            (Questions.answered today question index)
            model {practice = model.practice {ongoing = Just (Practice.replied question index now)}}
        replanned <- replanning (maybe id Exam.drilled (Questions.drillOf today question index)) answered
        revise replanned (Progress.recordNote today)
  Train Carding -> maybe (pure model) (carding model) (model.practice.ongoing >>= Practice.asking)
  Drill step
    | Drills place : _ <- model.screens -> do
        (today, _) <- moment
        let deal = fromMaybe Drills.Anything place
            facing' = model.drilling.stream >>= Drills.facing
            moved =
              model
                { drilling = Drilling.stepped today deal model.practice.answers step model.drilling
                , choosing = Nothing
                }
        case (step, facing') of
          (Drilling.Carding, Just question) -> carding model question
          (Drilling.Reply index, Just question)
            | Just Nothing <- (.picked) <$> model.drilling.stream ->
                keepAnswers (Questions.answered today question index) moved
                  >>= (`revise` Progress.recordNote today)
            | otherwise -> pure model
          _ -> keepDrilling moved >>= drilled device
    | otherwise -> pure model
  Reckon step -> do
    (today, _) <- moment
    now <- getCurrentTime
    keepReckoning model {reckoning = Reckoning.stepped now today step model.reckoning}
  Copy step -> settled model >>= copying device step
  Landed path isWhole -> landed device path isWhole model
  Explore step -> do
    (today, _) <- moment
    seed <- floor . (* 1000) . utcTimeToPOSIXSeconds <$> getCurrentTime
    moved <- keepExploring model {exploring = explored seed today step model.exploring}
    if judgedIn moved.exploring > judgedIn model.exploring
      then revise moved (Progress.recordNote today)
      else pure moved
  Locating key ->
    update device (Go (Vestibular Anatomy)) model
      >>= update device (Explore (if isJust (regionNamed key) then Area (Just key) else Dissect (Find key)))
  Propose content
    | "\n" `T.isInfixOf` content
    , Just theme <- Essay.ownTheme [] proposal ->
        again (BeginEssay theme) model
    | otherwise -> pure model {drafting = model.drafting {proposal}}
    where
      proposal = T.filter (/= '\n') content
  BeginEssay theme -> do
    (today, _) <- moment
    let boards = map (.board) model.exam.exams
        chosen = if isNothing theme.source then fromMaybe theme (Essay.ownTheme boards theme.title) else theme
        essay = Essay.begun today chosen model.exam.essays
    replanning (\plan -> plan {Exam.essays = plan.essays <> [essay]}) model
      >>= again (Go (Vestibular (Composing essay.number)))
  Edit wanted edit -> do
    (today, _) <- moment
    let written = find ((== wanted) . (.number)) model.exam.essays
        change essay = if essay.number == wanted then Drafting.edited today edit essay else essay
    revised <-
      replanning
        (\plan -> plan {Exam.essays = map change plan.essays})
        model
          { drafting = maybe id (Drafting.following edit) written model.drafting
          , choosing = Nothing
          }
    if edit == Drafting.Finish then revise revised (Progress.recordNote today) else pure revised
  TurnTo stop -> pure model {drafting = model.drafting {stop = Just stop}}
  CopyEssay wanted -> do
    mapM_
      (\essay -> device.copy (essay.theme.title <> "\n\n" <> essay.text))
      (find ((== wanted) . (.number)) model.exam.essays)
    pure model {drafting = model.drafting {isCopied = True}}
  AskRemoval -> pure model {drafting = model.drafting {isRemoving = True}}
  DiscardEssay wanted ->
    replanning (\plan -> plan {Exam.essays = filter ((/= wanted) . (.number)) plan.essays}) model
      >>= again (Tab (Vestibular Essays))
  Mocking step -> do
    (stepped, corner) <- rehearse step model {choosing = Nothing}
    (today, _) <- moment
    studied <-
      if length stepped.exam.mocks > length model.exam.mocks
        then revise stepped (Progress.recordNote today)
        else pure stepped
    maybe (pure studied) (\place -> again (Go (Vestibular place)) studied) corner
  Applying step ->
    replanning
      (\plan -> plan {Exam.sisu = decided (Exam.scoresOf plan) step plan.sisu})
      model {admission = applied step model.admission}
  Dating step -> do
    (today, _) <- moment
    replanning
      (dated model.milestones.ahead step)
      model {milestones = walked today step model.milestones, choosing = Nothing}
  Arranging step ->
    pure model {planning = arranged model.today model.exam step model.planning}
  StartClock name place minutes -> do
    now <- getCurrentTime
    keepClock (Just (Clock.set name place minutes now)) model
  Tackle name place minutes ->
    again (StartClock name place minutes) model >>= again (leadingTo place)
  ToggleClock -> do
    now <- getCurrentTime
    keepClock (Clock.toggled now <$> model.clock) model
  StopClock -> keepClock Nothing model
  Beat -> do
    now <- getCurrentTime
    tape <- listened device now model.tape
    let clock = Clock.ticked now <$> model.clock
    if any Clock.isRunning model.clock && any Clock.isOver clock
      then device.play "chime.wav" *> keepClock clock model {tape}
      else pure model {clock, tape, reckoning = Reckoning.ticked now model.reckoning}
  Train step -> training step model
  Back ->
    leave model >>= \left ->
      (drilled device <=< preparing device . seating . charting) $
        left {screens = if length left.screens > 1 then drop 1 left.screens else left.screens}
  Toggle topic goal ->
    let changed = Study.toggled goal topic model.progress
        finished = Set.fromList topic.goals `Set.isSubsetOf` changed.doneGoals
     in reviseWith (anchored topic) topic (if finished then changed {mark = Just Done} else changed)
  MarkAs mark topic -> reviseWith model topic (Study.marked mark topic model.progress)
  Restart topic -> reviseWith model topic Study.restarted
  Visit address
    | Just spot <- Moment.fromAddress address
    , Just (topic, lesson) <- lessonShowing spot.video ->
        if (videoOf . snd <$> attended model) == Just spot.video
          then model <$ (device.steer (SeekTo spot.seconds) *> device.steer Resume)
          else do
            arrived <- again (attend topic lesson) model
            pure arrived {theater = seated spot.seconds}
    | otherwise -> model <$ device.browse address
  Screening step -> screening step
  Choose choice -> do
    named <- settled model
    pure
      named
        { choosing = if model.choosing == Just choice then Nothing else Just choice
        , query = ""
        , copies = named.copies {outcome = Nothing}
        , notebook = if choice `elem` [Menu, Searching] then Notebook.rest named.notebook else named.notebook
        , opened = if choice == Menu then Set.union (above named) named.opened else named.opened
        }
  Unfold slug ->
    pure
      model {unfolded = if model.unfolded == Just slug then Nothing else Just slug, choosing = Nothing}
  ToggleLater -> pure model {later = not model.later}
  Close -> settled model {choosing = Nothing}
  Pace hours -> keepStudy model {pace = hours, choosing = Nothing}
  Prefer track teacher ->
    keepStudy
      model {teachers = Map.alter (const teacher) (trackKey track) model.teachers, choosing = Nothing}
  Watch topic address watch -> do
    let watches
          | Map.lookup address model.watches == Just watch = Map.delete address model.watches
          | otherwise = Map.insert address watch model.watches
    kept <- keepStudy (anchored topic) {watches}
    if Study.statusIn kept.progress topic `elem` [Learning, Learned]
      then pure kept
      else reviseWith kept topic (Study.marked Studying topic kept.progress)
  Browsing step -> keepTip model {syllabus = turned step model.syllabus}
  Pursue course -> keepStudies model {studies = Just (toggled course (studiesOf model))}
  Embark screen -> do
    home <- keepStudies model {studies = Just (studiesOf model)} >>= again (Tab Journal)
    if screen == Journal then pure home else again (Go screen) home
  Jot topic item -> do
    named <- settled model
    let page = itemPage topic item
    housed (Just topic.title) page named >>= write page [Editor.WriteAtEnd]
  Write name msgs
    | isJust model.naming -> do
        named <- settled model
        write (nameAfter name model named) msgs named
    | otherwise -> write name msgs model
  Typing name content at -> write name (Notebook.typing (Notebook.sheet name model.notebook) content at) model
  Snap page holder -> settled model >>= shooting device Camera page Nothing holder
  Pictured path -> case model.shot of
    Just taken | taken.path == path -> do
      let album = Map.insert taken.source path model.album
          picture = Picture {source = taken.source, caption = ""}
      housed taken.holder taken.page model {album, shot = Nothing}
        >>= write taken.page [Editor.Attach taken.spot (Picture.toText picture)]
    _ -> pure model
  Dictate page holder caption -> do
    named <- settled model
    when (isRolling model.theater) (device.steer Halt)
    housed holder page named >>= dictating device page Nothing caption
  Taping step -> do
    operated <- operate device step model
    case step of
      Discard page key _ -> write page [Editor.Clear key] operated
      _ -> pure operated
  Picked start end -> pure model {notebook = Notebook.picked start end model.notebook}
  Rest -> do
    named <- settled model
    pure
      named
        { notebook = Notebook.rest named.notebook
        , session = awaiting named.today named.progress named.exam named.exploring.book named.pages
        }
  TurnMonth back -> pure model {monthsBack = max 0 back}
  ShowEarlier -> pure model {earlier = model.earlier + 10}
  Resize window -> pure (charting model {window})
  Shake -> pure model {gusts = model.gusts + 1}
  Open name
    | name == nameOf model.today -> again (Tab Journal) model
    | Just topic <- Study.topicNamed name -> again (Go (Discipline topic.slug)) model
    | otherwise -> again (Go (Note name)) model
  NewPage parent -> do
    left <- leave model
    let name = Tree.untitled (map pageInfo left.pages)
    created <- record left name (map nestedIn (maybeToList parent))
    unfolding <-
      remember (visiting (Note name) created) {opened = maybe id Set.insert parent created.opened}
    pure unfolding {naming = Just (name, "")}
  Naming name draft
    | "\n" `T.isInfixOf` draft -> do
        let finished = model {naming = Just (name, T.filter (/= '\n') draft)}
        named <- settled finished
        if model.choosing == Just Menu
          then pure named
          else write (nameAfter name finished named) [Editor.WriteAtEnd] named
    | otherwise ->
        pure model {naming = Just (name, draft), notice = Nothing, choosing = Menu <$ model.choosing}
  CreateNamed typed
    | not (validName name) || isJournal name -> pure model {notice = Just badName}
    | any (sameName name . (.name)) model.pages -> again (Open name) model
    | otherwise -> record model name [] >>= again (Open name)
    where
      name = T.strip typed
  Search query -> pure model {query, notice = Nothing}
  Fold name ->
    remember
      model
        { opened =
            if name `Set.member` model.opened
              then Set.delete name model.opened
              else Set.insert name model.opened
        }
  FoldCourses -> remember model {folded = not model.folded}
  Adjust settings -> keepSettings model {settings}
  Pin name ->
    write
      name
      [ Editor.SetProperty
          "fixada"
          (if Map.member "fixada" (propertiesOf model name) then Nothing else Just "sim")
      ]
      model {choosing = Just Menu}
  Duplicate name -> do
    let copy = Tree.fresh (name <> " (cópia)") (map pageInfo model.pages)
        blocks = concat [page.blocks | page <- model.pages, page.name == name]
    copied <- record model copy blocks
    bare <-
      write
        copy
        [ Editor.SetProperty "fixada" Nothing
        , Editor.SetProperty "ordem" Nothing
        ]
        copied
    again (Open copy) bare
  Move name target -> case Tree.place (map pageInfo model.pages) name target of
    Nothing -> pure model
    Just placement -> do
      let set key value page now
            | Map.lookup key (propertiesOf now page) == value = pure now
            | otherwise = write page [Editor.SetProperty key value] now
          opening = model {opened = maybe id Set.insert placement.parent model.opened}
      nested <- set "dentro" (Tree.inside <$> placement.parent) name opening
      foldM
        (\now (index, sibling) -> set "ordem" (Just (T.pack (show index))) sibling now)
        nested
        (zip [0 :: Int ..] placement.siblings)
  Remove name -> do
    left <- leave model
    mapM_ (\store -> exclusively store (trashPage store name)) left.store
    let staying = filter (/= Note name) left.screens
        pages = filter (not . sameName name . (.name)) left.pages
    pure
      left
        { pages
        , notebook = Notebook.gather (nameOf left.today) pages
        , screens = if null staying then [Library] else staying
        }
  where
    again = update device
    write = writing device
    anchored topic = case currentSlice model topic of
      Just part
        | Map.notMember (topic.slug, part) model.syllabus.parts ->
            model {syllabus = turned (Syllabus.Unfold topic.slug part True) model.syllabus}
      _ -> model
    training step now =
      keepPractice now {practice = trained now.exam step now.practice, choosing = Nothing}
        >>= practising device
    screening = \case
      PlayPause -> model <$ device.steer (if isRolling model.theater then Halt else Resume)
      Rewind -> model <$ device.steer (SeekTo (max 0 (model.theater.seconds - 10)))
      Retry ->
        pure
          model
            { theater =
                (seated model.theater.seconds) {attempt = model.theater.attempt + 1}
            }
      Reach seconds phase -> case attended model of
        Just (topic, lesson)
          | phase == Ended
          , not (watched model lesson) ->
              keeping lesson now >>= again (Watch topic lesson.url Watched)
          | phase /= Playing || seconds `mod` 5 == 0 -> keeping lesson now
        _ -> pure now
        where
          now = model {theater = following seconds phase model.theater}
    keeping lesson now
      | places == now.places = pure now
      | otherwise = keepPlaces now {places}
      where
        places = placed lesson.url now.theater now.places
    seating now = case attended now of
      Just (_, lesson) -> now {theater = seated (fromMaybe 0 (resumeAt now lesson))}
      Nothing -> now
    attending now = case (now.studies, listToMaybe now.screens >>= courseOf) of
      (Just studies, Just course)
        | studies.latest /= course -> keepStudies now {studies = Just studies {latest = course}}
      _ -> pure now
    entering arrived =
      attending arrived >>= \now -> case now.screens of
        Vestibular Questions : _ -> practising device now {practice = unfocused now.practice}
        Vestibular Anatomy : _ -> embodied device now
        Drills _ : _ ->
          drilled
            device
            now {drilling = now.drilling {passing = Drills.unfiltered, onlyMissed = False, stream = Nothing}}
        Careers track : _ -> keepDrilling now {drilling = now.drilling {career = track}} >>= drilled device
        Discipline _ : _ -> drilled device now >>= preparing device
        _ -> preparing device now
    charting now
      | take 1 now.screens == [Atlas] =
          now {charted = chart (max 290 (now.window.across - 40)) (map pageInfo now.pages)}
      | otherwise = now
    visiting screen left =
      left
        { screens = screen : left.screens
        , recent = case screen of
            Note name -> take 30 (name : filter (/= name) left.recent)
            _ -> left.recent
        }
    above now =
      Set.fromList
        [ info.name | name <- maybeToList (current now), info <- Tree.ancestors (map pageInfo now.pages) name
        ]
    leave now = do
      kept <- maybe pure (keeping . snd) (attended now) now
      named <- ceased device kept >>= hushed device >>= settled
      pure
        named
          { choosing = Nothing
          , concluded = Nothing
          , unfolded = Nothing
          , later = False
          , notice = Nothing
          , query = ""
          , notebook = Notebook.rest named.notebook
          , drafting = undrafted
          , rehearsal = rested named.rehearsal
          , reckoning = Reckoning.stopped named.reckoning
          , admission = relisted named.admission
          , milestones = unopened named.today
          , planning = unplanned named.today
          }
    reviseWith now topic change = do
      (today, _) <- moment
      revised <- revise now (Study.changeTopic today topic change)
      let wasFinished = Exam.isFinished now.progress topic
          concluded
            | not (Exam.isFinished revised.progress topic) = Nothing
            | wasFinished = now.concluded
            | otherwise = Just topic
      replanning (Exam.wake today revised.progress) revised {concluded}
    revise now change = case now.store of
      Nothing -> pure now {progress = change now.progress}
      Just store -> do
        progress <- exclusively store (reviseProgress store change)
        pure now {progress}

carding :: Model -> Questions.Question -> IO Model
carding model question = case listToMaybe (mapMaybe Study.topicAt question.topics) of
  Nothing -> pure model
  Just topic -> do
    let blocks = concat [page.blocks | page <- model.pages, sameName page.name topic.title]
        written = filter (not . T.null . (.text)) blocks
    saved <-
      if Questions.isCarded question blocks
        then pure model
        else record model topic.title ((if null written then [] else blocks) <> Questions.cardOf question)
    keepAnswers
      (Questions.carded question)
      saved {notebook = Notebook.gather (nameOf saved.today) saved.pages}

nestedIn :: PageName -> Block
nestedIn holder = Block 0 (Properties.toText (Map.singleton "dentro" (Tree.inside holder)))

attended :: Model -> Maybe (Topic, Lesson)
attended model = case model.screens of
  Room slug address : _ -> lessonAt slug address
  _ -> Nothing

current :: Model -> Maybe PageName
current model = case model.screens of
  Note name : _ -> Just name
  _ -> Nothing

settled :: Model -> IO Model
settled model = case model.naming of
  Just (old, draft)
    | new <- T.strip draft, not (T.null new), new /= old -> rename old new calm
  _ -> pure calm
  where
    calm = model {naming = Nothing}

nameAfter :: PageName -> Model -> Model -> PageName
nameAfter name before after = case before.naming of
  Just (old, draft) | old == name, not (any ((== name) . (.name)) after.pages) -> T.strip draft
  _ -> name

badName :: Text
badName = "Escolha outro nome para a página."

rename :: PageName -> PageName -> Model -> IO Model
rename old new model
  | not (validName new) || isJournal new = pure model {notice = Just badName}
  | any (sameName new) (filter (not . sameName old) (map (.name) model.pages)) =
      pure model {notice = Just "Já existe uma nota com esse nome."}
  | otherwise = do
      (pages, progress) <- case model.store of
        Nothing -> pure (map (relink old new . moved) model.pages, model.progress)
        Just store -> exclusively store $ do
          progress <- fromMaybe model.progress <$> renameNote store old new
          pages <- loadPages store
          pure (pages, progress)
      remember
        model
          { pages
          , progress
          , notebook = Notebook.gather (nameOf model.today) pages
          , screens = [if screen == Note old then Note new else screen | screen <- model.screens]
          , recent = map follow model.recent
          , opened = Set.map follow model.opened
          }
  where
    follow name = if name == old then new else name
    moved page
      | page.name == old = Page {name = new, blocks = page.blocks}
      | otherwise = page

housed :: Maybe PageName -> PageName -> Model -> IO Model
housed holder page model = case holder of
  Nothing -> pure model
  Just above -> owned above [] model >>= owned page [nestedIn above]
  where
    owned name blocks now
      | any (sameName name . (.name)) now.pages = pure now
      | otherwise = record now name blocks

shooting :: Device -> Lens -> PageName -> Maybe Int -> Maybe PageName -> Model -> IO Model
shooting device lens page spot holder model = case model.store of
  Nothing -> pure model
  Just store -> do
    (source, path) <- sourceAt Pictures store <$> getCurrentTime
    case lens of
      Album -> device.pick path
      Camera -> device.snap path
    pure model {shot = Just Shot {page, spot, holder, source, path}}

dictating :: Device -> PageName -> Maybe Int -> Text -> Model -> IO Model
dictating device page spot caption model = case model.store of
  Nothing -> pure model
  Just store -> do
    (source, path) <- sourceAt Sounds store <$> getCurrentTime
    let line = Picture.toText Picture {source, caption = Picture.tidy caption}
    ceased device model
      >>= writing device page [Editor.Attach spot line]
      >>= rolling device source path

writing :: Device -> PageName -> [Editor.Msg] -> Model -> IO Model
writing device name msgs model = foldM perform model {notebook} (settling effects)
  where
    (notebook, effects) = Notebook.tell name msgs model.notebook
    settling done =
      take 1 [effect | effect@(Editor.Save _) <- reverse done]
        <> filter (not . isSave) done
    isSave = \case
      Editor.Save _ -> True
      _ -> False
    perform now = \case
      Editor.Save blocks -> record now name blocks
      Editor.CopyText _ -> pure now
      Editor.Dictate spot -> dictating device name (Just spot) "" now
      Editor.Capture lens spot -> shooting device lens name (Just spot) Nothing now
      Editor.CreatePage -> do
        let created = Tree.untitled (map pageInfo now.pages)
        record now created [] >>= writing device name [Editor.LinkCreatedPage created]

record :: Model -> PageName -> [Block] -> IO Model
record model name blocks = case model.store of
  Nothing -> pure (holding Page {name, blocks} model)
  Just store -> do
    (today, _) <- moment
    (page, progress) <- exclusively store (saveNote store today name blocks)
    pure (holding page model {progress})
  where
    holding page now
      | any (sameName page.name . (.name)) now.pages = now {pages = replacing page now.pages}
      | otherwise =
          let pages = page : now.pages
           in now {pages, notebook = Notebook.knowing pages now.notebook}
    replacing page = map (\other -> if sameName other.name page.name then page else other)

withBook :: Book -> Model -> Model
withBook book model = model {exploring = model.exploring {book}}
