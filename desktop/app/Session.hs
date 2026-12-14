module Session
  ( Session
  , State (..)
  , Sheet (..)
  , Active (..)
  , Exam (..)
  , start
  , current
  , send
  , edit
  , quiet
  , go
  , showEarlier
  , pastDays
  , createPage
  , createNamed
  , createLinked
  , renamePage
  , removePage
  , duplicatePage
  , setProperty
  , movePage
  , changeTopic
  , reveal
  , answer
  , prefer
  , toggleSidebar
  , toggleUnfolded
  , dismiss
  , flush
  , autosave
  ) where

import Control.Exception (IOException, displayException, try)
import Control.Monad (forM_, unless, void, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (delete, find, nub, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Ord (Down (Down))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (Day)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..), getZonedTime, zonedTimeToLocalTime)
import GHC.Clock (getMonotonicTime)
import Lainbit.Calendar (nameOf)
import Lainbit.Document qualified as Document
import Lainbit.Editor (Effect (..), Field (..), Model, Msg (..))
import Lainbit.Editor qualified as Editor
import Lainbit.Entry (Entry (..))
import Lainbit.Entry qualified as Entry
import Lainbit.Notes
  ( Backlink
  , Card (..)
  , Page (..)
  , PageInfo (..)
  , PageName
  , backlinks
  , isJournal
  , pageInfo
  , sameName
  )
import Lainbit.Outline (Block (..), pageProperties)
import Lainbit.Preferences (Preferences (..), loadPreferences, savePreferences)
import Lainbit.Progress (Progress, TopicProgress)
import Lainbit.Progress qualified as Progress
import Lainbit.Properties qualified as Properties
import Lainbit.Records (renameNote, reviseProgress, saveNote)
import Lainbit.Roadmap (Topic)
import Lainbit.Srs (Grade)
import Lainbit.Store (Store, exclusively, loadPages, loadProgress, openStore, trashPage, validName)
import Lainbit.Study qualified as Study
import Lainbit.Tree (Family, Placement (..), Target)
import Lainbit.Tree qualified as Tree
import Route (Route (..))
import System.FilePath ((</>))

data Session = Session
  { store :: Store
  , settings :: FilePath
  , state :: IORef State
  }

data State = State
  { route :: Route
  , today :: Day
  , hour :: Int
  , pages :: [Page]
  , infos :: [PageInfo]
  , progress :: Progress
  , due :: [Card]
  , family :: Family
  , citations :: [Backlink]
  , sheets :: Map PageName Sheet
  , front :: PageName
  , active :: Maybe Active
  , earlier :: Int
  , exam :: Exam
  , preferences :: Preferences
  , problem :: Maybe Text
  }

data Sheet = Sheet
  { model :: Model
  , unsaved :: Maybe Unsaved
  }

data Active = Active
  { key :: Int
  , revision :: Int
  , entry :: Entry
  }
  deriving stock (Show, Eq)

data Unsaved = Unsaved
  { due :: Double
  , content :: [Block]
  }

data Exam = Exam
  { queue :: [Card]
  , revealed :: Bool
  , answered :: Int
  }
  deriving stock (Show, Eq)

start :: FilePath -> IO Session
start folder = do
  store <- openStore folder
  pages <- loadPages store
  progress <- loadProgress store
  preferences <- loadPreferences settings
  (today, hour) <- moment
  state <-
    newIORef $
      arrive
        Today
        State
          { route = Today
          , today = today
          , hour = hour
          , pages = pages
          , infos = map pageInfo pages
          , progress = progress
          , due = []
          , family = Tree.family []
          , citations = []
          , sheets = Map.empty
          , front = nameOf today
          , active = Nothing
          , earlier = 5
          , exam = Exam [] False 0
          , preferences = preferences
          , problem = Nothing
          }
  pure (Session store settings state)
  where
    settings = folder </> "preferences.json"

current :: Session -> IO State
current session = readIORef session.state

moment :: IO (Day, Int)
moment = do
  LocalTime day time <- zonedTimeToLocalTime <$> getZonedTime
  pure (day, todHour time)

send :: Session -> PageName -> Msg -> IO [Effect]
send session name msg = do
  before <- current session
  case Map.lookup name before.sheets of
    Nothing -> pure []
    Just sheet -> do
      now <- getMonotonicTime
      let (changed, effects) = Editor.update msg sheet.model
          written = Sheet changed (foldl' (schedule now) sheet.unsaved effects)
          takesOver = name /= before.front && Editor.engaged changed
          others = if takesOver then Map.adjust hushed before.front before.sheets else before.sheets
          front = if takesOver then name else before.front
          held = if takesOver then Nothing else before.active
          placed = before {sheets = Map.insert name written others, front = front, active = held}
      writeIORef session.state (synced placed)
      pure effects

edit :: Session -> (Entry -> Entry) -> IO [Effect]
edit session change = do
  before <- current session
  case before.active of
    Nothing -> pure []
    Just active -> do
      let old = active.entry
          new = change old
      writeIORef session.state before {active = Just (Active active.key active.revision new)}
      if new.text /= old.text
        then send session before.front (Type new.text new.caret)
        else if new /= old then send session before.front CloseMenu else pure []

quiet :: Session -> IO ()
quiet session = modifyIORef' session.state $ \before ->
  synced before {sheets = Map.map hushed before.sheets}

hushed :: Sheet -> Sheet
hushed sheet = Sheet (Editor.quiet sheet.model) sheet.unsaved

go :: Session -> Route -> IO ()
go session destination = do
  saved <- flush session
  when saved $ do
    (today, hour) <- moment
    modifyIORef'
      session.state
      (\before -> arrive destination before {today = today, hour = hour, earlier = 5})
    settled <- current session
    keep session (visited settled.route settled.preferences)

visited :: Route -> Preferences -> Preferences
visited destination preferences = case destination of
  Trail course -> preferences {course = course}
  Open name | not (isJournal name) -> preferences {recent = take 30 (name : delete name preferences.recent)}
  _ -> preferences

arrive :: Route -> State -> State
arrive destination before = derived . synced $ case destination of
  Today -> opened Today (nameOf before.today) (nameOf before.today : earlierDays before)
  Open requested
    | name == nameOf before.today -> arrive Today before
    | otherwise -> opened (Open name) name [name]
    where
      name = maybe requested (.name) (find (sameName requested . (.name)) before.pages)
  Review ->
    (cleared Review) {exam = Exam (Study.dueOn before.today before.progress before.pages) False 0}
  _ -> cleared destination
  where
    cleared place = before {route = place, sheets = Map.empty, active = Nothing}

    opened place name names =
      before
        { route = place
        , front = name
        , active = Nothing
        , sheets = Map.fromList [(each, sheetOf before (each == name) each) | each <- names]
        }

derived :: State -> State
derived state =
  state
    { due = Study.dueOn state.today state.progress state.pages
    , family = Tree.family state.infos
    , citations = backlinks state.front state.pages
    }

earlierDays :: State -> [PageName]
earlierDays state = take state.earlier (pastDays state)

pastDays :: State -> [PageName]
pastDays state = sortOn Down [info.name | info <- state.infos, info.journal, info.name /= nameOf state.today]

sheetOf :: State -> Bool -> PageName -> Sheet
sheetOf state isMain name = Sheet model Nothing
  where
    content = maybe [] (.blocks) (find (sameName name . (.name)) state.pages)
    fresh = Editor.open (nameOf state.today) (map (.name) state.infos) content
    startsWriting = isMain && not (Tree.isUntitled name) && Document.isBlank (Editor.document fresh)
    model = if startsWriting then fst (Editor.update WriteAtEnd fresh) else fresh

showEarlier :: Session -> IO ()
showEarlier session = modifyIORef' session.state $ \before ->
  let wider = before {earlier = before.earlier + 10}
      added = Map.fromList [(name, sheetOf wider False name) | name <- earlierDays wider]
   in wider {sheets = Map.union wider.sheets added}

synced :: State -> State
synced state = state {active = found}
  where
    found = do
      sheet <- Map.lookup state.front state.sheets
      (key, field) <- Editor.activeField sheet.model
      pure $ case state.active of
        Just active
          | active.key == key
          , active.revision == field.revision
          , active.entry.text == field.input ->
              active
        _ -> Active key field.revision (Entry.start field.input field.cursor)

schedule :: Double -> Maybe Unsaved -> Effect -> Maybe Unsaved
schedule now waiting = \case
  Save blocks -> Just (Unsaved (now + 0.6) blocks)
  _ -> waiting

flush :: Session -> IO Bool
flush session = do
  before <- current session
  and
    <$> mapM (saveSheet session) (Map.keys (Map.filter (not . isNothing . (.unsaved)) before.sheets))

autosave :: Session -> IO (Maybe Double)
autosave session = do
  now <- getMonotonicTime
  before <- current session
  forM_ (Map.toList before.sheets) $ \(name, sheet) ->
    forM_ sheet.unsaved $ \waiting -> when (waiting.due <= now) (void (saveSheet session name))
  after <- current session
  let waits = [max 0 (waiting.due - now) | Just waiting <- map (.unsaved) (Map.elems after.sheets)]
  pure (if null waits then Nothing else Just (minimum waits))

saveSheet :: Session -> PageName -> IO Bool
saveSheet session name = do
  before <- current session
  case Map.lookup name before.sheets >>= (.unsaved) of
    Nothing -> pure True
    Just waiting -> do
      (day, _) <- moment
      result <- try (exclusively session.store (saveNote session.store day name waiting.content))
      case result of
        Right (page, progress) -> do
          modifyIORef' session.state $ \state ->
            catalogued (replaced page state.pages) $
              state
                { sheets = Map.adjust (waitingFor Nothing) name state.sheets
                , progress = progress
                , problem = Nothing
                }
          pure True
        Left e -> do
          now <- getMonotonicTime
          modifyIORef' session.state $ \state ->
            state
              { sheets = Map.adjust (waitingFor (Just (Unsaved (now + 3) waiting.content))) name state.sheets
              , problem = Just (explain "Não consegui salvar" e)
              }
          pure False

waitingFor :: Maybe Unsaved -> Sheet -> Sheet
waitingFor unsaved sheet = Sheet sheet.model unsaved

replaced :: Page -> [Page] -> [Page]
replaced page pages
  | any (sameName page.name . (.name)) pages =
      map (\other -> if sameName other.name page.name then page else other) pages
  | otherwise = page : pages

catalogued :: [Page] -> State -> State
catalogued pages before = derived before {pages = pages, infos = infos, sheets = sheets}
  where
    infos = map pageInfo pages
    names = map (.name) infos
    sheets
      | names == map (.name) before.infos = before.sheets
      | otherwise =
          Map.map
            (\sheet -> Sheet (fst (Editor.update (SetPages names) sheet.model)) sheet.unsaved)
            before.sheets

createPage :: Session -> Maybe PageName -> IO ()
createPage session parent = do
  before <- current session
  create session (Tree.untitled before.infos) parent

createNamed :: Session -> Text -> IO ()
createNamed session typed
  | validName name = create session name Nothing
  | otherwise = complain session "Escolha outro nome para a página."
  where
    name = T.strip typed

createLinked :: Session -> IO ()
createLinked session = do
  before <- current session
  let name = Tree.untitled before.infos
  _ <- send session before.front (LinkCreatedPage name)
  create session name (Just before.front)

create :: Session -> PageName -> Maybe PageName -> IO ()
create session name parent = do
  before <- current session
  saved <- flush session
  when saved $ do
    let exists = any (sameName name . (.name)) before.infos
        content =
          [ Block
              { indent = 0
              , text = maybe "" (Properties.toText . Map.singleton "dentro" . Tree.inside) parent
              }
          ]
    done <- if exists then pure True else writePage session before.today name content
    when done $ do
      forM_ parent $ \above -> adjust session (\p -> p {unfolded = nub (above : p.unfolded)})
      go session (Open name)

writePage :: Session -> Day -> PageName -> [Block] -> IO Bool
writePage session day name content =
  attempt session "Não consegui salvar a página" $ do
    (page, progress) <- exclusively session.store (saveNote session.store day name content)
    modifyIORef'
      session.state
      (\state -> catalogued (replaced page state.pages) state {progress = progress})

renamePage :: Session -> PageName -> Text -> IO ()
renamePage session old typed
  | name == old || T.null name = pure ()
  | not (validName name) = complain session "Escolha outro nome para a página."
  | otherwise = do
      saved <- flush session
      when saved . void . attempt session "Não consegui renomear" $ do
        result <- exclusively session.store (renameNote session.store old name)
        case result of
          Nothing -> complain session "Já existe uma nota com esse nome."
          Just progress -> do
            pages <- exclusively session.store (loadPages session.store)
            let follow each = if each == old then name else each
            adjust session (\p -> p {unfolded = map follow p.unfolded, recent = map follow p.recent})
            modifyIORef' session.state $ \before ->
              let moved = catalogued pages before {progress = progress, problem = Nothing}
               in arrive (if before.route == Open old then Open name else before.route) moved
  where
    name = T.strip typed

removePage :: Session -> PageName -> IO ()
removePage session name = do
  modifyIORef' session.state (\state -> state {sheets = Map.delete name state.sheets})
  done <-
    attempt session "Não consegui excluir" (exclusively session.store (trashPage session.store name))
  when done $ do
    modifyIORef' session.state $ \state ->
      catalogued (filter (not . sameName name . (.name)) state.pages) state
    adjust session (\p -> p {unfolded = delete name p.unfolded, recent = delete name p.recent})
  after <- current session
  when (after.route == Open name) (go session (if done then Library else Open name))

duplicatePage :: Session -> PageName -> IO ()
duplicatePage session name = do
  saved <- flush session
  before <- current session
  when saved . forM_ (find ((== name) . (.name)) before.pages) $ \page -> do
    let copy = Tree.fresh (name <> " (cópia)") before.infos
        bare = rewritten [SetProperty "fixada" Nothing, SetProperty "ordem" Nothing] page.blocks
    done <- writePage session before.today copy bare
    when done (go session (Open copy))

setProperty :: Session -> PageName -> Text -> Maybe Text -> IO ()
setProperty session name key value = do
  before <- current session
  if Map.member name before.sheets
    then do
      _ <- send session name msg
      void (saveSheet session name)
    else forM_ (find ((== name) . (.name)) before.pages) $ \page ->
      void (writePage session before.today name (rewritten [msg] page.blocks))
  where
    msg = SetProperty key value

rewritten :: [Msg] -> [Block] -> [Block]
rewritten msgs blocks = Document.toBlocks (Editor.document (foldl' step (Editor.open "" [] blocks) msgs))
  where
    step model msg = fst (Editor.update msg model)

movePage :: Session -> PageName -> Target -> IO ()
movePage session name target = do
  before <- current session
  forM_ (Tree.place before.infos name target) $ \placement -> do
    setProperty session name "dentro" (Tree.inside <$> placement.parent)
    forM_ (zip [0 :: Int ..] placement.siblings) $ \(index, sibling) -> do
      let order = T.pack (show index)
          known = find ((== sibling) . (.name)) before.pages >>= Map.lookup "ordem" . pageProperties . (.blocks)
      unless (known == Just order) (setProperty session sibling "ordem" (Just order))

changeTopic :: Session -> Topic -> TopicProgress -> IO ()
changeTopic session topic new = do
  (day, _) <- moment
  void (revise session (Study.changeTopic day topic new))

reveal :: Session -> IO ()
reveal session = modifyIORef' session.state $ \state ->
  state {exam = Exam state.exam.queue True state.exam.answered}

answer :: Session -> Grade -> IO ()
answer session grade = do
  before <- current session
  forM_ (take 1 before.exam.queue) $ \card -> do
    (day, _) <- moment
    done <- revise session (Progress.recordReview day card.cardId grade)
    when done . modifyIORef' session.state $ \state ->
      state {exam = Exam (Study.requeue grade state.exam.queue) False (state.exam.answered + 1)}

revise :: Session -> (Progress -> Progress) -> IO Bool
revise session change = attempt session "Não consegui salvar o progresso" $ do
  progress <- exclusively session.store (reviseProgress session.store change)
  modifyIORef' session.state (\state -> derived state {progress = progress})

prefer :: Session -> Text -> Maybe Text -> IO ()
prefer session track teacher = adjust session (\p -> p {teachers = Map.alter (const teacher) track p.teachers})

toggleSidebar :: Session -> IO ()
toggleSidebar session = adjust session (\p -> p {sidebarHidden = not p.sidebarHidden})

toggleUnfolded :: Session -> PageName -> IO ()
toggleUnfolded session name =
  adjust
    session
    (\p -> p {unfolded = if name `elem` p.unfolded then delete name p.unfolded else name : p.unfolded})

adjust :: Session -> (Preferences -> Preferences) -> IO ()
adjust session change = do
  state <- current session
  keep session (change state.preferences)

keep :: Session -> Preferences -> IO ()
keep session new = do
  state <- current session
  when (new /= state.preferences) $ do
    modifyIORef' session.state (\before -> before {preferences = new})
    void (attempt session "Não consegui salvar as preferências" (savePreferences session.settings new))

dismiss :: Session -> IO ()
dismiss session = modifyIORef' session.state (\state -> state {problem = Nothing})

complain :: Session -> Text -> IO ()
complain session what = modifyIORef' session.state (\state -> state {problem = Just what})

attempt :: Session -> Text -> IO () -> IO Bool
attempt session what action =
  try action >>= \case
    Right () -> pure True
    Left e -> False <$ complain session (explain what e)

explain :: Text -> IOException -> Text
explain what e = what <> ": " <> T.pack (displayException e)
