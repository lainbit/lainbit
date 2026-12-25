module Main (main) where

import Control.Exception (IOException, try)
import Control.Monad (forM_)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (modifyIORef, newIORef, readIORef, writeIORef)
import Data.List (nub, permutations, sort, subsequences)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (addDays, fromGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Lainbit.Body qualified as Body
import Lainbit.Curriculum (curriculum)
import Lainbit.Dates qualified as Dates
import Lainbit.Dissection (Dissection (trial))
import Lainbit.Dissection qualified as Dissection
import Lainbit.Drills qualified as Drills
import Lainbit.Editor (Field (cursor))
import Lainbit.Editor qualified as Editor
import Lainbit.Essay (Essay (..), Theme (Theme), gradeOf)
import Lainbit.Exam (Board (Fuvest, Inep))
import Lainbit.Exam qualified as Exam
import Lainbit.Facts (answerOf)
import Lainbit.Format qualified as Format
import Lainbit.Hunt (Hunt (..))
import Lainbit.Lessons (lessonsOf)
import Lainbit.Mobile.Admission (Admission (..))
import Lainbit.Mobile.Admission qualified as Admission
import Lainbit.Mobile.Atlas (Chart (..), Edge (..), Place (..), chart, nodeHeight)
import Lainbit.Mobile.Clock qualified as Clock
import Lainbit.Mobile.Copying qualified as Copying
import Lainbit.Mobile.Drafting (Drafting (..), Edit (..), undrafted)
import Lainbit.Mobile.Dress (dress)
import Lainbit.Mobile.Drilling (Drilling (..))
import Lainbit.Mobile.Drilling qualified as Drilling
import Lainbit.Mobile.Exploring (Exploring (..))
import Lainbit.Mobile.Exploring qualified as Exploring
import Lainbit.Mobile.Finder (Found (..), choices)
import Lainbit.Mobile.Footsteps (freshen)
import Lainbit.Mobile.Lessons
  ( Slice (..)
  , isUnfolded
  , itemPage
  , lessonsIn
  , nextLesson
  , resumeAt
  , slices
  , videoOf
  )
import Lainbit.Mobile.Menu qualified as Menu
import Lainbit.Mobile.Milestones qualified as Milestones
import Lainbit.Mobile.Model
  ( Aspect (ByBoard)
  , Choice (..)
  , Corner (..)
  , Destination (..)
  , ExamChoice (..)
  , Model (..)
  , Msg (..)
  , Screen (..)
  , Section (..)
  , Watch (..)
  , open
  , propertiesOf
  )
import Lainbit.Mobile.Model qualified as Model
import Lainbit.Mobile.Notebook qualified as Notebook
import Lainbit.Mobile.Pieces (leadingTo)
import Lainbit.Mobile.Planning qualified as Planning
import Lainbit.Mobile.Practice
  ( Practice (..)
  , Round (..)
  , Training (Carding, Focusing, Moving, OnBoard, Restarting)
  , idle
  )
import Lainbit.Mobile.Practice qualified as Practice
import Lainbit.Mobile.Reckoning (Reckoning (..))
import Lainbit.Mobile.Reckoning qualified as Reckoning
import Lainbit.Mobile.Rehearsal
  ( Ask (..)
  , Rehearsal (sheet)
  , Sheet (questions)
  , Step
    ( Aiming
    , Asking
    , Beginning
    , Choosing
    , Deleting
    , Erasing
    , Essaying
    , Facing
    , Flagging
    , HandIn
    , Hitting
    , Keeping
    , Leave
    , Noting
    , Picking
    , Titling
    )
  , offerOf
  )
import Lainbit.Mobile.Rehearsal qualified as Rehearsal
import Lainbit.Mobile.Rich (Touch (..), touched)
import Lainbit.Mobile.Session
import Lainbit.Mobile.Settings
import Lainbit.Mobile.Settings qualified as Settings
import Lainbit.Mobile.Studies (Studies (..))
import Lainbit.Mobile.Syllabus qualified as Syllabus
import Lainbit.Mobile.Tape (Listening (at), Step (..), Tape (..))
import Lainbit.Mobile.Tape qualified as Tape
import Lainbit.Mobile.Theater (Step (PlayPause, Reach, Retry, Rewind), Theater (..))
import Lainbit.Mobile.Tokens (bg, foreground)
import Lainbit.Mobile.Trail (trail)
import Lainbit.Mock (Mock (..), Part (area), Sitting (..), Taken (..), averageOf, hitsOf)
import Lainbit.Moment (Moment (..))
import Lainbit.Moment qualified as Moment
import Lainbit.Notes (Card (..), Page (..), PageInfo (..), allCards, pageInfo)
import Lainbit.Organs (Spot (key))
import Lainbit.Organs qualified as Organs
import Lainbit.Outline (Block (..))
import Lainbit.Picture (Picture (..))
import Lainbit.Picture qualified as Picture
import Lainbit.Progress
  ( Mark (..)
  , Progress (reviews)
  , TopicProgress (..)
  , emptyProgress
  , updateTopic
  )
import Lainbit.Questions
  ( Area (..)
  , Language (..)
  , Origin (..)
  , Question (..)
  , Shelf (..)
  , topicsOn
  )
import Lainbit.Questions qualified as Questions
import Lainbit.Roadmap (Course (Computing, Enem), Lesson (..), Topic (..), Track (..))
import Lainbit.Round (Round (..))
import Lainbit.Sisu qualified as Sisu
import Lainbit.Sitting (Offer (..), offersOf)
import Lainbit.Sound qualified as Sound
import Lainbit.Srs (Grade (..))
import Lainbit.Srs qualified as Srs
import Lainbit.Study qualified as Study
import Lainbit.Table qualified as Table
import Lainbit.Training (Focus (..), Pick (question), Subject (..))
import Lainbit.Tree qualified as Tree
import Native.Diff (NodeId, Op (..), patch, render)
import Native.Runtime (App (..), Device (..), Steering (..), Tune (..), Window (..))
import Native.View hiding (Place)
import System.Directory
  ( copyFile
  , createDirectoryIfMissing
  , doesFileExist
  , getTemporaryDirectory
  , removePathForcibly
  )
import System.FilePath ((</>))
import Test.Hspec

data Live = Live
  { kinds :: Map NodeId Widget
  , traits :: Map NodeId (Map PropKey Prop)
  , heard :: Map NodeId [Event]
  , kids :: Map NodeId [NodeId]
  , top :: Maybe NodeId
  }

data Shape = Shape Widget [Prop] [Event] [Shape]
  deriving stock (Show, Eq)

blank :: Live
blank = Live Map.empty Map.empty Map.empty Map.empty Nothing

run :: Live -> [Op] -> Live
run = foldl' step
  where
    step live = \case
      Create n w ->
        live
          { kinds = Map.insert n w live.kinds
          , traits = Map.insert n Map.empty live.traits
          , kids = Map.insert n [] live.kids
          }
      Set n p -> live {traits = Map.adjust (Map.insert (propKey p) p) n live.traits}
      Unset n k -> live {traits = Map.adjust (Map.delete k) n live.traits}
      Listen n e -> live {heard = Map.insertWith (<>) n [e] live.heard}
      Mute n e -> live {heard = Map.adjust (filter (/= e)) n live.heard}
      Insert p i c -> live {kids = Map.adjust (\cs -> take i cs <> [c] <> drop i cs) p live.kids}
      Detach p c -> live {kids = Map.adjust (filter (/= c)) p live.kids}
      Destroy n -> live {kinds = Map.delete n live.kinds}
      Root n -> live {top = Just n}

shape :: Live -> NodeId -> Shape
shape live n =
  Shape
    (live.kinds Map.! n)
    (Map.elems (Map.findWithDefault Map.empty n live.traits))
    (Map.findWithDefault [] n live.heard)
    (map (shape live) (Map.findWithDefault [] n live.kids))

shown :: Live -> Maybe Shape
shown live = shape live <$> live.top

fresh :: View () -> Maybe Shape
fresh view = let (_, ops, _) = render 0 view in shown (run blank ops)

patched :: View () -> View () -> (Live, [Op], [Op])
patched old new =
  let (node, first, next) = render 0 old
      (_, second, _) = patch next node new
   in (run (run blank first) second, first, second)

cleared, given :: Op -> [PropKey]
cleared op = [key | Unset _ key <- [op]]
given op = [propKey prop | Set _ prop <- [op]]

list :: [Text] -> View ()
list items = column [gap 8] [label [keyed i] i | i <- items]

creates :: [Op] -> Int
bank :: Text -> IO ByteString
bank path = either missing id <$> try (BS.readFile ("../frontend/public/" <> T.unpack path))
  where
    missing :: IOException -> ByteString
    missing = const BS.empty

shelved :: IO [Shelf]
shelved = do
  index <- bank "questions/index.json"
  let entries = fromMaybe [] (Aeson.decodeStrict index) :: [Aeson.Value]
      ours = filter isOurs entries
  either fail pure (Aeson.eitherDecode (Aeson.encode ours))
  where
    isOurs = \case
      Aeson.Object entry -> KeyMap.lookup "exam" entry `elem` map Just ["enem", "fuvest", "unicamp", "unesp"]
      _ -> False

creates ops = length [() | Create {} <- ops]

keysIn :: View msg -> [Text]
keysIn node = maybe id (:) node.key (concatMap keysIn node.children)

head' :: [a] -> a
head' = foldr const (error "nothing here")

frontOf :: Prompt -> Text
frontOf = \case
  Flash card -> card.front
  Recollect topic -> topic.title
  Locate spot -> spot.key

deviceOn :: FilePath -> Window -> Device
deviceOn folder window =
  Device
    { window
    , folder
    , browse = const (pure ())
    , asset = bank
    , copy = const (pure ())
    , play = const (pure ())
    , steer = const (pure ())
    , pick = const (pure ())
    , snap = const (pure ())
    , export = \_ _ -> pure ()
    , bring = const (pure ())
    , remind = \_ _ _ -> pure True
    , dictate = const (pure True)
    , cease = pure ()
    , tune = const (pure ())
    , hear = pure (False, 0)
    }

main :: IO ()
main = hspec $ do
  let window = Window {across = 412, down = 915}
      app = trail (deviceOn "." window)
      steps =
        foldl
          (\model msg -> model >>= app.update msg)
          (pure (open window Nothing (fromGregorian 2026 1 1) emptyProgress))
      onBank =
        foldl
          (\model msg -> model >>= app.update msg)
          ( do
              found <- shelved
              let blank' = open window Nothing (fromGregorian 2026 1 1) emptyProgress
              pure blank' {practice = idle {shelves = found}}
          )
  describe "areas" $ do
    let onAreas = Go (Areas (Just Foundations))
        panelOf = "unfolded-primeiro-programa"
    it "unfolds a stop and folds it on a second tap" $ do
      once <- steps [onAreas, Unfold "primeiro-programa"]
      twice <- steps [onAreas, Unfold "primeiro-programa", Unfold "primeiro-programa"]
      keysIn (app.view once) `shouldContain` [panelOf]
      keysIn (app.view twice) `shouldNotContain` [panelOf]
    it "folds the panel on back before leaving the screen" $ do
      unfolded <- steps [onAreas, Unfold "primeiro-programa"]
      returned <- maybe (pure unfolded) (\msg -> app.update msg unfolded) (app.back unfolded)
      keysIn (app.view returned) `shouldContain` ["areas"]
      keysIn (app.view returned) `shouldNotContain` [panelOf]
    it "forgets the panel when leaving the screen" $ do
      returned <-
        steps
          [ onAreas
          , Unfold "primeiro-programa"
          , Go (Discipline "primeiro-programa")
          , Back
          ]
      keysIn (app.view returned) `shouldNotContain` [panelOf]
  describe "window" $ do
    let sideways = Window {across = 915, down = 412}
    it "keeps the screen and whatever is open when the phone turns" $ do
      let panel = "unfolded-primeiro-programa"
      rotated <- steps [Go (Areas (Just Foundations)), Unfold "primeiro-programa", app.resized sideways]
      rotated.window `shouldBe` sideways
      keysIn (app.view rotated) `shouldContain` ["areas"]
      keysIn (app.view rotated) `shouldContain` [panel]
    it "hides the top bar only while writing on a short window" $ do
      let page = "2026-01-01"
          writing = [Write page [Editor.WriteAtEnd]]
      upright <- steps writing
      short <- steps (app.resized sideways : writing)
      resting <- steps [app.resized sideways]
      keysIn (app.view upright) `shouldContain` ["top"]
      keysIn (app.view short) `shouldNotContain` ["top"]
      keysIn (app.view resting) `shouldContain` ["top"]
  describe "projects" $ do
    let locked = "desenho-de-programas"
    it "keeps locked projects folded until asked" $ do
      folded <- steps [Go Projects]
      shownLater <- steps [Go Projects, ToggleLater]
      keysIn (app.view folded) `shouldContain` ["primeiro-programa"]
      keysIn (app.view folded) `shouldNotContain` [locked]
      keysIn (app.view shownLater) `shouldContain` [locked]
    it "folds them again when coming back" $ do
      returned <- steps [Go Projects, ToggleLater, Go (Discipline locked), Back]
      keysIn (app.view returned) `shouldNotContain` [locked]
  describe "journal" $ do
    let day = "2026-01-01"
        key content = Typing day content (T.length content)
        begun = [Write day [Editor.WriteAtEnd]]
        texts model = [(block.indent, block.text) | page <- model.pages, page.name == day, block <- page.blocks]
        focused model = snd <$> Editor.activeField (Notebook.sheet day model.notebook)
    it "opens on the journal" $ do
      model <- steps []
      keysIn (app.view model) `shouldContain` ["journal"]
    it "keeps what is typed and splits the line on enter" $ do
      model <- steps (begun <> [key "um", Typing day "um\n" 3, key "dois"])
      texts model `shouldBe` [(0, "um"), (0, "dois")]
    it "splits in the middle of a line, leaving the caret on the new one" $ do
      model <- steps (begun <> [key "umdois", Typing day "um\ndois" 3])
      texts model `shouldBe` [(0, "um"), (0, "dois")]
      fmap (.cursor) (focused model) `shouldBe` Just 0
    it "keeps the same native field when enter opens a new line" $ do
      typed <- steps (begun <> [key "um"])
      split <- steps (begun <> [key "um", Typing day "um\n" 3])
      let (node, _, next) = render 0 (settle (app.view typed))
          (_, ops, _) = patch next node (settle (app.view split))
      [w | Create _ w <- ops, w == Field] `shouldBe` []
    it "turns pasted lines into blocks" $ do
      model <- steps (begun <> [key "a\nb\nc"])
      texts model `shouldBe` [(0, "a"), (0, "b"), (0, "c")]
    it "writes the answer of a card inside it and queues the card" $ do
      model <-
        steps
          ( begun
              <> [ key "O que é um gene?"
                 , Write day [Editor.Apply Format.Card (Editor.Range 16 16)]
                 , Typing day "O que é um gene?\n #card" 17
                 , key "Um trecho de DNA"
                 , Rest
                 ]
          )
      texts model `shouldBe` [(0, "O que é um gene? #card"), (1, "Um trecho de DNA")]
      map frontOf model.session.queue `shouldBe` ["O que é um gene?"]
    it "joins a line with the one above when erasing at its start" $ do
      model <-
        steps
          ( begun
              <> [ key "um"
                 , Typing day "um\n" 3
                 , key "dois"
                 , Write day [Editor.JoinAbove]
                 ]
          )
      texts model `shouldBe` [(0, "umdois")]
      fmap (.cursor) (focused model) `shouldBe` Just 2
    it "shows the toolbar only while writing, and back puts the tabs back" $ do
      writing <- steps begun
      closed <- maybe (pure writing) (\msg -> app.update msg writing) (app.back writing)
      keysIn (app.view writing) `shouldContain` ["toolbar"]
      keysIn (app.view writing) `shouldNotContain` ["tabs"]
      keysIn (app.view closed) `shouldContain` ["tabs"]
    it "offers commands after a slash and applies the chosen one" $ do
      offered <- steps (begun <> [key "/tar"])
      chosen <- steps (begun <> [key "/tar", Write day [Editor.Choose 0]])
      keysIn (app.view offered) `shouldContain` ["suggestions"]
      texts chosen `shouldBe` [(0, "TODO ")]
    it "lays the month out from sunday, and never turns past this month" $ do
      now <- steps []
      keysIn (app.view now) `shouldContain` ["4", "2026-01-01", "5", "2026-01-02"]
      ahead <- steps [TurnMonth (-1)]
      ahead.monthsBack `shouldBe` 0
      december <- steps [TurnMonth 1]
      keysIn (app.view december) `shouldContain` ["2025-12-31"]
  describe "pages" $ do
    let names model = map (.name) model.pages
        contents name model = [map (.text) page.blocks | page <- model.pages, page.name == name]
        created = [NewPage Nothing, Naming "Sem título" "Receitas", Rest]

    it "creates a page under the name that was typed" $ do
      model <- steps created
      take 1 model.screens `shouldBe` [Note "Receitas"]
      names model `shouldContain` ["Receitas"]
      names model `shouldNotContain` ["Sem título"]

    it "moves on to the first line when enter is pressed in the title" $ do
      model <- steps [NewPage Nothing, Naming "Sem título" "Receitas\n"]
      model.notebook.front `shouldBe` Just "Receitas"

    it "keeps what is typed in a page" $ do
      model <- steps (created <> [Write "Receitas" [Editor.WriteAtEnd], Typing "Receitas" "Bolo" 4])
      contents "Receitas" model `shouldBe` [["Bolo"]]

    it "refuses the name of another page and says why" $ do
      model <- steps (created <> [NewPage Nothing, Naming "Sem título" "receitas", Rest])
      model.notice `shouldBe` Just "Já existe uma nota com esse nome."
      length (filter (== "Receitas") (names model)) `shouldBe` 1

    it "follows the links when a page is renamed" $ do
      let day = "2026-01-01"
      model <-
        steps
          ( created
              <> [ Tab Journal
                 , Write day [Editor.WriteAtEnd]
                 , Typing day "ver [[Receitas]]" 16
                 , Rest
                 , Open "Receitas"
                 , Naming "Receitas" "Doces"
                 , Rest
                 ]
          )
      contents day model `shouldBe` [["ver [[Doces]]"]]

    it "paints the page with the chosen color" $ do
      model <- steps (created <> [Write "Receitas" [Editor.SetProperty "cor" (Just "verde")]])
      propertiesOf model "Receitas" `shouldBe` Map.singleton "cor" "verde"

    it "leaves the cover out of a page inside another, until asked" $ do
      let inner = created <> [NewPage (Just "Receitas"), Naming "Sem título" "Doces", Rest]
      plain <- steps inner
      covered <- steps (inner <> [Write "Doces" [Editor.SetProperty "cover" (Just "shown")]])
      keysIn (app.view plain) `shouldNotContain` ["art"]
      keysIn (app.view covered) `shouldContain` ["art"]

    it "removes a page and returns to where it was opened" $ do
      model <- steps (Tab Library : created <> [Remove "Receitas"])
      names model `shouldNotContain` ["Receitas"]
      model.screens `shouldBe` [Library]

    it "opens the discipline of a page named after a topic" $ do
      forM_ (take 1 curriculum) $ \topic -> do
        model <- steps [Open topic.title]
        take 1 model.screens `shouldBe` [Discipline topic.slug]

  describe "discipline" $ do
    let on topic msgs = steps (Go (Discipline topic.slug) : msgs)
        topicAt slug = foldr const (error "no topic") (Study.topicAt slug)
        algorithms = topicAt "algoritmos"
        has model = (`elem` keysIn (app.view model))
        addresses model topic = map (.url) (lessonsIn model topic)
        unfolded model topic = [slice.name | slice <- slices model topic, isUnfolded model topic slice.name]
    it "opens only the part of the next lecture" $ do
      model <- on algorithms []
      unfolded model algorithms `shouldBe` ["Fundamentos"]
    it "keeps a finished part open and opens the next one" $ do
      model <- on algorithms []
      let first = foldr const (error "no part") (slices model algorithms)
      finished <- on algorithms [Watch algorithms lesson.url Watched | lesson <- first.lessons]
      unfolded finished algorithms `shouldBe` ["Fundamentos", "Ordenação"]
    it "folds and unfolds a part by hand" $ do
      let turning isOpen = Browsing (Syllabus.Unfold "algoritmos" "Fundamentos" isOpen)
      folded <- on algorithms [turning False]
      unfolded folded algorithms `shouldBe` []
      again <- app.update (turning True) folded
      unfolded again algorithms `shouldBe` ["Fundamentos"]
    it "has the next three lectures of a long part until asked for all" $ do
      untried <- steps []
      let (topic, long) =
            foldr
              const
              (error "no long part")
              [ (one, slice)
              | one <- curriculum
              , slice <- slices untried one
              , length slice.lessons > 4
              , isUnfolded untried one slice.name
              ]
          urls = map (.url) long.lessons
          listed model = filter (`elem` urls) (keysIn (app.view model))
      short <- on topic []
      listed short `shouldBe` take 3 urls
      further <- app.update (Watch topic (head' urls) Watched) short
      listed further `shouldBe` take 3 (drop 1 urls)
      whole <- app.update (Browsing (Syllabus.Lengthen topic.slug long.name)) short
      listed whole `shouldBe` urls
    it "keeps the notes of an item on a page inside the discipline" $ do
      let item = "Notação assintótica"
          page = itemPage algorithms item
          note = Browsing (Syllabus.Annotate page)
      closed <- on algorithms []
      has closed "unwritten" `shouldBe` False
      opened <- app.update note closed
      has opened "unwritten" `shouldBe` True
      written <- app.update (Jot algorithms item) opened >>= app.update (Typing page "limite" 6)
      has written "unwritten" `shouldBe` False
      map (.name) written.pages `shouldMatchList` [algorithms.title, page]
      Map.lookup "dentro" (propertiesOf written page) `shouldBe` Just (Tree.inside algorithms.title)
      has written ("outline-" <> page) `shouldBe` True
    it "offers to start over only while learning" $ do
      untried <- on algorithms []
      has untried "restart" `shouldBe` False
      learning <- app.update (Watch algorithms (head' (addresses untried algorithms)) Watched) untried
      has learning "restart" `shouldBe` True
    it "hides the tip for good" $ do
      untried <- on algorithms []
      has untried "tip" `shouldBe` True
      hidden <- app.update (Browsing Syllabus.HideTip) untried
      has hidden "tip" `shouldBe` False
    it "lets only the thumbnail give way in a lecture card" $ do
      model <- on algorithms []
      let nodesOf node = node : concatMap nodesOf node.children
          cards = [node | node <- nodesOf (app.view model), node.widget == Supple]
          yielding card = [inner.key | inner <- card.children, KShrink `elem` map propKey inner.props]
      nub (map yielding cards) `shouldBe` [[Just "cover"]]
    it "lists the books of the discipline" $ do
      model <- on algorithms []
      has model "books" `shouldBe` True
  describe "studies" $ do
    let offers model = (`elem` keysIn (app.view model))
        newcomer = do
          model <- steps []
          pure model {studies = Nothing, screens = [Welcome]}
        continued msgs begun = foldl (\model msg -> model >>= app.update msg) begun msgs
        coursesOf model = (.courses) <$> model.studies
    it "asks a newcomer what to study, without tabs" $ do
      model <- newcomer
      offers model "start" `shouldBe` True
      offers model "tabs" `shouldBe` False
      offers model "toggle" `shouldBe` False
    it "leads whoever prepares for an exam to the plan" $ do
      model <- continued [Embark (Vestibular Setup)] newcomer
      model.screens `shouldBe` [Vestibular Setup, Journal]
      coursesOf model `shouldBe` Just [Enem]
      offers model "Prova" `shouldBe` True
      offers model "Computação" `shouldBe` False
    it "keeps at least one course marked" $ do
      same <- continued [Pursue Enem] newcomer
      coursesOf same `shouldBe` Just [Enem]
      swapped <- continued [Pursue Computing, Pursue Enem, Embark Course] newcomer
      coursesOf swapped `shouldBe` Just [Computing]
      swapped.screens `shouldBe` [Course, Journal]
    it "offers on the journal the course seen last" $ do
      let onJournal tab = continued [Tab tab, Tab Journal] (steps [])
      exam <- onJournal (Vestibular Today)
      (.latest) <$> exam.studies `shouldBe` Just Enem
      computing <- onJournal Course
      (.latest) <$> computing.studies `shouldBe` Just Computing
      keysIn (app.view exam) `shouldNotBe` keysIn (app.view computing)
    it "switches courses from the menu" $ do
      opened <- steps [Choose Menu, Choose StudiesChoice]
      offers opened "options" `shouldBe` True
      offers opened "exam" `shouldBe` True
      without <- app.update (Pursue Enem) opened
      offers without "exam" `shouldBe` False
      offers without "options" `shouldBe` True
    it "greets only once, and never someone who already has notes" $ do
      folder <- (</> "lainbit-first-steps") <$> getTemporaryDirectory
      removePathForcibly folder
      createDirectoryIfMissing True folder
      let device = deviceOn folder window
          launch = (trail device).initial
      first <- launch
      first.screens `shouldBe` [Welcome]
      map (.name) first.pages `shouldBe` ["Comece por aqui"]
      length first.session.queue `shouldBe` 3
      again <- launch
      again.screens `shouldBe` [Welcome]
      settled <-
        (trail device).update (Embark Journal) again >>= (trail device).update (Remove "Comece por aqui")
      settled.pages `shouldBe` []
      later <- launch
      (later.screens, later.pages) `shouldBe` ([Journal], [])
      mapM_ (removePathForcibly . (folder </>)) ["greeted.txt", "studies.txt"]
      writeFile (folder </> "pages" </> "Ideias.md") "- uma"
      known <- launch
      known.screens `shouldBe` [Journal]
      map (.name) known.pages `shouldBe` ["Ideias"]
      coursesOf known `shouldBe` Just [Enem, Computing]
      removePathForcibly folder
  describe "menu" $ do
    let named name = [NewPage Nothing, Naming "Sem título" name, Rest]
        within = [NewPage (Just "Receitas"), Naming "Sem título" "Doces", Rest]
        names model = map (.name) model.pages
        shownKeys model = keysIn (app.view model)

    it "keeps an unnamed page inside its parent while it is written" $ do
      model <-
        steps
          ( named "Receitas"
              <> [ NewPage (Just "Receitas")
                 , Write "Sem título" [Editor.WriteAtEnd]
                 , Typing "Sem título" "Bolo" 4
                 ]
          )
      Map.lookup "dentro" (propertiesOf model "Sem título") `shouldBe` Just "[[Receitas]]"

    it "opens over the screen, unfolded down to the current page, and back closes it" $ do
      menu <- steps (named "Receitas" <> within <> [Choose Menu])
      shownKeys menu `shouldContain` ["drawer"]
      shownKeys menu `shouldContain` ["Doces"]
      closed <- maybe (pure menu) (\msg -> app.update msg menu) (app.back menu)
      shownKeys closed `shouldNotContain` ["drawer"]
      take 1 closed.screens `shouldBe` [Note "Doces"]

    it "folds the courses away and brings them back" $ do
      away <- steps [Choose Menu, FoldCourses]
      shownKeys away `shouldNotContain` ["projects"]
      back' <- steps [Choose Menu, FoldCourses, FoldCourses]
      shownKeys back' `shouldContain` ["projects"]

    it "renames a page without leaving the menu" $ do
      model <-
        steps
          ( named "Receitas"
              <> [ Tab Journal
                 , Choose Menu
                 , Choose (PageOptions "Receitas" (Contact 0 0 0 0 0))
                 , Naming "Receitas" "Receitas"
                 , Naming "Receitas" "Bolos\n"
                 ]
          )
      names model `shouldBe` ["Bolos"]
      model.choosing `shouldBe` Just Menu
      model.screens `shouldBe` [Journal]

    it "duplicates the content but not the pin" $ do
      model <-
        steps
          ( named "Receitas"
              <> [ Write "Receitas" [Editor.WriteAtEnd]
                 , Typing "Receitas" "Bolo" 4
                 , Pin "Receitas"
                 , Duplicate "Receitas"
                 ]
          )
      take 1 model.screens `shouldBe` [Note "Receitas (cópia)"]
      Map.member "fixada" (propertiesOf model "Receitas") `shouldBe` True
      propertiesOf model "Receitas (cópia)" `shouldBe` Map.empty
      [map (.text) page.blocks | page <- model.pages, page.name == "Receitas (cópia)"]
        `shouldBe` [["Bolo"]]

    it "moves a page into the one above it and out again" $ do
      let roots model = map (.name) (Tree.roots (map pageInfo model.pages))
          start = named "Arroz" <> named "Feijão"
      nested <- steps (start <> [Move "Feijão" (Tree.Within "Arroz")])
      roots nested `shouldBe` ["Arroz"]
      out <-
        steps
          ( start
              <> [ Move "Feijão" (Tree.Within "Arroz")
                 , Move "Feijão" (Tree.Above "Arroz")
                 ]
          )
      roots out `shouldBe` ["Feijão", "Arroz"]

  describe "colours" $ do
    it "blends a translucent colour over a solid one" $
      argb (Over (Faded 0.5 (rgb 0xffffff)) (rgb 0x000000)) `shouldBe` 0xff808080

    it "keeps the hidden channels of a colour that faded away" $
      argb (Faded 0 (rgb 0x123456)) `shouldBe` 0x00123456

    it "finds named colours inside blends" $
      recolored (`lookup` [("sky", 0xff0000ff)]) (Faded 0.5 (Named "sky" 0xff000000))
        `shouldBe` Solid 0x800000ff

  describe "settings" $ do
    let wardrobe settings =
          ( dress
              settings
              ( label
                  [ ink foreground
                  , fill bg
                  , corner 26
                  , face "body" 400
                  ]
                  "x"
              )
          ).props
        texts view = [content | Text content <- view.props] <> concatMap texts view.children

    it "dresses a view in the chosen theme, font and corners" $ do
      let props = wardrobe standard {theme = Paper, prose = Lexend, corners = Square}
      props `shouldContain` [Ink (Solid 0xff2a2319)]
      props `shouldContain` [Fill (Solid 0xfff8f1e3)]
      props `shouldContain` [Corner 3]
      props `shouldContain` [Face "lexend" 400]

    it "leaves circles round whatever the corners" $
      (dress standard {corners = Square} (label [height 20, corner 10] "1")).props
        `shouldContain` [Corner 10]

    it "leaves no colour or font without a theme on any screen" $ do
      let loose = \case
            Ink (Named name _) -> [name]
            Fill (Named name _) -> [name]
            Tint (Named name _) -> [name]
            Face family _ | family `elem` ["display", "body"] -> [family]
            _ -> []
          unresolved view = concatMap loose view.props <> concatMap unresolved view.children
      forM_
        ( [[Choose (Customization each)] | each <- [minBound .. maxBound]]
            <> [ [Choose Menu]
               , [Choose Searching]
               , [Tab Course]
               , [Tab Library]
               ]
        )
        $ \msgs -> do
          model <- steps msgs
          unresolved (app.view model) `shouldBe` []

    it "applies a preset and takes it off again" $
      forM_ presets $ \preset -> do
        toggled preset standard `shouldSatisfy` (`wearing` preset)
        toggled preset (toggled preset standard) `shouldBe` standard

    it "takes the suggestion, streak and bear off the journal" $ do
      plain <- steps []
      keysIn (app.view plain) `shouldContain` ["panel"]
      keysIn (app.view plain) `shouldContain` ["friend"]
      hidden <- steps [Adjust standard {suggestion = False, friend = False}]
      keysIn (app.view hidden) `shouldNotContain` ["panel"]
      keysIn (app.view hidden) `shouldNotContain` ["speech"]
      keysIn (app.view hidden) `shouldNotContain` ["friend"]

    it "offers to go back only when something changed" $ do
      same <- steps [Choose (Customization Colors)]
      texts (app.view same) `shouldNotContain` ["Voltar tudo ao padrão"]
      changed <- steps [Choose (Customization Colors), Adjust standard {Settings.theme = Ocean}]
      texts (app.view changed) `shouldContain` ["Voltar tudo ao padrão"]

    it "survives being written down and read back" $ do
      let chosen = standard {theme = Wine, accent = "rosa", size = Huge}
      read (show chosen) `shouldBe` chosen

  describe "finder" $ do
    let named name = [NewPage Nothing, Naming "Sem título" name, Rest]
        searching query = [Choose Searching, Search query]
        labels model = [(choice.label, choice.hint) | choice <- choices model]

    it "finds pages without minding accents or case" $ do
      model <- steps (named "Equações" <> searching "equacoes")
      take 1 (labels model) `shouldBe` [("Equações", "")]

    it "puts the last opened pages first" $ do
      model <-
        steps
          ( named "Arroz"
              <> named "Feijão"
              <> [ Open "Arroz"
                 , Tab Journal
                 , Choose Searching
                 ]
          )
      take 2 (map fst (labels model)) `shouldBe` ["Arroz", "Feijão"]

    it "offers to create only what does not exist" $ do
      missing <- steps (named "Arroz" <> searching "Arr")
      last (labels missing) `shouldBe` ("Arr", "criar página")
      existing <- steps (named "Arroz" <> searching "arroz")
      map snd (labels existing) `shouldNotContain` ["criar página"]

    it "creates a page with the typed name and opens it" $ do
      model <- steps (searching "Feijão" <> [CreateNamed "Feijão"])
      take 1 model.screens `shouldBe` [Note "Feijão"]
      model.choosing `shouldBe` Nothing

    it "searches the lectures from three letters on" $ do
      short <- steps (searching "al")
      long <- steps (searching "algoritmo")
      filter ("aula de" `T.isPrefixOf`) (map snd (labels short)) `shouldBe` []
      filter ("aula de" `T.isPrefixOf`) (map snd (labels long)) `shouldNotBe` []

  describe "map" $ do
    let page name content = pageInfo Page {name, blocks = [Block 0 content]}
        infos =
          [ page "Receitas" "ver [[doces]] e [[Nada]]"
          , page "Doces" "ver [[Receitas]]"
          , page "Ideias" "soltas"
          , page "2026-01-01" "li [[Ideias]]"
          , page "2026-01-02" "dia sem ligação"
          ]
        drawn = chart 372 infos

    it "shows the pages and only the days that link to something" $
      map (.name) drawn.places `shouldBe` ["Receitas", "Doces", "Ideias", "2026-01-01"]

    it "joins the pages that exist" $
      drawn.edges
        `shouldBe` [ Edge "Receitas" "Doces"
                   , Edge "Doces" "Receitas"
                   , Edge "2026-01-01" "Ideias"
                   ]

    it "keeps every page inside the drawing" $
      forM_ drawn.places $ \node -> do
        (node.x, node.width / 2) `shouldSatisfy` \(x, half) -> x - half >= 0 && x + half <= drawn.across
        node.y `shouldSatisfy` \y -> y - nodeHeight / 2 >= 0 && y + nodeHeight / 2 <= drawn.down

    it "has nothing to draw without pages" $
      (chart 372 []).places `shouldBe` []

  describe "touched" $ do
    let source = "a **bc** [[Mat]] fim"

    it "counts the marks that are not drawn" $
      map (touched source) [0, 2, 4, 9, 12] `shouldBe` [At 0, At 4, At 8, At 17, At 20]

    it "opens the link under the finger" $
      touched source 5 `shouldBe` On "Mat"

    it "opens the address under the finger" $
      touched "ver [site](https://a.b)" 5 `shouldBe` Out "https://a.b"

    it "leaves the caret at the end of a formula" $
      touched "é $2^{10}$ sim" 3 `shouldBe` At 9

  describe "review" $ do
    let deck =
          allCards
            [ Page
                { name = "P"
                , blocks =
                    [ Block 0 "a #card"
                    , Block 1 "x"
                    , Block 0 "b #card"
                    , Block 1 "y"
                    ]
                }
            ]
        start = (open window Nothing (fromGregorian 2026 1 1) emptyProgress) {session = begin (map Flash deck)}
        play = foldl (\model msg -> model >>= app.update msg) (pure start)
        fronts model = map frontOf model.session.queue
    it "sends a wrong card to the end and drops a remembered one" $ do
      wrong <- play [ShowAnswer, Answer Again]
      fronts wrong `shouldBe` ["b", "a"]
      recalled <- play [ShowAnswer, Answer Again, ShowAnswer, Answer Good]
      fronts recalled `shouldBe` ["a"]
      remembered recalled.session `shouldBe` 1
    it "reveals a question by its options and only asks again after a wrong one" $ do
      let quizzed =
            start
              { session =
                  begin
                    ( map Flash $
                        allCards [Page {name = "P", blocks = Block 0 "2 + 2? #card" : map (Block 1) ["TODO 3", "DONE 4"]}]
                    )
              , screens = [Review]
              }
          chosen index = app.update (Pick index) quizzed
          offered model =
            filter
              ( `elem`
                  [ "show"
                  , "again"
                  , "Errei"
                  , "Bom"
                  ]
              )
              (keysIn (app.view model))
      offered quizzed `shouldBe` []
      wrong <- chosen 0
      offered wrong `shouldBe` ["again"]
      right <- chosen 1
      offered right `shouldBe` ["Bom"]
      stubborn <- app.update (Pick 1) wrong
      stubborn.session.chosen `shouldBe` Just 0
    it "undoes an answer, in the queue and in the progress" $ do
      back <- play [ShowAnswer, Answer Again, Undo]
      fronts back `shouldBe` ["a", "b"]
      back.progress `shouldBe` emptyProgress
    it "holds back new cards after fifteen and offers ten more" $ do
      let many =
            [ Page
                { name = "P"
                , blocks = concat [[Block 0 (T.pack (show n) <> " #card"), Block 1 "x"] | n <- [1 .. 30 :: Int]]
                }
            ]
          full = start {pages = many, screens = [Review]}
          answerAll model =
            foldl
              (\now msg -> now >>= app.update msg)
              (pure model)
              (concat (replicate (length model.session.queue) [ShowAnswer, Answer Good]))
          offers = filter (== "more") . keysIn . app.view
      rested <- freshen full
      length rested.session.queue `shouldBe` 15
      offers rested `shouldBe` []
      done <- answerAll rested
      offers done `shouldBe` ["more"]
      further <- app.update LearnMore done
      length further.session.queue `shouldBe` 10
      last' <- answerAll further >>= app.update LearnMore
      length last'.session.queue `shouldBe` 5
      ended <- answerAll last'
      offers ended `shouldBe` []
    it "reviews one subject at a time and then offers the rest" $ do
      let page name fronts' = Page {name, blocks = concat [[Block 0 (front <> " #card"), Block 1 "x"] | front <- fronts']}
          mixed =
            start
              { session =
                  begin
                    (map Flash $ allCards [page "P" ["a", "b"], page "Redes de computadores" ["c"], page "Q" ["d", "e"]])
              , screens = [Review]
              }
          follow = foldl (\now msg -> now >>= app.update msg) (pure mixed)
          offers = filter (`elem` ["deck-choice", "rest", "more"]) . keysIn . app.view
          passed = [ShowAnswer, Answer Good]
          onlyQ = Focus (Just (OfPage "Q"))
      offers mixed `shouldBe` ["deck-choice"]
      subjects mixed.session
        `shouldBe` [OfTrack Networks, OfPage "P", OfPage "Q", OfPage "Redes de computadores"]
      filtered <- follow [ShowAnswer, onlyQ]
      map frontOf (selected filtered.session) `shouldBe` ["d", "e"]
      filtered.session.revealed `shouldBe` False
      again <- follow [onlyQ, ShowAnswer, Answer Again]
      map frontOf (selected again.session) `shouldBe` ["e", "d"]
      fronts again `shouldBe` ["a", "b", "e", "c", "d"]
      undone' <- follow ([onlyQ] <> passed <> [Undo])
      map frontOf (selected undone'.session) `shouldBe` ["d", "e"]
      part <- follow ([onlyQ] <> passed <> passed)
      offers part `shouldBe` ["rest"]
      whole <- follow ([onlyQ] <> passed <> passed <> [Focus Nothing])
      fronts whole `shouldBe` ["a", "b", "c"]
    it "asks about finished topics before the cards and undoes the answer" $ do
      let today = fromGregorian 2026 1 1
          slug = "primeiro-programa"
          progress = updateTopic today slug (TopicProgress (Just Done) Set.empty) emptyProgress
          ahead = addDays 30 today
          learnt = Exam.wake today progress Exam.blank
          back =
            (open window Nothing ahead progress)
              { session = awaiting ahead progress learnt Map.empty [page' "P"]
              , exam = learnt
              , screens = [Review]
              }
          page' name = Page {name, blocks = [Block 0 "a #card", Block 1 "x"]}
          title = "Introdução à programação"
          follow = foldl (\now msg -> now >>= app.update msg) (pure back)
          keptIn model = Map.lookup slug model.exam.kept
      fronts back `shouldBe` [title, "a"]
      filter (`elem` ["goals", "show", "without-notes"]) (keysIn (app.view back))
        `shouldBe` ["goals", "show"]
      checking <- follow [ShowAnswer]
      filter (`elem` ["without-notes", "Errei", "Bom"]) (keysIn (app.view checking))
        `shouldBe` ["without-notes", "Errei", "Bom"]
      forgotten <- follow [ShowAnswer, Answer Again]
      fronts forgotten `shouldBe` ["a"]
      keptIn forgotten `shouldNotBe` keptIn back
      undone' <- follow [ShowAnswer, Answer Again, Undo]
      fronts undone' `shouldBe` [title, "a"]
      keptIn undone' `shouldBe` keptIn back
    it "asks how it went when a topic is finished, once" $ do
      let topic = head' (mapMaybe Study.topicAt ["primeiro-programa"])
          start' = open window Nothing (fromGregorian 2026 1 1) emptyProgress
          follow = foldl (\now msg -> now >>= app.update msg) (pure start' {screens = [Discipline topic.slug]})
          asks = elem "finish" . keysIn . app.view
          known = MarkAs Done topic
      done <- follow [known]
      asks done `shouldBe` True
      isJust (app.back done) `shouldBe` True
      elem "returning" (keysIn (app.view done)) `shouldBe` True
      never <- follow [known, Settle topic Nothing]
      asks never `shouldBe` True
      fmap (.due) (Map.lookup topic.slug never.exam.kept) `shouldBe` Just Nothing
      elem "Voltar a revisar" (keysIn (app.view never)) `shouldBe` True
      dismissed <- follow [known, Dismiss]
      asks dismissed `shouldBe` False
      away <- follow [known, Go Review]
      asks away `shouldBe` False
      regretted <- follow [known, MarkAs Studying topic]
      asks regretted `shouldBe` False
    it "hides the answer until asked" $ do
      let answers = filter ("answer-" `T.isPrefixOf`) . keysIn . app.view
      asked <- play [Go Review]
      told <- play [Go Review, ShowAnswer]
      answers asked `shouldBe` []
      answers told `shouldBe` ["answer-0"]
  describe "exam" $ do
    let planned = steps [Tab (Vestibular Today), Replan Exam.Begin]
        offers texts model = all (`elem` keysIn (app.view model)) texts
    it "asks for a plan first and then opens the day" $ do
      asked' <- steps [Tab (Vestibular Today)]
      offers ["exam-setup", "exam-Setup", "ready"] asked' `shouldBe` True
      ready <- planned
      ready.screens `shouldBe` [Vestibular Today]
      offers ["exam-today", "exam-Today", "strip"] ready `shouldBe` True
      ready.exam.started `shouldSatisfy` isJust
    it "finds a region of the body and remembers what was missed" $ do
      let square = [0, 0, 100, 0, 100, 100, 0, 100]
          side = Body.Figure {areas = [("chest", square)], muscles = [("Deltoide", square)]}
          within model = model {Model.exploring = model.exploring {Exploring.shapes = Just (Body.Shapes side side)}}
          touch = Explore (Exploring.Touch Body.Front (50, 50))
      opened <- within <$> steps [Tab (Vestibular Anatomy)]
      offers ["exam-Anatomy", "figures", "search"] opened `shouldBe` True
      picked <- app.update touch opened
      (picked.exploring.muscle, picked.exploring.area) `shouldBe` (Just "Deltoide", Just "shoulder")
      hunting <- app.update (Explore Exploring.Seek) picked
      offers ["asking", "leave"] hunting `shouldBe` True
      answered <- app.update touch hunting
      let asked = fmap (.asked) hunting.exploring.hunt
      fmap (.answer) answered.exploring.hunt `shouldBe` Just (Just "chest")
      Map.keys answered.exploring.book `shouldBe` [key | Just key <- [asked], key /= "chest"]
      offers ["verdict", "next"] answered `shouldBe` True
    it "names the parts of the systems and lights what was touched" $ do
      let part name =
            Organs.Part
              { Organs.id = name
              , Organs.kind = name
              , Organs.name = name
              , Organs.quiz = True
              , Organs.low = (0, 0, 0)
              , Organs.step = (1, 1, 1)
              , Organs.positions = 0
              , Organs.vertices = 0
              , Organs.indices = 0
              , Organs.triangles = 0
              }
          manifest = Map.fromList [("digestive", map part ["mouth", "stomach", "liver", "pancreas"])]
          within model =
            model
              { Model.exploring =
                  model.exploring {Exploring.dissection = Dissection.untouched {Dissection.manifest = manifest}}
              }
          doing = Explore . Exploring.Dissect
      opened <- within <$> steps [Tab (Vestibular Anatomy)]
      touched' <- app.update (doing (Dissection.Point "liver")) opened
      offers ["exhibit", "alone", "digestive"] touched' `shouldBe` True
      asked <- app.update (doing Dissection.Ask) touched'
      offers ["asking", "leave"] asked `shouldBe` True
      regions <- app.update (Explore (Exploring.Atlas True)) asked
      (regions.exploring.isAtlas, regions.exploring.dissection.trial) `shouldBe` (True, Nothing)
    it "brings a missed region back in the review" $ do
      let missed' = Map.fromList [("hand", Srs.review today Again Nothing)]
          today = fromGregorian 2026 7 1
          session = awaiting today emptyProgress Exam.blank missed' []
      map promptKey session.queue `shouldBe` ["body/hand"]
      ready <- steps []
      let model = ready {Model.session = session, Model.exploring = ready.exploring {Exploring.book = missed'}}
      told <- app.update (Answer Good) model
      null told.session.queue `shouldBe` True
      told.exploring.book `shouldNotBe` missed'
      undone' <- app.update Undo told
      undone'.exploring.book `shouldBe` missed'
      map promptKey undone'.session.queue `shouldBe` ["body/hand"]
    it "chooses the time of a day from the week" $ do
      opened <- steps [Tab (Vestibular Setup), Choose (ExamMenu (Hours 0) (Contact 0 300 400 0 0))]
      offers ["menu"] opened `shouldBe` True
      chosen <- app.update (Replan (Exam.Spend 0 180)) opened
      offers ["menu"] chosen `shouldBe` False
      take 1 chosen.exam.week `shouldBe` [180]
    it "marks the day of an exam on its calendar" $ do
      let day = fromGregorian 2030 11 3
          onSetup msgs = steps (Tab (Vestibular Setup) : msgs)
          datesOf model = map (.date) model.exam.exams
      opened <- onSetup [Arranging (Planning.Unfolding Exam.Inep)]
      offers ["planner", "calendar"] opened `shouldBe` True
      offers ["unmark"] opened `shouldBe` False
      dated <- app.update (Replan (Exam.Schedule Exam.Inep (Just day))) opened
      datesOf dated `shouldBe` [Just day]
      offers ["planner"] dated `shouldBe` False
      again <- app.update (Arranging (Planning.Unfolding Exam.Inep)) dated
      again.planning.month `shouldBe` day
      offers ["unmark"] again `shouldBe` True
    it "never goes without an exam" $ do
      let toggle board = Replan (Exam.Enrol board)
          boardsOf model = map (.board) model.exam.exams
      stuck <- steps [Tab (Vestibular Setup), toggle Exam.Inep]
      boardsOf stuck `shouldBe` [Exam.Inep]
      offers ["stuck"] stuck `shouldBe` True
      both <- app.update (toggle Exam.Fuvest) stuck
      offers ["stuck"] both `shouldBe` False
      swapped <- app.update (toggle Exam.Inep) both
      boardsOf swapped `shouldBe` [Exam.Fuvest]
    it "opens the week day by day only when asked" $ do
      plain <- steps [Tab (Vestibular Setup)]
      offers ["week"] plain `shouldBe` False
      custom <- app.update (Arranging Planning.DayByDay) plain
      offers ["week"] custom `shouldBe` True
      same <- app.update (Replan (Exam.Spend 0 90)) custom
      offers ["week"] same `shouldBe` True
      rhythmic <- app.update (Replan (Exam.Rhythm Exam.blank.week)) same
      offers ["week"] rhythmic `shouldBe` False
    it "skips a subject already known and takes it back" $ do
      let topic = head' (Exam.topicsIn Exam.blank Writing)
          finished model = Exam.isFinished model.progress topic
      ready <- planned
      learned <- app.update (Know topic) ready
      finished learned `shouldBe` True
      learned.exam.kept `shouldSatisfy` (not . null)
      forgotten <- app.update (Know topic) learned
      finished forgotten `shouldBe` False
      forgotten.exam.kept `shouldSatisfy` null
  describe "overview" $ do
    it "starts simple and grows with what was studied" $ do
      start <- steps [Tab Overview]
      forM_ ["overview", "Para hoje", "Esta semana", "calendar"] $ \key ->
        keysIn (app.view start) `shouldContain` [key]
      forM_ ["Sua memória", "Questões"] $ \key -> keysIn (app.view start) `shouldNotContain` [key]
      later <- onBank [Practise (OnTopic "seres-vivos"), Train (Practice.Reply 0), Tab Overview]
      keysIn (app.view later) `shouldContain` ["Questões"]
  describe "commands" $ do
    it "groups the menu and lists the headings of the page" $ do
      let day = "2026-01-01"
          key text = Write day [Editor.Type text (T.length text)]
      offered <- steps [Write day [Editor.WriteAtEnd], key "/"]
      forM_ ["group-Básico", "group-Cor"] $ \name -> keysIn (app.view offered) `shouldContain` [name]
      listed <- steps [Write day [Editor.WriteAtEnd], key "/ndice", Write day [Editor.Choose 0]]
      keysIn (app.view listed) `shouldNotContain` ["suggestions"]
  describe "copies" $ do
    let withPhones :: (FilePath -> (String -> IO (IO Model -> Msg -> IO Model, Model)) -> IO ()) -> IO ()
        withPhones act = do
          folder <- (</> "lainbit-copies") <$> getTemporaryDirectory
          removePathForcibly folder
          let phone name = do
                createDirectoryIfMissing True (folder </> name)
                let device =
                      (deviceOn (folder </> name) window)
                        { export = \path _ -> copyFile path (folder </> "shared.zip")
                        , bring = copyFile (folder </> "shared.zip")
                        }
                    app' = trail device
                launched <- app'.initial
                begun <- app'.update (Embark Journal) launched
                pure (\model msg -> model >>= app'.update msg, begun)
          act (folder </> "shared.zip") phone
          removePathForcibly folder
        saving go model = foldl' go (pure model) [Copy Copying.Save, Landed (model.folder <> "/copia.zip") True]
        bringing go model = foldl' go (pure model) [Copy Copying.Bring, Landed (model.folder <> "/trazida.zip") True]
        namesOf model = sort (map (.name) model.pages)
    it "carries notes, progress and choices to another phone" $
      withPhones $ \_ phone -> do
        (go, begun) <- phone "old"
        written <-
          foldl'
            go
            (pure begun)
            [ CreateNamed "Ideias"
            , Write "Ideias" [Editor.WriteAtEnd]
            , Typing "Ideias" "uma" 3
            , Adjust standard {Settings.theme = Ocean}
            ]
        saved <- saving go written
        fmap fst saved.copies.latest `shouldBe` Just saved.today
        doesFileExist (saved.folder <> "/copia.zip") `shouldReturn` False
        (go', other) <- phone "new"
        edited <-
          foldl'
            go'
            (pure other)
            [ CreateNamed "Minha"
            , CreateNamed "Ideias"
            , Write "Ideias" [Editor.WriteAtEnd]
            , Typing "Ideias" "outra" 5
            ]
        brought <- bringing go' edited
        brought.copies.outcome `shouldBe` Just Copying.Brought
        namesOf brought
          `shouldBe` sort (["Ideias", "Ideias (da cópia)", "Minha"] <> filter (`notElem` ["Ideias"]) (namesOf begun))
        brought.settings.theme `shouldBe` Ocean
        twice <- bringing go' brought
        namesOf twice `shouldBe` namesOf brought
    it "refuses a strange file and changes nothing" $
      withPhones $ \shared phone -> do
        (go, begun) <- phone "only"
        forM_ ["oi", "PK oi", "{\"format\":\"outro\",\"pages\":[]}"] $ \content -> do
          writeFile shared content
          refused <- bringing go begun
          namesOf refused `shouldBe` namesOf begun
          refused.copies.outcome `shouldSatisfy` \case
            Just (Copying.Refused _) -> True
            _ -> False
    it "reads a copy saved by the site" $
      withPhones $ \shared phone -> do
        (go, begun) <- phone "only"
        writeFile shared $
          "{\"format\":\"lainbit-1\",\"pages\":[{\"name\":\"Site\",\"blocks\":[{\"indent\":0,\"text\":\"oi\"}]}],"
            <> "\"progress\":{\"topics\":{\"logica\":{\"mark\":\"Done\",\"doneGoals\":[]}},\"cards\":{},\"activity\":{\"2026-01-01\":2},\"reviews\":4},"
            <> "\"exam\":null,\"lessons\":{},\"answers\":{},\"keeps\":{}}"
        brought <- bringing go begun
        brought.copies.outcome `shouldBe` Just Copying.Brought
        namesOf brought `shouldContain` ["Site"]
        brought.progress.reviews `shouldBe` 4
    it "asks for a copy after three days, and again a week after the last" $ do
      let first = fromGregorian 2026 1 1
          never = Copying.uncopied first
          on days = addDays days first
          saved = never {Copying.latest = Just (first, "10:00")}
      map ((`Copying.due` never) . on) [2, 3] `shouldBe` [Nothing, Just Copying.Never]
      map ((`Copying.due` saved) . on) [6, 7] `shouldBe` [Nothing, Just (Copying.Overdue 7)]
      Copying.due (on 5) (Copying.snoozed (on 3) never) `shouldBe` Nothing
      Copying.due (on 6) (Copying.snoozed (on 3) never) `shouldBe` Just Copying.Never
    it "offers the reminder again when the calendar did not keep it" $ do
      set <- steps [Tab Review, Copy (Copying.At 20), Copy Copying.Remind]
      set.copies.reminder `shouldBe` Just 20
      keysIn (app.view set) `shouldContain` ["again"]
      again <- app.update (Copy Copying.Forget) set
      keysIn (app.view again) `shouldContain` ["add"]
  describe "sums" $ do
    let playing = foldl (\now msg -> now >>= app.update msg) . pure
        solving model = case model.reckoning.stage of
          Reckoning.Answering now ->
            playing model [Reckon (Reckoning.Enter (T.pack (show (answerOf now.fact))))] >>= solving
          _ -> pure model
    it "practises a round, corrects a miss and counts the day" $ do
      lobby <- steps [Tab Facts]
      forM_ ["today", "setup", "tips", "board"] $ \key -> keysIn (app.view lobby) `shouldContain` [key]
      asking <- playing lobby [Reckon Reckoning.BeginToday]
      keysIn (app.view asking) `shouldContain` ["card"]
      wrong <- playing asking [Reckon (Reckoning.Enter "9999")]
      keysIn (app.view wrong) `shouldContain` ["correction"]
      done <- solving wrong
      forM_ ["done", "today"] $ \key -> keysIn (app.view done) `shouldContain` [key]
      Set.toList done.reckoning.days `shouldBe` [done.today]
      Map.size done.reckoning.progress `shouldBe` 10
      left <- playing done [Tab Journal, Tab Facts]
      keysIn (app.view left) `shouldContain` ["setup"]
  describe "public exams" $ do
    let papers =
          [ Drills.Booklet
              { exam = "pf"
              , name = "PF"
              , banca = "Cebraspe"
              , year
              , file = "concurso/pf/" <> T.pack (show year) <> "/careers.json"
              , count = 20
              , topics = Map.fromList [("portugues-concursos", 5), ("direito-penal", 5)]
              }
          | year <- [2018, 2021]
          ]
        ready =
          (open window Nothing (fromGregorian 2026 1 1) emptyProgress)
            { drilling = Drilling.catalogued papers Drilling.unopened
            }
        drilling' = foldl (\model msg -> model >>= app.update msg) (pure ready)
        asked model = model.drilling.stream >>= Drills.facing
        penal = Drills (Just (Drills.About "direito-penal"))
        wrongOn model = maybe 0 (\question -> if question.answer == 0 then 1 else 0) (asked model)
        reply index = Drill (Drilling.Reply index)
    it "opens every career and the way back from a topic" $ do
      forM_ [Core .. Education] $ \track -> do
        model <- drilling' [Tab (Careers track)]
        keysIn (app.view model) `shouldContain` ["careers"]
        model.drilling.career `shouldBe` track
      topic <- drilling' [Go (Discipline "direito-penal")]
      keysIn (app.view topic) `shouldContain` ["practice"]
      keysIn (app.view topic) `shouldContain` ["Concursos"]
    it "asks about the chosen topic and names who made the paper" $ do
      model <- drilling' [Go penal]
      forM_ ["drill-training", "options", "skip"] $ \key -> keysIn (app.view model) `shouldContain` [key]
      fmap (.topics) (asked model) `shouldSatisfy` maybe False (elem "direito-penal")
      (asked model >>= (.origin)) `shouldBe` Just (Origin {name = "PF", banca = "Cebraspe"})
    it "keeps the first answer and brings the mistakes back" $ do
      model <- drilling' [Go penal]
      wrong <- app.update (reply (wrongOn model)) model
      same <- app.update (reply 0) wrong
      map (.right) (Map.elems same.practice.answers) `shouldBe` [False]
      keysIn (app.view wrong) `shouldContain` ["verdict"]
      again <- app.update (Go (Drills (Just Drills.Mistakes))) wrong
      fmap (.code) (asked again) `shouldBe` fmap (.code) (asked model)
      lobby <- app.update (Tab (Drills Nothing)) wrong
      keysIn (app.view lobby) `shouldContain` ["Para você agora"]
    it "turns a missed question into a card in the topic" $ do
      model <- drilling' [Go penal]
      done <- app.update (reply (wrongOn model)) model >>= app.update (Drill Drilling.Carding)
      map (.carded) (Map.elems done.practice.answers) `shouldBe` [True]
      map (.name) done.pages `shouldBe` ["Direito Penal"]
    it "filters by year and says so when nothing is left" $ do
      let recent = Drills.Filters {banca = Nothing, since = Drills.TwoYears, exam = Nothing}
      model <- drilling' [Go penal, Drill (Drilling.Filtering recent)]
      asked model `shouldBe` Nothing
      keysIn (app.view model) `shouldContain` ["nothing"]
      whole <- app.update (Drill (Drilling.Filtering Drills.unfiltered)) model
      asked whole `shouldSatisfy` isJust
    it "searches a long list of choices" $ do
      let entry index = T.pack ("Prova " <> show index)
          listing query =
            keysIn
              ( stack
                  []
                  (Menu.menu ready {Model.query = query} Start 300 (Contact 0 0 0 0 0) (map choiceOf [1 .. 30 :: Int]))
              )
          choiceOf index = Menu.Entry (entry index) (entry index) Nothing False Close
      listing "" `shouldContain` ["Prova 7"]
      listing "prova 7" `shouldNotContain` ["Prova 8"]
  describe "questions" $ do
    let asking model = (.question) <$> (model.practice.ongoing >>= Practice.facing)
        codeOf model = fmap (.code) (asking model)
        playing = foldl (\now msg -> now >>= app.update msg) . pure
        wrongOn model = maybe 0 (\question -> if question.answer == 0 then 1 else 0) (asking model)
        onSubject track = Train (Focusing (OnSubject (Subject track Nothing)))
    it "finds every paper and every topic in the curriculum" $ do
      found <- shelved
      length found `shouldSatisfy` (> 100)
      [slug | slug <- Map.keys (topicsOn found), null (Study.topicAt slug)] `shouldBe` []
      forM_ found $ \shelf -> do
        paper <-
          Aeson.eitherDecodeStrict <$> bank ("questions/" <> shelf.file) :: IO (Either String [Question])
        fmap (not . null) paper `shouldBe` Right True
    it "opens a round of ten and waits for an answer" $ do
      model <- onBank [Tab (Vestibular Questions)]
      keysIn (app.view model) `shouldContain` ["exam-questions"]
      keysIn (app.view model) `shouldContain` ["options"]
      keysIn (app.view model) `shouldNotContain` ["verdict"]
      keysIn (app.view model) `shouldNotContain` ["back"]
      fmap (length . (.picks)) model.practice.ongoing `shouldBe` Just 10
    it "marks the answer once and goes on to another question" $ do
      model <- onBank [Tab (Vestibular Questions)]
      replied <- playing model [Train (Practice.Reply 0), Train (Practice.Reply 1)]
      fmap (.chosen) (Map.elems replied.practice.answers) `shouldBe` [0]
      length replied.exam.drills `shouldBe` 1
      keysIn (app.view replied) `shouldContain` ["verdict"]
      next' <- app.update (Train (Moving 1)) replied
      codeOf next' `shouldSatisfy` isJust
      codeOf next' `shouldNotBe` codeOf model
      keysIn (app.view next') `shouldContain` ["back"]
      back' <- app.update (Train (Moving (-1))) next'
      codeOf back' `shouldBe` codeOf model
      keysIn (app.view back') `shouldContain` ["verdict"]
    it "ends with the score, what to review and another round" $ do
      model <- onBank [Tab (Vestibular Questions)]
      done <- playing model (concat (replicate 10 [Train (Practice.Reply 0), Train (Moving 1)]))
      asking done `shouldBe` Nothing
      keysIn (app.view done) `shouldContain` ["outcome"]
      keysIn (app.view done) `shouldContain` ["lost"]
      more <- app.update (Train Restarting) done
      codeOf more `shouldSatisfy` isJust
      fmap (.at) more.practice.ongoing `shouldBe` Just 0
    it "turns a wrong answer into a card only once" $ do
      model <- onBank [Practise (OnTopic "seres-vivos")]
      done <- playing model [Train (Practice.Reply (wrongOn model)), Train Carding, Train Carding]
      length (allCards done.pages) `shouldBe` 1
      map (.carded) (Map.elems done.practice.answers) `shouldBe` [True]
    it "goes to the subject of a topic and forgets it on another visit" $ do
      topic <- onBank [Practise (OnTopic "seres-vivos")]
      take 1 topic.screens `shouldBe` [Vestibular Questions]
      Practice.subjectHere topic.practice `shouldBe` Just (Subject Biology Nothing)
      fmap (elem "seres-vivos" . (.topics)) (asking topic) `shouldBe` Just True
      again <- app.update (Tab (Vestibular Questions)) topic
      Practice.subjectHere again.practice `shouldBe` Just (Subject Portuguese Nothing)
    it "remembers the subject and keeps the round when it is tapped again" $ do
      model <- onBank [Tab (Vestibular Questions), onSubject Physics]
      moved <- playing model [Train (Moving 1), onSubject Physics]
      fmap (.at) moved.practice.ongoing `shouldBe` Just 1
      later <- playing moved [Tab Journal, Tab (Vestibular Questions)]
      Practice.focusOf later.practice `shouldBe` OnSubject (Subject Physics Nothing)
      fmap (.at) later.practice.ongoing `shouldBe` Just 0
    it "offers only the missed questions once there are some" $ do
      model <- onBank [Tab (Vestibular Questions)]
      keysIn (app.view model) `shouldNotContain` ["missed"]
      wrong <- app.update (Train (Practice.Reply (wrongOn model))) model
      keysIn (app.view wrong) `shouldContain` ["missed"]
      retaking <- app.update (Train (Focusing OnMissed)) wrong
      codeOf retaking `shouldBe` codeOf model
      fmap (length . (.picks)) retaking.practice.ongoing `shouldBe` Just 1
    it "asks in the chosen foreign language and trades Spanish for English elsewhere" $ do
      let spanish = Subject Portuguese (Just Spanish)
      model <- onBank [Tab (Vestibular Questions), Train (Focusing (OnSubject spanish))]
      let spoken now = [pick.question.language | round' <- maybeToList now.practice.ongoing, pick <- round'.picks]
      spoken model `shouldBe` replicate 10 (Just Spanish)
      fuvest <- app.update (Train (OnBoard Fuvest)) model
      Practice.subjectHere fuvest.practice `shouldBe` Just (Subject Portuguese (Just English))
      keysIn (app.view fuvest) `shouldNotContain` ["Espanhol"]
  describe "essays" $ do
    let theme = Theme Inep Nothing "Tema"
        onEssay msgs = steps ([Tab (Vestibular Essays), BeginEssay theme] <> msgs)
        essayOf model = take 1 model.exam.essays
        edits = map (Edit 1)
    it "opens the new essay at the first question and goes back to the list" $ do
      model <- onEssay []
      model.screens `shouldBe` [Vestibular (Composing 1), Vestibular Essays]
      keysIn (app.view model) `shouldContain` ["exam-essay"]
      length (filter (== "answer") (keysIn (app.view model))) `shouldBe` 1
    it "begins an essay of one's own on enter" $ do
      typed <- steps [Tab (Vestibular Essays), Propose "Meu tema"]
      typed.drafting.proposal `shouldBe` "Meu tema"
      typed.exam.essays `shouldBe` []
      begun <- app.update (Propose "Meu tema\n") typed
      map (.theme) (essayOf begun) `shouldBe` [Theme Inep Nothing "Meu tema"]
      empty' <- steps [Tab (Vestibular Essays), Propose "\n"]
      (empty'.drafting.proposal, length empty'.exam.essays) `shouldBe` ("", 0)
    it "keeps the same question open while it is being answered" $ do
      model <- onEssay (edits [Reply 0 "a", Reply 0 "ab"])
      model.drafting.stop `shouldBe` Just 0
      map (take 1 . (.answers)) (essayOf model) `shouldBe` [["ab"]]
      keysIn (app.view model) `shouldContain` ["next"]
    it "leaves the questions closed while the text is being written" $ do
      model <- onEssay (edits [Rewrite "Um texto"])
      keysIn (app.view model) `shouldNotContain` ["answer"]
      keysIn (app.view model) `shouldContain` ["copy"]
    it "asks for the five marks after it is finished" $ do
      written <- onEssay (edits [Rewrite "Um texto"])
      keysIn (app.view written) `shouldNotContain` ["marking"]
      done <- onEssay (edits (Finish : [Grade skill 160 | skill <- [minBound ..]]))
      keysIn (app.view done) `shouldContain` ["marking"]
      map gradeOf (essayOf done) `shouldBe` [Just 800]
      reopened <- app.update (Edit 1 Reopen) done
      keysIn (app.view reopened) `shouldNotContain` ["marking"]
    it "asks before throwing an essay away" $ do
      asked <- onEssay [AskRemoval]
      asked.drafting.isRemoving `shouldBe` True
      length asked.exam.essays `shouldBe` 1
      gone <- app.update (DiscardEssay 1) asked
      gone.exam.essays `shouldBe` []
      gone.screens `shouldBe` [Vestibular Essays]
      gone.drafting `shouldBe` undrafted
  describe "mocks" $ do
    let onMocks msgs = steps (Tab (Vestibular Mocks) : map Mocking msgs)
        continue msgs model = foldl (\now msg -> now >>= app.update msg) (pure model) msgs
        counts = [Hitting 0 30, Hitting 1 28, Hitting 2 12, Hitting 3 25]
        offer year wanted = do
          found <- shelved
          pure (take 1 [one | one <- offersOf Inep year found, one.label == wanted])
        sat year wanted = do
          model <- onBank [Tab (Vestibular Mocks), Mocking (Rehearsal.OnYear year)]
          offers <- offer year wanted
          continue (map (Mocking . Beginning) offers) model
        questionsOf model = foldMap (.questions) model.rehearsal.sheet
    it "keeps a mock only when its numbers make sense" $ do
      blankOne <- onMocks [Noting, Keeping]
      length blankOne.exam.mocks `shouldBe` 0
      keysIn (app.view blankOne) `shouldContain` ["form"]
      kept <- onMocks (Noting : Titling "Da escola" : Essaying 1200 : counts <> [Keeping])
      [(one.name, hitsOf one, one.essay) | one <- kept.exam.mocks]
        `shouldBe` [("Da escola", 95, Just 1000)]
      keysIn (app.view kept) `shouldContain` ["mock-1"]
      keysIn (app.view kept) `shouldNotContain` ["form"]
    it "draws a chart from the second mock on" $ do
      let noting = Noting : counts <> [Keeping]
      one <- onMocks noting
      keysIn (app.view one) `shouldNotContain` ["climb"]
      two <- onMocks (noting <> noting <> [Aiming 500])
      keysIn (app.view two) `shouldContain` ["climb"]
      Map.elems two.exam.goals `shouldBe` [500]
      asked <- continue [Mocking (Deleting (Just 1))] two
      keysIn (app.view asked) `shouldContain` ["erase"]
      erased <- continue [Mocking (Erasing 1)] asked
      keysIn (app.view erased) `shouldNotContain` ["erase"]
      map (.number) erased.exam.mocks `shouldBe` [2]
    it "gives the manual mock a score per area once the bank is there" $ do
      model <- onBank [Tab (Vestibular Mocks)]
      kept <- continue (map Mocking (Noting : counts <> [Keeping])) model
      map (Map.size . (.scores)) kept.exam.mocks `shouldBe` [4]
      map averageOf kept.exam.mocks `shouldSatisfy` all isJust
    it "leaves the areas without any hit out of the mock" $ do
      model <- onBank [Tab (Vestibular Mocks)]
      kept <- continue (map Mocking [Noting, Hitting 0 30, Keeping]) model
      map (map (.area) . (.parts)) kept.exam.mocks `shouldBe` [[Just Letters]]
      map (Map.keys . (.scores)) kept.exam.mocks `shouldBe` [[Letters]]
    it "has a paper picked from the start, and none for a board without papers" $ do
      model <- onBank [Tab (Vestibular Mocks)]
      keysIn (app.view model) `shouldContain` ["start"]
      chosen <- continue (map Mocking [Rehearsal.OnYear 2024, Choosing [Numeracy]]) model
      fmap (.label) (offerOf chosen.rehearsal (offersOf Inep 2024 chosen.practice.shelves))
        `shouldBe` Just "Matemática"
      let menu = Choose (ExamMenu (AboutPaper ByBoard) (Contact 0 0 0 0 0))
      other <- continue [menu, Mocking (Rehearsal.OnBoard Exam.Other)] chosen
      keysIn (app.view other) `shouldContain` ["missing"]
      keysIn (app.view other) `shouldNotContain` ["start"]
      other.choosing `shouldBe` Nothing
    it "sits an old exam with the clock running" $ do
      model <- sat 2024 "2º dia"
      model.screens `shouldBe` [Vestibular Taking, Vestibular Mocks]
      length (questionsOf model) `shouldBe` 89
      fmap (.left) model.clock `shouldBe` Just (300 * 60)
      keysIn (app.view model) `shouldContain` ["exam-taking"]
      keysIn (app.view model) `shouldContain` ["side"]
    it "keeps the answers, the flags and the place" $ do
      model <- sat 2024 "Matemática"
      let code = maybe "" (.code) (listToMaybe (questionsOf model))
      picked <- continue (map Mocking [Picking code 2, Flagging code, Facing 3]) model
      fmap (Map.toList . (.paper.chosen)) picked.exam.sitting `shouldBe` Just [(code, 2)]
      fmap (.at) picked.exam.sitting `shouldBe` Just 3
      fmap (Set.toList . (.flagged)) picked.exam.sitting `shouldBe` Just [code]
      back <- continue [Back] picked
      back.screens `shouldBe` [Vestibular Mocks]
      keysIn (app.view back) `shouldContain` ["going"]
    it "grades what was handed in and shows the correction" $ do
      model <- sat 2024 "Matemática"
      let asked = questionsOf model
          replies = [Picking question.code question.answer | question <- take 20 asked]
      handed <- continue (map Mocking (replies <> [Asking (Just Handing), HandIn])) model
      handed.screens `shouldBe` [Vestibular (Result 1), Vestibular Mocks]
      handed.exam.sitting `shouldSatisfy` null
      handed.clock `shouldSatisfy` null
      map hitsOf handed.exam.mocks `shouldBe` [20]
      map (Map.keys . (.scores)) handed.exam.mocks `shouldBe` [[Numeracy]]
      sum (map (.done) handed.exam.drills)
        `shouldBe` length (filter (any (isJust . Study.topicAt) . (.topics)) (take 20 asked))
      Map.size handed.practice.answers `shouldBe` 20
      keysIn (app.view handed) `shouldContain` ["review"]
      keysIn (app.view handed) `shouldContain` ["verdict"]
    it "shows only the hits in a year without parameters" $ do
      model <- sat 2026 "Humanas"
      handed <- continue [Mocking HandIn] model
      map (Map.size . (.scores)) handed.exam.mocks `shouldBe` [0]
      keysIn (app.view handed) `shouldContain` ["areas"]
    it "throws the answers away only when the user leaves" $ do
      model <- sat 2024 "Matemática"
      asked <- continue [Mocking (Asking (Just Leaving))] model
      asked.exam.sitting `shouldSatisfy` isJust
      gone <- continue [Mocking Leave] asked
      gone.exam.sitting `shouldSatisfy` null
      gone.screens `shouldBe` [Vestibular Mocks]
      gone.exam.mocks `shouldBe` []
  describe "sisu" $ do
    let onSisu msgs = onBank (Tab (Vestibular Sisu) : map Applying msgs)
        typed = [Admission.Scoring index 700 | index <- [0 .. 4]]
        seeking = Admission.Seeking "medicina ufmg"
    it "finds courses in the bundled table" $ do
      empty <- onSisu []
      keysIn (app.view empty) `shouldContain` ["exam-sisu"]
      keysIn (app.view empty) `shouldContain` ["ideas"]
      keysIn (app.view empty) `shouldNotContain` ["results"]
      found <- onSisu [seeking]
      keysIn (app.view found) `shouldContain` ["results"]
      nothing <- onSisu [Admission.Seeking "curso de nada"]
      keysIn (app.view nothing) `shouldContain` ["nothing"]
    it "keeps the typed scores and the chosen courses" $ do
      listed <- onSisu []
      let wanted = map (.key) (take 1 (foldMap (Sisu.matching "medicina ufmg") listed.admission.catalogue))
          wanting = typed <> map Admission.Wanting (wanted <> wanted)
      length wanted `shouldBe` 1
      model <- onSisu wanting
      model.exam.sisu `shouldBe` Sisu.Choices {targets = wanted, mine = Just (replicate 5 700)}
      keysIn (app.view model) `shouldContain` ["climb"]
      left <- onSisu (wanting <> map Admission.Forgetting wanted <> [Admission.Restoring])
      left.exam.sisu `shouldBe` Sisu.unchosen
    it "never takes a score above 1000" $ do
      model <- onSisu [Admission.Scoring 4 9999]
      model.exam.sisu.mine `shouldBe` Just [0, 0, 0, 0, 1000]

  describe "dates" $ do
    let dating = foldl (\now step -> now >>= follow step) (steps [Tab (Vestibular Dates)])
        follow step model = app.update (Dating (step (rowsIn model))) model
        rowsIn model = concatMap (Dates.rowsOf model.today model.exam.exams model.exam.dates Nothing) model.exam.exams
        rowAt stage rows = fromMaybe (blankRow stage) (listToMaybe [one | one <- rows, one.stage == stage])
        blankRow stage =
          Dates.Row {slot = Dates.Blank Inep stage, board = Inep, label = "", stage, found = Nothing}
        signup = fromGregorian 2026 5 20
    it "opens a calendar on the step and closes it once a day is picked" $ do
      open' <- dating [Milestones.Opening . rowAt Dates.Signup]
      keysIn (app.view open') `shouldContain` ["calendar"]
      marked <-
        dating
          [ Milestones.Opening . rowAt Dates.Signup
          , \rows -> Milestones.Marking (rowAt Dates.Signup rows) signup
          ]
      keysIn (app.view marked) `shouldNotContain` ["calendar"]
      [(one.stage, one.day, one.warning) | one <- marked.exam.dates]
        `shouldBe` [(Dates.Signup, signup, 7)]
    it "keeps the exam day in the plan" $ do
      let mark rows = Milestones.Marking (rowAt Dates.FirstRound rows) signup
      marked <- dating [mark]
      map (.date) marked.exam.exams `shouldBe` [Just signup]
      length marked.exam.dates `shouldBe` 0
      unmarked <- dating [mark, Milestones.Unmarking . rowAt Dates.FirstRound]
      map (.date) unmarked.exam.exams `shouldBe` [Nothing]
    it "changes the warning and takes the date away" $ do
      let mark rows = Milestones.Marking (rowAt Dates.Call rows) signup
          warn rows = Milestones.Warning (rowAt Dates.Call rows) 30
      warned <- dating [mark, warn]
      map (.warning) warned.exam.dates `shouldBe` [30]
      gone <- dating [mark, warn, Milestones.Unmarking . rowAt Dates.Call]
      length gone.exam.dates `shouldBe` 0

  describe "room" $ do
    let slug = "primeiro-programa"
        lessons = lessonsOf slug
        (first, second) = (head' lessons, lessons !! 1)
        enter lesson = Go (Room slug lesson.url)
        reach seconds = Screening . Reach seconds
        video = videoOf first
        nextLesson' model = Study.topicAt slug >>= nextLesson model
    it "keeps the player above what scrolls and shows the discipline below" $ do
      keys <- keysIn . app.view <$> steps [enter first]
      keys `shouldContain` ["theater", first.url <> "0"]
      filter (`elem` keys) ["marks", "onward", "notes", "queue", "tabs"]
        `shouldBe` ["marks", "onward", "notes", "queue", "tabs"]
    it "remembers where the lecture stopped and starts there" $ do
      left <- steps [enter first, reach 92 Playing, Back]
      Map.lookup first.url left.places `shouldBe` Just 92
      resumeAt left first `shouldBe` Just 92
      back <- app.update (enter first) left
      back.theater.start `shouldBe` 92
    it "starts over what was barely begun" $ do
      left <- steps [enter first, reach 9 Playing, Back, enter first]
      left.theater.start `shouldBe` 0
    it "marks the lecture as watched at the end and points to the next" $ do
      ended <- steps [enter first, reach 1200 Ended]
      Map.lookup first.url ended.watches `shouldBe` Just Watched
      Map.member first.url ended.places `shouldBe` False
      fmap ((.url) . snd) (nextLesson' ended) `shouldBe` Just second.url
    it "does not undo a mark when the lecture ends again" $ do
      ended <- steps [enter first, reach 1200 Ended, reach 3 Playing, reach 1200 Ended]
      Map.lookup first.url ended.watches `shouldBe` Just Watched
    it "puts the lecture left halfway before the others" $ do
      left <- steps [enter second, reach 92 Paused, Back]
      fmap ((.url) . snd) (nextLesson' left) `shouldBe` Just second.url
    it "tries again from where it got stuck" $ do
      again <- steps [enter first, reach 92 Playing, reach 0 Stuck, Screening Retry]
      (again.theater.start, again.theater.attempt, again.theater.phase) `shouldBe` (92, 1, Waiting)
    it "opens the lecture at the minute written in a note" $ do
      opened <- steps [Visit (Moment.address (Moment video 65))]
      opened.screens `shouldBe` [Room slug first.url, Journal]
      opened.theater.start `shouldBe` 65
    it "steers the player when the minute is of the lecture on screen" $ do
      orders <- newIORef []
      let steered = trail (deviceOn "." window) {steer = \order -> modifyIORef orders (<> [order])}
          go model msg = model >>= steered.update msg
          blank' = open window Nothing (fromGregorian 2026 1 1) emptyProgress
      _ <-
        foldl
          go
          (pure blank')
          [ enter first
          , reach 40 Playing
          , Visit (Moment.address (Moment video 65))
          , Screening Rewind
          , Screening PlayPause
          ]
      readIORef orders `shouldReturn` [SeekTo 65, Resume, SeekTo 30, Halt]
  describe "pictures" $ do
    let anywhere = open window Nothing (fromGregorian 2026 1 1) emptyProgress
        picture = Picture {source = "picture:a1", caption = ""}
        line = Picture.toText picture
        holding = anywhere {album = Map.singleton "picture:a1" "/pictures/a1.webp"}
        withStore
          :: ((IO Model -> Msg -> IO Model) -> Model -> IO [(Text, FilePath)] -> IO ()) -> IO ()
        withStore act = do
          folder <- (</> "lainbit-pictures") <$> getTemporaryDirectory
          removePathForcibly folder
          createDirectoryIfMissing True folder
          asked <- newIORef []
          let ask how path = modifyIORef asked (<> [(how, path)])
              shooter = trail (deviceOn folder window) {pick = ask "album", snap = ask "camera"}
          launched <- shooter.initial
          begun <- shooter.update (Embark Journal) launched
          act (\model msg -> model >>= shooter.update msg) begun (readIORef asked)
          removePathForcibly folder
        blocksOf name model = concat [page.blocks | page <- model.pages, page.name == name]
    it "puts the photo asked by a command on the line of the command" $
      withStore $ \go begun asked -> do
        let name = "Ideias"
            offered = [CreateNamed name, Write name [Editor.WriteAtEnd], Typing name "/foto" 5]
        chosen <- foldl' go (pure begun) (offered <> [Write name [Editor.Choose 0]])
        blocksOf name chosen `shouldBe` [Block 0 ""]
        [(how, path)] <- asked
        how `shouldBe` "camera"
        taken <- go (pure chosen) (Pictured path)
        Map.elems taken.album `shouldBe` [path]
        [Block 0 (Picture.toText (Picture source' "")) | source' <- Map.keys taken.album]
          `shouldBe` blocksOf name taken
        ignored <- go (pure taken) (Pictured path)
        ignored.pages `shouldBe` taken.pages
    it "opens the note of an item only when its photo arrives" $
      withStore $ \go begun asked -> do
        let topic = head' curriculum
            page = itemPage topic (head' topic.goals)
        waiting <- go (pure begun) (Snap page (Just topic.title))
        map (.name) waiting.pages `shouldBe` map (.name) begun.pages
        [(_, path)] <- asked
        taken <- go (pure waiting) (Pictured path)
        length (blocksOf page taken) `shouldBe` 2
        [topic.title, page] `shouldSatisfy` all (`elem` map (.name) taken.pages)
    it "shows the caption and how to remove only while the picture is chosen" $ do
      let go = foldl (\model msg -> model >>= app.update msg) (pure holding)
          name = "Ideias"
          written = [CreateNamed name, Write name [Editor.Attach Nothing line]]
      chosen <- go written
      ["drop", "captioning"] `shouldSatisfy` all (`elem` keysIn (app.view chosen))
      rested <- go (written <> [Rest])
      ["drop", "captioning"] `shouldSatisfy` all (`notElem` keysIn (app.view rested))
      keysIn (app.view rested) `shouldContain` ["picture:a1"]
      named <- go (written <> [Write name [Editor.Caption 0 "folha"], Rest])
      keysIn (app.view named) `shouldContain` ["caption"]
    it "says when the picture is on another device" $ do
      away <-
        foldl
          (\model msg -> model >>= app.update msg)
          (pure anywhere)
          [CreateNamed "Ideias", Write "Ideias" [Editor.Attach Nothing line]]
      keysIn (app.view away) `shouldContain` ["missing"]
    it "shows the picture full screen until back" $ do
      near <- app.update (Choose (Enlarged picture)) holding
      keysIn (app.view near) `shouldContain` ["enlarged"]
      back <- maybe (pure near) (\msg -> app.update msg near) (app.back near)
      keysIn (app.view back) `shouldNotContain` ["enlarged"]
  describe "tables" $ do
    let name = "Ideias"
        command =
          [ CreateNamed name
          , Write name [Editor.WriteAtEnd]
          , Typing name "/tabela" 7
          , Write name [Editor.Choose 0]
          ]
        written model = concat [page.blocks | page <- model.pages, page.name == name]
    it "opens on the first cell with tools for lines and columns" $ do
      chosen <- steps command
      written chosen `shouldBe` [Block 0 (Table.toText Table.blank)]
      keysIn (app.view chosen) `shouldSatisfy` \keys -> all (`elem` keys) ["editor-0", "row-add", "column-drop"]
      rested <- steps (command <> [Rest])
      keysIn (app.view rested) `shouldSatisfy` \keys -> all (`notElem` keys) ["editor-0", "row-add"]
    it "goes to the cell below with a line break" $ do
      typed <- steps (command <> [Typing name "rio" 3, Typing name "rio\n" 4, Typing name "Nilo" 4])
      take 3 (T.lines (T.concat [text | Block _ text <- written typed]))
        `shouldBe` ["| rio |  |  |", "| --- | --- | --- |", "| Nilo |  |  |"]
    it "turns a pasted text into one cell" $ do
      pasted <- steps (command <> [Typing name "a\nb\nc" 5])
      take 1 (T.lines (T.concat [text | Block _ text <- written pasted])) `shouldBe` ["| a b c |  |  |"]
  describe "mind maps" $
    it "shows the lines inside as a map while folded" $ do
      let name = "Ideias"
          lines' =
            [ CreateNamed name
            , Write
                name
                [ Editor.WriteAtEnd
                , Editor.Type "Célula #map" 11
                , Editor.Break (Editor.Range 11 11)
                , Editor.Type "Núcleo" 6
                , Editor.Nest 1
                ]
            , Rest
            ]
      opened <- steps lines'
      keysIn (app.view opened) `shouldNotContain` ["mind-map"]
      folded <- steps (lines' <> [Write name [Editor.ToggleFold 0]])
      keysIn (app.view folded) `shouldContain` ["mind-map"]
      keysIn (app.view folded) `shouldContain` ["leaf"]
  describe "sounds" $ do
    let name = "Ideias"
        withTape act = do
          folder <- (</> "lainbit-sounds") <$> getTemporaryDirectory
          removePathForcibly folder
          createDirectoryIfMissing True folder
          orders <- newIORef []
          isAllowed <- newIORef True
          let recorder =
                trail
                  (deviceOn folder window)
                    { dictate = \path -> do
                        canStart <- readIORef isAllowed
                        if canStart then True <$ writeFile path "som" else pure False
                    , tune = \order -> modifyIORef orders (<> [order])
                    , hear = pure (True, 1.5)
                    }
              go model msg = model >>= recorder.update msg
          begun <- foldl' go recorder.initial [Embark Journal, CreateNamed name]
          () <- act recorder go begun orders isAllowed
          removePathForcibly folder
        sourceIn model =
          head'
            [ sound.source
            | page <- model.pages
            , page.name == name
            , block <- page.blocks
            , Just sound <- [Sound.fromText block.text]
            ]
        stateIn model = Tape.stateOf (sourceIn model) model.tape
    it "records what is said and remembers it on the next launch" $
      withTape $ \recorder go begun _ _ -> do
        live <- go (pure begun) (Dictate name Nothing "aula [1]")
        stateIn live `shouldBe` Tape.Recording 0
        fmap fst (recorder.beat live) `shouldBe` Just 0.25
        saved <- foldl' go (pure live) [Beat, Taping Cease]
        [text | page <- saved.pages, page.name == name, Block _ text <- page.blocks]
          `shouldBe` ["![aula [1)](" <> sourceIn saved <> ")"]
        fmap fst (recorder.beat saved) `shouldBe` Nothing
        later <- recorder.initial
        later.tape.sounds `shouldBe` saved.tape.sounds
        Map.keys later.tape.sounds `shouldBe` [sourceIn saved]
    it "waits for the microphone, and says when it was refused" $
      withTape $ \_ go begun _ isAllowed -> do
        writeIORef isAllowed False
        asking <- go (pure begun) (Dictate name Nothing "")
        stateIn asking `shouldBe` Tape.Asking
        refused <- go (pure asking) (Taping (Allowed False))
        stateIn refused `shouldBe` Tape.Refused
        writeIORef isAllowed True
        live <- go (pure asking) (Taping (Allowed True))
        stateIn live `shouldBe` Tape.Recording 0
        again <- go (pure refused) (Taping (Retake (sourceIn refused)))
        stateIn again `shouldBe` Tape.Recording 0
    it "keeps what was said when leaving the page or the app" $
      withTape $ \_ go begun _ _ -> do
        left <- foldl' go (pure begun) [Dictate name Nothing "", Tab Library]
        length left.tape.sounds `shouldBe` 1
        hidden <- foldl' go (pure begun) [Dictate name Nothing "", Taping Hush]
        length hidden.tape.sounds `shouldBe` 1
    it "plays, seeks, changes speed and rests" $
      withTape $ \recorder go begun orders _ -> do
        saved <- foldl' go (pure begun) [Dictate name Nothing "", Taping Cease]
        let source' = sourceIn saved
        heard' <- foldl' go (pure saved) [Taping (PlayOrRest source'), Beat]
        fmap (.at) heard'.tape.listening `shouldBe` Just 1.5
        fmap fst (recorder.beat heard') `shouldBe` Just 0.25
        _ <-
          foldl' go (pure heard') [Taping Quicken, Taping (Seek source' 0.5), Taping (PlayOrRest source')]
        drop 1 <$> readIORef orders `shouldReturn` [Roll 1, Roll 1.5, Jump 0.5, Stay]
    it "stops recording what is removed" $
      withTape $ \_ go begun _ _ -> do
        live <- go (pure begun) (Dictate name Nothing "")
        gone <- go (pure live) (Taping (Discard name 0 (sourceIn live)))
        gone.tape.recording `shouldBe` Nothing
        concat [page.blocks | page <- gone.pages, page.name == name] `shouldBe` [Block 0 ""]
  describe "clock" $ do
    let noon = UTCTime (fromGregorian 2026 1 1) 43200
        later seconds = addUTCTime seconds noon
        hour = Clock.set "Redação" Essays 60 noon
    it "counts down by the time of day, whatever the beats" $ do
      Clock.remaining hour `shouldBe` "60:00"
      Clock.remaining (Clock.ticked (later 55.2) hour) `shouldBe` "59:05"
    it "stands still while paused" $ do
      let paused = Clock.toggled (later 60) hour
      Clock.isRunning paused `shouldBe` False
      Clock.remaining (Clock.ticked (later 600) paused) `shouldBe` "59:00"
      Clock.remaining (Clock.ticked (later 660) (Clock.toggled (later 600) paused)) `shouldBe` "58:00"
    it "stops at the end" $ do
      let over = Clock.ticked (later 4000) hour
      (Clock.isOver over, Clock.isRunning over) `shouldBe` (True, False)
    it "beats only while it runs" $ do
      running <- steps [StartClock "Redação" (ToScreen (Vestibular Essays)) 60]
      paused <- app.update ToggleClock running
      still <- steps []
      map (isJust . app.beat) [running, paused, still] `shouldBe` [True, False, False]
    it "starts with the errand of the day and shows in the menu" $ do
      begun <- steps [Tackle "Biomas" (ToScreen (Discipline "biomas")) 45]
      listToMaybe begun.screens `shouldBe` Just (Discipline "biomas")
      fmap (.left) begun.clock `shouldBe` Just (45 * 60)
      opened <- mapM (app.update (Choose Menu)) [begun, begun {clock = Nothing}]
      map (elem "timer" . keysIn . app.view) opened `shouldBe` [True, False]
    it "leads back to the questions of the same subject" $ do
      let history = OnSubject (Subject History Nothing)
      begun <- steps [Tackle "Questões de História" (ToPractice history) 45, Tab Journal]
      fmap (.place) begun.clock `shouldBe` Just (ToPractice history)
      back <- app.update (leadingTo (ToPractice history)) begun
      listToMaybe back.screens `shouldBe` Just (Vestibular Questions)
      back.practice.focus `shouldBe` Just history
  describe "render" $
    it "shows the root patched building it" $ do
      let (_, ops, next) = render 0 (list ["a", "b"])
      [Root n | Create n _ <- take 1 ops] `shouldBe` drop (length ops - 1) ops
      next `shouldBe` 3

  describe "patch" $ do
    let orders = concatMap permutations (subsequences ["a", "b", "c", "d"])
    let check old new = let (live, _, _) = patched old new in shown live `shouldBe` fresh new

    it "does nothing when the view is the same" $ do
      let (_, _, ops) = patched (list ["a", "b"]) (list ["a", "b"])
      ops `shouldBe` []

    it "clears what is gone before setting what is new" $ do
      let (_, _, ops) = patched (column [] [label [keyed "a"] "x"]) (column [] [rich [keyed "a"] [bare "y"]])
      [key | op <- ops, key <- cleared op <> given op] `shouldBe` [KText, KRuns]

    it "sets only the prop that changed" $ do
      let (_, _, ops) = patched (label [size 12] "x") (label [size 14] "x")
      length ops `shouldBe` 1
      check (label [size 12] "x") (label [size 14] "x")

    it "brings the new in before letting the old go" $ do
      let (_, _, ops) = patched (list ["a", "b", "c"]) (list ["a", "d", "c"])
          positions wanted = [at | (at, op) <- zip [0 :: Int ..] ops, wanted op]
      maximum (positions (\case Insert {} -> True; _ -> False))
        `shouldSatisfy` (< minimum (positions (\case Detach {} -> True; _ -> False)))
      check (list ["a", "b", "c"]) (list ["a", "d", "c"])

    it "empties a scroll before filling it again" $ do
      let page name = scroll [] (label [keyed name] name)
          (_, _, ops) = patched (page "a") (page "b")
          changes = [op | op <- ops, case op of Insert {} -> True; Detach {} -> True; _ -> False]
      map (\case Detach {} -> "out"; _ -> "in" :: Text) changes `shouldBe` ["out", "in"]
      check (page "a") (page "b")

    it "reaches the same view from any shuffle" $
      forM_ [(old, new) | old <- orders, new <- orders] $
        \(old, new) -> check (list old) (list new)

    it "unsets a prop that went away" $
      check (label [bold, ink (rgb 0xff0000)] "x") (label [] "x")

    it "moves keyed children instead of rebuilding them" $ do
      let (_, _, ops) = patched (list ["a", "b", "c"]) (list ["c", "a", "b"])
      creates ops `shouldBe` 0
      check (list ["a", "b", "c"]) (list ["c", "a", "b"])

    it "adds and removes keyed children" $ do
      check (list ["a", "b", "c"]) (list ["b", "d"])
      check (list []) (list ["x", "y"])
      check (list ["x", "y"]) (list [])

    it "survives two children with the same key" $
      check (list ["a", "a"]) (list ["a", "b", "a"])

    it "replaces a widget of another kind" $ do
      check (column [] [label [] "a"]) (column [] [button [] "a"])
      check (label [] "a") (row [] [label [] "a"])

    it "pairs unkeyed children in order" $ do
      let old = column [] [label [] "a", button [] "b"]
          new = column [] [label [] "z", button [] "b", label [] "c"]
          (_, _, ops) = patched old new
      creates ops `shouldBe` 1
      check old new

    it "follows handlers on and off" $ do
      check (button [onTap ()] "a") (button [] "a")
      check (button [] "a") (button [onTap ()] "a")

  describe "settle" $
    it "tells each child its parent and the gap before it" $ do
      let View {children} = settle (column [gap 8] [label [] "a", label [] "b"])
      [[p | p@(Lead _) <- c.props] | c <- children] `shouldBe` [[], [Lead 8]]
      [[p | p@(Within _) <- c.props] | c <- children] `shouldBe` [[Within Column], [Within Column]]
