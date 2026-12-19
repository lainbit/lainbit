module App
  ( App (..)
  , Dialog (..)
  , Grip (..)
  , Column (..)
  , newApp
  , say
  , tell
  , write
  , visit
  , act
  , follow
  , present
  , close
  , settle
  , typed
  , reset
  , newPage
  ) where

import Control.Monad (unless, void, when)
import Data.Foldable (for_)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Gallery (Gallery)
import Lainbit.Editor (Effect (..), Msg (Unselect))
import Lainbit.Entry (Entry)
import Lainbit.Notes (PageName)
import Lainbit.Roadmap (Track)
import Lainbit.Tree qualified as Tree
import NanoUI (NanoUI, Rect (Rect), V2, Var, newVar, readVar, setClipboard, writeVar)
import NanoUI.Monad (liftIO, requestFrame)
import Prose (Ink)
import Route (Route (..))
import Session (Session, State (..))
import Session qualified

data App = App
  { session :: Session
  , gallery :: Gallery
  , dialog :: IORef Dialog
  , draft :: Var Text
  , grip :: IORef Grip
  , gust :: IORef Double
  , caret :: IORef Rect
  , column :: IORef (Maybe Column)
  , goal :: IORef (Maybe Float)
  , chasing :: IORef Int
  }

data Dialog
  = Closed
  | Palette Int
  | PageMenu PageName V2 Bool
  | BlockMenu V2
  | TeacherMenu Track V2
  | Personalize Bool
  | RenameTitle PageName
  | RenameRow PageName
  deriving stock (Show, Eq)

data Grip = Reaching | Holding | Released
  deriving stock (Show, Eq)

data Column = Column
  { ink :: Ink
  , limit :: Float
  }

newApp :: Session -> Gallery -> IO App
newApp session gallery =
  App session gallery
    <$> newIORef Closed
    <*> newVar ""
    <*> newIORef Reaching
    <*> newIORef (-1000)
    <*> newIORef (Rect 0 0 0 0)
    <*> newIORef Nothing
    <*> newIORef Nothing
    <*> newIORef 0

say :: App -> Msg -> NanoUI ()
say app msg = do
  state <- liftIO (Session.current app.session)
  tell app state.front msg

tell :: App -> PageName -> Msg -> NanoUI ()
tell app name msg = liftIO (Session.send app.session name msg) >>= perform app

write :: App -> (Entry -> Entry) -> NanoUI ()
write app change = liftIO (Session.edit app.session change) >>= perform app

act :: App -> (Session -> IO ()) -> NanoUI ()
act app action = do
  liftIO (action app.session)
  requestFrame

visit :: App -> Route -> NanoUI ()
visit app destination = do
  settle app
  act app (`Session.go` destination)
  greet app

newPage :: App -> Maybe PageName -> NanoUI ()
newPage app parent = do
  settle app
  act app (`Session.createPage` parent)
  greet app

greet :: App -> NanoUI ()
greet app = do
  state <- liftIO (Session.current app.session)
  case state.route of
    Open name | Tree.isUntitled name -> present app (RenameTitle name) ""
    _ -> pure ()

follow :: App -> NanoUI ()
follow app = do
  liftIO (writeIORef app.chasing 3)
  requestFrame

present :: App -> Dialog -> Text -> NanoUI ()
present app dialog initial = do
  unless (keepsWriting dialog) (act app Session.quiet)
  writeVar app.draft initial
  liftIO $ do
    writeIORef app.grip (if reaches dialog then Reaching else Released)
    writeIORef app.dialog dialog
  requestFrame
  where
    keepsWriting = \case
      BlockMenu _ -> True
      _ -> False
    reaches = \case
      Personalize _ -> False
      _ -> True

close :: App -> NanoUI ()
close app = do
  open <- liftIO (readIORef app.dialog)
  liftIO (writeIORef app.dialog Closed)
  when (isBlockMenu open) (say app Unselect)
  requestFrame
  where
    isBlockMenu = \case
      BlockMenu _ -> True
      _ -> False

settle :: App -> NanoUI ()
settle app = do
  open <- liftIO (readIORef app.dialog)
  wanted <- typed app
  close app
  case open of
    RenameTitle name -> rename name wanted
    RenameRow name -> rename name wanted
    _ -> pure ()
  where
    rename name wanted = unless (T.null wanted) (act app (\session -> Session.renamePage session name wanted))

typed :: App -> NanoUI Text
typed app = T.strip <$> readVar app.draft

reset :: App -> NanoUI ()
reset app = do
  writeVar app.draft ""
  requestFrame

perform :: App -> [Effect] -> NanoUI ()
perform app effects = do
  for_ effects $ \case
    CopyText source -> void (setClipboard source)
    CreatePage -> do
      act app Session.createLinked
      greet app
    Capture _ _ -> pure ()
    Dictate _ -> pure ()
    Save _ -> pure ()
  unless (null effects) requestFrame
