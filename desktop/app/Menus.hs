module Menus (menus) where

import App (App (..), Dialog (..))
import App qualified
import Control.Monad (forM, forM_, unless, void, when)
import Data.Foldable (for_)
import Data.IORef (readIORef, writeIORef)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Gallery qualified
import Icon (Icon)
import Icon qualified
import Lainbit.Document (Row (..))
import Lainbit.Document qualified as Document
import Lainbit.Editor (Msg (..))
import Lainbit.Editor qualified as Editor
import Lainbit.Format (Kind (..))
import Lainbit.Format qualified as Format
import Lainbit.Notes (PageInfo (..), PageName, isJournal)
import Lainbit.Preferences (Preferences (..))
import Lainbit.Roadmap (Track)
import Lainbit.Study qualified as Study
import Lainbit.Tree (Steps (..))
import Lainbit.Tree qualified as Tree
import Look (Look (..), Shades (..), Tone (..))
import Look qualified
import NanoUI
  ( AlignX (AlignCenter)
  , AlignY (AlignMiddle)
  , CanvasConfig (..)
  , CustomDrawContext (..)
  , FontWeight (..)
  , NanoUI
  , Rect (Rect)
  , UiCursorKind (UiCursorPointer)
  , V2 (V2)
  , canvas
  , canvasConfigured
  , colorTransparent
  , columnWith
  , defaultCanvasConfig
  , disabledWhen
  , drawContext
  , drawRoundedRect
  , drawTextWith
  , fitH
  , fixedW
  , fixedWH
  , gap
  , layersWith
  , pinAt
  , respClicked
  , rowWith
  , scrollWith
  , tight
  , withAlpha
  , withKey
  )
import NanoUI.Monad (liftIO, requestFrame)
import Palette (palette)
import Parts
  ( Outcome (..)
  , Skin (..)
  , bare
  , button
  , buttonWide
  , contained
  , field
  , iconButton
  , paragraph
  , place
  , quiet
  , scrim
  , swatches
  )
import Prose (Ink (..))
import Prose qualified
import Room (Room (..))
import Session (Sheet (..), State (..))
import Session qualified

menus :: App -> State -> Room -> Shades -> NanoUI ()
menus app state room shades = do
  dialog <- liftIO (readIORef app.dialog)
  case dialog of
    Palette at -> scrim app room.width room.height (withAlpha Look.deep 0.6) >> palette app state room shades at
    PageMenu name at isSure -> veil >> for_ (pageNamed state name) (pageMenu app state room shades at isSure)
    BlockMenu at -> veil >> blockMenu app state room shades at
    TeacherMenu track at -> veil >> teacherMenu app state room shades track at
    Personalize isSure -> veil >> personalize app state room shades isSure
    _ -> pure ()
  where
    veil = scrim app room.width room.height colorTransparent

pageNamed :: State -> PageName -> Maybe PageInfo
pageNamed state name = find ((== name) . (.name)) state.infos

panel :: Room -> Shades -> V2 -> Float -> Float -> NanoUI () -> NanoUI ()
panel room shades (V2 x y) width height body =
  layersWith (place left top (width + 28) (height + 28)) $ do
    _ <- canvas (fixedWH (width + 28) (height + 28)) $ \area -> drawRoundedRect area 22 shades.raised
    columnWith (pinAt 14 14 . fixedW width . fitH . gap 0 . tight) body
  where
    left = max 8 (min x (room.width - width - 36))
    top = max 8 (min y (room.height - height - 36))

option :: Shades -> Icon -> Text -> NanoUI Bool
option shades drawing label = respClicked <$> buttonWide 236 (optionSkin shades) (Just drawing) label

optionSkin :: Shades -> Skin
optionSkin shades = (quiet Look.text shades.line) {radius = 10, edge = 10}

dangerSkin :: Skin
dangerSkin = (quiet Look.ink Look.danger) {fill = Look.danger, radius = 10, edge = 10}

space :: Float -> NanoUI ()
space height = void $ canvas (fixedWH 1 height) (const (pure ()))

pageMenu :: App -> State -> Room -> Shades -> V2 -> Bool -> PageInfo -> NanoUI ()
pageMenu app state room shades at isSure page = panel room shades at 236 (if isFree then 262 else 186) $ do
  color <- swatches 18 (Map.lookup "cor" page.properties)
  for_ color $ \chosen -> App.act app (\session -> Session.setProperty session page.name "cor" chosen)
  space 12
  create <- option shades Icon.plus "Página aqui dentro"
  when create (App.newPage app (Just page.name))
  when isFree $ do
    rename <- option shades Icon.pencil "Renomear"
    when rename (App.present app (RenameRow page.name) page.name)
  copy <- option shades Icon.copy "Duplicar"
  when copy (App.close app >> App.act app (`Session.duplicatePage` page.name))
  pin <- option shades Icon.pin (if isPinned then "Desafixar" else "Fixar no topo")
  when pin $ do
    App.close app
    App.act
      app
      ( \session -> Session.setProperty session page.name "fixada" (if isPinned then Nothing else Just "sim")
      )
  when isFree $
    if isSure
      then do
        sure <- buttonWide 236 dangerSkin (Just Icon.trash) "Excluir mesmo"
        when (respClicked sure) (App.close app >> App.act app (`Session.removePage` page.name))
      else do
        remove <- option shades Icon.trash "Excluir"
        when remove (change (PageMenu page.name at True))
  space 8
  rowWith (gap 2 . tight) $ do
    layersWith (fixedWH 88 34 . bare) $
      layersWith (place 10 5 78 24) (paragraph 78 (Prose.face 15 WeightNormal Look.muted) "Mover")
    forM_ moves $ \(drawing, title, target) -> withKey title . disabledWhen (isNothing target) $ do
      pressed <-
        iconButton
          34
          (quiet (if isJust target then Look.text else withAlpha Look.text 0.3) shades.line) {tall = 34}
          drawing
          title
      when
        (respClicked pressed)
        (for_ target (\to -> App.act app (\session -> Session.movePage session page.name to)))
  where
    isFree = isNothing (Study.topicNamed page.name) && not page.journal
    isPinned = Map.member "fixada" page.properties
    steps = Tree.steps state.infos page
    moves =
      [ (Icon.up, "Para cima", steps.up)
      , (Icon.down, "Para baixo", steps.down)
      , (Icon.outdent, "Tirar de dentro", steps.outward)
      , (Icon.indent, "Pôr dentro da página de cima", steps.inward)
      ]
    change dialog = liftIO (writeIORef app.dialog dialog) >> requestFrame

blockMenu :: App -> State -> Room -> Shades -> V2 -> NanoUI ()
blockMenu app state room shades at = for_ (Map.lookup state.front state.sheets) $ \sheet -> do
  let rows = maybe [] (`Document.spanRows` Editor.document sheet.model) (Editor.selectedSpan sheet.model)
      first = take 1 rows
      kinds = [Format.kindOf row.text | row <- first, not (Format.isCode row.text)]
  panel room shades at 290 (if null kinds then 186 else 274) $ do
    color <- swatches 22 (case first of row : _ -> row.color; [] -> Nothing)
    for_ color (App.say app . Paint)
    space 12
    unless (null kinds) $ do
      forM_ [take 3 choices, drop 3 choices] $ \line -> rowWith (gap 4 . tight) . forM_ line $ \(kind, label) -> withKey label $ do
        let isActive = kinds == [kind]
            skin = quiet (if isActive then Look.ink else Look.text) (if isActive then Look.accent else shades.line)
        pressed <-
          buttonWide
            94
            skin {fill = if isActive then Look.accent else shades.background, centred = True}
            Nothing
            label
        when (respClicked pressed) (forM_ rows (\row -> App.say app (TurnInto row.rowId kind)))
      space 12
    forM_
      [ (Icon.up, "Mover para cima", Move (-1))
      , (Icon.down, "Mover para baixo", Move 1)
      , (Icon.copy, "Duplicar", Duplicate)
      ]
      $ \(drawing, label, msg) -> withKey label $ do
        pressed <- buttonWide 290 (optionSkin shades) (Just drawing) label
        when (respClicked pressed) (App.say app msg)
    remove <- buttonWide 290 (optionSkin shades) (Just Icon.trash) "Excluir"
    when (respClicked remove) (App.say app Erase >> App.close app)
  where
    choices =
      [ (Paragraph, "Texto")
      , (Bullet, "Lista")
      , (Title, "Título")
      , (Subtitle, "Subtítulo")
      , (Quote, "Citação")
      , (Task, "Tarefa")
      ]

teacherMenu :: App -> State -> Room -> Shades -> Track -> V2 -> NanoUI ()
teacherMenu app state room shades track at = panel room shades at 236 (38 * fromIntegral (length names + 1)) $
  forM_ (Nothing : map Just names) $ \choice -> withKey (fromMaybe "" choice) $ do
    let isActive = choice == favourite
        skin = (optionSkin shades) {fill = if isActive then shades.line else colorTransparent}
    pressed <- buttonWide 236 skin Nothing (fromMaybe "Qualquer professor" choice)
    when (respClicked pressed) $ do
      App.close app
      App.act app (\session -> Session.prefer session key choice)
  where
    names = Study.teachersOf track
    key = T.pack (show track)
    favourite = Map.lookup key state.preferences.teachers

personalize :: App -> State -> Room -> Shades -> Bool -> NanoUI ()
personalize app state room shades isSure = panel room shades (V2 (room.width - 420) 118) width height $
  scrollWith (fixedWH width height . bare) . columnWith (fixedW width . fitH . bare) $ do
    heading "Cor"
    color <- swatches 26 (Map.lookup "cor" properties)
    for_ color (set "cor")
    heading "Ícone"
    forM_ (chunks 9 (Nothing : map Just emojis)) $ \line -> rowWith (gap 4 . tight) . forM_ line $ \choice ->
      withKey (fromMaybe "" choice) $ do
        let isActive = choice == Map.lookup "icone" properties
            skin =
              (quiet Look.text shades.line)
                { fill = if isActive then Look.accent else colorTransparent
                , radius = 10
                , size = 20
                , edge = 0
                , tall = 36
                , centred = True
                }
        pressed <-
          buttonWide 36 skin (if isNothing choice then Just Icon.close else Nothing) (fromMaybe "" choice)
        when (respClicked pressed) (set "icone" choice)
    space 8
    outcome <- field app shades.deep "Ou cole outro emoji" (fixedWH width 38)
    when (outcome /= Typing) $ do
      typed <- App.typed app
      unless (T.null typed) (set "icone" (Just (T.take 8 typed)))
      App.reset app
    heading "Desenho"
    forM_ (chunks 4 (("nenhuma", "Sem desenho") : Look.scenes)) $ \line -> rowWith (gap 6 . tight) $ do
      pictures <- forM line $ \(scene, label) -> do
        found <-
          if scene == "nenhuma" then pure Nothing else Gallery.picture app.gallery (Gallery.artFile scene)
        pure (scene, label, found)
      forM_ pictures $ \(scene, label, found) -> withKey scene $ do
        let isActive = Just scene == Map.lookup "capa" properties
        pressed <- canvasConfigured (pressable 88 96) $ \area@(Rect x y w _) -> do
          context <- drawContext
          drawRoundedRect
            area
            14
            (if isActive then Look.accent else if cdcHovered context then shades.line else colorTransparent)
          unless (scene == "nenhuma") $ do
            drawRoundedRect (Rect (x + 8) (y + 8) 72 60) 12 look.tone.color
            contained (Rect (x + 12) (y + 12) 64 52) found
          drawTextWith
            caption.font
            (V2 (x + w / 2) (y + 82))
            AlignCenter
            AlignMiddle
            label
            (if isActive then Look.ink else Look.text)
        when (respClicked pressed) (set "capa" (if isActive then Nothing else Just scene))
    when isFree $ do
      space 14
      pressed <-
        if isSure
          then button dangerSkin (Just Icon.trash) "Excluir mesmo"
          else button (optionSkin shades) (Just Icon.trash) "Excluir página"
      when (respClicked pressed) $
        if isSure
          then App.close app >> App.act app (`Session.removePage` name)
          else liftIO (writeIORef app.dialog (Personalize True)) >> requestFrame
  where
    width = 372
    height = min 560 (room.height - 190)
    name = state.front
    properties = maybe Map.empty ((.properties) . Editor.document . (.model)) (Map.lookup name state.sheets)
    look = Look.lookOf (Study.topicNamed name) name properties
    isFree = isNothing (Study.topicNamed name) && not (isJournal name)
    caption = Prose.face 13 WeightNormal Look.text
    set key value = App.act app (\session -> Session.setProperty session name key value)
    pressable w h = defaultCanvasConfig {canvasLayout = fixedWH w h, canvasCursor = Just (\_ _ _ -> UiCursorPointer)}

    heading label = do
      space 10
      paragraph width (Prose.face 15 WeightSemiBold Look.muted) label
      space 6

chunks :: Int -> [a] -> [[a]]
chunks size found = case splitAt size found of
  ([], _) -> []
  (line, rest) -> line : chunks size rest

emojis :: [Text]
emojis =
  T.words
    "📚 📖 📝 💡 🧠 🎯 ⭐ 🔥 💻 λ 🧮 📐 📊 🔬 🧪 🧬 🌱 🌎 🏛️ ⚖️ 🎨 🎵 💬 🚀"
