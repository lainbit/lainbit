module Lainbit.Editor
  ( Model (..)
  , Menu (..)
  , Selection (..)
  , Awaiting (..)
  , Draft (..)
  , Range (..)
  , Msg (..)
  , Effect (..)
  , open
  , update
  , document
  , focusedRow
  , focusedGrid
  , activeField
  , engaged
  , quiet
  , visible
  , choices
  , selectedSpan
  , Screen (..)
  , Line (..)
  , Content (..)
  , Chapter (..)
  , Field (..)
  , Fold (..)
  , screen
  ) where

import Control.Applicative ((<|>))
import Data.List (find, mapAccumL)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Completion
  ( Insertion (Discard, NewPage, NewTable, Repeat, Shoot, Speak, Tinted)
  , Item (..)
  , Lens
  , Match
  )
import Lainbit.Completion qualified as Completion
import Lainbit.Document (Caret (..), Doc (..), Edit (..), Place, Row (..), Span)
import Lainbit.Document qualified as Document
import Lainbit.Flashcard (Flashcard, flashcardsAt)
import Lainbit.Format
  ( Continuation (..)
  , Frame (..)
  , Kind (Heading, Subtitle, Title, Toggle)
  , Style
  )
import Lainbit.Format qualified as Format
import Lainbit.History (History (..))
import Lainbit.History qualified as History
import Lainbit.Markup (Token, tokenize)
import Lainbit.MindMap (Node)
import Lainbit.MindMap qualified as MindMap
import Lainbit.Moment (Moment)
import Lainbit.Numbered qualified as Numbered
import Lainbit.Outline (Block (..))
import Lainbit.Picture (Picture (..))
import Lainbit.Picture qualified as Picture
import Lainbit.Properties (Properties)
import Lainbit.Sound qualified as Sound
import Lainbit.Table (Cell (..), Table)
import Lainbit.Table qualified as Table

data Model = Model
  { history :: History Doc
  , focus :: Maybe Caret
  , moves :: Int
  , typingIn :: Maybe Int
  , folded :: Set Int
  , menu :: Maybe Menu
  , selection :: Maybe Selection
  , awaiting :: Maybe Awaiting
  , today :: Text
  , pages :: [Text]
  , captures :: Bool
  , grids :: Bool
  , draft :: Maybe Draft
  }
  deriving stock (Show, Eq)

data Draft = Draft
  { cell :: Cell
  , written :: Text
  }
  deriving stock (Show, Eq)

data Menu = Menu
  { match :: Match
  , highlighted :: Int
  }
  deriving stock (Show, Eq)

data Selection = Selection
  { anchor :: Int
  , tip :: Int
  }
  deriving stock (Show, Eq)

data Awaiting = Awaiting
  { target :: Int
  , replacing :: Match
  }
  deriving stock (Show, Eq)

data Range = Range
  { start :: Int
  , end :: Int
  }
  deriving stock (Show, Eq)

data Msg
  = Focus Int Int
  | Blur Int
  | Type Text Int
  | Paste Text
  | Break Range
  | JoinAbove
  | Unstyle
  | GoUp
  | GoDown
  | WriteAtEnd
  | Stamp Text Moment
  | Apply Style Range
  | InsertCode Text
  | Attach (Maybe Int) Text
  | Caption Int Text
  | Clear Int
  | EnterCell Int Cell Int
  | Reshape Int Table.Change
  | TurnInto Int Kind
  | ToggleTask Int
  | ToggleFold Int
  | Highlight Int
  | Choose Int
  | CloseMenu
  | LinkCreatedPage Text
  | Select Int
  | ExtendTo Int
  | SelectAll
  | Unselect
  | Nest Int
  | Move Int
  | Drop Int Place
  | Paint (Maybe Text)
  | Duplicate
  | Copy
  | Cut
  | Erase
  | SetProperty Text (Maybe Text)
  | SetPages [Text]
  | Undo
  | Redo
  deriving stock (Show, Eq)

data Effect
  = Save [Block]
  | CopyText Text
  | CreatePage
  | Capture Lens Int
  | Dictate Int
  deriving stock (Show, Eq)

open :: Text -> [Text] -> [Block] -> Model
open today pages blocks =
  Model
    { history = History.start (Document.fromBlocks blocks)
    , focus = Nothing
    , moves = 0
    , typingIn = Nothing
    , folded = Set.empty
    , menu = Nothing
    , selection = Nothing
    , awaiting = Nothing
    , today = today
    , pages = pages
    , captures = False
    , grids = False
    , draft = Nothing
    }

document :: Model -> Doc
document model = model.history.current

focusedRow :: Model -> Maybe Row
focusedRow model = do
  at <- model.focus
  Document.rowAt at.row (document model)

focusedGrid :: Model -> Maybe Int
focusedGrid model = do
  r <- focusedRow model
  r.rowId <$ gridOf model r

activeField :: Model -> Maybe (Int, Field)
activeField model = do
  at <- model.focus
  r <- focusedRow model
  pure (r.rowId, fieldOf model r at)

engaged :: Model -> Bool
engaged model = isJust model.focus || isJust model.selection

quiet :: Model -> Model
quiet model = model {focus = Nothing, selection = Nothing, menu = Nothing, draft = Nothing}

visible :: Model -> Doc
visible model = doc {rows = Document.visibleRows model.folded doc}
  where
    doc = document model

choices :: Model -> [Item]
choices model = case model.menu of
  Just shown -> filter (offered . (.insertion)) (Completion.items model.today model.pages shown.match)
  Nothing -> []
  where
    offered = \case
      Shoot _ -> model.captures
      Speak -> model.captures
      NewTable -> model.grids
      _ -> True

selectedSpan :: Model -> Maybe Span
selectedSpan model = do
  chosen <- model.selection
  pure (Document.ordered chosen.anchor chosen.tip (document model))

type Step = (Model, [Effect])

update :: Msg -> Model -> Step
update msg model = case msg of
  Focus key at -> case Document.rowAt key doc of
    Just r -> still (moveTo (Caret key (T.length (Format.frame r.text).opening + at)) model)
    Nothing -> still model
  Blur key
    | fmap (.row) model.focus == Just key ->
        still (model {focus = Nothing, menu = Nothing, draft = Nothing})
    | otherwise -> still model
  Type new at -> onFocused (typed new at)
  Paste source -> onFocused $ \r -> case gridOf model r of
    Just table ->
      let now = draftOf table r
       in celled table (now.written <> source) (T.length now.written + T.length source) r
    Nothing -> edited (Document.paste r.rowId (Document.fromPlain source) doc) model
  Break range -> onFocused $ \r -> maybe (broken range r) (`underneath` r) (gridOf model r)
  JoinAbove -> onFocused $ \r -> maybe (joinedAbove r) (`emptied` r) (gridOf model r)
  Unstyle -> onFocused $ \r ->
    let plain = if Format.isCode r.text then "" else Format.body r.text
     in apply (Edit (Document.setText r.rowId plain doc) (Caret r.rowId 0)) model
  GoUp -> onFocused $ \r -> still (maybe model (`moveTo` model) (Document.caretAbove r.rowId (visible model)))
  GoDown -> onFocused goDown
  WriteAtEnd -> case lastRow of
    Just r | T.null r.text -> still (moveTo (Caret r.rowId 0) model)
    _ -> apply (Document.append "" doc) model
  Stamp title moment -> apply (Document.stamp title moment ((.row) <$> model.focus) doc) model
  Apply style range -> styled style range
  InsertCode language -> insertCode (Format.codeBlock language)
  Attach key block -> attached (key >>= (`Document.rowAt` doc)) block
  Caption key caption -> captioned key (Picture.tidy caption)
  Clear key
    | isJust (Document.rowAt key doc) ->
        apply (Edit (Document.setText key "" doc) (Caret key 0)) model
    | otherwise -> still model
  EnterCell key cell at -> onGrid key $ \table r -> still (entered table r cell at model)
  Reshape key shape -> onGrid key $ \table r ->
    case Table.reshape shape (draftOf table r).cell table of
      Just (new, cell) -> regrid new (Just cell) r
      Nothing -> update (Clear key) model
  TurnInto key kind -> retext key (Format.turnInto kind)
  ToggleTask key -> retext key Format.flipTask
  ToggleFold key
    | isHollow key -> apply (Document.addChild key doc) model
    | otherwise -> still (model {folded = toggled key model.folded})
  Highlight index -> still (highlight index model)
  Choose index -> choose index
  CloseMenu -> still (model {menu = Nothing})
  LinkCreatedPage name -> linkPage name
  Select key -> still (select (Selection key key) model)
  ExtendTo key -> still (select (Selection (anchorFor key) key) model)
  SelectAll -> case (listToMaybe shownRows, listToMaybe (reverse shownRows)) of
    (Just top, Just bottom) -> still (select (Selection top.rowId bottom.rowId) model)
    _ -> still model
  Unselect -> still (model {selection = Nothing})
  Nest delta -> onTarget (Document.shiftSpan delta)
  Move direction -> case (model.selection, model.focus) of
    (Nothing, Just at) ->
      let move = if direction < 0 then Document.moveUp else Document.moveDown
       in change (maybe doc (.doc) (move at doc)) model
    _ -> onTarget (Document.moveSpan direction)
  Drop key place -> change (fromMaybe doc (Document.relocate (spanAround key) place doc)) model
  Paint color -> onTarget (painted color)
  Duplicate -> onTarget Document.duplicate
  Copy -> (model, [CopyText (Document.toPlain (targetRows doc)) | isJust targetSpan])
  Cut ->
    let (erased, effects) = erase
     in (erased, [CopyText (Document.toPlain (targetRows doc)) | isJust targetSpan] <> effects)
  Erase -> erase
  SetProperty key new -> change (Document.setProperty key new doc) model
  SetPages names -> still (model {pages = names})
  Undo -> travel (History.undo model.history)
  Redo -> travel (History.redo model.history)
  where
    doc = document model
    shownRows = (visible model).rows
    lastRow = listToMaybe (reverse doc.rows)

    isHollow :: Int -> Bool
    isHollow key =
      fmap (Format.kindOf . (.text)) (Document.rowAt key doc) == Just Toggle
        && not (Document.hasChildren key doc)

    onFocused :: (Row -> Step) -> Step
    onFocused act = maybe (still model) act (focusedRow model)

    onGrid :: Int -> (Table -> Row -> Step) -> Step
    onGrid key act = fromMaybe (still model) $ do
      r <- Document.rowAt key doc
      table <- gridOf model r
      pure (act table r)

    draftOf :: Table -> Row -> Draft
    draftOf table r = draftAt table model.draft (maybe 0 (.offset) (find ((== r.rowId) . (.row)) model.focus))

    entered :: Table -> Row -> Cell -> Int -> Model -> Model
    entered table r cell at base =
      (moveTo (Caret r.rowId at) base) {draft = Just (Draft inside (Table.cellAt inside table))}
      where
        inside = Table.within table cell

    regrid :: Table -> Maybe Cell -> Row -> Step
    regrid new next r = case next of
      Just cell -> (entered new r cell (T.length (Table.cellAt cell new)) now, effects)
      Nothing -> (effects <>) <$> leaving r now
      where
        (now, effects) = change (Document.setText r.rowId (Table.toText new) doc) model

    leaving :: Row -> Model -> Step
    leaving r now = case Document.caretBelow r.rowId (visible now) of
      Just next -> still (moveTo next now)
      Nothing -> apply (Document.insertAfter r.rowId "" (document now)) now

    underneath :: Table -> Row -> Step
    underneath table r =
      let (new, next) = Table.below (draftOf table r).cell table
       in regrid new next r

    emptied :: Table -> Row -> Step
    emptied table r
      | Table.isBlank table = update (Clear r.rowId) model
      | otherwise = still model

    celled :: Table -> Text -> Int -> Row -> Step
    celled table new at r =
      let cell = (draftOf table r).cell
          flat = T.replace "\n" " " new
          changed = Document.setText r.rowId (Table.toText (Table.setCell cell flat table)) doc
       in ( (typingOn r.rowId changed)
              { focus = Just (Caret r.rowId at)
              , menu = Nothing
              , draft = Just (Draft cell flat)
              }
          , [save changed]
          )

    typed :: Text -> Int -> Row -> Step
    typed new at r
      | Just table <- gridOf model r = celled table new at r
      | otherwise = proseTyped new at r

    proseTyped :: Text -> Int -> Row -> Step
    proseTyped new at r =
      let shape = Format.frame r.text
          code = Format.isCode r.text
          raw = shape.opening <> new <> shape.closing
          formatted = if code then raw else Format.autoformat raw
          offset = T.length shape.opening + at + T.length formatted - T.length raw
          changed = Document.setText r.rowId formatted doc
          suggestion = if code then Nothing else Completion.detect formatted offset
          written =
            (typingOn r.rowId changed)
              { focus = Just (Caret r.rowId offset)
              , menu = fmap (`Menu` 0) suggestion
              }
          reshaped = T.length (Format.frame formatted).opening /= T.length shape.opening
       in (if reshaped then moveTo (Caret r.rowId offset) written else written, [save changed])

    typingOn :: Int -> Doc -> Model
    typingOn key changed = model {history = remember changed model.history, typingIn = Just key}
      where
        remember = if model.typingIn == Just key then History.replaceCurrent else History.record

    joinedAbove :: Row -> Step
    joinedAbove r = case listToMaybe (reverse (takeWhile ((/= r.rowId) . (.rowId)) doc.rows)) of
      Just above
        | Format.isWidget above.text || isJust (gridOf model above)
        , not (T.null r.text) ->
            still (moveTo (Caret above.rowId 0) model)
      _ -> edited (Document.mergeUp r.rowId doc) model

    attached :: Maybe Row -> Text -> Step
    attached wanted block = case wanted <|> lastRow of
      Just r
        | T.null (T.strip (Format.body r.text)) ->
            apply (Edit (Document.setText r.rowId block doc) (Caret r.rowId 0)) model
        | otherwise -> apply (Document.insertAfter r.rowId block doc) model
      Nothing -> apply (Document.append block doc) model

    captioned :: Int -> Text -> Step
    captioned key caption = fromMaybe (still model) $ do
      picture <- Picture.fromText . (.text) =<< Document.rowAt key doc
      let changed = Document.setText key (Picture.toText picture {caption}) doc
      pure
        ( (typingOn key changed) {focus = Just (Caret key 0), menu = Nothing, selection = Nothing}
        , [save changed]
        )

    broken :: Range -> Row -> Step
    broken range r
      | Format.isCode r.text = still model
      | Format.afterQuestion r.text from to = apply (Document.addChild r.rowId doc) model
      | Just (Continuation marker bare) <- Format.continuing r.text
      , bare || from >= T.length marker =
          if bare
            then apply (Edit (Document.setText r.rowId "" doc) (Caret r.rowId 0)) model
            else edited (continuedWith marker <$> Document.split r.rowId from to doc) model
      | otherwise = edited (Document.split r.rowId from to doc) model
      where
        shift = T.length (Format.frame r.text).opening
        from = shift + range.start
        to = shift + range.end

    continuedWith :: Text -> Edit -> Edit
    continuedWith marker (Edit new at) =
      let rest = maybe "" (.text) (Document.rowAt at.row new)
       in Edit (Document.setText at.row (marker <> rest) new) (Caret at.row (T.length marker))

    goDown :: Row -> Step
    goDown r = case Document.caretBelow r.rowId (visible model) of
      Just below -> still (moveTo below model)
      Nothing
        | Format.isCode r.text ->
            let end = T.length r.text
             in edited (Document.split r.rowId end end doc) model
        | otherwise -> still model

    styled :: Style -> Range -> Step
    styled style range = case focusedRow model of
      Just r
        | Just table <- gridOf model r
        , style `elem` [Format.Bold, Format.Formula] ->
            let (new, at) = Format.style style (draftOf table r).written range.start range.end
                (changed, effects) = celled table new at r
             in (changed {moves = changed.moves + 1}, effects)
        | isJust (gridOf model r) -> still model
        | not (Format.isWidget r.text) ->
            let shift = T.length (Format.frame r.text).opening
             in restyle doc r.rowId r.text (shift + range.start) (shift + range.end)
        | otherwise -> onBlank (Document.insertAfter r.rowId "" doc)
      Nothing -> onBlank blankAtEnd
      where
        onBlank (Edit new at) = restyle new at.row "" 0 0

        restyle base key source from to =
          let (new, offset) = Format.style style source from to
              (moved, effects) = apply (Edit (Document.setText key new base) (Caret key offset)) model
           in (moved {menu = fmap (`Menu` 0) (Completion.detect new offset)}, effects)

    blankAtEnd :: Edit
    blankAtEnd = case lastRow of
      Just r | T.null r.text -> Edit doc (Caret r.rowId 0)
      _ -> Document.append "" doc

    insertCode :: Text -> Step
    insertCode snippet = case focusedRow model of
      Just r
        | T.null r.text -> apply (Edit (Document.setText r.rowId snippet doc) (Caret r.rowId inside)) model
        | otherwise -> apply (within (Document.insertAfter r.rowId snippet doc)) model
      Nothing ->
        let Edit new at = blankAtEnd
         in apply (Edit (Document.setText at.row snippet new) (Caret at.row inside)) model
      where
        inside = T.length (Format.frame snippet).opening
        within (Edit new at) = Edit new (Caret at.row inside)

    retext :: Int -> (Text -> Text) -> Step
    retext key f = case Document.rowAt key doc of
      Just r -> change (Document.setText key (f r.text) doc) model
      Nothing -> still model

    choose :: Int -> Step
    choose index = fromMaybe (still model) $ do
      shown <- model.menu
      r <- focusedRow model
      item <- listToMaybe (drop index (choices model))
      pure $ case item.insertion of
        Completion.Quiz ->
          edited (Document.quiz r.rowId (fst (Completion.accept shown.match item.insertion r.text)) doc) model
        NewPage -> (model {menu = Nothing, awaiting = Just (Awaiting r.rowId shown.match)}, [CreatePage])
        NewTable -> tabled (fst (Completion.accept shown.match item.insertion r.text)) r
        Shoot lens -> (<> [Capture lens r.rowId]) <$> accepted shown.match item.insertion r
        Speak -> (<> [Dictate r.rowId]) <$> accepted shown.match item.insertion r
        Repeat -> followed Duplicate (accepted shown.match item.insertion r)
        Discard -> followed Erase (accepted shown.match item.insertion r)
        Tinted color -> followed (Paint color) (accepted shown.match item.insertion r)
        insertion -> accepted shown.match insertion r

    followed :: Msg -> Step -> Step
    followed after (now, effects) =
      let (later, more) = update after now
       in (later, if null more then effects else more)

    tabled :: Text -> Row -> Step
    tabled rest r
      | T.null (T.strip (Format.body rest)) =
          apply (Edit (with (Table.toText Table.blank)) (Caret r.rowId 0)) model
      | otherwise = apply (Document.insertAfter r.rowId (Table.toText Table.blank) (with rest)) model
      where
        with new = Document.setText r.rowId new doc

    linkPage :: Text -> Step
    linkPage name = fromMaybe (still model) $ do
      waiting <- model.awaiting
      r <- Document.rowAt waiting.target doc
      let (linked, effects) = accepted waiting.replacing (Completion.pageLink name) r
      pure (linked {awaiting = Nothing}, effects)

    accepted :: Match -> Completion.Insertion -> Row -> Step
    accepted found insertion r =
      let (new, offset) = Completion.accept found insertion r.text
       in apply (Edit (Document.setText r.rowId new doc) (Caret r.rowId offset)) model

    anchorFor :: Int -> Int
    anchorFor key = case (model.selection, model.focus) of
      (Just chosen, _) -> chosen.anchor
      (Nothing, Just at) -> at.row
      (Nothing, Nothing) -> key

    targetSpan :: Maybe Span
    targetSpan = case selectedSpan model of
      Just chosen -> Just chosen
      Nothing -> Document.single . (.row) <$> model.focus

    targetRows :: Doc -> [Row]
    targetRows base = maybe [] (`Document.spanRows` base) targetSpan

    onTarget :: (Span -> Doc -> Doc) -> Step
    onTarget act = case targetSpan of
      Just chosen -> change (act chosen doc) model
      Nothing -> still model

    spanAround :: Int -> Span
    spanAround key = case selectedSpan model of
      Just chosen | any ((== key) . (.rowId)) (Document.spanRows chosen doc) -> chosen
      _ -> Document.single key

    painted :: Maybe Text -> Span -> Doc -> Doc
    painted color chosen base =
      foldr (\r -> Document.setColor r.rowId color) base (Document.spanRows chosen base)

    erase :: Step
    erase =
      let (erased, effects) = onTarget Document.remove
       in (erased {selection = Nothing, focus = Nothing, menu = Nothing}, effects)

    travel :: Maybe (History Doc) -> Step
    travel Nothing = still model
    travel (Just moved) =
      let restored = model {history = moved, typingIn = Nothing, menu = Nothing}
          back = model.focus >>= (`caretAfter` moved.current)
       in (maybe restored (`moveTo` restored) back, [save moved.current])

    caretAfter :: Caret -> Doc -> Maybe Caret
    caretAfter at new = case Document.rowAt at.row new of
      Just r -> Just (Caret r.rowId (min at.offset (T.length r.text)))
      Nothing -> do
        let index = length (takeWhile ((/= at.row) . (.rowId)) doc.rows)
        r <- listToMaybe (drop (min index (length new.rows - 1)) new.rows)
        pure (Caret r.rowId (T.length r.text))

still :: Model -> Step
still model = (model, [])

save :: Doc -> Effect
save = Save . Document.toBlocks

change :: Doc -> Model -> Step
change new model
  | new == old = still model
  | otherwise = (model {history = History.record tidy model.history, typingIn = Nothing}, [save tidy])
  where
    old = document model
    tidy = renumbered old new

renumbered :: Doc -> Doc -> Doc
renumbered old new = new {rows = Numbered.renumber old.rows new.rows}

apply :: Edit -> Model -> Step
apply (Edit new at) model =
  let (changed, effects) = change new model
   in (moveTo at changed, effects)

edited :: Maybe Edit -> Model -> Step
edited result model = maybe (still model) (`apply` model) result

moveTo :: Caret -> Model -> Model
moveTo at model =
  model
    { focus = Just at
    , moves = model.moves + 1
    , menu = Nothing
    , selection = Nothing
    , draft = Nothing
    }

select :: Selection -> Model -> Model
select chosen model = model {selection = Just chosen, focus = Nothing, menu = Nothing, draft = Nothing}

highlight :: Int -> Model -> Model
highlight index model = case (model.menu, length (choices model)) of
  (Just shown, count) | count > 0 -> model {menu = Just (Menu shown.match (index `mod` count))}
  _ -> model

toggled :: Int -> Set Int -> Set Int
toggled key keys
  | key `Set.member` keys = Set.delete key keys
  | otherwise = Set.insert key keys

data Screen = Screen
  { heading :: Properties
  , body :: [Line]
  , suggestions :: [Item]
  , suggested :: Int
  }
  deriving stock (Show, Eq)

data Line = Line
  { key :: Int
  , level :: Int
  , nest :: Int
  , kind :: Kind
  , tint :: Maybe Text
  , source :: Text
  , content :: Content
  , field :: Maybe Field
  , fold :: Fold
  , selected :: Bool
  , cards :: [Flashcard]
  , mapped :: Maybe [Node]
  }
  deriving stock (Show, Eq)

data Content
  = Prose [Token]
  | Code Text Text
  | Figure Picture
  | Voice Picture
  | Grid Table (Maybe Cell)
  | Divider
  | Contents [Chapter]
  deriving stock (Show, Eq)

data Chapter = Chapter
  { key :: Int
  , level :: Int
  , title :: Text
  }
  deriving stock (Show, Eq)

data Field = Field
  { input :: Text
  , cursor :: Int
  , revision :: Int
  }
  deriving stock (Show, Eq)

data Fold = Leaf | Expanded | Collapsed
  deriving stock (Show, Eq)

screen :: Model -> Screen
screen model =
  Screen
    { heading = doc.properties
    , body = zipWith line nests shownRows
    , suggestions = choices model
    , suggested = maybe 0 (.highlighted) model.menu
    }
  where
    doc = document model
    shownRows = (visible model).rows
    nests = nestsOf [(r.indent, Format.kindOf r.text) | r <- shownRows]
    chosen = Set.fromList (maybe [] (map (.rowId) . (`Document.spanRows` doc)) (selectedSpan model))

    line :: Int -> Row -> Line
    line nest r =
      Line
        { key = r.rowId
        , level = r.indent
        , nest
        , kind = Format.kindOf r.text
        , tint = r.color
        , source = (Format.frame r.text).value
        , content = contentOf r
        , field = fieldOf model r <$> caretIn r
        , fold = foldOf r
        , selected = r.rowId `Set.member` chosen
        , cards = cardsOf inside
        , mapped =
            if MindMap.isMap r.text && foldOf r /= Leaf
              then Just (MindMap.branches (drop 1 inside))
              else Nothing
        }
      where
        inside = Document.spanRows (Document.single r.rowId) doc

    cardsOf :: [Row] -> [Flashcard]
    cardsOf rows = case [Block {indent = r.indent, text = r.text} | r <- rows] of
      question : answer -> flashcardsAt question answer
      [] -> []

    contentOf :: Row -> Content
    contentOf r
      | Just table <- gridOf model r =
          Grid table ((.cell) . draftAt table model.draft . (.offset) <$> caretIn r)
      | otherwise = written r.text

    caretIn :: Row -> Maybe Caret
    caretIn r = find ((== r.rowId) . (.row)) model.focus

    written :: Text -> Content
    written source
      | Just shape <- Format.codeFrame source = Code (T.strip (T.drop 3 shape.opening)) shape.value
      | Just sound <- Sound.fromText source = Voice sound
      | Just picture <- Picture.fromText source = Figure picture
      | source == "---" = Divider
      | source == "[TOC]" = Contents chapters
      | otherwise = Prose (tokenize (Format.body source))

    chapters :: [Chapter]
    chapters =
      [ Chapter {key = r.rowId, level, title = Format.body r.text}
      | r <- doc.rows
      , Just level <- [depthOf (Format.kindOf r.text)]
      ]

    depthOf :: Kind -> Maybe Int
    depthOf = \case
      Title -> Just 0
      Subtitle -> Just 1
      Heading -> Just 2
      _ -> Nothing

    foldOf :: Row -> Fold
    foldOf r
      | not (Document.hasChildren r.rowId doc) = Leaf
      | r.rowId `Set.member` model.folded = Collapsed
      | otherwise = Expanded

nestsOf :: [(Int, Kind)] -> [Int]
nestsOf = snd . mapAccumL step []
  where
    step parents (indent, kind) =
      let above = dropWhile ((>= indent) . fst) parents
       in ((indent, kind) : above, length (filter (Format.isSameKind kind . snd) above))

gridOf :: Model -> Row -> Maybe Table
gridOf model r
  | model.grids = Table.fromText r.text
  | otherwise = Nothing

draftAt :: Table -> Maybe Draft -> Int -> Draft
draftAt table draft offset = fromMaybe (Draft usual (Table.cellAt usual table)) draft
  where
    usual = if offset > 0 then Table.corner table else Cell {line = 0, column = 0}

fieldOf :: Model -> Row -> Caret -> Field
fieldOf model r at = case gridOf model r of
  Just table ->
    let now = draftAt table model.draft at.offset
     in Field now.written (max 0 (min (T.length now.written) at.offset)) model.moves
  Nothing -> Field shape.value (max 0 (min (T.length shape.value) inside)) model.moves
  where
    shape = Format.frame r.text
    inside = at.offset - T.length shape.opening
