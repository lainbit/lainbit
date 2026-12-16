module Lainbit.Outline
  ( Row
  , RowId(..)
  , shifted
  , Doc
  , Caret
  , Edit
  , fromBlocks
  , toBlocks
  , isBlank
  , renameLinks
  , setText
  , split
  , insertAfter
  , append
  , addChild
  , indentRow
  , outdentRow
  , renumber
  , mergeUp
  , mergeDown
  , insertBeside
  , ancestors
  , changedAt
  , pasteBeside
  , caretAbove
  , caretBelow
  , moveUp
  , moveDown
  , hasChildren
  , isCard
  , visibleRows
  , cycleTask
  , setColor
  , setProperty
  , Span
  , Place(..)
  , single
  , ordered
  , spanRows
  , remove
  , duplicate
  , shiftSpan
  , moveSpan
  , relocate
  , paste
  , quiz
  , List
  , finishedList
  , recallList
  , fromPlain
  , toPlain
  ) where

import Prelude hiding (append)
import Prim hiding (Row)

import Control.Alternative (guard, (<|>))
import Data.Array as Array
import Data.Foldable (foldl, foldr)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), Replacement(..), replaceAll, stripPrefix, trim)
import Data.String as Strings
import Data.String.CodeUnits as String
import Foreign.Object as Object
import Lainbit.Numbered as Numbered
import Lainbit.Properties (Properties)
import Lainbit.Properties as Properties
import Lainbit.Table as Table
import Lainbit.Types (Block)

newtype RowId = RowId Int

derive instance Eq RowId
derive instance Ord RowId
derive newtype instance Show RowId

shifted :: Int -> RowId -> RowId
shifted offset (RowId id) = RowId (id + offset)

type Row = { id :: RowId, indent :: Int, text :: String, color :: Maybe String }

type Doc = { properties :: Properties, rows :: Array Row, nextId :: RowId }

type Span = { first :: RowId, last :: RowId }

data Place = Before RowId | Inside RowId | After RowId

derive instance Eq Place

type Caret = { id :: RowId, offset :: Int }

type Edit = { doc :: Doc, caret :: Caret }

fromBlocks :: Array Block -> Doc
fromBlocks blocks = { properties, rows: Array.mapWithIndex toRow filled, nextId: RowId (Array.length filled) }
  where
  { properties, body } = fromMaybe { properties: Object.empty, body: blocks } do
    { head, tail } <- Array.uncons blocks
    { properties: _, body: tail } <$> Properties.fromText head.text

  filled = if Array.null body then [ { indent: 0, text: "" } ] else body

  toRow index block =
    let
      { text, value } = Properties.takeTrailing Properties.Color block.text
    in
      { id: RowId index, indent: block.indent, text, color: value }

toBlocks :: Doc -> Array Block
toBlocks doc = heading <> map toBlock doc.rows
  where
  heading
    | Object.isEmpty doc.properties = []
    | otherwise = [ { indent: 0, text: Properties.toText doc.properties } ]

  toBlock row = { indent: row.indent, text: Properties.addTrailing Properties.Color row.color row.text }

renameLinks :: String -> String -> Doc -> Doc
renameLinks from to doc = doc { properties = map follow doc.properties, rows = map (\row -> row { text = follow row.text }) doc.rows }
  where
  follow = replaceAll (Pattern ("[[" <> from <> "]]")) (Replacement ("[[" <> to <> "]]"))

isBlank :: Doc -> Boolean
isBlank doc = Array.all (\row -> trim row.text == "") doc.rows

setText :: RowId -> String -> Doc -> Doc
setText id text doc =
  doc { rows = map (\row -> if row.id == id then row { text = text } else row) doc.rows }

renumber :: Doc -> Doc -> Doc
renumber before after = after { rows = Numbered.renumber before.rows after.rows }

split :: { id :: RowId, start :: Int, end :: Int } -> Doc -> Maybe Edit
split at doc = do
  { index, row } <- locate at.id doc
  let
    parent = hasChildren row.id doc
    followed = maybe false (\next -> next.indent == row.indent) (Array.index doc.rows (index + 1))
    before = String.take at.start row.text
    after = String.drop at.end row.text

    insertAt position new rows =
      doc { rows = Array.take position rows <> [ new ] <> Array.drop position rows, nextId = shifted 1 doc.nextId }

    result
      | row.text == "" && row.indent > 0 && not parent && not followed = outdentRow { id: row.id, offset: 0 } doc
      | at.end == 0 && row.text /= "" = Just
          { doc: insertAt index { id: doc.nextId, indent: row.indent, text: "", color: Nothing } doc.rows
          , caret: { id: row.id, offset: 0 }
          }
      | otherwise = Just
          { doc:
              insertAt (index + 1)
                { id: doc.nextId, indent: if parent then row.indent + 1 else row.indent, text: after, color: Nothing }
                (setText row.id before doc).rows
          , caret: { id: doc.nextId, offset: 0 }
          }
  result

insertAfter :: RowId -> String -> Doc -> Edit
insertAfter id text doc = case locate id doc of
  Nothing -> append text doc
  Just { index, row } ->
    insertRow (index + 1) (if hasChildren id doc then row.indent + 1 else row.indent) text doc

append :: String -> Doc -> Edit
append text doc = insertRow (Array.length doc.rows) 0 text doc

insertBeside :: RowId -> String -> Doc -> Edit
insertBeside id text doc = case locate id doc, extract (single id) doc.rows of
  Just { row }, Just { before, inside } -> insertRow (Array.length before + Array.length inside) row.indent text doc
  _, _ -> append text doc

addChild :: RowId -> Doc -> Edit
addChild id doc = if hasChildren id doc then added else fromMaybe added (indentRow added.caret added.doc)
  where
  added = insertAfter id "" doc

insertRow :: Int -> Int -> String -> Doc -> Edit
insertRow position indent text doc =
  { doc:
      doc
        { rows = Array.take position doc.rows <> [ { id: doc.nextId, indent, text, color: Nothing } ] <> Array.drop position doc.rows
        , nextId = shifted 1 doc.nextId
        }
  , caret: { id: doc.nextId, offset: 0 }
  }

indentRow :: Caret -> Doc -> Maybe Edit
indentRow caret doc = do
  { index, row } <- locate caret.id doc
  above <- Array.index doc.rows (index - 1)
  guard (above.indent >= row.indent)
  pure { doc: shiftSubtree 1 index row doc, caret }

outdentRow :: Caret -> Doc -> Maybe Edit
outdentRow caret doc = do
  { index, row } <- locate caret.id doc
  guard (row.indent > 0)
  pure { doc: shiftSubtree (-1) index row doc, caret }

mergeUp :: RowId -> Doc -> Maybe Edit
mergeUp id doc = do
  { index, row } <- locate id doc
  above <- Array.index doc.rows (index - 1)
  if above.text == "---" then do
    remaining <- Array.deleteAt (index - 1) doc.rows
    pure { doc: doc { rows = normalize remaining }, caret: { id, offset: 0 } }
  else do
    remaining <- Array.deleteAt index doc.rows
    let joined = setText above.id (above.text <> row.text) (doc { rows = remaining })
    pure
      { doc: joined { rows = normalize joined.rows }
      , caret: { id: above.id, offset: String.length above.text }
      }

mergeDown :: RowId -> (String -> String) -> Doc -> Maybe Edit
mergeDown id strip doc = do
  { index, row } <- locate id doc
  next <- Array.index doc.rows (index + 1)
  let end = { id, offset: String.length row.text }
  if next.text == "---" then do
    remaining <- Array.deleteAt (index + 1) doc.rows
    pure { doc: doc { rows = normalize remaining }, caret: end }
  else do
    merged <- mergeUp next.id (setText next.id (strip next.text) doc)
    pure (merged { caret = end })

ancestors :: RowId -> Doc -> Array RowId
ancestors id doc = maybe [] climb (locate id doc)
  where
  climb { index, row } = (foldr step { level: row.indent, found: [] } (Array.take index doc.rows)).found

  step :: Row -> { level :: Int, found :: Array RowId } -> { level :: Int, found :: Array RowId }
  step row acc
    | row.indent < acc.level = { level: row.indent, found: Array.snoc acc.found row.id }
    | otherwise = acc

changedAt :: Doc -> Doc -> Maybe Caret
changedAt from to = do
  let index = Array.length (Array.takeWhile identity (Array.zipWith eq from.rows to.rows))
  row <- Array.index to.rows index <|> Array.last to.rows
  let
    edited = do
      old <- Array.find (\r -> r.id == row.id) from.rows
      guard (old.text /= row.text)
      pure { id: row.id, offset: String.length row.text - sharedEnd old.text row.text }
    vanished = do
      old <- Array.index from.rows index
      guard (not (Array.any (\r -> r.id == old.id) to.rows))
      above <- Array.index to.rows (max 0 (index - 1))
      pure { id: above.id, offset: String.length above.text }
    returned = do
      guard (not (Array.any (\r -> r.id == row.id) from.rows))
      pure { id: row.id, offset: String.length row.text }
  edited <|> vanished <|> returned

sharedEnd :: String -> String -> Int
sharedEnd old new = min (limit - count old new) (count (reversed old) (reversed new))
  where
  limit = min (String.length old) (String.length new)
  count a b = Array.length (Array.takeWhile identity (Array.zipWith eq (String.toCharArray a) (String.toCharArray b)))
  reversed = String.fromCharArray <<< Array.reverse <<< String.toCharArray

caretAbove :: RowId -> Doc -> Maybe Caret
caretAbove id doc = do
  { index } <- locate id doc
  row <- Array.index doc.rows (index - 1)
  pure { id: row.id, offset: String.length row.text }

caretBelow :: RowId -> Doc -> Maybe Caret
caretBelow id doc = do
  { index } <- locate id doc
  row <- Array.index doc.rows (index + 1)
  pure { id: row.id, offset: 0 }

locate :: RowId -> Doc -> Maybe { index :: Int, row :: Row }
locate id doc = do
  index <- Array.findIndex (\row -> row.id == id) doc.rows
  row <- Array.index doc.rows index
  pure { index, row }

shiftSubtree :: Int -> Int -> Row -> Doc -> Doc
shiftSubtree delta index row doc =
  doc { rows = Array.take index doc.rows <> map shift (Array.cons row below.init) <> below.rest }
  where
  below = Array.span (\next -> next.indent > row.indent) (Array.drop (index + 1) doc.rows)
  shift r = r { indent = r.indent + delta }

normalize :: Array Row -> Array Row
normalize rows = (foldl step { open: [], done: [] } rows).done
  where
  step :: { open :: Array Int, done :: Array Row } -> Row -> { open :: Array Int, done :: Array Row }
  step acc row =
    let
      parents = Array.dropWhile (_ >= row.indent) acc.open
    in
      { open: Array.cons row.indent parents
      , done: Array.snoc acc.done (row { indent = Array.length parents })
      }

hasChildren :: RowId -> Doc -> Boolean
hasChildren id doc = fromMaybe false do
  { index, row } <- locate id doc
  next <- Array.index doc.rows (index + 1)
  pure (next.indent > row.indent)

moveDown :: Caret -> Doc -> Maybe Edit
moveDown caret doc = do
  { index } <- locate caret.id doc
  rows <- swapWithNextSibling index doc.rows
  pure { doc: doc { rows = rows }, caret }

moveUp :: Caret -> Doc -> Maybe Edit
moveUp caret doc = do
  { index, row } <- locate caret.id doc
  previous <- Array.findLastIndex (\r -> r.indent <= row.indent) (Array.take index doc.rows)
  sibling <- Array.index doc.rows previous
  guard (sibling.indent == row.indent)
  rows <- swapWithNextSibling previous doc.rows
  pure { doc: doc { rows = rows }, caret }

swapWithNextSibling :: Int -> Array Row -> Maybe (Array Row)
swapWithNextSibling index rows = do
  first <- subtreeAt index
  second <- subtreeAt (index + Array.length first)
  a <- Array.head first
  b <- Array.head second
  guard (a.indent == b.indent)
  pure (Array.take index rows <> second <> first <> Array.drop (index + Array.length first + Array.length second) rows)
  where
  subtreeAt i = do
    row <- Array.index rows i
    pure (Array.cons row (Array.takeWhile (\r -> r.indent > row.indent) (Array.drop (i + 1) rows)))

setColor :: RowId -> Maybe String -> Doc -> Doc
setColor id color doc = doc { rows = map (\row -> if row.id == id then row { color = color } else row) doc.rows }

setProperty :: Properties.Property -> Maybe String -> Doc -> Doc
setProperty property value doc = doc { properties = Properties.set property value doc.properties }

single :: RowId -> Span
single id = { first: id, last: id }

ordered :: RowId -> RowId -> Doc -> Span
ordered a b doc = case Array.findIndex (\row -> row.id == a) doc.rows, Array.findIndex (\row -> row.id == b) doc.rows of
  Just x, Just y | x > y -> { first: b, last: a }
  _, _ -> { first: a, last: b }

spanRows :: Span -> Doc -> Array Row
spanRows span doc = maybe [] _.inside (extract span doc.rows)

remove :: Span -> Doc -> Doc
remove span doc = case extract span doc.rows of
  Nothing -> doc
  Just { before, after }
    | Array.null before && Array.null after ->
        doc { rows = [ { id: doc.nextId, indent: 0, text: "", color: Nothing } ], nextId = shifted 1 doc.nextId }
    | otherwise -> doc { rows = normalize (before <> after) }

duplicate :: Span -> Doc -> Doc
duplicate span doc = case extract span doc.rows of
  Nothing -> doc
  Just { before, inside, after } -> doc
    { rows = normalize (before <> inside <> Array.mapWithIndex (\offset row -> row { id = shifted offset doc.nextId }) inside <> after)
    , nextId = shifted (Array.length inside) doc.nextId
    }

shiftSpan :: Int -> Span -> Doc -> Doc
shiftSpan delta span doc = fromMaybe doc do
  { before, inside, after } <- extract span doc.rows
  top <- Array.head inside
  let
    limit = maybe 0 (\row -> row.indent + 1) (Array.last before)
    level = top.indent + delta
  guard (level >= 0 && level <= limit)
  pure doc { rows = normalize (before <> map (\row -> row { indent = max 0 (row.indent + delta) }) inside <> after) }

moveSpan :: Int -> Span -> Doc -> Doc
moveSpan direction span doc = fromMaybe doc do
  { before, inside, after } <- extract span doc.rows
  top <- Array.head inside
  if direction < 0 then do
    index <- Array.findLastIndex (\row -> row.indent <= top.indent) before
    target <- Array.index before index
    relocate span (Before target.id) doc
  else do
    target <- Array.head after
    relocate span (After target.id) doc

relocate :: Span -> Place -> Doc -> Maybe Doc
relocate span place doc = do
  { before, inside, after } <- extract span doc.rows
  top <- Array.head inside
  let
    rest = before <> after
    insert position indent =
      doc
        { rows = normalize
            ( Array.take position rest
                <> map (\row -> row { indent = max 0 (row.indent - top.indent + indent) }) inside
                <> Array.drop position rest
            )
        }
  case place of
    Before id -> do
      { index, row } <- locate id (doc { rows = rest })
      pure (insert index row.indent)
    Inside id -> do
      { index, row } <- locate id (doc { rows = rest })
      pure (insert (index + 1) (row.indent + 1))
    After id -> do
      target <- extract (single id) rest
      row <- Array.head target.inside
      pure (insert (Array.length target.before + Array.length target.inside) row.indent)

extract :: Span -> Array Row -> Maybe { before :: Array Row, inside :: Array Row, after :: Array Row }
extract { first, last } rows = do
  from <- Array.findIndex (\row -> row.id == first) rows
  to <- Array.findIndex (\row -> row.id == last) rows
  guard (from <= to)
  let
    chosen = Array.slice from (to + 1) rows
    top = foldl (\level row -> min level row.indent) 1000 chosen
    children = Array.takeWhile (\row -> row.indent > (if from == to then top else maybe top _.indent (Array.last chosen))) (Array.drop (to + 1) rows)
    inside = chosen <> children
  pure { before: Array.take from rows, inside, after: Array.drop (from + Array.length inside) rows }

paste :: { id :: RowId, start :: Int, end :: Int } -> Array Block -> Doc -> Maybe Edit
paste at blocks doc = do
  { index, row } <- locate at.id doc
  let
    before = String.take at.start row.text
    after = String.drop at.end row.text
    level = if before /= "" && hasChildren row.id doc then row.indent + 1 else row.indent
    added = pastedRows level blocks doc
    tail = { id: shifted (Array.length added) doc.nextId, indent: level, text: after, color: Nothing }
    placed
      | before == "" && after == "" = added
      | before == "" = Array.snoc added (row { text = after })
      | after == "" = Array.cons (row { text = before }) added
      | otherwise = Array.cons (row { text = before }) (Array.snoc added tail)
  last <- Array.last added
  pure
    { doc: doc
        { rows = normalize (Array.take index doc.rows <> placed <> Array.drop (index + 1) doc.rows)
        , nextId = shifted 1 tail.id
        }
    , caret: { id: last.id, offset: String.length last.text }
    }

pasteBeside :: Span -> Array Block -> Doc -> Maybe Edit
pasteBeside span blocks doc = do
  { before, inside, after } <- extract span doc.rows
  top <- Array.head inside
  let added = pastedRows top.indent blocks doc
  last <- Array.last added
  pure
    { doc: doc { rows = normalize (before <> inside <> added <> after), nextId = shifted (Array.length added) doc.nextId }
    , caret: { id: last.id, offset: String.length last.text }
    }

pastedRows :: Int -> Array Block -> Doc -> Array Row
pastedRows level blocks doc = Array.mapWithIndex place blocks
  where
  place offset block = { id: shifted offset doc.nextId, indent: level + block.indent, text: block.text, color: Nothing }

quiz :: RowId -> String -> Doc -> Maybe Edit
quiz id question doc = do
  { doc: filled } <- paste { id, start: 0, end: 0 } ([ { indent: 0, text: asked <> " #card" } ] <> Array.replicate 4 { indent: 1, text: "TODO " }) (setText id "" doc)
  pure { doc: filled, caret: { id: doc.nextId, offset: String.length asked } }
  where
  asked = trim question

type List = { parent :: Maybe Row, above :: Maybe Row, items :: Array Row }

listAt :: RowId -> Doc -> Maybe List
listAt id doc = do
  { index, row } <- locate id doc
  guard (isTask row)
  let
    before = Array.reverse (Array.take index doc.rows)
    family = Array.takeWhile (\other -> other.indent >= row.indent)
    beside = Array.filter (\other -> other.indent == row.indent)
    earlier = Array.span isTask (beside (family before))
    later = Array.takeWhile isTask (beside (family (Array.drop (index + 1) doc.rows)))
  pure
    { parent: Array.find (\other -> other.indent < row.indent) before
    , above: Array.head earlier.rest
    , items: Array.reverse earlier.init <> [ row ] <> later
    }
  where
  isTask row = stripPrefix (Pattern "TODO ") row.text /= Nothing || isDone row

isDone :: Row -> Boolean
isDone row = maybe false (\rest -> trim rest /= "") (stripPrefix (Pattern "DONE ") row.text)

finishedList :: RowId -> Doc -> Maybe List
finishedList id doc = do
  list <- listAt id doc
  guard (Array.length list.items > 1 && Array.all isDone list.items)
  guard (not (maybe false isCard list.parent))
  pure list

isCard :: Row -> Boolean
isCard row = Array.elem "#card" (Strings.split (Pattern " ") row.text)

recallList :: String -> List -> Doc -> Doc
recallList question list doc = fromMaybe doc do
  first <- Array.head list.items
  last <- Array.last list.items
  pure (recalled question list { first: first.id, last: last.id } first.indent doc)

recalled :: String -> List -> Span -> Int -> Doc -> Doc
recalled question list span indent doc = case list.parent, list.above of
  Just parent, _ | canAsk parent -> ask parent doc
  Nothing, Just above | canAsk above && not (hasChildren above.id doc) && directlyAbove above -> ask above (nested doc)
  _, _ -> added
  where
  canAsk row = trim row.text /= "" && row.text /= "---" && not (Strings.contains (Pattern "\n") row.text) && not (Strings.contains (Pattern "```") row.text)
  ask row = setText row.id (if isCard row then row.text else trim row.text <> " #card")
  place = fromMaybe 0 (Array.findIndex (\row -> row.id == span.first) doc.rows)
  directlyAbove row = map _.id (Array.index doc.rows (place - 1)) == Just row.id

  nested current = case extract span current.rows of
    Nothing -> current
    Just { before, inside, after } -> current { rows = before <> map (\row -> row { indent = row.indent + 1 }) inside <> after }

  added = nested doc # \current -> current
    { rows = Array.take place current.rows <> [ { id: doc.nextId, indent, text: question <> " #card", color: Nothing } ] <> Array.drop place current.rows
    , nextId = shifted 1 doc.nextId
    }

fromPlain :: String -> Array Block
fromPlain source = (foldl step { fenced: false, blocks: [] } lines).blocks >>= Table.apart
  where
  lines = Strings.split (Pattern "\n") source

  step acc raw
    | acc.fenced = acc { fenced = trim raw /= "```", blocks = appendLine raw acc.blocks }
    | trim raw == "" = acc
    | Table.isLine raw && maybe false (_.text >>> Table.isLine) (Array.last acc.blocks) = acc { blocks = appendLine (trim raw) acc.blocks }
    | otherwise =
        let
          content = String.dropWhile isSpace raw
          indent = foldl (\total c -> total + if c == '\t' then 2 else 1) 0 (String.toCharArray (String.takeWhile isSpace raw)) / 2
          text = fromMarkdown content
        in
          { fenced: stripPrefix (Pattern "```") content /= Nothing, blocks: Array.snoc acc.blocks { indent, text } }

  isSpace c = c == ' ' || c == '\t'

  appendLine line blocks = fromMaybe blocks do
    { init, last } <- Array.unsnoc blocks
    pure (Array.snoc init (last { text = last.text <> "\n" <> line }))

fromMarkdown :: String -> String
fromMarkdown content = fromMaybe content (Array.findMap translate marks)
  where
  translate mark = (mark.to <> _) <$> stripPrefix (Pattern mark.from) content

  marks =
    [ { from: "- [ ] ", to: "TODO " }
    , { from: "- [x] ", to: "DONE " }
    , { from: "- [X] ", to: "DONE " }
    , { from: "* [ ] ", to: "TODO " }
    , { from: "* [x] ", to: "DONE " }
    , { from: "* ", to: "- " }
    , { from: "• ", to: "- " }
    , { from: "•\t", to: "- " }
    , { from: "> [!tip] ", to: "> [!note] " }
    , { from: "> [!info] ", to: "> [!note] " }
    , { from: "> [!important] ", to: "> [!note] " }
    , { from: "> [!warning] ", to: "> [!note] " }
    , { from: "#### ", to: "### " }
    , { from: "##### ", to: "### " }
    ]

toPlain :: Array Row -> String
toPlain rows = Strings.joinWith "\n" (map line rows)
  where
  top = foldl (\level row -> min level row.indent) 1000 rows
  line row = Strings.joinWith "" (Array.replicate (row.indent - top) "  ") <> row.text

visibleRows :: Array RowId -> Doc -> Array Row
visibleRows collapsed doc = (foldl step { hiddenBelow: Nothing, shown: [] } doc.rows).shown
  where
  step :: { hiddenBelow :: Maybe Int, shown :: Array Row } -> Row -> { hiddenBelow :: Maybe Int, shown :: Array Row }
  step acc row = case acc.hiddenBelow of
    Just level | row.indent > level -> acc
    _ ->
      { hiddenBelow: if Array.elem row.id collapsed then Just row.indent else Nothing
      , shown: Array.snoc acc.shown row
      }

cycleTask :: String -> String
cycleTask text = case stripPrefix (Pattern "TODO ") text, stripPrefix (Pattern "DONE ") text of
  Just rest, _ -> "DONE " <> rest
  _, Just rest -> rest
  _, _ -> "TODO " <> text
