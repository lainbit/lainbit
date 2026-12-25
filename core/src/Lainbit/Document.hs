module Lainbit.Document
  ( Row (..)
  , Doc (..)
  , Caret (..)
  , Edit (..)
  , Span (..)
  , Place (..)
  , fromBlocks
  , toBlocks
  , isBlank
  , rowAt
  , setText
  , setColor
  , setProperty
  , split
  , insertAfter
  , append
  , addChild
  , quiz
  , stamp
  , indentRow
  , outdentRow
  , mergeUp
  , moveUp
  , moveDown
  , caretAbove
  , caretBelow
  , hasChildren
  , visibleRows
  , single
  , ordered
  , spanRows
  , remove
  , duplicate
  , shiftSpan
  , moveSpan
  , relocate
  , paste
  , fromPlain
  , toPlain
  ) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.List (find, mapAccumL)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Format (Kind (Subtitle, Task, Title))
import Lainbit.Format qualified as Format
import Lainbit.Moment (Moment (..))
import Lainbit.Moment qualified as Moment
import Lainbit.Outline (Block (Block))
import Lainbit.Properties (Properties)
import Lainbit.Properties qualified as Properties
import Lainbit.Table qualified as Table

data Row = Row
  { rowId :: Int
  , indent :: Int
  , text :: Text
  , color :: Maybe Text
  }
  deriving stock (Show, Eq)

data Doc = Doc
  { properties :: Properties
  , rows :: [Row]
  , nextId :: Int
  }
  deriving stock (Show, Eq)

data Caret = Caret
  { row :: Int
  , offset :: Int
  }
  deriving stock (Show, Eq)

data Edit = Edit
  { doc :: Doc
  , caret :: Caret
  }
  deriving stock (Show, Eq)

data Span = Span
  { first :: Int
  , final :: Int
  }
  deriving stock (Show, Eq)

data Place = Before Int | Inside Int | After Int
  deriving stock (Show, Eq)

fromBlocks :: [Block] -> Doc
fromBlocks blocks = Doc found (zipWith toRow [0 ..] filled) (length filled)
  where
    (found, content) = case blocks of
      Block _ source : rest | Just properties <- Properties.fromText source -> (properties, rest)
      _ -> (Map.empty, blocks)

    filled = if null content then [Block 0 ""] else content

    toRow :: Int -> Block -> Row
    toRow key (Block level source) =
      let (body, color) = Properties.takeTrailing "cor" source
       in Row key level body color

toBlocks :: Doc -> [Block]
toBlocks doc = heading <> map toBlock doc.rows
  where
    heading = [Block 0 (Properties.toText doc.properties) | not (Map.null doc.properties)]

    toBlock :: Row -> Block
    toBlock r = Block r.indent (Properties.addTrailing "cor" r.color r.text)

isBlank :: Doc -> Bool
isBlank doc = all (T.null . T.strip . (.text)) doc.rows

rowAt :: Int -> Doc -> Maybe Row
rowAt key doc = find ((== key) . (.rowId)) doc.rows

setText :: Int -> Text -> Doc -> Doc
setText key new = onRow key (\r -> r {text = new})

setColor :: Int -> Maybe Text -> Doc -> Doc
setColor key new = onRow key (\r -> r {color = new})

setProperty :: Text -> Maybe Text -> Doc -> Doc
setProperty key new doc = doc {properties = Map.alter (const new) key doc.properties}

onRow :: Int -> (Row -> Row) -> Doc -> Doc
onRow key change doc = doc {rows = map (\r -> if r.rowId == key then change r else r) doc.rows}

split :: Int -> Int -> Int -> Doc -> Maybe Edit
split key start end doc = do
  (before, r, after) <- locate key doc
  let isParent = startsDeeper r after
      level = if isParent then r.indent + 1 else r.indent
      grown new = doc {rows = new, nextId = doc.nextId + 1}
      result
        | T.null r.text && r.indent > 0 && not isParent = outdentRow (Caret key 0) doc
        | end == 0 && not (T.null r.text) =
            Just (Edit (grown (before <> (Row doc.nextId r.indent "" Nothing : r : after))) (Caret key 0))
        | otherwise =
            let kept = r {text = T.take start r.text}
                moved = Row doc.nextId level (T.drop end r.text) Nothing
             in Just (Edit (grown (before <> (kept : moved : after))) (Caret doc.nextId 0))
  result

insertAfter :: Int -> Text -> Doc -> Edit
insertAfter key new doc = case locate key doc of
  Nothing -> append new doc
  Just (before, r, after) ->
    let level = if startsDeeper r after then r.indent + 1 else r.indent
     in insertRow (before <> [r]) level new after doc

append :: Text -> Doc -> Edit
append new doc = insertRow doc.rows 0 new [] doc

stamp :: Text -> Moment -> Maybe Int -> Doc -> Edit
stamp title moment writing doc = Edit stamped at {offset = T.length marker}
  where
    Edit stamped at
      | any belongs doc.rows = written (writing <|> sectionEnd <|> lastKey doc) marker doc
      | otherwise =
          let Edit titled heading = written (lastKey doc) (headed title) doc
           in insertAfter heading.row marker titled
    marker = Moment.marker moment
    headed = (Format.prefix Subtitle <>)
    belongs r = r.text == headed title || Moment.mentions moment.video r.text
    lastKey = fmap (.rowId) . listToMaybe . reverse . (.rows)
    sectionEnd = case break belongs (reverse doc.rows) of
      (after, r : _) ->
        (.rowId) <$> listToMaybe (reverse (r : takeWhile (not . isHeading) (reverse after)))
      _ -> Nothing
    isHeading r = Format.kindOf r.text `elem` [Title, Subtitle]
    written key text base = case key >>= (`rowAt` base) of
      Just r
        | T.null r.text -> Edit (setText r.rowId text base) (Caret r.rowId 0)
        | otherwise -> insertAfter r.rowId text base
      Nothing -> append text base

insertRow :: [Row] -> Int -> Text -> [Row] -> Doc -> Edit
insertRow before level new after doc =
  Edit
    (doc {rows = before <> (Row doc.nextId level new Nothing : after), nextId = doc.nextId + 1})
    (Caret doc.nextId 0)

addChild :: Int -> Doc -> Edit
addChild key doc
  | hasChildren key doc = added
  | otherwise = fromMaybe added (indentRow added.caret added.doc)
  where
    added = insertAfter key "" doc

quiz :: Int -> Text -> Doc -> Maybe Edit
quiz key source doc = do
  (before, r, after) <- locate key doc
  let question = T.strip source
      alternatives = [Row (doc.nextId + n) (r.indent + 1) (Format.prefix Task) Nothing | n <- [0 .. 3]]
  pure
    ( Edit
        doc
          { rows = before <> (r {text = Format.tagged question} : alternatives) <> after
          , nextId = doc.nextId + length alternatives
          }
        (Caret key (T.length question))
    )

indentRow :: Caret -> Doc -> Maybe Edit
indentRow at doc = do
  (before, r, after) <- locate at.row doc
  above <- lastOf before
  guard (above.indent >= r.indent)
  pure (Edit (shiftSubtree 1 before r after doc) at)

outdentRow :: Caret -> Doc -> Maybe Edit
outdentRow at doc = do
  (before, r, after) <- locate at.row doc
  guard (r.indent > 0)
  pure (Edit (shiftSubtree (-1) before r after doc) at)

shiftSubtree :: Int -> [Row] -> Row -> [Row] -> Doc -> Doc
shiftSubtree delta before r after doc = doc {rows = before <> map (shiftBy delta) (r : below) <> rest}
  where
    (below, rest) = span (deeperThan r) after

shiftBy :: Int -> Row -> Row
shiftBy delta r = r {indent = max 0 (r.indent + delta)}

mergeUp :: Int -> Doc -> Maybe Edit
mergeUp key doc = do
  (before, r, after) <- locate key doc
  above <- lastOf before
  let joined = above {text = above.text <> r.text}
      merged = normalize (take (length before - 1) before <> (joined : after))
  pure (Edit (doc {rows = merged}) (Caret above.rowId (T.length above.text)))

moveDown :: Caret -> Doc -> Maybe Edit
moveDown at doc = do
  (before, r, after) <- locate at.row doc
  let (below, rest) = span (deeperThan r) after
  sibling : others <- Just rest
  guard (sibling.indent == r.indent)
  let (siblingBelow, remaining) = span (deeperThan sibling) others
  pure (Edit (doc {rows = before <> (sibling : siblingBelow) <> (r : below) <> remaining}) at)

moveUp :: Caret -> Doc -> Maybe Edit
moveUp at doc = do
  (before, r, _) <- locate at.row doc
  sibling <- find (\other -> other.indent <= r.indent) (reverse before)
  guard (sibling.indent == r.indent)
  moved <- moveDown (Caret sibling.rowId 0) doc
  pure (Edit moved.doc at)

caretAbove :: Int -> Doc -> Maybe Caret
caretAbove key doc = do
  (before, _, _) <- locate key doc
  above <- lastOf before
  pure (Caret above.rowId (T.length above.text))

caretBelow :: Int -> Doc -> Maybe Caret
caretBelow key doc = do
  (_, _, after) <- locate key doc
  below <- listToMaybe after
  pure (Caret below.rowId 0)

hasChildren :: Int -> Doc -> Bool
hasChildren key doc = case locate key doc of
  Just (_, r, after) -> startsDeeper r after
  Nothing -> False

visibleRows :: Set Int -> Doc -> [Row]
visibleRows folded doc = go doc.rows
  where
    go :: [Row] -> [Row]
    go [] = []
    go (r : rest)
      | r.rowId `Set.member` folded = r : go (dropWhile (deeperThan r) rest)
      | otherwise = r : go rest

single :: Int -> Span
single key = Span key key

ordered :: Int -> Int -> Doc -> Span
ordered a b doc = case find (`elem` [a, b]) (map (.rowId) doc.rows) of
  Just key | key == b -> Span b a
  _ -> Span a b

spanRows :: Span -> Doc -> [Row]
spanRows chosen doc = maybe [] (\(_, inside, _) -> inside) (extract chosen doc.rows)

remove :: Span -> Doc -> Doc
remove chosen doc = case extract chosen doc.rows of
  Nothing -> doc
  Just ([], _, []) -> doc {rows = [Row doc.nextId 0 "" Nothing], nextId = doc.nextId + 1}
  Just (before, _, after) -> doc {rows = normalize (before <> after)}

duplicate :: Span -> Doc -> Doc
duplicate chosen doc = case extract chosen doc.rows of
  Nothing -> doc
  Just (before, inside, after) ->
    let copies = zipWith (\key r -> r {rowId = key}) [doc.nextId ..] inside
     in doc {rows = normalize (before <> inside <> copies <> after), nextId = doc.nextId + length inside}

shiftSpan :: Int -> Span -> Doc -> Doc
shiftSpan delta chosen doc = fromMaybe doc $ do
  (before, inside, after) <- extract chosen doc.rows
  top <- listToMaybe inside
  let limit = maybe 0 (\r -> r.indent + 1) (lastOf before)
      level = top.indent + delta
  guard (level >= 0 && level <= limit)
  pure (doc {rows = normalize (before <> map (shiftBy delta) inside <> after)})

moveSpan :: Int -> Span -> Doc -> Doc
moveSpan direction chosen doc = fromMaybe doc $ do
  (before, inside, after) <- extract chosen doc.rows
  top <- listToMaybe inside
  if direction < 0
    then do
      target <- find (\r -> r.indent <= top.indent) (reverse before)
      relocate chosen (Before target.rowId) doc
    else do
      target <- listToMaybe after
      relocate chosen (After target.rowId) doc

relocate :: Span -> Place -> Doc -> Maybe Doc
relocate chosen place doc = do
  (before, inside, after) <- extract chosen doc.rows
  top <- listToMaybe inside
  let others = doc {rows = before <> after}
      insert earlier level later =
        doc {rows = normalize (earlier <> map (shiftBy (level - top.indent)) inside <> later)}
  case place of
    Before key -> do
      (earlier, r, later) <- locate key others
      pure (insert earlier r.indent (r : later))
    Inside key -> do
      (earlier, r, later) <- locate key others
      pure (insert (earlier <> [r]) (r.indent + 1) later)
    After key -> do
      (earlier, group, later) <- extract (single key) others.rows
      r <- listToMaybe group
      pure (insert (earlier <> group) r.indent later)

paste :: Int -> [Block] -> Doc -> Maybe Edit
paste key blocks doc = do
  (before, r, after) <- locate key doc
  let added =
        zipWith
          (\new (Block level source) -> Row new (r.indent + level) source Nothing)
          [doc.nextId ..]
          blocks
      kept = [r | not (T.null r.text)]
  end <- lastOf added
  pure
    ( Edit
        (doc {rows = normalize (before <> kept <> added <> after), nextId = doc.nextId + length added})
        (Caret end.rowId (T.length end.text))
    )

fromPlain :: Text -> [Block]
fromPlain source = concatMap apart (reverse (snd (foldl' step (False, []) (T.splitOn "\n" source))))
  where
    step :: (Bool, [Block]) -> Text -> (Bool, [Block])
    step (fenced, done) raw
      | fenced = (T.strip raw /= "```", continue raw done)
      | T.null (T.strip raw) = (False, done)
      | Table.isLine raw
      , Block _ body : _ <- done
      , all Table.isLine (T.lines body) =
          (False, continue (T.strip raw) done)
      | otherwise =
          let content = T.dropWhile (`elem` (" \t" :: String)) raw
              level = (T.length raw - T.length content) `div` 2
              body = maybe content ("- " <>) (T.stripPrefix "* " content)
           in ("```" `T.isPrefixOf` content, Block level body : done)

    continue :: Text -> [Block] -> [Block]
    continue raw = \case
      Block level body : done -> Block level (body <> "\n" <> raw) : done
      [] -> []

    apart :: Block -> [Block]
    apart block@(Block level body)
      | all Table.isLine pieces && not (Table.isTable body) = map (Block level) pieces
      | otherwise = [block]
      where
        pieces = T.splitOn "\n" body

toPlain :: [Row] -> Text
toPlain chosen = T.intercalate "\n" [T.replicate (r.indent - top) "  " <> r.text | r <- chosen]
  where
    top = foldr (min . (.indent)) maxBound chosen

locate :: Int -> Doc -> Maybe ([Row], Row, [Row])
locate key doc = case break ((== key) . (.rowId)) doc.rows of
  (before, r : after) -> Just (before, r, after)
  _ -> Nothing

extract :: Span -> [Row] -> Maybe ([Row], [Row], [Row])
extract chosen rows = do
  let (before, from) = break ((== chosen.first) . (.rowId)) rows
      (upTo, rest) = break ((== chosen.final) . (.rowId)) from
  end : later <- Just rest
  let (children, after) = span (deeperThan end) later
  pure (before, upTo <> (end : children), after)

normalize :: [Row] -> [Row]
normalize = snd . mapAccumL step []
  where
    step :: [Int] -> Row -> ([Int], Row)
    step open r =
      let ancestors = dropWhile (>= r.indent) open
       in (r.indent : ancestors, r {indent = length ancestors})

deeperThan :: Row -> Row -> Bool
deeperThan parent r = r.indent > parent.indent

startsDeeper :: Row -> [Row] -> Bool
startsDeeper r = maybe False (deeperThan r) . listToMaybe

lastOf :: [a] -> Maybe a
lastOf = listToMaybe . reverse
