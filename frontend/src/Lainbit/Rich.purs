module Lainbit.Rich
  ( Mark(..)
  , Node(..)
  , Solid(..)
  , Range
  , Change
  , parse
  , shown
  , shownAt
  , sourceRange
  , retype
  , toggle
  , marksIn
  , linkIn
  , relink
  , copied
  , parted
  , restsAtEdge
  , joined
  , spotFor
  ) where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Foldable (all, foldMap, foldl)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), contains, toLower, toUpper, trim)
import Data.String.CodeUnits (drop, dropRight, indexOf, indexOf', lastIndexOf, length, slice, take, takeRight, toCharArray)
import Data.Tuple (Tuple(..))

data Mark = Bold | Italic | Strike | Highlight | Blank | Web String | Page | Code

derive instance Eq Mark

data Solid = Math | MathBlock | Fence

derive instance Eq Solid

data Node
  = Plain { at :: Int, text :: String }
  | Solid { solid :: Solid, at :: Int, text :: String, inner :: String }
  | Marked { mark :: Mark, at :: Int, from :: Int, to :: Int, end :: Int, inside :: Array Node }

type Range = { start :: Int, end :: Int }

type Change = { text :: String, start :: Int, end :: Int }

type Found = { at :: Int, size :: Int, node :: Int -> Node }

type Piece = { marks :: Array Mark, text :: String, at :: Int }

parse :: String -> Array Node
parse = parseAt 0

parseAt :: Int -> String -> Array Node
parseAt base source
  | source == "" = []
  | otherwise = case firstFound source of
      Nothing -> [ Plain { at: base, text: source } ]
      Just { at, node, size } ->
        (if at == 0 then [] else [ Plain { at: base, text: take at source } ])
          <> [ node (base + at) ]
          <> parseAt (base + at + size) (drop (at + size) source)

firstFound :: String -> Maybe Found
firstFound source = foldl earliest Nothing (Array.mapMaybe (_ $ source) finders)
  where
  earliest best candidate = case best of
    Just found | found.at <= candidate.at -> best
    _ -> Just candidate

finders :: Array (String -> Maybe Found)
finders =
  [ solid Fence "```" anywhere
  , leaf Code "`" "`" isFilled
  , solid MathBlock "$$" anywhere
  , solid Math "$" hugs
  , paired "**" Bold (closingStars 2) opensBold
  , paired "*" Italic (closingStars 1) opensItalic
  , paired "~~" Strike (closingPair "~~") opens
  , paired "==" Highlight (closingPair "==") opens
  , leaf Page "[[" "]]" (\inner -> trim inner /= "" && not (contains (Pattern "[[") inner) && not (hasBreak inner))
  , blank
  , webLink
  ]
  where
  anywhere _ _ = true
  isFilled inner = inner /= ""

solid :: Solid -> String -> (String -> String -> Boolean) -> String -> Maybe Found
solid kind mark accepts source = search mark (\rest -> indexOf (Pattern mark) rest) accepts source <#> \{ at, inner } ->
  let
    size = length inner + 2 * length mark
  in
    { at, size, node: \base -> Solid { solid: kind, at: base, text: slice at (at + size) source, inner } }

leaf :: Mark -> String -> String -> (String -> Boolean) -> String -> Maybe Found
leaf mark open close accepts source =
  search open (\rest -> indexOf (Pattern close) rest) (const accepts) source <#> \{ at, inner } ->
    group mark (length open) (length close) at inner \base -> [ Plain { at: base, text: inner } ]

paired :: String -> Mark -> (String -> Maybe Int) -> (String -> String -> Boolean) -> String -> Maybe Found
paired mark kind close accepts source = search mark close accepts source <#> \{ at, inner } ->
  group kind (length mark) (length mark) at inner \base -> parseAt base inner

blank :: String -> Maybe Found
blank source = search "{{" (\rest -> indexOf (Pattern "}}") rest) (\_ inner -> not (contains (Pattern "{{") inner)) source <#> \{ at, inner } ->
  group Blank 2 2 at inner \base -> parseAt base inner

webLink :: String -> Maybe Found
webLink source = do
  middle <- indexOf (Pattern "](http") source
  at <- lastIndexOf (Pattern "[") (take middle source)
  size <- indexOf (Pattern ")") (drop (middle + 2) source)
  let
    label = slice (at + 1) middle source
    url = take size (drop (middle + 2) source)
  guard (label /= "" && not (contains (Pattern " ") url))
  pure (group (Web url) 1 (3 + size) at label \base -> parseAt base label)

group :: Mark -> Int -> Int -> Int -> String -> (Int -> Array Node) -> Found
group mark opening closing at inner inside =
  { at
  , size: opening + length inner + closing
  , node: \base ->
      let
        from = base + opening
        to = from + length inner
      in
        Marked { mark, at: base, from, to, end: to + closing, inside: inside from }
  }

search
  :: String
  -> (String -> Maybe Int)
  -> (String -> String -> Boolean)
  -> String
  -> Maybe { at :: Int, inner :: String }
search open close accepts source = from 0
  where
  from start = do
    at <- indexOf' (Pattern open) start source
    let
      rest = drop (at + length open) source
      found = do
        end <- close rest
        let inner = take end rest
        guard (end > 0)
        guard (accepts (letterAt (at - 1) source) inner)
        pure { at, inner }
    if isJust found then found else from (at + length open)

closingPair :: String -> String -> Maybe Int
closingPair mark rest = do
  at <- indexOf (Pattern mark) rest
  guard (canClose at (length mark) rest)
  pure at

closingStars :: Int -> String -> Maybe Int
closingStars wanted rest = next 0 false
  where
  next from isInner = do
    at <- indexOf' (Pattern "*") from rest
    let
      size = starsFrom at
      other = 3 - wanted
    if size == other then
      if wanted == 2 || isInner || canOpen at size rest then next (at + size) (not isInner) else next (at + size) isInner
    else if size == wanted then
      if isInner && startsInner then Nothing
      else if canClose at size rest then Just at
      else Nothing
    else Just (if isInner then at + other else at)

  startsInner = starsFrom 0 == 3 - wanted

  starsFrom at = if letterAt at rest == "*" then 1 + starsFrom (at + 1) else 0

canClose :: Int -> Int -> String -> Boolean
canClose at size rest = not (isSpace (letterAt (at - 1) rest)) || not (isWord (letterAt (at + size) rest))

canOpen :: Int -> Int -> String -> Boolean
canOpen at size rest = letterAt (at + size) rest /= "" && not (isSpace (letterAt (at + size) rest))

opens :: String -> String -> Boolean
opens previous inner =
  not (isSpace (take 1 inner)) && not (hasBreak inner) && (not (isWord previous) || splitsWord)
  where
  splitsWord = isLetter previous && length inner > 1 && isLetter (take 1 inner)

opensBold :: String -> String -> Boolean
opensBold _ inner = not (isSpace (take 1 inner))

opensItalic :: String -> String -> Boolean
opensItalic previous inner = previous /= "*" && (take 1 inner /= "*" || take 2 inner == "**") && opens previous inner

hugs :: String -> String -> Boolean
hugs previous inner = not (isWord previous) && trim inner == inner && not (hasBreak inner)

letterAt :: Int -> String -> String
letterAt at text = if at < 0 then "" else slice at (at + 1) text

isLetter :: String -> Boolean
isLetter text = toLower text /= toUpper text

isWord :: String -> Boolean
isWord text = isLetter text || (text >= "0" && text <= "9")

isSpace :: String -> Boolean
isSpace text = text /= "" && trim text == ""

hasBreak :: String -> Boolean
hasBreak = contains (Pattern "\n")

pieces :: String -> Array Piece
pieces = parse >=> flatten []

flatten :: Array Mark -> Node -> Array Piece
flatten marks = case _ of
  Plain { at, text } -> [ { marks, text, at } ]
  Solid { at, text } -> [ { marks, text, at } ]
  Marked { mark, inside } -> inside >>= flatten (Array.snoc marks mark)

textOf :: Array Piece -> String
textOf = foldMap _.text

shown :: String -> String
shown = pieces >>> textOf

shownAt :: String -> Int -> Int
shownAt source offset = shownIn (pieces source) offset

shownIn :: Array Piece -> Int -> Int
shownIn all offset = foldl (\total piece -> total + clamp 0 (length piece.text) (offset - piece.at)) 0 all

type Stop = { at :: Int, isTight :: Boolean }

stops :: Node -> Array Stop
stops = case _ of
  Plain { at, text } -> [ loose at, loose (at + length text) ]
  Solid { at, text } -> [ loose at, loose (at + length text) ]
  Marked { mark, at, from, to, end, inside } ->
    let
      isTight = not (grows mark)
      tighten stop = if isTight && (stop.at == from || stop.at == to) then stop { isTight = true } else stop
    in
      [ loose at ] <> map tighten ([ loose from ] <> (inside >>= stops) <> [ loose to ]) <> [ loose end ]
  where
  loose at = { at, isTight: false }

grows :: Mark -> Boolean
grows mark = Array.elem mark [ Bold, Italic, Strike, Highlight ]

spotsFor :: String -> Int -> Array Int
spotsFor source offset = Array.nub (map _.at (free <> tight) <> within)
  where
  all = pieces source
  landed = Array.filter (\stop -> shownIn all stop.at == offset) (parse source >>= stops)
  { yes: tight, no: free } = Array.partition _.isTight landed
  within = Array.fromFoldable (charAt all offset)

charAt :: Array Piece -> Int -> Maybe Int
charAt all offset = do
  { head, tail } <- Array.uncons all
  if offset < length head.text then Just (head.at + offset) else charAt tail (offset - length head.text)

spotFor :: String -> Int -> Int
spotFor source offset = fromMaybe (length source) (Array.head (spotsFor source offset))

sourceRange :: String -> Range -> Range
sourceRange source { start, end } =
  if start == end then { start: spot, end: spot }
  else
    { start: fromMaybe (length source) (charAt all start)
    , end: maybe (length source) (_ + 1) (charAt all (end - 1))
    }
  where
  all = pieces source
  spot = spotFor source start

restsAtEdge :: String -> Int -> Maybe Int
restsAtEdge source offset = do
  let spots = Array.sort (spotsFor source offset)
  current <- Array.head (spotsFor source offset)
  final <- Array.last spots
  guard (final /= current)
  pure final

type Typing =
  { source :: String
  , value :: String
  , caret :: Int
  , resting :: Maybe Int
  , styles :: Array Mark
  }

retype :: Typing -> { text :: String, caret :: Int }
retype { source, value, caret, resting, styles } =
  if start == end then insertAt (kept <> spotsFor source start)
  else if added == "" then removed
  else fromMaybe (insertIn removed) replaced
  where
  before = shown source
  { start, end, added } = difference before value caret
  wholePage = if added == "" && end - start == 1 then pageEnding (parse source) (shownIn (pieces source)) end else Nothing
  gone = fromMaybe { start, end } wholePage
  removed = cut source gone
  kept = Array.fromFoldable (resting >>= \at -> if shownAt source at == start then Just at else Nothing)

  dressed = if Array.null styles || trim added == "" then added else write [ { marks: styles, text: added, at: 0 } ]
  inset = if dressed == added then 0 else fromMaybe 0 (indexOf (Pattern added) dressed)

  place at = { text: take at source <> dressed <> drop at source, caret: at + inset + length added }

  insertAt spots =
    let
      tries = map place spots
      first = fromMaybe (place (length source)) (Array.head tries)
    in
      if hasMarks added then first
      else fromMaybe first (Array.find (\try -> shown try.text == value) tries)

  insertIn left =
    { text: take left.caret left.text <> added <> drop left.caret left.text, caret: left.caret + length added }

  replaced = do
    at <- charAt (pieces source) start
    let grown = take at source <> added <> drop at source
    guard (shown grown == take start before <> added <> drop start before)
    let left = cut grown { start: start + length added, end: end + length added }
    guard (shown left.text == value)
    pure { text: left.text, caret: (sourceRange left.text { start, end: start + length added }).end }

hasMarks :: String -> Boolean
hasMarks text = Array.any (\mark -> contains (Pattern mark) text) [ "*", "~", "=", "`", "$", "[", "]", "{", "}", "(", ")" ]

difference :: String -> String -> Int -> { start :: Int, end :: Int, added :: String }
difference before after caret = between (length before - (if endsAlike then tail else sharedEnd 0))
  where
  tail = length after - caret
  endsAlike = tail <= length before && takeRight tail before == takeRight tail after

  between end =
    let
      stop = length after - (length before - end)
      start = sharedStart 0 (min end stop)
    in
      { start, end, added: slice start stop after }

  sharedStart at limit
    | at < limit && letterAt at before == letterAt at after = sharedStart (at + 1) limit
    | otherwise = at

  sharedEnd size
    | size < min (length before) (length after)
        && letterAt (length before - size - 1) before == letterAt (length after - size - 1) after = sharedEnd (size + 1)
    | otherwise = size

pageEnding :: Array Node -> (Int -> Int) -> Int -> Maybe Range
pageEnding nodes position offset = Array.findMap find nodes
  where
  find = case _ of
    Marked { mark: Page, from, to } | position to == offset -> Just { start: position from, end: offset }
    Marked { inside } -> pageEnding inside position offset
    _ -> Nothing

cut :: String -> Range -> { text :: String, caret :: Int }
cut source { start, end } = { text, caret: spot }
  where
  all = pieces source
  before = textOf all
  expected = take start before <> drop end before
  parts = split start end all
  without left part = take part.at left <> drop (part.at + length part.text) left
  spliced = foldl without source (Array.reverse parts.inside)
  rewritten = write (parts.before <> parts.after)
  text = fromMaybe expected (Array.find (\try -> shown try == expected) [ spliced, rewritten ])

  spot
    | text == spliced, Just at <- charAt all start, shownAt text at == start = at
    | otherwise = spotFor text start

split :: Int -> Int -> Array Piece -> { before :: Array Piece, inside :: Array Piece, after :: Array Piece }
split start end all = (foldl step { offset: 0, before: [], inside: [], after: [] } all) # \{ before, inside, after } -> { before, inside, after }
  where
  step acc piece =
    let
      size = length piece.text
      first = clamp 0 size (start - acc.offset)
      last = clamp 0 size (end - acc.offset)
      part from to = if from >= to then [] else [ piece { text = slice from to piece.text, at = piece.at + from } ]
    in
      { offset: acc.offset + size
      , before: acc.before <> part 0 first
      , inside: acc.inside <> part first last
      , after: acc.after <> part last size
      }

write :: Array Piece -> String
write all = case Array.uncons all of
  Nothing -> ""
  Just { head, tail } -> case outermost head.marks all of
    Nothing -> head.text <> write tail
    Just mark ->
      let
        belongs piece = if isLeaf mark then piece.marks == head.marks else Array.elem mark piece.marks
        { init, rest } = Array.span belongs all
        inside = write (map (\piece -> piece { marks = Array.delete mark piece.marks }) init)
      in
        wrapped mark inside <> write rest

outermost :: Array Mark -> Array Piece -> Maybe Mark
outermost marks all = _.mark <$> foldl better Nothing (map measured marks)
  where
  measured mark =
    { mark
    , reach: if isLeaf mark then 0 else length (textOf (Array.takeWhile (\piece -> Array.elem mark piece.marks) all))
    }
  better best next = case best of
    Just current | current.reach > next.reach || (current.reach == next.reach && rank current.mark <= rank next.mark) -> best
    _ -> Just next

isLeaf :: Mark -> Boolean
isLeaf mark = mark == Code || mark == Page

rank :: Mark -> Int
rank = case _ of
  Blank -> 0
  Web _ -> 1
  Highlight -> 2
  Bold -> 3
  Strike -> 4
  Italic -> 5
  Page -> 6
  Code -> 7

wrapped :: Mark -> String -> String
wrapped mark inside =
  if trim inside == "" then inside
  else if isLeaf mark then open <> inside <> close
  else leading <> open <> trimmed <> close <> trailing
  where
  leading = spacesBefore inside
  trailing = spacesAfter inside
  trimmed = dropRight (length trailing) (drop (length leading) inside)

  { open, close } = case mark of
    Bold -> { open: "**", close: "**" }
    Italic -> { open: "*", close: "*" }
    Strike -> { open: "~~", close: "~~" }
    Highlight -> { open: "==", close: "==" }
    Blank -> { open: "{{", close: "}}" }
    Web url -> { open: "[", close: "](" <> url <> ")" }
    Page -> { open: "[[", close: "]]" }
    Code -> { open: "`", close: "`" }

spacesBefore :: String -> String
spacesBefore text = if isSpace (take 1 text) then take 1 text <> spacesBefore (drop 1 text) else ""

spacesAfter :: String -> String
spacesAfter text = if isSpace (takeRight 1 text) then spacesAfter (dropRight 1 text) <> takeRight 1 text else ""

marksIn :: String -> Range -> Array Mark
marksIn source { start, end } = case Array.uncons (filled inside) of
  Nothing -> []
  Just { head, tail } -> Array.filter (\mark -> all (\piece -> Array.elem mark piece.marks) tail) head.marks
  where
  { inside } = split start end (pieces source)

filled :: Array Piece -> Array Piece
filled = Array.filter \piece -> trim piece.text /= ""

linkIn :: String -> Range -> Maybe String
linkIn source range = Array.findMap address (marksIn source range)

address :: Mark -> Maybe String
address = case _ of
  Web url -> Just url
  _ -> Nothing

toggle :: Mark -> String -> Range -> Change
toggle mark source range = restyle source range (if isOn then Array.delete mark else add)
  where
  isOn = Array.elem mark (marksIn source range)
  add marks = if Array.elem mark marks then marks else Array.snoc marks mark

relink :: Maybe String -> String -> Range -> Change
relink url source range = restyle source range \marks ->
  Array.filter (address >>> isJust >>> not) marks <> maybe [] (Array.singleton <<< Web) url

restyle :: String -> Range -> (Array Mark -> Array Mark) -> Change
restyle source range alter = { text, start: tight.start, end: tight.end }
  where
  all = pieces source
  letters = textOf all
  tight = sourceRange text range
  text = fromMaybe source (Array.find keepsLetters [ styled range, styled (wholeWords letters range) ])
  keepsLetters try = shown try == letters

  styled { start, end } =
    let
      { before, inside, after } = split start end all
    in
      write (before <> map (\piece -> piece { marks = alter piece.marks }) inside <> after)

wholeWords :: String -> Range -> Range
wholeWords text { start, end } = { start: back start, end: forth end }
  where
  back at = if isWord (letterAt (at - 1) text) then back (at - 1) else at
  forth at = if isWord (letterAt at text) then forth (at + 1) else at

copied :: String -> Range -> String
copied source { start, end } = write (split start end (pieces source)).inside

parted :: String -> Range -> { before :: String, after :: String }
parted source range = { before: half (take at.start source) before, after: half (drop at.end source) after }
  where
  at = sourceRange source range
  { before, after } = split range.start range.end (pieces source)
  half raw part = if shown raw == textOf part then raw else write part

joined :: String -> String -> String
joined first second = if sameMarks (lettersOf (pieces candidate)) (lettersOf both) then candidate else first <> second
  where
  both = pieces first <> pieces second
  candidate = write both
  lettersOf found = found >>= \piece -> map (\letter -> { letter, marks: piece.marks }) (toCharArray piece.text)
  sameMarks one other = Array.length one == Array.length other && Array.all identical (Array.zip one other)
  identical (Tuple left right) = left.letter == right.letter && Array.length left.marks == Array.length right.marks && all (\mark -> Array.elem mark right.marks) left.marks
