module Lainbit.Readable
  ( Wanted (..)
  , placed
  , document
  , readable
  , datedIn
  ) where

import Data.ByteString qualified as BS
import Data.Char (isAlphaNum, isControl, isDigit, isSpace)
import Data.List (find, mapAccumL)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Calendar (Day, toGregorian)
import Lainbit.Calendar (dateOf, nameOf, titleOf)
import Lainbit.Essay (Essay (..), Step (..), Theme (..), steps)
import Lainbit.Notes (Page (..), PageInfo (..), PageName, isJournal, nameKey, pageInfo)
import Lainbit.Outline (Block (..), normalize, pageProperties)
import Lainbit.Properties qualified as Properties
import Lainbit.Tree qualified as Tree

data Wanted = Wanted
  { folders :: [Text]
  , name :: Text
  }
  deriving stock (Show, Eq)

data Piece = Gap | Item Text | Paragraph Text

readable :: [Page] -> [Essay] -> [(Text, Text)]
readable pages essays = zipWith written pages paths <> zip (drop (length pages) paths) (map composed essays)
  where
    infos = map pageInfo pages
    paths = placed (map wanted pages <> map filed essays)
    filed essay = Wanted ["Redações"] (nameOf essay.day <> " " <> T.replace "/" "-" essay.theme.title)
    wanted page
      | isJournal page.name = Wanted ["Diário"] page.name
      | otherwise = Wanted ("Páginas" : map (.name) (Tree.ancestors infos page.name)) page.name
    homes = Map.fromList (zip (map (nameKey . (.name)) pages) paths)
    written page path = (path, document (linked homes) (heading page) page.blocks)
    heading page
      | isJournal page.name = titleOf page.name
      | otherwise = maybe "" (<> " ") (Map.lookup "icone" (pageProperties page.blocks)) <> page.name

composed :: Essay -> Text
composed essay =
  T.intercalate "\n\n" (["# " <> essay.theme.title, situation, body] <> plan) <> "\n"
  where
    situation = maybe ("Rascunho de " <> datedIn essay.day) (("Terminada em " <>) . datedIn) essay.finished
    body = if T.null (T.strip essay.text) then "Ainda sem texto." else essay.text
    ideas =
      [ "**" <> step.question <> "**\n\n" <> answer
      | (step, answer) <- zip (steps essay.theme.board) essay.answers
      , not (T.null (T.strip answer))
      ]
    plan = if null ideas then [] else "## Ideias" : ideas

datedIn :: Day -> Text
datedIn day = dateOf day <> " de " <> T.pack (show year)
  where
    (year, _, _) = toGregorian day

linked :: Map.Map Text Text -> PageName -> Text
linked homes name = fromMaybe name $ do
  path <- Map.lookup (nameKey name) homes
  leaf <- listToMaybe (reverse (T.splitOn "/" (fromMaybe path (T.stripSuffix ".md" path))))
  pure (if nameKey leaf == nameKey name then name else leaf <> "|" <> name)

document :: (PageName -> Text) -> Text -> [Block] -> Text
document retarget title blocks = joined (Paragraph ("# " <> T.unwords (T.lines title)) : pieces)
  where
    pieces = snd (mapAccumL piece 1 (normalize (map plain content)))
    content = case blocks of
      first : others | isJust (Properties.fromText first.text) -> others
      _ -> blocks
    plain block = Block block.indent (fst (Properties.takeTrailing "cor" block.text))
    piece base block
      | block.indent == 0 = case marked block.text of
          Just (mark, text) -> (0, Item (item 0 mark (rewritten retarget text)))
          Nothing
            | T.null (T.strip block.text) -> (1, Gap)
            | otherwise -> (1, Paragraph (rewritten retarget block.text))
      | otherwise =
          let (mark, text) = fromMaybe ("- ", block.text) (marked block.text)
           in (base, Item (item (block.indent - base) mark (rewritten retarget text)))

marked :: Text -> Maybe (Text, Text)
marked text =
  listToMaybe
    ([(mark, rest) | (lead, mark) <- leads, Just rest <- [T.stripPrefix lead text]] <> numbered)
  where
    leads = [("- ", "- "), ("+ ", "- "), ("TODO ", "- [ ] "), ("DONE ", "- [x] ")]
    digits = T.takeWhile isDigit text
    numbered =
      [ (digits <> ". ", rest)
      | T.length digits `elem` [1 .. 9]
      , Just rest <- [T.stripPrefix (digits <> ". ") text]
      ]

item :: Int -> Text -> Text -> Text
item depth mark text = T.intercalate "\n" (zipWith line [0 :: Int ..] (T.splitOn "\n" text))
  where
    margin = T.replicate depth "    "
    hanging = margin <> T.replicate (if "[" `T.isInfixOf` mark then 2 else T.length mark) " "
    line 0 content = T.stripEnd (margin <> mark <> content)
    line _ content
      | T.null (T.strip content) = ""
      | otherwise = hanging <> content

joined :: [Piece] -> Text
joined = (<> "\n") . fst . foldl' next ("", Gap)
  where
    next (text, before) piece = case (piece, before) of
      (Gap, _) -> (text, Gap)
      (Item content, Item _) -> (text <> "\n" <> content, piece)
      (Item content, _) -> (text <> "\n\n" <> content, piece)
      (Paragraph content, _) -> (if T.null text then content else text <> "\n\n" <> content, piece)

rewritten :: (PageName -> Text) -> Text -> Text
rewritten retarget = go
  where
    go text
      | T.null text = ""
      | Just (code, rest) <-
          listToMaybe [found | mark <- ["```", "`", "$$", "$"], Just found <- [fenced mark text]] =
          code <> go rest
      | Just (inside, rest) <- enclosed "{{" "}}" text
      , not ("\n" `T.isInfixOf` inside || "==" `T.isInfixOf` inside) =
          "==" <> go (T.strip inside) <> "==" <> go rest
      | Just (inside, rest) <- enclosed "[[" "]]" text
      , not (T.null (T.strip inside)) =
          "[[" <> retarget (T.strip inside) <> "]]" <> go rest
      | otherwise =
          let (calm, rest) = T.break (`elem` ("`${[" :: String)) (T.drop 1 text)
           in T.take 1 text <> calm <> go rest
    fenced mark text = do
      (inside, rest) <- enclosed mark mark text
      pure (mark <> inside <> mark, rest)

enclosed :: Text -> Text -> Text -> Maybe (Text, Text)
enclosed opening closing text = do
  (inside, found) <- T.breakOn closing <$> T.stripPrefix opening text
  rest <- T.stripPrefix closing found
  if T.null inside then Nothing else Just (inside, rest)

placed :: [Wanted] -> [Text]
placed = snd . mapAccumL next Set.empty
  where
    next taken wanted = (Set.insert (T.toCaseFold path) taken, path <> ".md")
      where
        path = free taken (pathOf wanted)
    free taken path =
      fromMaybe path . find ((`Set.notMember` taken) . T.toCaseFold) $
        path : [path <> " (" <> T.pack (show number) <> ")" | number <- [2 :: Int ..]]

pathOf :: Wanted -> Text
pathOf wanted
  | T.length deep <= 170 = deep
  | otherwise = T.intercalate "/" (take 1 wanted.folders <> [leaf])
  where
    segments = T.splitOn "/" wanted.name
    leaf = safe (last segments)
    deep = T.intercalate "/" (map (guarded . safe) (wanted.folders <> init segments) <> [leaf])
    guarded folder = if ".md" `T.isSuffixOf` T.toLower folder then folder <> "_" else folder

safe :: Text -> Text
safe name
  | T.null bare = "Sem nome"
  | reserved || "." `T.isPrefixOf` bare = "_" <> bare
  | otherwise = bare
  where
    bare =
      T.dropWhileEnd
        (\c -> isSpace c || c == '.')
        (shortened (T.unwords (T.words (T.concatMap swapped name))))
    swapped c
      | isControl c || isSpace c = " "
      | c `elem` ("?*\x200e\x200f\xfeff" :: String) = ""
      | c == '"' = "'"
      | c == '<' = "("
      | c == '>' = ")"
      | c `elem` (":\\|/" :: String) = "-"
      | otherwise = T.singleton c
    stem = T.toLower (T.takeWhile isAlphaNum bare)
    reserved =
      T.length stem == T.length (T.strip (T.takeWhile (/= '.') bare))
        && (stem `elem` ["con", "prn", "aux", "nul"] || isJust (port "com") || isJust (port "lpt"))
    port kind =
      T.stripPrefix kind stem >>= \rest -> if T.length rest == 1 && T.all isDigit rest then Just rest else Nothing

shortened :: Text -> Text
shortened = until fits (T.dropEnd 1) . T.take 70
  where
    fits name = BS.length (encodeUtf8 name) <= 130
