module EditorSpec (spec) where

import Data.Foldable (forM_)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Lainbit.Completion (Item (..), Lens (Camera))
import Lainbit.Document (Caret (..), Doc, Place (..))
import Lainbit.Document qualified as Document
import Lainbit.Editor
  ( Effect (..)
  , Field (..)
  , Line (..)
  , Model (..)
  , Msg (..)
  , Range (..)
  , Screen (..)
  , open
  , update
  )
import Lainbit.Editor qualified as Editor
import Lainbit.Format (Kind (..), Style (Blank, Bold), body, kindOf, prefix, style)
import Lainbit.Formula (blockOf, readable)
import Lainbit.Keymap (Key (..), KeyPress (..), keymap)
import Lainbit.Markup (Token (..), tokenize)
import Lainbit.MindMap qualified as MindMap
import Lainbit.Moment (Moment (..))
import Lainbit.Moment qualified as Moment
import Lainbit.Numbered (shownAt)
import Lainbit.Outline (Block (Block), normalize)
import Lainbit.Picture (Picture (..))
import Lainbit.Picture qualified as Picture
import Lainbit.Rich qualified as Rich
import Lainbit.Search (finds)
import Lainbit.Sound qualified as Sound
import Lainbit.Table (Cell (..))
import Lainbit.Table qualified as Table
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

spec :: Spec
spec = do
  describe "Document" $ do
    prop "blocks survive a round trip" $
      forAll someBlocks $ \blocks ->
        Document.toBlocks (Document.fromBlocks blocks) === (if null blocks then [Block 0 ""] else blocks)

    it "keeps page properties and block colors" $ do
      let blocks = [Block 0 "cor:: rosa\nicone:: 🌱", Block 0 "a\ncor:: azul"]
      Document.toBlocks (Document.fromBlocks blocks) `shouldBe` blocks

  describe "Editor" $ do
    prop "no command sequence breaks the tree or loses the focus" $ \hasGrids ->
      forAll someBlocks $ \blocks ->
        forAll (listOf someMsg) $ \msgs ->
          let model = (if hasGrids then gridded else run) msgs blocks
              doc = Editor.document model
           in conjoin
                [ normalize (Document.toBlocks doc) === Document.toBlocks doc
                , counterexample "focus on a missing block" (focusExists model doc)
                ]

    it "Enter continues the list" $
      contents (run [Focus 0 3, Break (Range 3 3), Type "milk" 4] [Block 0 "- tea"])
        `shouldBe` [Block 0 "- tea", Block 0 "- milk"]

    it "Enter on an empty item leaves the list" $
      contents (run [Focus 0 0, Break (Range 0 0)] [Block 0 "- "]) `shouldBe` [Block 0 ""]

    it "Enter after a question opens its answer" $
      contents (run [Focus 0 2, Break (Range 2 2)] [Block 0 "Q? #card"])
        `shouldBe` [Block 0 "Q? #card", Block 1 ""]

    it "undoes typing as one step and redoes it" $ do
      let typing = [Focus 0 0, Type "h" 1, Type "hi" 2]
      contents (run (typing <> [Undo]) [Block 0 ""]) `shouldBe` [Block 0 ""]
      contents (run (typing <> [Undo, Redo]) [Block 0 ""]) `shouldBe` [Block 0 "hi"]

    it "[] becomes a task and its marker leaves the field" $ do
      let model = run [Focus 0 0, Type "[] " 3] [Block 0 ""]
      contents model `shouldBe` [Block 0 "TODO "]
      fieldAt model `shouldBe` Just ("", 0)

    it "/haskell creates a code block with the cursor inside" $ do
      let model = run [Focus 0 0, Type "/haskell" 8, Choose 0] [Block 0 ""]
      contents model `shouldBe` [Block 0 "```haskell\n\n```"]
      fieldAt model `shouldBe` Just ("", 0)

    it "typing code leaves the fences alone" $
      contents (run [Focus 0 0, Type "main = pure ()" 14] [Block 0 "```haskell\n\n```"])
        `shouldBe` [Block 0 "```haskell\nmain = pure ()\n```"]

    it "the page command asks for a page and then links to it" $ do
      let asking = run [Focus 0 0, Type "/página" 7] [Block 0 ""]
          (waiting, effects) = update (Choose 0) asking
      effects `shouldBe` [CreatePage]
      contents (fst (update (LinkCreatedPage "Cálculo") waiting)) `shouldBe` [Block 0 "[[Cálculo]]"]

    it "a picture takes the place of an empty line, or comes after a written one" $ do
      contents (run [Attach (Just 0) snapshot] [Block 0 "", Block 0 "fim"])
        `shouldBe` [Block 0 snapshot, Block 0 "fim"]
      contents (run [Attach (Just 0) snapshot] [Block 0 "tema", Block 0 "fim"])
        `shouldBe` [Block 0 "tema", Block 0 snapshot, Block 0 "fim"]
      contents (run [Attach Nothing snapshot] [Block 0 "tema", Block 0 "fim"])
        `shouldBe` [Block 0 "tema", Block 0 "fim", Block 0 snapshot]

    it "only who can take pictures is offered to" $ do
      let typed = Type "/foto" 5
          capable = (open "hoje" [] []) {captures = True}
          asking = foldl' (\model msg -> fst (update msg model)) capable [Focus 0 0, typed]
          (shot, effects) = update (Choose 0) asking
      length (Editor.choices (run [Focus 0 0, typed] [Block 0 ""])) `shouldBe` 0
      length (Editor.choices asking) `shouldBe` 2
      effects `shouldBe` [Save [Block 0 ""], Capture Camera 0]
      contents shot `shouldBe` [Block 0 ""]

    it "commands repeat, discard and paint the line they are on" $ do
      let chosen name = run [Focus 0 4, Type ("tema /" <> name) (6 + T.length name), Choose 0] [Block 0 "tema"]
      contents (chosen "duplicar") `shouldBe` [Block 0 "tema ", Block 0 "tema "]
      contents (chosen "excluir") `shouldBe` [Block 0 ""]
      contents (chosen "azul") `shouldBe` [Block 0 "tema \ncor:: azul"]

    it "finds commands by what they start with, then by other names" $ do
      let found name =
            map (.label) (Editor.choices (run [Focus 0 0, Type ("/" <> name) (1 + T.length name)] [Block 0 ""]))
      take 2 (found "li") `shouldBe` ["Lista", "Lista numerada"]
      found "h3" `shouldBe` ["Tópico"]
      found "callout" `shouldBe` ["Destaque"]
      contents (run [Focus 0 0, Type "/numerada" 9, Choose 0] [Block 0 ""]) `shouldBe` [Block 0 "1. "]

    it "the contents list every heading of the page" $ do
      let page = [Block 0 "[TOC]", Block 0 "# Um", Block 0 "texto", Block 1 "### Dois"]
      take 1 (map (.content) (Editor.screen (run [] page)).body)
        `shouldBe` [Editor.Contents [Editor.Chapter 1 0 "Um", Editor.Chapter 3 2 "Dois"]]

    it "a command asks to record on the line of the command" $ do
      let asking =
            foldl'
              (\model msg -> fst (update msg model))
              (open "hoje" [] []) {captures = True}
              [Focus 0 0, Type "/falando" 8]
          (spoken, effects) = update (Choose 0) asking
      effects `shouldBe` [Save [Block 0 ""], Dictate 0]
      map (.content) (Editor.screen (fst (update (Attach (Just 0) "![](sound:a1)") spoken))).body
        `shouldBe` [Editor.Voice (Picture "sound:a1" "")]

    it "the caption of a picture is written as one step" $ do
      let captioned = [Caption 0 "a", Caption 0 "a [b]\n"]
      contents (run captioned [Block 0 snapshot]) `shouldBe` [Block 0 "![a [b) ](picture:a1)"]
      contents (run (captioned <> [Undo]) [Block 0 snapshot]) `shouldBe` [Block 0 snapshot]
      contents (run [Caption 0 "a"] [Block 0 "texto"]) `shouldBe` [Block 0 "texto"]

    it "nothing is written over a picture" $ do
      contents (run [Focus 1 0, JoinAbove] [Block 0 snapshot, Block 0 "texto"])
        `shouldBe` [Block 0 snapshot, Block 0 "texto"]
      contents (run [Focus 1 0, JoinAbove] [Block 0 snapshot, Block 0 ""]) `shouldBe` [Block 0 snapshot]
      contents (run [Focus 0 0, Apply Bold (Range 0 0)] [Block 0 snapshot])
        `shouldBe` [Block 0 snapshot, Block 0 "****"]
      contents (run [Clear 0] [Block 0 snapshot]) `shouldBe` [Block 0 ""]

    it "bold wraps the selection" $
      contents (run [Focus 0 0, Apply Bold (Range 0 2)] [Block 0 "hi"]) `shouldBe` [Block 0 "**hi**"]

    it "moving a block carries its children" $
      contents (run [Focus 0 0, Move 1] [Block 0 "a", Block 1 "child", Block 0 "b"])
        `shouldBe` [Block 0 "b", Block 0 "a", Block 1 "child"]

    it "cut copies and saves" $
      snd (update Cut (run [Select 1] [Block 0 "a", Block 0 "b"]))
        `shouldBe` [CopyText "b", Save [Block 0 "a"]]

    it "does not save when nothing changed" $
      snd (update (Nest 1) (run [Focus 0 0] [Block 0 "a"])) `shouldBe` []

    it "turns a line into a question with options" $ do
      let asked =
            fst
              ( update
                  (Choose 0)
                  (fst (update (Type "Capital? /questão" 17) (fst (update (Focus 0 0) (open "hoje" [] [])))))
              )
      map (\l -> (l.level, l.kind, l.source)) (Editor.screen asked).body
        `shouldBe` ((0, Paragraph, "Capital? #card") : replicate 4 (1, Task, ""))

    it "hides the selection of a card" $
      style Blank "DNA vira RNA" 0 3 `shouldBe` ("{{DNA}} vira RNA #card", 7)

  describe "Keymap" $ do
    it "Backspace joins with the block above unless it is code" $ do
      let pressed = keymap [] `flip` plainKey Backspace
      pressed (run [Focus 1 0] [Block 0 "a", Block 0 "b"]) `shouldBe` Just JoinAbove
      pressed (run [Focus 0 0] [Block 0 "a"]) `shouldBe` Nothing
      pressed (run [Focus 1 0] [Block 0 "```c\n\n```", Block 0 "b"]) `shouldBe` Nothing

    it "digits paint the selected blocks" $ do
      let selected = run [Select 0] [Block 0 "a"]
      keymap ["azul", "rosa"] selected (plainKey (Letter '2')) `shouldBe` Just (Paint (Just "rosa"))
      keymap ["azul", "rosa"] selected (plainKey (Letter '0')) `shouldBe` Just (Paint Nothing)
      keymap ["azul", "rosa"] selected (plainKey (Letter '3')) `shouldBe` Nothing

    it "undoes even when no block is focused" $
      keymap [] (open "2026-12-13" [] []) (KeyPress (Letter 'z') True False False (Range 0 0) False)
        `shouldBe` Just Undo

  describe "Markup" $
    it "splits bold, math and links" $
      tokenize "a **b** $x^2$ [[Álgebra]]"
        `shouldBe` [Plain "a ", Strong "b", Plain " ", Math "x^2", Plain " ", PageLink "Álgebra"]

  describe "Rich" $ do
    it "nests marks and remembers where each piece starts" $
      Rich.pieces "a **b *c*** d"
        `shouldBe` [ Rich.Piece 0 "a " []
                   , Rich.Piece 4 "b " [Rich.Bold]
                   , Rich.Piece 7 "c" [Rich.Bold, Rich.Italic]
                   , Rich.Piece 11 " d" []
                   ]

    it "reads highlights, strikes, blanks and links" $
      map
        (\piece -> (piece.content, piece.marks))
        (Rich.pieces "==m== ~~r~~ {{l}} [s](https://a.b) https://c.d")
        `shouldBe` [ ("m", [Rich.Highlight])
                   , (" ", [])
                   , ("r", [Rich.Strike])
                   , (" ", [])
                   , ("l", [Rich.Blank])
                   , (" ", [])
                   , ("s", [Rich.Web "https://a.b"])
                   , (" ", [])
                   , ("https://c.d", [Rich.Web "https://c.d"])
                   ]

    it "leaves loose marks alone" $
      forM_ ["2 * 3 * 4", "custa $5 e $6 reais", "a == b", "snake~~", "[x](y)"] $ \source ->
        Rich.pieces source `shouldBe` [Rich.Piece 0 source []]

    prop "keeps every piece where it was written" $ \letters ->
      let source = T.pack (map (\index -> "a *~=$`[]{}" !! (index `mod` 11)) letters)
       in all (\piece -> piece.content `T.isPrefixOf` T.drop piece.at source) (Rich.pieces source)

  describe "Formula" $ do
    it "writes powers, fractions, roots and symbols as plain text" $
      map
        readable
        ["2^{10}", "x_1^2", "\\frac{a+b}{2}", "\\sqrt{x}", "\\pi r^2 \\leq 3", "a^{q}", "10^{-3}"]
        `shouldBe` ["2¹⁰", "x₁²", "(a+b)/2", "√x", "πr² ≤ 3", "a^q", "10⁻³"]

    it "finds a formula that fills the block" $
      map blockOf ["$$x$$", "a $$x$$", "$x$"] `shouldBe` [Just "x", Nothing, Nothing]

  describe "Format" $ do
    it "reads each kind of block and gives its text back" $
      forM_ [Bullet, Number "12", Toggle, Title, Subtitle, Heading, Quote, Callout, Task, Done] $ \kind -> do
        kindOf (prefix kind <> "a") `shouldBe` kind
        body (prefix kind <> "a") `shouldBe` "a"

    it "keeps years and prices as plain text" $
      map kindOf ["2026. fim", "1.5", ". a"] `shouldBe` [Paragraph, Paragraph, Paragraph]

    it "reads the minute of a lecture as the start of a block" $ do
      let marked = "[1:05](https://youtu.be/abc?t=65) "
      kindOf (marked <> "a ideia") `shouldBe` Timed marked
      body (marked <> "a ideia") `shouldBe` "a ideia"
      kindOf "[site](https://youtu.be/abc?t=65) a" `shouldBe` Paragraph

  describe "Picture" $ do
    it "is a whole line" $ do
      Picture.fromText " ![folha 2](picture:a1) " `shouldBe` Just (Picture "picture:a1" "folha 2")
      Picture.fromText "![](https://a.b/c.png)" `shouldBe` Just (Picture "https://a.b/c.png" "")
      map
        Picture.fromText
        ["veja ![](picture:a1)", "![]()", "![a]b](picture:a1)", "[a](picture:a1)", "![](a b)"]
        `shouldBe` replicate 5 Nothing
    it "tells a sound from a picture" $
      map (fmap (.caption) . Sound.fromText) ["![aula](sound:a1)", "![](picture:a1)"]
        `shouldBe` [Just "aula", Nothing]
    it "is written as it was read" $
      fmap Picture.toText (Picture.fromText "![x](picture:a1)") `shouldBe` Just "![x](picture:a1)"
  describe "Moment" $ do
    let lecture = Moment "abc"
        stamped at = Stamp "Laços" (lecture at)
    it "gives the clock and finds its way back from the address" $ do
      map Moment.clock [5, 65, 3725] `shouldBe` ["0:05", "1:05", "1:02:05"]
      Moment.fromAddress (Moment.address (lecture 65)) `shouldBe` Just (lecture 65)
      map Moment.fromAddress ["https://youtu.be/abc", "https://example.com/abc?t=1"]
        `shouldBe` [Nothing, Nothing]

    it "opens a section with the name of the lecture and writes after the minute" $
      contents (run [stamped 5, Type "a ideia" 7] [])
        `shouldBe` [Block 0 "## Laços", Block 0 "[0:05](https://youtu.be/abc?t=5) a ideia"]

    it "adds to the section of the lecture, before the next heading" $
      contents
        ( run
            [stamped 65]
            [ Block 0 "## Laços"
            , Block 0 "[0:05](https://youtu.be/abc?t=5) a"
            , Block 0 "b"
            , Block 0 "## Outra"
            , Block 0 "c"
            ]
        )
        `shouldBe` [ Block 0 "## Laços"
                   , Block 0 "[0:05](https://youtu.be/abc?t=5) a"
                   , Block 0 "b"
                   , Block 0 "[1:05](https://youtu.be/abc?t=65) "
                   , Block 0 "## Outra"
                   , Block 0 "c"
                   ]

    it "loses the minute when erasing at the start" $
      contents (run [stamped 5, Type "a" 1, Unstyle] []) `shouldBe` [Block 0 "## Laços", Block 0 "a"]

  describe "Table" $ do
    it "reads the heading, fills short rows and keeps escaped bars" $
      Table.fromText "| a | b |\n| --- | :-- |\n| 1 \\| 2 |\n| x | y |"
        `shouldBe` Just (Table.Table ["a", "b"] ["---", ":--"] [["1 | 2", ""], ["x", "y"]])

    it "needs the line of dashes" $
      map Table.fromText ["| a |", "| a |\n| b |", "texto"] `shouldBe` [Nothing, Nothing, Nothing]

    it "is written as it was read" $ do
      let source = "| a | 1 \\| 2 |\n| --- | :-: |\n| x |  |"
      fmap Table.toText (Table.fromText source) `shouldBe` Just source

    it "is written one cell at a time, with the spaces being typed" $ do
      let model = gridded [EnterCell 0 (Cell 1 1) 0, Type "bom dia " 8] [Block 0 small]
      contents model `shouldBe` [Block 0 "| a | b |\n| --- | --- |\n| c | bom dia  |"]
      fieldAt model `shouldBe` Just ("bom dia ", 8)

    it "goes down with a break, grows at the end and leaves an empty last row" $ do
      let down = Break (Range 0 0)
      contents (gridded [EnterCell 0 (Cell 0 1) 0, down, Type "x" 1] [Block 0 small])
        `shouldBe` [Block 0 "| a | b |\n| --- | --- |\n| c | x |"]
      contents (gridded [EnterCell 0 (Cell 1 0) 0, down] [Block 0 small])
        `shouldBe` [Block 0 "| a | b |\n| --- | --- |\n| c | d |\n|  |  |"]
      contents (gridded [EnterCell 0 (Cell 1 0) 0, down, down, Type "fim" 3] [Block 0 small])
        `shouldBe` [Block 0 small, Block 0 "fim"]

    it "gains and loses rows and columns, and goes away with the last" $ do
      let shaped change cell =
            [text | Block _ text <- contents (gridded [EnterCell 0 cell 0, Reshape 0 change] [Block 0 small])]
      shaped Table.AddColumn (Cell 0 0) `shouldBe` ["| a |  | b |\n| --- | --- | --- |\n| c |  | d |"]
      shaped Table.DropRow (Cell 0 0) `shouldBe` ["| c | d |\n| --- | --- |"]
      shaped Table.DropColumn (Cell 1 1) `shouldBe` ["| a |\n| --- |\n| c |"]
      contents
        ( gridded
            [EnterCell 0 (Cell 0 0) 0, Reshape 0 Table.DropColumn, Reshape 0 Table.DropColumn]
            [Block 0 small]
        )
        `shouldBe` [Block 0 ""]

    it "comes from the command and from a pasted text" $ do
      contents (gridded [WriteAtEnd, Type "/tabela" 7, Choose 0] [])
        `shouldBe` [Block 0 (Table.toText Table.blank)]
      contents (gridded [WriteAtEnd, Paste ("| solta |\na\n" <> small)] [])
        `shouldBe` [Block 0 "| solta |", Block 0 "a", Block 0 small]

    it "stays as plain text where tables cannot be drawn" $
      fieldAt (run [Focus 0 0] [Block 0 small]) `shouldBe` Just (small, 0)

  describe "MindMap" $
    it "hangs the lines inside as branches" $ do
      let blocks = [Block 0 "## Célula #map", Block 1 "- Núcleo", Block 2 "DNA", Block 1 "Membrana", Block 0 "fora"]
          node key text = MindMap.Node {MindMap.key = key, MindMap.text = text, MindMap.kids = []}
      map (.mapped) (Editor.screen (run [] blocks)).body
        `shouldBe` [ Just [(node 1 "Núcleo") {MindMap.kids = [node 2 "DNA"]}, node 3 "Membrana"]
                   , Nothing
                   , Nothing
                   , Nothing
                   , Nothing
                   ]
      MindMap.titleOf "## Célula #map" `shouldBe` "Célula"

  describe "Numbered" $ do
    it "renumbers the items after a removed one" $
      contents (run [Select 1, Erase] [Block 0 "1. a", Block 0 "2. b", Block 0 "3. c"])
        `shouldBe` [Block 0 "1. a", Block 0 "2. c"]

    it "respects a list numbered by hand" $
      contents (run [Select 1, Erase] [Block 0 "1. a", Block 0 "5. b", Block 0 "9. c"])
        `shouldBe` [Block 0 "1. a", Block 0 "9. c"]

    it "counts how deep an item is inside items of its own kind" $
      map
        (.nest)
        (Editor.screen (run [] [Block 0 "- a", Block 1 "x", Block 2 "- b", Block 0 "1. c"])).body
        `shouldBe` [0, 0, 1, 0]

    it "opens an empty toggle by writing inside it" $
      contents (run [ToggleFold 0] [Block 0 "+ a"]) `shouldBe` [Block 0 "+ a", Block 1 ""]

    it "shows letters and roman numerals by depth" $
      zipWith shownAt [0, 1, 2, 3] ["4", "4", "4", "4"] `shouldBe` ["4.", "d.", "iv.", "4."]

  describe "Search" $
    it "ignores accents and case" $
      finds "calculo" "Cálculo I" `shouldBe` True

small :: Text
small = "| a | b |\n| --- | --- |\n| c | d |"

gridded :: [Msg] -> [Block] -> Model
gridded msgs blocks =
  foldl
    (\model msg -> fst (update msg model))
    (open "2026-12-13" [] blocks) {Editor.grids = True}
    msgs

run :: [Msg] -> [Block] -> Model
run msgs blocks = foldl (\model msg -> fst (update msg model)) (open "2026-12-13" ["Álgebra"] blocks) msgs

contents :: Model -> [Block]
contents = Document.toBlocks . Editor.document

fieldAt :: Model -> Maybe (Text, Int)
fieldAt model = do
  found <- listToMaybe (mapMaybe (.field) (Editor.screen model).body)
  pure (found.input, found.cursor)

focusExists :: Model -> Doc -> Bool
focusExists model doc = maybe True (\at -> isJust (Document.rowAt at.row doc)) model.focus

plainKey :: Key -> KeyPress
plainKey pressed = KeyPress pressed False False False (Range 0 0) False

someBlocks :: Gen [Block]
someBlocks = normalize <$> listOf (Block <$> choose (0, 3) <*> frequency [(6, someText), (1, pure small)])

someText :: Gen Text
someText = T.pack <$> listOf (elements "ab -\n#[]/é")

someMsg :: Gen Msg
someMsg =
  oneof
    [ Focus <$> someKey <*> choose (0, 4)
    , Type <$> someText <*> choose (0, 4)
    , Paste <$> someText
    , Break <$> someRange
    , Apply <$> elements [minBound .. maxBound] <*> someRange
    , ExtendTo <$> someKey
    , Select <$> someKey
    , ToggleFold <$> someKey
    , Drop <$> someKey <*> (elements [Before, Inside, After] <*> someKey)
    , Nest <$> elements [-1, 1]
    , Move <$> elements [-1, 1]
    , Choose <$> choose (0, 3)
    , Attach <$> oneof [pure Nothing, Just <$> someKey] <*> pure snapshot
    , Caption <$> someKey <*> someText
    , Clear <$> someKey
    , EnterCell <$> someKey <*> (Cell <$> choose (0, 3) <*> choose (0, 3)) <*> choose (0, 4)
    , Reshape <$> someKey <*> elements [minBound .. maxBound]
    , elements
        [JoinAbove, Unstyle, GoUp, GoDown, WriteAtEnd, SelectAll, Duplicate, Cut, Erase, Undo, Redo]
    ]

snapshot :: Text
snapshot = "![](picture:a1)"

someKey :: Gen Int
someKey = choose (0, 8)

someRange :: Gen Range
someRange = do
  from <- choose (0, 4)
  size <- choose (0, 3)
  pure (Range from (from + size))
