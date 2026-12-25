module BlockView
  ( Action (..)
  , Writing (..)
  , Drawn (..)
  , gutter
  , blockView
  ) where

import Control.Monad (forM_, unless, when)
import Data.List (find)
import Data.Maybe (isJust, isNothing)
import Data.Text qualified as T
import Lainbit.Editor (Chapter (..), Content (..), Fold (..), Line (..), Msg (..), Range (..))
import Lainbit.Entry (Entry (..), Motion (At))
import Lainbit.Entry qualified as Entry
import Lainbit.Format (Kind (..))
import Lainbit.Notes (PageName)
import Lainbit.Numbered (shownAt)
import Lainbit.Wrap (Piece (..), Row (..))
import Lainbit.Wrap qualified as Wrap
import Look (Tone (..))
import Look qualified
import NanoUI
  ( AlignX (..)
  , AlignY (AlignMiddle)
  , CanvasConfig (..)
  , CanvasM
  , Color
  , Composition
  , CustomDrawContext (..)
  , Drag2D (..)
  , Input (..)
  , Modifiers (..)
  , MouseButton (MouseLeft)
  , NanoUI
  , Rect (Rect)
  , UiCursorKind (..)
  , V2 (V2)
  , askInput
  , canvasConfigured
  , defaultCanvasConfig
  , drawCircle
  , drawContext
  , drawRect
  , drawRoundedRect
  , drawStrokeAA
  , drawStrokeRoundedRect
  , drawTextWith
  , fixedWH
  , pressedIn
  , respClicked
  , respRect
  , respRightClicked
  , useDrag2DOn
  , withAlpha
  )
import Prose (Ink (..))
import Prose qualified

data Action = Say Msg | Edit (Entry -> Entry) | Visit PageName | Options Int

data Writing = Writing
  { entry :: Entry
  , preedit :: Maybe Composition
  }

data Drawn = Drawn
  { actions :: [Action]
  , caret :: Maybe Rect
  , ink :: Ink
  , limit :: Float
  }

data Sheet = Sheet
  { rows :: [Row Ink]
  , rowHeight :: Float
  , inset :: Float
  , top :: Float
  , height :: Float
  }

gutter :: Float
gutter = 30

indentStep :: Float
indentStep = 28

blockView :: Float -> Color -> Line -> Maybe Writing -> NanoUI Drawn
blockView width tone line writing = do
  let (runs, at) = shown
  sheet <- layout runs
  marks <- maybe (pure []) (highlights sheet . (.entry)) writing
  bar <- traverse (const (caretIn sheet at)) writing
  resp <-
    canvasConfigured
      defaultCanvasConfig
        { canvasLayout = fixedWH width sheet.height
        , canvasCursor = Just (\_ rect point -> pointer sheet rect point)
        }
      (paint sheet marks bar)
  input <- askInput
  drag <- useDrag2DOn resp
  let Rect x y _ settled = respRect resp
      V2 mouseX mouseY = dragPosition drag
      point = V2 (mouseX - x) (mouseY - y)
      V2 pointX _ = point
      began = dragActive drag && pressedIn MouseLeft input
      extending = modShift (inputModifiers input)
      link = linkAt sheet point
      actions offset
        | began = pressed sheet pointX link extending (inputMouseClicks input) offset
        | dragActive drag && isWriting = [Edit (Entry.move True (At offset))]
        | respClicked resp, Just name <- link = [Visit name]
        | respRightClicked resp = [Options line.key]
        | otherwise = []
  offset <- if dragActive drag then offsetUnder point else pure 0
  pure
    Drawn
      { actions = actions offset
      , caret = if settled > 0 then fmap (shifted x y) bar else Nothing
      , ink = base
      , limit = textWidth
      }
  where
    isWriting = isJust writing
    isCode = case line.content of
      Code _ _ -> True
      _ -> False
    isDivider = line.content == Divider && not isWriting
    base = if isCode then Prose.codeInk else Prose.inkOf line.kind
    markWidth = case line.kind of
      _ | isCode -> 16
      Bullet -> 20
      Task -> 30
      Done -> 30
      Number _ -> 30
      Toggle -> 22
      Quote -> 18
      Callout -> 18
      _ -> 0
    left = fromIntegral line.level * indentStep + gutter
    textLeft = left + markWidth
    textWidth = max 60 (width - textLeft - (if isCode then 16 else 4))

    shown = case writing of
      Just now -> Prose.composed base now.entry now.preedit
      Nothing -> case line.content of
        Prose tokens -> (Prose.proseRuns tone base tokens, 0)
        Code _ source -> ([(base, source)], 0)
        Figure _ -> ([(base, line.source)], 0)
        Voice _ -> ([(base, line.source)], 0)
        Grid _ _ -> ([(base, line.source)], 0)
        Divider -> ([], 0)
        Contents chapters -> ([(base, T.intercalate "\n" (map (.title) chapters))], 0)

    layout runs = do
      found <- Wrap.wrap Prose.measure textWidth runs
      let each = Prose.lineHeight base
          above = case line.kind of
            _ | isCode -> 16
            Title -> 18
            Subtitle -> 12
            _ -> 4
          below = if isCode then 16 else 4
      pure
        Sheet
          { rows = found
          , rowHeight = each
          , inset = textLeft
          , top = above
          , height = above + each * fromIntegral (length found) + below
          }

    highlights sheet now = concat <$> mapM (highlight sheet (Entry.range now)) (zip [0 ..] sheet.rows)

    highlight :: Sheet -> Range -> (Int, Row Ink) -> NanoUI [Rect]
    highlight sheet range (index, row)
      | range.start >= range.end || range.end <= row.start || range.start > row.stop = pure []
      | otherwise = do
          first <- Wrap.edgeOf Prose.measure row (max row.start range.start)
          final <- Wrap.edgeOf Prose.measure row (min row.stop range.end)
          let trailing = if range.end > row.stop then 6 else 0
              y = sheet.top + fromIntegral index * sheet.rowHeight
          pure [Rect (sheet.inset + first) y (final - first + trailing) sheet.rowHeight]

    caretIn :: Sheet -> Int -> NanoUI Rect
    caretIn sheet at = do
      let index = Wrap.rowOf sheet.rows at
          y = sheet.top + fromIntegral index * sheet.rowHeight
      x <- maybe (pure 0) (\row -> Wrap.edgeOf Prose.measure row at) (nth index sheet.rows)
      pure (Rect (sheet.inset + x) (y + 3) 2 (sheet.rowHeight - 6))

    offsetUnder (V2 x y) = do
      raw <- layout [(base, maybe line.source (\now -> now.entry.text) writing)]
      let index = max 0 (min (length raw.rows - 1) (floor ((y - raw.top) / raw.rowHeight)))
      maybe (pure 0) (\row -> Wrap.offsetAt Prose.measure row (x - raw.inset)) (nth index raw.rows)

    pressed sheet x link extending clicks offset
      | extending && not isWriting = [Say (ExtendTo line.key)]
      | x < left = [Say (if line.fold == Leaf then Select line.key else ToggleFold line.key)]
      | x < sheet.inset && line.kind `elem` [Task, Done] && not isCode = [Say (ToggleTask line.key)]
      | Just _ <- link = []
      | isWriting && clicks >= 3 = [Edit Entry.selectAll]
      | isWriting && clicks == 2 = [Edit (Entry.selectWord . Entry.move False (At offset))]
      | isWriting = [Edit (Entry.move extending (At offset))]
      | otherwise = [Say (Focus line.key offset)]

    linkAt :: Sheet -> V2 -> Maybe PageName
    linkAt sheet (V2 x y) = do
      row <- nth (floor ((y - sheet.top) / sheet.rowHeight)) sheet.rows
      let inside piece = x >= sheet.inset + piece.left && x < sheet.inset + piece.left + piece.width
      piece <- find inside row.pieces
      piece.mark.target

    pointer :: Sheet -> Rect -> V2 -> UiCursorKind
    pointer sheet (Rect x y _ _) (V2 px py)
      | px - x < sheet.inset - 2 = UiCursorPointer
      | Just _ <- linkAt sheet (V2 (px - x) (py - y)) = UiCursorPointer
      | otherwise = UiCursorText

    paint :: Sheet -> [Rect] -> Maybe Rect -> Rect -> CanvasM ()
    paint sheet marks bar (Rect x y w h) = do
      context <- drawContext
      let wash color amount = drawRoundedRect (Rect (x + left - 8) y (w - left + 8) h) 10 (withAlpha color amount)
          firstMiddle = y + sheet.top + sheet.rowHeight / 2
      forM_ (line.tint >>= Look.toneNamed) (\found -> wash found.color 0.16)
      when isCode $
        drawRoundedRect (Rect (x + left) (y + 3) (w - left) (h - 6)) 12 (withAlpha Look.deep 0.6)
      when line.selected (wash Look.accent 0.2)
      forM_ [1 .. line.level] $ \level ->
        let guide = x + gutter + fromIntegral (level - 1) * indentStep + 4
         in drawRect (Rect guide y 1 h) (withAlpha Look.text 0.12)
      handle context (V2 (x + left - 16) firstMiddle)
      when isDivider $ drawRect (Rect (x + left) (y + h / 2) (w - left) 1) (withAlpha Look.text 0.2)
      unless isCode $ kindMark (V2 (x + left) firstMiddle) h y
      forM_ language $ \name ->
        drawTextWith Prose.small (V2 (x + w - 14) (y + 18)) AlignEnd AlignMiddle name Look.muted
      forM_ marks $ \mark -> drawRect (shifted x y mark) (withAlpha Look.accent 0.28)
      when isEmptyWriting $
        drawTextWith
          base.font
          (V2 (x + sheet.inset) firstMiddle)
          AlignStart
          AlignMiddle
          hint
          (withAlpha Look.muted 0.6)
      Prose.drawRows (V2 (x + sheet.inset) (y + sheet.top)) sheet.rowHeight sheet.rows
      forM_ bar $ \rect -> drawRect (shifted x y rect) tone

    language = case line.content of
      Code name _ | not (T.null name) -> Just name
      _ -> Nothing

    hint = if isCode then "Seu código" else "Escreva, ou digite / para inserir"

    isEmptyWriting = case writing of
      Just now -> T.null now.entry.text && isNothing now.preedit
      Nothing -> False

    handle :: CustomDrawContext -> V2 -> CanvasM ()
    handle context (V2 cx cy) = case line.fold of
      Leaf -> when (cdcHovered context) $ drawCircle (V2 cx cy) 3 (withAlpha Look.muted 0.5)
      Collapsed -> do
        drawStrokeAA (V2 (cx - 2) (cy - 5)) (V2 (cx + 3) cy) 2 tone
        drawStrokeAA (V2 (cx + 3) cy) (V2 (cx - 2) (cy + 5)) 2 tone
      Expanded -> when (cdcHovered context) $ do
        drawStrokeAA (V2 (cx - 5) (cy - 2)) (V2 cx (cy + 3)) 2 Look.muted
        drawStrokeAA (V2 cx (cy + 3)) (V2 (cx + 5) (cy - 2)) 2 Look.muted

    kindMark :: V2 -> Float -> Float -> CanvasM ()
    kindMark (V2 markX markY) h y = case line.kind of
      Bullet -> drawCircle (V2 (markX + 6) markY) 3.5 tone
      Number digits ->
        drawTextWith
          (Prose.inkOf Paragraph).font
          (V2 markX markY)
          AlignStart
          AlignMiddle
          (shownAt line.nest digits)
          Look.text
      Toggle -> arrow (V2 (markX + 6) markY) (line.fold == Expanded)
      Quote -> stripe
      Callout -> stripe
      Task -> drawStrokeRoundedRect (Rect markX (markY - 10) 20 20) 7 2 Look.muted
      Done -> do
        drawRoundedRect (Rect markX (markY - 10) 20 20) 7 tone
        drawStrokeAA (V2 (markX + 5) markY) (V2 (markX + 9) (markY + 4)) 2.5 Look.ink
        drawStrokeAA (V2 (markX + 9) (markY + 4)) (V2 (markX + 15) (markY - 4)) 2.5 Look.ink
      _ -> pure ()
      where
        stripe = drawRoundedRect (Rect markX (y + 4) 4 (h - 8)) 2 tone

    arrow :: V2 -> Bool -> CanvasM ()
    arrow (V2 cx cy) isOpen
      | isOpen = do
          drawStrokeAA (V2 (cx - 5) (cy - 2)) (V2 cx (cy + 3)) 2 tone
          drawStrokeAA (V2 cx (cy + 3)) (V2 (cx + 5) (cy - 2)) 2 tone
      | otherwise = do
          drawStrokeAA (V2 (cx - 2) (cy - 5)) (V2 (cx + 3) cy) 2 tone
          drawStrokeAA (V2 (cx + 3) cy) (V2 (cx - 2) (cy + 5)) 2 tone

nth :: Int -> [a] -> Maybe a
nth index found
  | index < 0 = Nothing
  | otherwise = case drop index found of
      one : _ -> Just one
      [] -> Nothing

shifted :: Float -> Float -> Rect -> Rect
shifted x y (Rect left top width height) = Rect (x + left) (y + top) width height
