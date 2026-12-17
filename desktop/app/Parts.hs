module Parts
  ( bare
  , paragraph
  , prose
  , proseRows
  , heightOf
  , Skin (..)
  , quiet
  , filled
  , button
  , buttonWide
  , iconButton
  , linkText
  , Outcome (..)
  , field
  , place
  , isOver
  , contained
  , covering
  , roundedOff
  , bear
  , swatches
  , scrim
  ) where

import App (App (..), Grip (..))
import App qualified
import Control.Monad (forM, forM_, void, when)
import Data.Foldable (for_)
import Data.IORef (readIORef, writeIORef)
import Data.List (find)
import Data.Maybe (catMaybes, isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Gallery (Picture (..))
import Icon (Icon, icon)
import Lainbit.Markup (Token (Plain))
import Lainbit.Notes (PageName)
import Lainbit.Wrap (Piece (..), Row (..))
import Lainbit.Wrap qualified as Wrap
import Look (Tone (..))
import Look qualified
import NanoUI
  ( AlignX (AlignStart)
  , AlignY (AlignMiddle)
  , CanvasConfig (..)
  , CanvasM
  , Color
  , CustomDrawContext (..)
  , FontWeight (..)
  , LayoutModifier
  , NanoUI
  , PointerMode (PointerPass)
  , Rect (Rect)
  , Response
  , Style (..)
  , TextInputConfig (..)
  , Theme (..)
  , UiCursorKind (UiCursorPointer)
  , V2 (V2)
  , canvas
  , canvasConfigured
  , colorTransparent
  , colorWhite
  , defaultCanvasConfig
  , defaultTextInputConfig
  , drawCircle
  , drawContext
  , drawImage
  , drawPathWith
  , drawRoundedRect
  , drawStrokeAA
  , drawStrokeCircle
  , drawTextWith
  , fixedWH
  , gap
  , isFocused
  , layersWith
  , pinAt
  , pointer
  , requestFocus
  , respClicked
  , respId
  , respRect
  , respSubmitted
  , rowWith
  , styled
  , textInputConfigured'
  , tight
  , tooltip
  , uiMousePos
  , withClip
  , withKey
  )
import NanoUI.Monad (liftIO, requestFrame)
import NanoUI.Path (FillRule (EvenOdd), Paint (Solid))
import NanoUI.Path qualified as Path
import Prose (Ink (..))
import Prose qualified

bare :: LayoutModifier
bare = gap 0 . tight

place :: Float -> Float -> Float -> Float -> LayoutModifier
place x y width height = pinAt x y . fixedWH width height . bare

heightOf :: Float -> Ink -> Text -> NanoUI Float
heightOf width ink source = do
  rows <- Wrap.wrap Prose.measure width [(ink, source)]
  pure (Prose.lineHeight ink * fromIntegral (length rows))

paragraph :: Float -> Ink -> Text -> NanoUI ()
paragraph width ink source = void $ prose width ink.color ink [Plain source]

prose :: Float -> Color -> Ink -> [Token] -> NanoUI (Maybe PageName)
prose width tone ink tokens = Wrap.wrap Prose.measure width (Prose.proseRuns tone ink tokens) >>= proseRows width ink

proseRows :: Float -> Ink -> [Row Ink] -> NanoUI (Maybe PageName)
proseRows width ink rows = do
  resp <-
    canvasConfigured
      defaultCanvasConfig
        { canvasLayout = fixedWH width (each * fromIntegral (length rows))
        , canvasCursor = if hasLinks then Just (\_ _ _ -> UiCursorPointer) else Nothing
        }
      (\(Rect x y _ _) -> Prose.drawRows (V2 x y) each rows)
  V2 mouseX mouseY <- uiMousePos
  let Rect x y _ _ = respRect resp
      under = take 1 (drop (floor ((mouseY - y) / each)) rows)
      inside piece = mouseX - x >= piece.left && mouseX - x < piece.left + piece.width
  pure
    ( if respClicked resp
        then listToMaybe under >>= find inside . (.pieces) >>= (.mark.target)
        else Nothing
    )
  where
    each = Prose.lineHeight ink
    hasLinks = any (any (isJust . (.mark.target)) . (.pieces)) rows

data Skin = Skin
  { fill :: Color
  , lit :: Color
  , ink :: Color
  , radius :: Float
  , tall :: Float
  , edge :: Float
  , size :: Float
  , weight :: FontWeight
  , centred :: Bool
  }
  deriving stock (Show, Eq)

quiet :: Color -> Color -> Skin
quiet ink lit =
  Skin
    { fill = colorTransparent
    , lit = lit
    , ink = ink
    , radius = 12
    , tall = 38
    , edge = 12
    , size = 15
    , weight = WeightMedium
    , centred = False
    }

filled :: Color -> Color -> Color -> Skin
filled fill lit ink =
  Skin
    { fill = fill
    , lit = lit
    , ink = ink
    , radius = 16
    , tall = 40
    , edge = 16
    , size = 15
    , weight = WeightSemiBold
    , centred = True
    }

button :: Skin -> Maybe Icon -> Text -> NanoUI Response
button skin drawing label = do
  letters <- Prose.measure (Prose.face skin.size skin.weight skin.ink) label
  buttonWide (skin.edge * 2 + letters + 1 + iconSpace drawing label) skin drawing label

iconSpace :: Maybe Icon -> Text -> Float
iconSpace drawing label
  | isJust drawing = if T.null label then 18 else 27
  | otherwise = 0

buttonWide :: Float -> Skin -> Maybe Icon -> Text -> NanoUI Response
buttonWide width skin drawing label = layersWith (fixedWH width skin.tall . bare) $ do
  shown <- Prose.fitted ink (width - skin.edge * 2 - space + 1) label
  letters <- Prose.measure ink shown
  let start = if skin.centred then (width - letters - space) / 2 else skin.edge
  resp <- canvasConfigured pressable $ \area@(Rect x y _ h) -> do
    context <- drawContext
    drawRoundedRect area skin.radius (if cdcHovered context then skin.lit else skin.fill)
    drawTextWith ink.font (V2 (x + start + space) (y + h / 2)) AlignStart AlignMiddle shown skin.ink
  for_ drawing (icon (place start ((skin.tall - 18) / 2) 18 18 . pointer PointerPass) skin.ink)
  pure resp
  where
    ink = Prose.face skin.size skin.weight skin.ink
    space = iconSpace drawing label
    pressable =
      defaultCanvasConfig
        { canvasLayout = fixedWH width skin.tall
        , canvasCursor = Just (\_ _ _ -> UiCursorPointer)
        }

iconButton :: Float -> Skin -> Icon -> Text -> NanoUI Response
iconButton width skin drawing title = do
  resp <- buttonWide width skin {centred = True, edge = 0} (Just drawing) ""
  tooltip resp title
  pure resp

linkText :: Ink -> Text -> NanoUI Bool
linkText ink source = do
  width <- Prose.measure ink source
  resp <-
    canvasConfigured
      defaultCanvasConfig
        { canvasLayout = fixedWH (width + 1) (Prose.lineHeight ink)
        , canvasCursor = Just (\_ _ _ -> UiCursorPointer)
        }
      $ \(Rect x y w h) -> do
        context <- drawContext
        drawTextWith ink.font (V2 x (y + h / 2)) AlignStart AlignMiddle source ink.color
        when (cdcHovered context) $
          drawStrokeAA (V2 x (y + h - 3)) (V2 (x + w) (y + h - 3)) 1.5 ink.color
  pure (respClicked resp)

data Outcome = Typing | Submitted | Dropped
  deriving stock (Show, Eq)

field :: App -> Color -> Text -> LayoutModifier -> NanoUI Outcome
field app ground placeholder shape = do
  resp <-
    styled plainInput $
      textInputConfigured'
        defaultTextInputConfig {ticPlaceholder = placeholder, ticLayout = shape}
        app.draft
  focused <- isFocused (respId resp)
  grip <- liftIO (readIORef app.grip)
  let dropped = not focused && grip == Holding
  when (focused && grip /= Holding) (liftIO (writeIORef app.grip Holding))
  when dropped (liftIO (writeIORef app.grip Released))
  when (not focused && grip == Reaching) (requestFocus (respId resp) >> requestFrame)
  pure $
    if respSubmitted resp
      then Submitted
      else if dropped then Dropped else Typing
  where
    plainInput theme =
      theme
        { themeInput = (themeInput theme) {styleBg = ground, styleHoverBg = ground, styleActiveBg = ground}
        }

isOver :: Response -> NanoUI Bool
isOver resp = do
  V2 mouseX mouseY <- uiMousePos
  let Rect x y w h = respRect resp
  pure (w > 0 && mouseX >= x && mouseX < x + w && mouseY >= y && mouseY < y + h)

contained :: Rect -> Maybe Picture -> CanvasM ()
contained (Rect x y w h) found = for_ found $ \picture -> do
  let scale = min (w / picture.width) (h / picture.height)
      width = picture.width * scale
      height = picture.height * scale
  drawImage (Rect (x + (w - width) / 2) (y + (h - height) / 2) width height) picture.image colorWhite

covering :: Rect -> Maybe Picture -> CanvasM ()
covering area@(Rect x y w h) found = for_ found $ \picture -> do
  let scale = max (w / picture.width) (h / picture.height)
      width = picture.width * scale
      height = picture.height * scale
  withClip area $
    drawImage (Rect (x + (w - width) / 2) (y + h - height) width height) picture.image colorWhite

roundedOff :: Rect -> Float -> Color -> CanvasM ()
roundedOff area radius color = drawPathWith EvenOdd (Path.rect area <> Path.roundedRect area radius) (Solid color)

bear :: V2 -> Float -> Color -> CanvasM ()
bear (V2 x y) size tone = do
  forM_ [-1, 1] $ \way -> drawCircle (V2 (x + way * size * 0.31) (y - size * 0.3)) (size * 0.17) tone
  drawPathWith
    EvenOdd
    (Path.ellipse (V2 x (y + size * 0.05)) (V2 (size * 0.46) (size * 0.4)))
    (Solid tone)
  forM_ [-1, 1] $ \way -> drawCircle (V2 (x + way * size * 0.17) y) (size * 0.055) Look.ink
  drawPathWith
    EvenOdd
    (Path.ellipse (V2 x (y + size * 0.15)) (V2 (size * 0.08) (size * 0.055)))
    (Solid Look.ink)

swatches :: Float -> Maybe Text -> NanoUI (Maybe (Maybe Text))
swatches size chosen = rowWith (gap 7 . tight) $ do
  found <- forM (Nothing : map Just Look.palette) $ \choice -> withKey (maybe "" fst choice) $ do
    resp <-
      canvasConfigured
        defaultCanvasConfig
          { canvasLayout = fixedWH size size
          , canvasCursor = Just (\_ _ _ -> UiCursorPointer)
          }
        $ \(Rect x y w h) -> do
          context <- drawContext
          let middle = V2 (x + w / 2) (y + h / 2)
              reach = w / 2 - (if cdcHovered context then 0 else 2)
          case choice of
            Just (_, tone) -> drawCircle middle reach tone.color
            Nothing -> do
              drawStrokeCircle middle reach 2 Look.muted
              drawStrokeAA (V2 (x + w * 0.28) (y + h * 0.72)) (V2 (x + w * 0.72) (y + h * 0.28)) 2 Look.muted
          when
            (fmap fst choice == chosen)
            (drawCircle middle (w * 0.16) (maybe Look.muted (const Look.ink) choice))
    pure (if respClicked resp then Just (fst <$> choice) else Nothing)
  pure (listToMaybe (catMaybes found))

scrim :: App -> Float -> Float -> Color -> NanoUI ()
scrim app width height shade = do
  resp <- canvas (place 0 0 width height) (\area -> drawRoundedRect area 0 shade)
  when (respClicked resp) (App.settle app)
