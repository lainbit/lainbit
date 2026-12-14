module Icon
  ( Icon
  , icon
  , check
  , search
  , bold
  , code
  , task
  , card
  , formula
  , link
  , outdent
  , indent
  , undo
  , redo
  , close
  , chevron
  , panel
  , plus
  , pencil
  , more
  , sliders
  , copy
  , trash
  , up
  , down
  , pin
  , play
  , heart
  ) where

import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import NanoUI (Color, LayoutModifier, NanoUI, Svg, fontColor, parseSvg, svgIconWith)

newtype Icon = Icon (Either String Svg)

icon :: LayoutModifier -> Color -> Icon -> NanoUI ()
icon shape color (Icon drawing) = for_ drawing (svgIconWith (shape . fontColor color))

drawn :: Text -> [Text] -> Icon
drawn fill paths = Icon (parseSvg (encodeUtf8 (opening <> foldMap path paths <> "</svg>")))
  where
    opening =
      "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 24 24' fill='"
        <> fill
        <> "' stroke='currentColor' stroke-width='2.2' stroke-linecap='round' stroke-linejoin='round'>"
    path d = "<path d='" <> d <> "'/>"

check
  , search
  , bold
  , code
  , task
  , card
  , formula
  , link
  , outdent
  , indent
  , undo
  , redo
  , close
  , chevron
  , panel
  , plus
  , pencil
  , more
  , sliders
  , copy
  , trash
  , up
  , down
  , pin
  , play
  , heart
    :: Icon
check = drawn "none" ["M5 12.5l4.5 4.5L19 7.5"]
search = drawn "none" ["M11 4a7 7 0 1 0 0 14a7 7 0 0 0 0 -14z", "M16 16l5 5"]
bold = drawn "none" ["M7 5h6a3.5 3.5 0 0 1 0 7H7z", "M7 12h7a3.5 3.5 0 0 1 0 7H7z"]
code = drawn "none" ["M8 7l-5 5 5 5", "M16 7l5 5-5 5"]
task =
  drawn
    "none"
    ["M5 4h14a1 1 0 0 1 1 1v14a1 1 0 0 1 -1 1H5a1 1 0 0 1 -1 -1V5a1 1 0 0 1 1 -1z", "M8 12l3 3 5-6"]
card = drawn "none" ["M4 8h12v12H4z", "M8 8V4h12v12h-4"]
formula = drawn "none" ["M17 5H7l6 7-6 7h10"]
link =
  drawn
    "none"
    ["M10 14a4 4 0 0 0 6 0l3-3a4 4 0 0 0 -6 -6l-1 1", "M14 10a4 4 0 0 0 -6 0l-3 3a4 4 0 0 0 6 6l1-1"]
outdent = drawn "none" ["M4 5h16", "M11 12h9", "M4 19h16", "M7 9l-3 3 3 3"]
indent = drawn "none" ["M4 5h16", "M11 12h9", "M4 19h16", "M4 9l3 3-3 3"]
undo = drawn "none" ["M8 5L4 9l4 4", "M4 9h10a5 5 0 0 1 0 10h-4"]
redo = drawn "none" ["M16 5l4 4-4 4", "M20 9H10a5 5 0 0 0 0 10h4"]
close = drawn "none" ["M6 6l12 12", "M18 6L6 18"]
chevron = drawn "none" ["M9 6l6 6-6 6"]
panel = drawn "none" ["M4 5h16v14H4z", "M10 5v14"]
plus = drawn "none" ["M12 5v14", "M5 12h14"]
pencil = drawn "none" ["M4 20l1-5L16 4l4 4L9 19z", "M13.5 6.5l4 4"]
more = drawn "none" ["M5 12h.01", "M12 12h.01", "M19 12h.01"]
sliders = drawn "none" ["M4 7h10", "M18 7h2", "M16 5v4", "M4 17h2", "M10 17h10", "M8 15v4"]
copy = drawn "none" ["M9 9h11v11H9z", "M5 15H4V4h11v1"]
trash = drawn "none" ["M4 7h16", "M9 7V4h6v3", "M6 7l1 13h10l1-13"]
up = drawn "none" ["M12 19V5", "M6 11l6-6 6 6"]
down = drawn "none" ["M12 5v14", "M6 13l6 6 6-6"]
pin = drawn "currentColor" ["M9 4h6l-1 7 4 3H6l4-3z", "M12 14v6"]
play = drawn "currentColor" ["M8 5l11 7-11 7z"]
heart =
  drawn
    "currentColor"
    ["M12 20C5 15 3 12 3 8.5a4.5 4.5 0 0 1 9 -1a4.5 4.5 0 0 1 9 1c0 3.5-2 6.5-9 11.5z"]
