module Lainbit.Editor.Block
  ( Content(..)
  , contentOf
  , isWidget
  ) where

import Prelude
import Prim hiding (Row)

import Control.Alt ((<|>))
import Data.Maybe (Maybe(..), fromMaybe)
import Lainbit.Code.Snippet (Snippet)
import Lainbit.Code.Snippet as Code
import Lainbit.Format as Format
import Lainbit.Formula as Formula
import Lainbit.Outline (Row)
import Lainbit.Picture (Picture)
import Lainbit.Picture as Picture
import Lainbit.Sound (Sound)
import Lainbit.Sound as Sound
import Lainbit.Table (Table)
import Lainbit.Table as Table

data Content
  = CodeBlock Snippet
  | TableBlock Table
  | SoundBlock Sound
  | PictureBlock Picture
  | Equation String
  | Prose

contentOf :: Row -> Content
contentOf row = fromMaybe Prose
  $ (CodeBlock <$> Code.fromText row.text)
      <|> (TableBlock <$> Table.fromText row.text)
      <|> (SoundBlock <$> Sound.fromText row.text)
      <|> (PictureBlock <$> Picture.fromText row.text)
      <|> (Equation <$> equationOf row)

equationOf :: Row -> Maybe String
equationOf row
  | Format.kindOf row.text == Format.Text = Formula.blockOf row.text
  | otherwise = Nothing

isWidget :: Row -> Boolean
isWidget row = case contentOf row of
  CodeBlock _ -> true
  TableBlock _ -> true
  SoundBlock _ -> true
  PictureBlock _ -> true
  Equation _ -> false
  Prose -> false
