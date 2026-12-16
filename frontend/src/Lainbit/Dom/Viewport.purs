module Lainbit.Dom.Viewport (Visible, visible, onChange, onLeaveView) where

import Prelude

import Data.Foldable (sequence_)
import Data.Maybe (Maybe(..), maybe)
import Data.Traversable (sequence)
import Effect (Effect)
import Data.Nullable (Nullable, toMaybe)
import Lainbit.Dom.Element (viewport)
import Lainbit.Dom.Event (onTarget)
import Unsafe.Coerce (unsafeCoerce)
import Web.DOM (Element)

type Visible = { top :: Number, left :: Number, width :: Number, height :: Number }

foreign import data Visual :: Type

foreign import visualImpl :: Effect (Nullable Visual)

foreign import offsetTop :: Visual -> Effect Number

foreign import offsetLeft :: Visual -> Effect Number

foreign import width :: Visual -> Effect Number

foreign import height :: Visual -> Effect Number

foreign import onLeaveView :: Element -> Effect Unit -> Effect (Effect Unit)

visual :: Effect (Maybe Visual)
visual = toMaybe <$> visualImpl

visible :: Effect Visible
visible = visual >>= case _ of
  Nothing -> viewport <#> \size -> { top: 0.0, left: 0.0, width: size.width, height: size.height }
  Just view -> { top: _, left: _, width: _, height: _ } <$> offsetTop view <*> offsetLeft view <*> width view <*> height view

onChange :: Effect Unit -> Effect (Effect Unit)
onChange effect = do
  view <- visual
  stops <- sequence (maybe [] (\area -> [ onTarget "resize" (unsafeCoerce area) (const effect), onTarget "scroll" (unsafeCoerce area) (const effect) ]) view)
  pure (sequence_ stops)
