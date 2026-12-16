module Lainbit.Dom.Viewport (Visible, visible, onChange, onLeaveView) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_, sequence_)
import Data.Maybe (Maybe(..), maybe)
import Data.Traversable (sequence)
import Effect (Effect)
import Effect.Uncurried (mkEffectFn1)
import Lainbit.Browser (Thing, find, get, make, page, run, thing)
import Lainbit.Dom.Element (viewport)
import Lainbit.Dom.Event (onTarget)
import Unsafe.Coerce (unsafeCoerce)
import Web.DOM (Element)

type Visible = { top :: Number, left :: Number, width :: Number, height :: Number }

visible :: Effect Visible
visible = find "visualViewport" page >>= case _ of
  Nothing -> viewport <#> \{ width, height } -> { top: 0.0, left: 0.0, width, height }
  Just view -> { top: _, left: _, width: _, height: _ } <$> get "offsetTop" view <*> get "offsetLeft" view <*> get "width" view <*> get "height" view

onChange :: Effect Unit -> Effect (Effect Unit)
onChange effect = do
  view :: Maybe Thing <- find "visualViewport" page
  stops <- sequence (maybe [] (\area -> [ onTarget "resize" (unsafeCoerce area) (const effect), onTarget "scroll" (unsafeCoerce area) (const effect) ]) view)
  pure (sequence_ stops)

onLeaveView :: Element -> Effect Unit -> Effect (Effect Unit)
onLeaveView element effect = do
  sight <- make "IntersectionObserver"
    [ thing $ mkEffectFn1 \entries -> for_ (Array.last entries) \entry -> do
        isSeen <- get "isIntersecting" entry
        unless isSeen effect
    ]
  run "observe" [ thing element ] sight
  pure (run "disconnect" [] sight)
