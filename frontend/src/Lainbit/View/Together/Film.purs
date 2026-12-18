module Lainbit.View.Together.Film (Film, mkFilm) where

import Prelude

import Data.Foldable (for_)
import Data.Nullable (Nullable, null)
import Lainbit.Together.Media (Stream)
import Lainbit.Together.Media as Media
import React.Basic (element)
import React.Basic.DOM as R
import React.Basic.Hooks (Component, UnsafeReference(..), memo', reactComponent, readRefMaybe, useEffect, useRef)
import React.Basic.Hooks as React
import Unsafe.Reference (unsafeRefEq)
import Web.DOM.Node (Node)

type Film = { stream :: Stream, isMine :: Boolean }

mkFilm :: Component Film
mkFilm = map element $ memo' isSame $ reactComponent "TogetherFilm" \{ stream, isMine } -> React.do
  node <- useRef (null :: Nullable Node)

  useEffect (UnsafeReference stream) do
    found <- readRefMaybe node
    for_ found (Media.attach stream)
    pure (pure unit)

  pure $ R.video { ref: node, className: if isMine then "together-film is-mine" else "together-film", muted: true, autoPlay: true, playsInline: true }
  where
  isSame old new = old.isMine == new.isMine && unsafeRefEq old.stream new.stream
