module Lainbit.View.PageMark (pageMark, pageTone) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import Lainbit.Look as Look
import Lainbit.Properties as Properties
import Lainbit.Types (PageInfo, Topic)
import React.Basic (JSX, empty)
import React.Basic.DOM as R

pageMark :: Array Topic -> PageInfo -> JSX
pageMark topics page = R.span
  { className: "page-mark " <> pageTone topics page <> (if icon == Nothing then "" else " has-icon")
  , children: [ maybe empty R.text icon ]
  }
  where
  icon = Properties.lookup Properties.Icon page.properties

pageTone :: Array Topic -> PageInfo -> String
pageTone topics page = (Look.page (Array.find (\t -> t.title == page.name) topics) page.name page.properties).tone
