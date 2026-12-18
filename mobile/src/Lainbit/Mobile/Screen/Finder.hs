module Lainbit.Mobile.Screen.Finder
  ( finder
  ) where

import Data.Maybe (listToMaybe, maybeToList)
import Data.Text qualified as T
import Lainbit.Mobile.Finder
import Lainbit.Mobile.Look
import Lainbit.Mobile.Model
import Lainbit.Mobile.Pieces (covering, veil)
import Lainbit.Mobile.Tokens
import Native.Runtime (Window (..))
import Native.View

finder :: Model -> [View Msg]
finder model =
  [ veil 0.78
  , column
      [ keyed "finder"
      , wide
      , place Start Start
      , margin (covering + model.window.down * 0.12) 16 (covering + 16) 16
      , corner radius.sheet
      , fill raised
      ]
      ( field
          ( [ keyed "query"
            , wide
            , padding 22 28 22 28
            , ink foreground
            , tint accent
            , leading 32
            , hint "Buscar ou criar página"
            , caret 0 0
            , onType search
            ]
              <> display 600 24
          )
          model.query
          : [ label
                ( [ keyed "notice"
                  , ink muted
                  , margin 0 28 12 28
                  ]
                    <> body 500 14
                    <> [leading 20]
                )
                problem
            | problem <- maybeToList model.notice
            ]
            <> [ scroll
                   [keyed "results", grow]
                   ( column
                       [ keyed "found"
                       , padding 0 0 12 0
                       ]
                       (zipWith choiceRow [0 ..] offered)
                   )
               ]
      )
  ]
  where
    offered = choices model
    search typed _
      | "\n" `T.isInfixOf` typed = maybe (Search model.query) (.msg) (listToMaybe offered)
      | otherwise = Search typed
    choiceRow :: Int -> Found -> View Msg
    choiceRow index choice =
      row
        ( [ keyed (number index)
          , margin 0 12 0 12
          , padding 11 16 11 16
          , gap 10
          , corner radius.tag
          , onTap choice.msg
          ]
            <> [fill (faded foreground 0.09) | index == 0]
        )
        ( label
            ( [ keyed "label"
              , grow
              , single
              , ink foreground
              ]
                <> body 400 14.5
                <> [leading 19.6]
            )
            choice.label
            : [ label
                  ( [ keyed "hint"
                    , single
                    , limit 250
                    , ink muted
                    ]
                      <> body 400 12.5
                      <> [leading 16.9]
                  )
                  choice.hint
              | not (T.null choice.hint)
              ]
        )
