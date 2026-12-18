module Lainbit.View.Sound (Edit, mkSound) where

import Prelude

import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), isJust)
import Data.Monoid (guard)
import Data.Nullable (Nullable, null)
import Data.Number (fromString, isFinite)
import Data.String (length)
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Effect.Timer (clearInterval, setInterval)
import Lainbit.Dom (onEdit)
import Lainbit.Global (now)
import Lainbit.Language as Language
import Lainbit.Sound (Sound, State(..), hearKept, look, record, stop)
import Lainbit.View.Icon as Icon
import Lainbit.Words.Outliner (words)
import React.Basic (JSX, empty)
import React.Basic.DOM as R
import React.Basic.Events (handler_)
import React.Basic.Hooks (Component, component, readRef, readRefMaybe, useEffect, useRef, useState', writeRef, (/\))
import React.Basic.Hooks as React
import Web.DOM (Node)
import Web.HTML.HTMLMediaElement as Media

type Edit = { onCaption :: String -> Effect Unit, onRemove :: Effect Unit }

type Props = { sound :: Sound, edit :: Maybe Edit }

mkSound :: Component Props
mkSound = do
  player <- mkPlayer
  clock <- mkClock
  component "Sound" \{ sound, edit } -> React.do
    state /\ setState <- useState' Saving

    useEffect sound.source do
      launchAff_ (look sound.source >>= liftEffect <<< setState)
      forget <- hearKept sound.source setState
      pure (forget *> stop sound.source)

    let
      again = guard (isJust edit) $ R.button
        { type: "button"
        , className: "sound-again"
        , onClick: handler_ (launchAff_ (void (record sound.source)))
        , children: [ Icon.microphone, R.text words.sound.record ]
        }

      note text = R.p { className: "sound-note", children: [ R.text text ] }

    pure $ R.figure
      { className: "sound"
      , contentEditable: false
      , children:
          [ case state of
              Asking -> R.div { className: "sound-bar", children: [ note words.sound.asking ] }
              Recording since -> R.div
                { className: "sound-bar is-recording"
                , children:
                    [ R.button { type: "button", className: "sound-main", title: words.sound.stop, onClick: handler_ (stop sound.source), children: [ Icon.stop ] }
                    , R.span { className: "sound-live", children: [ R.text words.sound.recording ] }
                    , clock since
                    ]
                }
              Saving -> R.div { className: "sound-bar", children: [ note words.sound.saving ] }
              Ready { url, isKept } -> React.fragment
                [ player url
                , if isKept then empty else note words.sound.unkept
                ]
              Refused -> R.div { className: "sound-bar", children: [ note words.sound.refused, again ] }
              Gone -> R.div { className: "sound-bar", children: [ note words.sound.missing, again ] }
          , case edit of
              Just { onCaption, onRemove } -> R.div
                { className: "sound-foot"
                , children:
                    [ R.input
                        { className: "sound-caption"
                        , type: "text"
                        , value: sound.caption
                        , placeholder: words.sound.caption
                        , onChange: onEdit \typed -> onCaption typed.value
                        }
                    , R.button { type: "button", className: "sound-drop", title: words.sound.remove, onClick: handler_ onRemove, children: [ Icon.trash ] }
                    ]
                }
              Nothing | sound.caption == "" -> empty
              Nothing -> R.figcaption { className: "sound-caption", children: [ R.text sound.caption ] }
          ]
      }

mkClock :: Component Number
mkClock = component "SoundClock" \since -> React.do
  passed /\ setPassed <- useState' 0.0

  useEffect since do
    timer <- setInterval 250 do
      at <- now
      setPassed ((at - since) / 1000.0)
    pure (clearInterval timer)

  pure (time passed)

mkPlayer :: Component String
mkPlayer = component "SoundPlayer" \url -> React.do
  audio <- useRef (null :: Nullable Node)
  isMeasuring <- useRef false
  isPlaying /\ setPlaying <- useState' false
  at /\ setAt <- useState' 0.0
  total /\ setTotal <- useState' 0.0
  speed /\ setSpeed <- useState' 1.0

  let
    withAudio effect = readRefMaybe audio >>= \node -> for_ (node >>= Media.fromNode) effect

    measure = withAudio \media -> do
      found <- Media.duration media
      measuring <- readRef isMeasuring
      if isFinite found then do
        setTotal found
        when measuring do
          writeRef isMeasuring false
          Media.setCurrentTime 0.0 media
      else unless measuring do
        writeRef isMeasuring true
        Media.setCurrentTime 1.0e101 media

    follow = withAudio \media -> do
      measuring <- readRef isMeasuring
      unless measuring (Media.currentTime media >>= setAt)

    toggle = withAudio \media -> if isPlaying then Media.pause media else Media.play media

    quicken = withAudio \media -> do
      let next = if speed >= 2.0 then 1.0 else speed + 0.5
      Media.setPlaybackRate next media
      setSpeed next

    seek wanted = for_ (fromString wanted) \spot -> withAudio \media -> do
      Media.setCurrentTime spot media
      setAt spot

  pure $ R.div
    { className: "sound-bar"
    , children:
        [ R.audio
            { ref: audio
            , src: url
            , preload: "metadata"
            , onLoadedMetadata: handler_ measure
            , onDurationChange: handler_ measure
            , onTimeUpdate: handler_ follow
            , onPlay: handler_ (setPlaying true)
            , onPause: handler_ (setPlaying false)
            , onEnded: handler_ (setPlaying false)
            }
        , R.button
            { type: "button"
            , className: "sound-main"
            , title: if isPlaying then words.sound.pause else words.sound.play
            , onClick: handler_ toggle
            , children: [ if isPlaying then Icon.pause else Icon.play ]
            }
        , R.input
            { className: "sound-track"
            , type: "range"
            , title: words.sound.position
            , min: "0"
            , max: show total
            , step: "0.1"
            , value: show (min at total)
            , onChange: onEdit (seek <<< _.value)
            }
        , time (if at > 0.0 then at else total)
        , R.button
            { type: "button"
            , className: "sound-speed"
            , title: words.sound.speed
            , onClick: handler_ quicken
            , children: [ R.text (Language.decimal speed <> "x") ]
            }
        ]
    }

time :: Number -> JSX
time seconds = R.span { className: "sound-time", children: [ R.text (show (whole / 60) <> ":" <> padded (show (whole `mod` 60))) ] }
  where
  whole = Int.floor seconds
  padded digits = if length digits < 2 then "0" <> digits else digits
