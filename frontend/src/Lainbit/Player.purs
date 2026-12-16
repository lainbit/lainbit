module Lainbit.Player (Handlers, mount, toggle, skip, visit) where

import Prelude

import Data.Argonaut.Core (Json, stringify, toNumber, toObject, toString)
import Data.Argonaut.Encode (encodeJson)
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (hush)
import Data.Foldable (for_, traverse_)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.String (joinWith)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Timer (clearInterval, setInterval)
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object (Object)
import Foreign.Object as Object
import Lainbit.Language as Language
import Data.FoldableWithIndex (forWithIndex_)
import Lainbit.Dom.Element (appendTo, create, remove, setText, withId)
import Lainbit.Dom.Event (handling, onTarget, pressOf, prevent, stop)
import Web.DOM (Element)
import Web.DOM.Element as Element
import Web.HTML (window)
import Web.HTML.Location as Location
import Web.HTML.Window as Window
import Lainbit.Route (encodeSegment, setHash)
import React.Basic.Events (EventHandler)

type Handlers =
  { onTick :: Int -> Effect Unit
  , onPlaying :: Boolean -> Effect Unit
  , onEnded :: Effect Unit
  , onFailed :: Boolean -> Effect Unit
  , onLeave :: Int -> Effect Unit
  }

type Player =
  { frame :: Element
  , video :: String
  , seconds :: Ref Int
  , state :: Ref State
  , onTick :: Int -> Effect Unit
  }

data State = Waiting | Ended | Playing | Paused | Buffering

derive instance Eq State

active :: Ref (Maybe Player)
active = unsafePerformEffect (Ref.new Nothing)

awaited :: Ref (Maybe { video :: String, seconds :: Int })
awaited = unsafePerformEffect (Ref.new Nothing)

mount :: String -> { video :: String, title :: String, start :: Int } -> Handlers -> Effect (Effect Unit)
mount id lesson handlers = do
  wanted <- Ref.read awaited
  Ref.write Nothing awaited
  let
    start = case wanted of
      Just spot | spot.video == lesson.video -> spot.seconds
      _ -> lesson.start
  frame <- frameFor lesson start
  seconds <- Ref.new start
  state <- Ref.new Waiting
  greeting <- Ref.new Nothing
  let
    player = { frame, video: lesson.video, seconds, state, onTick: handlers.onTick }
    rest = Ref.read greeting >>= traverse_ clearInterval

    greet = do
      post frame (encodeJson { event: "listening", id: 1, channel: "widget" })
      send player "addEventListener" [ encodeJson "onError" ]

  stopListening <- onMessageFrom youtube frame \message ->
    for_ (jsonParser message # hush >>= toObject) \content -> do
      rest
      if (Object.lookup "event" content >>= toString) == Just "onError" then handlers.onFailed (isBlocked content)
      else for_ (Object.lookup "info" content >>= toObject) (follow player handlers)
  void $ onTarget "load" (Element.toEventTarget frame) \_ -> do
    rest
    greet
    timer <- setInterval 500 greet
    Ref.write (Just timer) greeting
  withId id \place -> do
    setText "" place
    appendTo place frame
  Ref.write (Just player) active
  pure do
    rest
    stopListening
    remove frame
    Ref.write Nothing active
    last <- Ref.read state
    at <- Ref.read seconds
    handlers.onLeave (if last == Ended then 0 else at)

frameFor :: { video :: String, title :: String, start :: Int } -> Int -> Effect Element
frameFor { video, title } start = do
  site <- window >>= Window.location >>= Location.origin
  isActive <- isActivated
  frame <- create "iframe"
  let
    options =
      [ "enablejsapi=1"
      , "autoplay=" <> if isActive then "1" else "0"
      , "start=" <> show start
      , "rel=0"
      , "playsinline=1"
      , "hl=" <> Language.tag
      , "origin=" <> encodeSegment site
      ]
  forWithIndex_ (attributes options) \name value -> Element.setAttribute name value frame
  pure frame
  where
  attributes options = Object.fromFoldable
    [ Tuple "title" title
    , Tuple "allow" "autoplay; encrypted-media; fullscreen; picture-in-picture"
    , Tuple "allowfullscreen" ""
    , Tuple "referrerpolicy" "strict-origin-when-cross-origin"
    , Tuple "src" (youtube <> "/embed/" <> encodeSegment video <> "?" <> joinWith "&" options)
    ]

isBlocked :: Object Json -> Boolean
isBlocked content = maybeElem (Object.lookup "info" content >>= toNumber >>= Int.fromNumber)
  where
  maybeElem code = Array.any (\blocked -> code == Just blocked) [ 100, 101, 150, 153 ]

follow :: Player -> Handlers -> Object Json -> Effect Unit
follow player handlers info = do
  for_ (Object.lookup "currentTime" info >>= toNumber) \time -> do
    before <- Ref.read player.seconds
    let at = Int.floor time
    when (at /= before) do
      Ref.write at player.seconds
      handlers.onTick at
  for_ (Object.lookup "playerState" info >>= toNumber <#> stateFrom) \next -> do
    before <- Ref.read player.state
    when (next /= before) do
      Ref.write next player.state
      case next of
        Playing -> handlers.onPlaying true
        Paused -> handlers.onPlaying false
        Ended -> handlers.onPlaying false *> handlers.onEnded
        _ -> pure unit

stateFrom :: Number -> State
stateFrom = case _ of
  0.0 -> Ended
  1.0 -> Playing
  2.0 -> Paused
  3.0 -> Buffering
  _ -> Waiting

toggle :: Effect Unit
toggle = withActive \player -> do
  state <- Ref.read player.state
  send player (if state == Playing || state == Buffering then "pauseVideo" else "playVideo") []

skip :: Int -> Effect Unit
skip distance = withActive \player -> do
  at <- Ref.read player.seconds
  seek player (at + distance)

visit :: String -> Int -> EventHandler
visit video seconds = handling \event -> do
  stop event
  { command, shift } <- pressOf event
  unless (command || shift) do
    prevent event
    Ref.read active >>= case _ of
      Just player | player.video == video -> do
        seek player seconds
        send player "playVideo" []
      _ -> do
        Ref.write (Just { video, seconds }) awaited
        setHash ("#/aula/" <> encodeSegment video)

withActive :: (Player -> Effect Unit) -> Effect Unit
withActive effect = Ref.read active >>= traverse_ effect

seek :: Player -> Int -> Effect Unit
seek player wanted = do
  let at = max 0 wanted
  Ref.write at player.seconds
  send player "seekTo" [ encodeJson at, encodeJson true ]
  player.onTick at

send :: Player -> String -> Array Json -> Effect Unit
send player func args = post player.frame (encodeJson (Object.fromFoldable [ Tuple "event" (encodeJson "command"), Tuple "func" (encodeJson func), Tuple "args" (encodeJson args) ]))

post :: Element -> Json -> Effect Unit
post frame message = postTo youtube frame (stringify message)

foreign import isActivated :: Effect Boolean

foreign import onMessageFrom :: String -> Element -> (String -> Effect Unit) -> Effect (Effect Unit)

foreign import postTo :: String -> Element -> String -> Effect Unit

youtube :: String
youtube = "https://www.youtube-nocookie.com"
