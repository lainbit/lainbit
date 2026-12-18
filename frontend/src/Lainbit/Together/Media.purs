module Lainbit.Together.Media
  ( Stream
  , Recorder
  , Outgoing
  , Incoming
  , askCamera
  , askScreen
  , askVoice
  , attach
  , canCapture
  , canRecord
  , enlarge
  , finish
  , mix
  , onEnded
  , pictureOf
  , play
  , record
  , stop
  , watch
  ) where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Nullable (Nullable)
import Effect (Effect)
import Effect.Aff (Aff)
import Web.DOM.Node (Node)
import Web.File.Blob (Blob)

foreign import data Stream :: Type

foreign import data Recorder :: Type

type Outgoing = { voice :: Nullable Stream, screen :: Nullable Stream, camera :: Nullable Stream }

type Incoming = { voice :: Stream, sound :: Stream, picture :: Stream, camera :: Stream }

foreign import canCapture :: Boolean

foreign import canRecord :: Boolean

foreign import askVoiceImpl :: Effect (Promise Stream)

foreign import askCameraImpl :: Effect (Promise Stream)

foreign import askScreenImpl :: Effect (Promise Stream)

foreign import stop :: Stream -> Effect Unit

foreign import onEnded :: Stream -> Effect Unit -> Effect Unit

foreign import pictureOf :: Stream -> Stream

foreign import play :: Stream -> Effect (Effect Unit)

foreign import watch :: Stream -> (Boolean -> Effect Unit) -> Effect (Effect Unit)

foreign import attach :: Stream -> Node -> Effect Unit

foreign import enlarge :: Node -> Effect Unit

foreign import mix :: Array Stream -> Recorder -> Effect Unit

foreign import record :: Array Stream -> Array Stream -> Effect Recorder

foreign import finishImpl :: Recorder -> Effect (Promise Blob)

askVoice :: Aff Stream
askVoice = toAffE askVoiceImpl

askCamera :: Aff Stream
askCamera = toAffE askCameraImpl

askScreen :: Aff Stream
askScreen = toAffE askScreenImpl

finish :: Recorder -> Aff Blob
finish = toAffE <<< finishImpl
