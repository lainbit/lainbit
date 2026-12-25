module Lainbit.Mobile.Android () where

import Control.Exception (SomeException, catch, displayException)
import Control.Monad (void)
import Data.Int (Int32)
import Data.Word (Word8)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (nullPtr)
import Foreign.StablePtr
  ( StablePtr
  , castPtrToStablePtr
  , castStablePtrToPtr
  , deRefStablePtr
  , freeStablePtr
  , newStablePtr
  )
import Lainbit.Mobile.Trail (trail)
import Native.Android (Env, JObject, JString, Session)
import Native.Android qualified as Android

type Handle = StablePtr Session

foreign export ccall "Java_lainbit_MainActivity_start"
  start :: Env -> JObject -> JString -> IO Handle

foreign export ccall "Java_lainbit_MainActivity_stop"
  stop :: Env -> JObject -> Handle -> IO ()

foreign export ccall "Java_lainbit_MainActivity_tap"
  tap
    :: Env -> JObject -> Handle -> Int32 -> Int32 -> Float -> Float -> Float -> Float -> IO ()

foreign export ccall "Java_lainbit_MainActivity_typed"
  typed :: Env -> JObject -> Handle -> Int32 -> JString -> Int32 -> IO ()

foreign export ccall "Java_lainbit_MainActivity_selected"
  selected :: Env -> JObject -> Handle -> Int32 -> Int32 -> Int32 -> IO ()

foreign export ccall "Java_lainbit_MainActivity_erased"
  erased :: Env -> JObject -> Handle -> Int32 -> IO ()

foreign export ccall "Java_lainbit_MainActivity_back"
  back :: Env -> JObject -> Handle -> IO Word8

foreign export ccall "Java_lainbit_MainActivity_inset"
  inset :: Env -> JObject -> Handle -> Int32 -> Int32 -> Int32 -> Int32 -> IO ()

foreign export ccall "Java_lainbit_MainActivity_laid"
  laid :: Env -> JObject -> Handle -> Int32 -> Int32 -> Int32 -> IO ()

foreign export ccall "Java_lainbit_MainActivity_followed"
  followed :: Env -> JObject -> Handle -> Int32 -> Int32 -> Int32 -> IO ()

foreign export ccall "Java_lainbit_MainActivity_chosen"
  chosen :: Env -> JObject -> Handle -> JString -> IO ()

foreign export ccall "Java_lainbit_MainActivity_permitted"
  permitted :: Env -> JObject -> Handle -> Word8 -> IO ()

foreign export ccall "Java_lainbit_MainActivity_dragged"
  dragged :: Env -> JObject -> Handle -> Int32 -> Int32 -> IO ()

foreign export ccall "Java_lainbit_MainActivity_pointed"
  pointed :: Env -> JObject -> Handle -> Int32 -> JString -> IO ()

foreign export ccall "Java_lainbit_MainActivity_hidden"
  hidden :: Env -> JObject -> Handle -> IO ()

foreign export ccall "Java_lainbit_MainActivity_wake"
  wake :: Env -> JObject -> Handle -> IO ()

foreign export ccall "Java_lainbit_MainActivity_resize"
  resize :: Env -> JObject -> Handle -> IO ()

foreign import ccall unsafe "__android_log_write"
  logWrite :: CInt -> CString -> CString -> IO CInt

start :: Env -> JObject -> JString -> IO Handle
start env this folder =
  guarded noSession (Android.open env this folder trail >>= newStablePtr)

stop :: Env -> JObject -> Handle -> IO ()
stop env _ handle = do
  during () handle (Android.close env)
  freeStablePtr handle

tap
  :: Env -> JObject -> Handle -> Int32 -> Int32 -> Float -> Float -> Float -> Float -> IO ()
tap env _ handle view offset x y inwardX inwardY =
  during () handle $ \session -> Android.tapped env session view offset (x, y) (inwardX, inwardY)

typed :: Env -> JObject -> Handle -> Int32 -> JString -> Int32 -> IO ()
typed env _ handle view content caret =
  during () handle $ \session -> Android.typed env session view content caret

selected :: Env -> JObject -> Handle -> Int32 -> Int32 -> Int32 -> IO ()
selected env _ handle view from to =
  during () handle $ \session -> Android.selected env session view from to

erased :: Env -> JObject -> Handle -> Int32 -> IO ()
erased env _ handle view = during () handle $ \session -> Android.erased env session view

back :: Env -> JObject -> Handle -> IO Word8
back env _ handle = fromIntegral . fromEnum <$> during False handle (Android.back env)

inset :: Env -> JObject -> Handle -> Int32 -> Int32 -> Int32 -> Int32 -> IO ()
inset env _ handle left top right bottom =
  during () handle $ \session -> Android.barsChanged env session left top right bottom

laid :: Env -> JObject -> Handle -> Int32 -> Int32 -> Int32 -> IO ()
laid env _ handle view width height =
  during () handle $ \session -> Android.laidOut env session view width height

followed :: Env -> JObject -> Handle -> Int32 -> Int32 -> Int32 -> IO ()
followed env _ handle view seconds phase =
  during () handle $ \session -> Android.followed env session view seconds phase

chosen :: Env -> JObject -> Handle -> JString -> IO ()
chosen env _ handle address = during () handle $ \session -> Android.chosen env session address

permitted :: Env -> JObject -> Handle -> Word8 -> IO ()
permitted env _ handle isAllowed =
  during () handle $ \session -> Android.permitted env session (isAllowed /= 0)

dragged :: Env -> JObject -> Handle -> Int32 -> Int32 -> IO ()
dragged env _ handle view position =
  during () handle $ \session -> Android.dragged env session view position

pointed :: Env -> JObject -> Handle -> Int32 -> JString -> IO ()
pointed env _ handle view name =
  during () handle $ \session -> Android.pointed env session view name

hidden :: Env -> JObject -> Handle -> IO ()
hidden env _ handle = during () handle (Android.hidden env)

wake :: Env -> JObject -> Handle -> IO ()
wake env _ handle = during () handle (Android.woken env)

resize :: Env -> JObject -> Handle -> IO ()
resize env _ handle = during () handle (Android.configured env)

noSession :: Handle
noSession = castPtrToStablePtr nullPtr

during :: a -> Handle -> (Session -> IO a) -> IO a
during fallback handle action
  | castStablePtrToPtr handle == nullPtr = pure fallback
  | otherwise = guarded fallback (deRefStablePtr handle >>= action)

guarded :: a -> IO a -> IO a
guarded fallback action =
  action `catch` \(problem :: SomeException) -> fallback <$ logError (displayException problem)

logError :: String -> IO ()
logError message =
  withCString "lainbit" $ \tag -> withCString message $ \content -> void (logWrite priority tag content)
  where
    priority = 6
