{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Native.Jni
  ( Env
  , Jni
  , Cache
  , newCache
  , runJni
  , Raw
  , Ref (..)
  , Java (..)
  , Object
  , JavaString
  , ByteArray
  , IntArray
  , FloatArray
  , Machine
  , type (<:)
  , Method (..)
  , Static (..)
  , New (..)
  , Field (..)
  , Constant (..)
  , Chars (..)
  , Arg
  , Result
  , Calls
  , call
  , static
  , new
  , get
  , set
  , constant
  , upcast
  , assume
  , nil
  , isNil
  , global
  , forget
  , framed
  , ints
  , floats
  , fromJava
  , bytes
  , machine
  , attached
  ) where

import Control.Exception (bracket, bracket_)
import Control.Monad (unless, when, zipWithM_)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Trans.Reader (ReaderT (..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal (create)
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int32, Int64)
import Data.Kind (Constraint, Type)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf16LE, encodeUtf16LE)
import Data.Word (Word8)
import Foreign.C.String (CString, withCString)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (withArray)
import Foreign.Ptr (FunPtr, Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (Storable, peek, peekElemOff, poke)
import GHC.TypeLits (ErrorMessage (..), TypeError)

data JNIEnv
data Opaque
data Member
data VM

type Env = Ptr JNIEnv
type Raw = Ptr Opaque
type JMember = Ptr Member
type Machine = Ptr VM

data Cache = Cache
  { classes :: IORef (Map String Raw)
  , members :: IORef (Map Site JMember)
  }

newCache :: IO Cache
newCache = Cache <$> newIORef Map.empty <*> newIORef Map.empty

data Link = Link
  { env :: Env
  , cache :: Cache
  }

newtype Jni a = Jni (ReaderT Link IO a)
  deriving newtype (Functor, Applicative, Monad, MonadIO)

runJni :: Cache -> Env -> Jni a -> IO a
runJni cache env (Jni action) = runReaderT action Link {env, cache}

withLink :: (Link -> IO a) -> Jni a
withLink = Jni . ReaderT

withEnv :: (Env -> IO a) -> Jni a
withEnv use = withLink (use . (.env))

newtype Ref c = Ref Raw
  deriving stock (Eq)

class Java c where
  type Super c :: Type
  type Super c = Object
  type Interfaces c :: [Type]
  type Interfaces c = '[]
  className :: String

data Object
data JavaString
data ByteArray
data IntArray
data FloatArray

instance Java Object where
  type Super Object = Object
  className = "java/lang/Object"

instance Java JavaString where
  className = "java/lang/String"

instance Java ByteArray where
  className = "[B"

instance Java IntArray where
  className = "[I"

instance Java FloatArray where
  className = "[F"

type family IsA c d :: Bool where
  IsA c c = 'True
  IsA Object d = 'False
  IsA c d = Or (Elem d (Interfaces c)) (IsA (Super c) d)

type family Elem x xs :: Bool where
  Elem x '[] = 'False
  Elem x (x ': rest) = 'True
  Elem x (y ': rest) = Elem x rest

type family Or a b :: Bool where
  Or 'True b = 'True
  Or a b = b

type family Holds (verdict :: Bool) c d :: Constraint where
  Holds 'True c d = ()
  Holds 'False c d = TypeError ('ShowType c ':<>: 'Text " is not a " ':<>: 'ShowType d)

type c <: d = Holds (IsA c d) c d

upcast :: forall d c. c <: d => Ref c -> Ref d
upcast (Ref raw) = Ref raw

assume :: Ref c -> Ref d
assume (Ref raw) = Ref raw

nil :: Ref c
nil = Ref nullPtr

isNil :: Ref c -> Bool
isNil (Ref raw) = raw == nullPtr

newtype Method c f = Method String

newtype Static c f = Static String

data New c f = New

newtype Field c t = Field String

newtype Constant c t = Constant String

newtype Chars = Chars Text

data Value = I Int32 | J Int64 | F Float | D Double | Z Bool | O Raw

class Arg a where
  descriptor :: String
  pass :: a -> Jni Value

instance Arg Int32 where
  descriptor = "I"
  pass = pure . I

instance Arg Int64 where
  descriptor = "J"
  pass = pure . J

instance Arg Float where
  descriptor = "F"
  pass = pure . F

instance Arg Double where
  descriptor = "D"
  pass = pure . D

instance Arg Bool where
  descriptor = "Z"
  pass = pure . Z

instance Java c => Arg (Ref c) where
  descriptor = typed @c
  pass (Ref raw) = pure (O raw)

instance Arg Text where
  descriptor = "Ljava/lang/String;"
  pass content = O <$> withEnv (rawString content)

instance Arg Chars where
  descriptor = "Ljava/lang/CharSequence;"
  pass (Chars content) = pass content

typed :: forall c. Java c => String
typed = case className @c of
  name@('[' : _) -> name
  name -> "L" <> name <> ";"

data Dispatch = OnObject | OnClass | Constructing
  deriving stock (Eq)

class Result r where
  answer :: String
  receive :: Dispatch -> Env -> Raw -> JMember -> Ptr () -> IO r

instance Result () where
  answer = "V"
  receive dispatch env target found args = do
    f <- slot env (if dispatch == OnObject then CallVoidMethodA else CallStaticVoidMethodA)
    callingVoid f env target found args

instance Result Int32 where
  answer = "I"
  receive dispatch env target found args = do
    f <- slot env (if dispatch == OnObject then CallIntMethodA else CallStaticIntMethodA)
    callingInt f env target found args

instance Result Float where
  answer = "F"
  receive dispatch env target found args = do
    f <- slot env (if dispatch == OnObject then CallFloatMethodA else CallStaticFloatMethodA)
    callingFloat f env target found args

instance Result Bool where
  answer = "Z"
  receive dispatch env target found args = do
    f <- slot env (if dispatch == OnObject then CallBooleanMethodA else CallStaticBooleanMethodA)
    (/= 0) <$> callingBool f env target found args

instance Java c => Result (Ref c) where
  answer = typed @c
  receive dispatch env target found args = do
    f <-
      slot
        env
        ( case dispatch of
            OnObject -> CallObjectMethodA
            OnClass -> CallStaticObjectMethodA
            Constructing -> NewObjectA
        )
    Ref <$> calling f env target found args

instance Result Text where
  answer = "Ljava/lang/String;"
  receive dispatch env target found args = do
    Ref raw <- receive @(Ref JavaString) dispatch env target found args
    rawText raw env

data Site = Site
  { finder :: Entry
  , owner :: String
  , name :: String
  , signature :: String
  }
  deriving stock (Eq, Ord)

class Calls f where
  parameters :: [String]
  returned :: String
  gather :: Dispatch -> Raw -> Site -> [Jni Value] -> f

instance (Arg a, Calls r) => Calls (a -> r) where
  parameters = descriptor @a : parameters @r
  returned = returned @r
  gather dispatch target site passed argument = gather dispatch target site (pass argument : passed)

instance Result r => Calls (Jni r) where
  parameters = []
  returned = answer @r
  gather dispatch target site passed = do
    owned <- classOf site.owner
    found <- memberOf site
    values <- sequence (reverse passed)
    withEnv $ \env -> do
      result <-
        arguments values (receive dispatch env (if dispatch == OnObject then target else owned) found)
      result <$ rescue env

call :: forall c d f. (Java d, c <: d, Calls f) => Ref c -> Method d f -> f
call (Ref target) (Method name) =
  gather OnObject target (Site GetMethodID (className @d) name (signatureOf @f (returned @f))) []

static :: forall c f. (Java c, Calls f) => Static c f -> f
static (Static name) =
  gather
    OnClass
    nullPtr
    (Site GetStaticMethodID (className @c) name (signatureOf @f (returned @f)))
    []

new :: forall c f. (Java c, Calls f) => New c f -> f
new New = gather Constructing nullPtr (Site GetMethodID (className @c) "<init>" (signatureOf @f "V")) []

signatureOf :: forall f. Calls f => String -> String
signatureOf ending = "(" <> concat (parameters @f) <> ")" <> ending

class Stored t where
  stored :: String
  getting :: Env -> Raw -> JMember -> IO t
  setting :: Env -> Raw -> JMember -> t -> IO ()

instance Stored Float where
  stored = "F"
  getting env target found = do
    f <- slot env GetFloatField
    getFloat f env target found
  setting env target found value = do
    f <- slot env SetFloatField
    setFloat f env target found value

instance Stored Int32 where
  stored = "I"
  getting env target found = do
    f <- slot env GetIntField
    getInt f env target found
  setting env target found value = do
    f <- slot env SetIntField
    setInt f env target found value

get :: forall c d t. (Java d, c <: d, Stored t) => Ref c -> Field d t -> Jni t
get (Ref target) (Field name) = do
  found <- memberOf (Site GetFieldID (className @d) name (stored @t))
  withEnv $ \env -> getting env target found

set :: forall c d t. (Java d, c <: d, Stored t) => Ref c -> Field d t -> t -> Jni ()
set (Ref target) (Field name) value = do
  found <- memberOf (Site GetFieldID (className @d) name (stored @t))
  withEnv $ \env -> setting env target found value

constant :: forall c t. (Java c, Java t) => Constant c t -> Jni (Ref t)
constant (Constant name) = do
  owner <- classOf (className @c)
  found <- memberOf (Site GetStaticFieldID (className @c) name (typed @t))
  withEnv $ \env -> do
    f <- slot env GetStaticObjectField
    got <- getStatic f env owner found
    Ref got <$ rescue env

global :: Ref c -> Jni (Ref c)
global (Ref local) = Ref <$> withEnv (rawGlobal local)

forget :: Ref c -> Jni ()
forget (Ref ref) = unless (ref == nullPtr) . withEnv $ \env -> do
  f <- slot env DeleteGlobalRef
  dropping f env ref

framed :: Jni a -> Jni a
framed action = withLink $ \link -> do
  push <- slot link.env PushLocalFrame
  pop <- slot link.env PopLocalFrame
  bracket_
    (frame push link.env 64)
    (onObject pop link.env nullPtr)
    (runJni link.cache link.env action)

ints :: [Int32] -> Jni (Ref IntArray)
ints = array NewIntArray SetIntArrayRegion

floats :: [Float] -> Jni (Ref FloatArray)
floats = array NewFloatArray SetFloatArrayRegion

array :: Storable a => Entry -> Entry -> [a] -> Jni (Ref b)
array making filling values = withEnv $ \env -> do
  make <- slot env making
  made <- newArray make env (fromIntegral count)
  load <- slot env filling
  withArray values $ \buffer -> regionOf load env made 0 (fromIntegral count) (castPtr buffer)
  pure (Ref made)
  where
    count = length values

fromJava :: Ref JavaString -> Jni Text
fromJava (Ref raw) = withEnv (rawText raw)

bytes :: Ref ByteArray -> Jni ByteString
bytes (Ref raw)
  | raw == nullPtr = pure BS.empty
  | otherwise = withEnv $ \env -> do
      measure <- slot env GetArrayLength
      count <- lengthOf measure env raw
      copy <- slot env GetByteArrayRegion
      create (fromIntegral count) (regionOf copy env raw 0 count . castPtr)

machine :: Jni Machine
machine = withEnv $ \env -> do
  f <- slot env GetJavaVM
  alloca $ \into -> machineOf f env into >> peek into

attached :: Machine -> (Env -> IO a) -> IO a
attached vm = bracket attach (const detach)
  where
    attach = do
      f <- invocation attachCurrentThread
      alloca $ \into -> attaching f vm into nullPtr >> peek into
    detach = invocation detachCurrentThread >>= \f -> detaching f vm
    invocation :: Int -> IO (FunPtr a)
    invocation index = do
      table <- peek (castPtr vm)
      peekElemOff table index

rawString :: Text -> Env -> IO Raw
rawString content env =
  unsafeUseAsCStringLen (encodeUtf16LE content) $ \(chars, bytes) -> do
    f <- slot env NewString
    newString f env (castPtr chars) (fromIntegral (bytes `div` 2))

rawText :: Raw -> Env -> IO Text
rawText raw env
  | raw == nullPtr = pure mempty
  | otherwise = do
      measure <- slot env GetStringLength
      count <- lengthOf measure env raw
      allocaBytes (2 * fromIntegral count) $ \into -> do
        f <- slot env GetStringRegion
        stringRegion f env raw 0 count into
        decodeUtf16LE <$> BS.packCStringLen (castPtr into, 2 * fromIntegral count)

rawGlobal :: Raw -> Env -> IO Raw
rawGlobal local env = do
  f <- slot env NewGlobalRef
  onObject f env local

rescue :: Env -> IO ()
rescue env = do
  f <- slot env ExceptionCheck
  pending <- check f env
  when (pending /= 0) $ do
    describe <- slot env ExceptionDescribe
    plain describe env
    clear <- slot env ExceptionClear
    plain clear env

classOf :: String -> Jni Raw
classOf name = cached (.classes) name $ \env -> do
  f <- slot env FindClass
  local <- withCString name (withName f env)
  rescue env
  rawGlobal local env

memberOf :: Site -> Jni JMember
memberOf site = do
  owned <- classOf site.owner
  cached (.members) site $ \env -> do
    f <- slot env site.finder
    found <- withCString site.name $ \name -> withCString site.signature (member f env owned name)
    found <$ rescue env

cached :: Ord k => (Cache -> IORef (Map k v)) -> k -> (Env -> IO v) -> Jni v
cached store key find = withLink $ \link -> do
  let known = store link.cache
  entries <- readIORef known
  case Map.lookup key entries of
    Just found -> pure found
    Nothing -> do
      found <- find link.env
      found <$ atomicModifyIORef' known (\latest -> (Map.insert key found latest, ()))

arguments :: [Value] -> (Ptr () -> IO a) -> IO a
arguments values use = allocaBytes (wordSize * length values) $ \buffer -> do
  zipWithM_ (\index -> store (buffer `plusPtr` (wordSize * index))) [0 ..] values
  use buffer
  where
    wordSize = 8
    store :: Ptr () -> Value -> IO ()
    store at = \case
      I value -> poke (castPtr at) value
      J value -> poke (castPtr at) value
      F value -> poke (castPtr at) value
      D value -> poke (castPtr at) value
      Z value -> poke (castPtr at) (if value then 1 else 0 :: Word8)
      O value -> poke (castPtr at) value

data Entry
  = FindClass
  | ExceptionDescribe
  | ExceptionClear
  | PushLocalFrame
  | PopLocalFrame
  | NewGlobalRef
  | DeleteGlobalRef
  | NewObjectA
  | GetMethodID
  | CallObjectMethodA
  | CallBooleanMethodA
  | CallIntMethodA
  | CallFloatMethodA
  | CallVoidMethodA
  | GetFieldID
  | GetIntField
  | GetFloatField
  | SetIntField
  | SetFloatField
  | GetStaticMethodID
  | CallStaticObjectMethodA
  | CallStaticBooleanMethodA
  | CallStaticIntMethodA
  | CallStaticFloatMethodA
  | CallStaticVoidMethodA
  | GetStaticFieldID
  | GetStaticObjectField
  | NewString
  | GetStringLength
  | GetArrayLength
  | NewIntArray
  | NewFloatArray
  | GetByteArrayRegion
  | SetIntArrayRegion
  | SetFloatArrayRegion
  | GetJavaVM
  | GetStringRegion
  | ExceptionCheck
  deriving stock (Eq, Ord)

position :: Entry -> Int
position = \case
  FindClass -> 6
  ExceptionDescribe -> 16
  ExceptionClear -> 17
  PushLocalFrame -> 19
  PopLocalFrame -> 20
  NewGlobalRef -> 21
  DeleteGlobalRef -> 22
  NewObjectA -> 30
  GetMethodID -> 33
  CallObjectMethodA -> 36
  CallBooleanMethodA -> 39
  CallIntMethodA -> 51
  CallFloatMethodA -> 57
  CallVoidMethodA -> 63
  GetFieldID -> 94
  GetIntField -> 100
  GetFloatField -> 102
  SetIntField -> 109
  SetFloatField -> 111
  GetStaticMethodID -> 113
  CallStaticObjectMethodA -> 116
  CallStaticBooleanMethodA -> 119
  CallStaticIntMethodA -> 131
  CallStaticFloatMethodA -> 137
  CallStaticVoidMethodA -> 143
  GetStaticFieldID -> 144
  GetStaticObjectField -> 145
  NewString -> 163
  GetStringLength -> 164
  GetArrayLength -> 171
  NewIntArray -> 179
  NewFloatArray -> 181
  GetByteArrayRegion -> 200
  SetIntArrayRegion -> 211
  SetFloatArrayRegion -> 213
  GetJavaVM -> 219
  GetStringRegion -> 220
  ExceptionCheck -> 228

attachCurrentThread, detachCurrentThread :: Int
attachCurrentThread = 4
detachCurrentThread = 5

slot :: Env -> Entry -> IO (FunPtr a)
slot env entry = do
  table <- peek (castPtr env)
  peekElemOff table (position entry)

type Access value result = Env -> Raw -> JMember -> value -> IO result

foreign import ccall "dynamic"
  withName :: FunPtr (Env -> CString -> IO Raw) -> Env -> CString -> IO Raw

foreign import ccall "dynamic"
  onObject :: FunPtr (Env -> Raw -> IO Raw) -> Env -> Raw -> IO Raw

foreign import ccall "dynamic"
  dropping :: FunPtr (Env -> Raw -> IO ()) -> Env -> Raw -> IO ()

foreign import ccall "dynamic"
  member
    :: FunPtr (Env -> Raw -> CString -> CString -> IO JMember)
    -> Env
    -> Raw
    -> CString
    -> CString
    -> IO JMember

foreign import ccall "dynamic"
  calling :: FunPtr (Access (Ptr ()) Raw) -> Access (Ptr ()) Raw

foreign import ccall "dynamic"
  callingInt :: FunPtr (Access (Ptr ()) Int32) -> Access (Ptr ()) Int32

foreign import ccall "dynamic"
  callingFloat :: FunPtr (Access (Ptr ()) Float) -> Access (Ptr ()) Float

foreign import ccall "dynamic"
  callingVoid :: FunPtr (Access (Ptr ()) ()) -> Access (Ptr ()) ()

foreign import ccall "dynamic"
  callingBool :: FunPtr (Access (Ptr ()) Word8) -> Access (Ptr ()) Word8

foreign import ccall "dynamic"
  newArray :: FunPtr (Env -> Int32 -> IO Raw) -> Env -> Int32 -> IO Raw

foreign import ccall "dynamic"
  regionOf
    :: FunPtr (Env -> Raw -> Int32 -> Int32 -> Ptr () -> IO ())
    -> Env
    -> Raw
    -> Int32
    -> Int32
    -> Ptr ()
    -> IO ()

foreign import ccall "dynamic"
  machineOf :: FunPtr (Env -> Ptr Machine -> IO Int32) -> Env -> Ptr Machine -> IO Int32

foreign import ccall "dynamic"
  attaching
    :: FunPtr (Machine -> Ptr Env -> Ptr () -> IO Int32) -> Machine -> Ptr Env -> Ptr () -> IO Int32

foreign import ccall "dynamic"
  detaching :: FunPtr (Machine -> IO Int32) -> Machine -> IO Int32

foreign import ccall "dynamic"
  getStatic :: FunPtr (Env -> Raw -> JMember -> IO Raw) -> Env -> Raw -> JMember -> IO Raw

foreign import ccall "dynamic"
  getFloat :: FunPtr (Env -> Raw -> JMember -> IO Float) -> Env -> Raw -> JMember -> IO Float

foreign import ccall "dynamic"
  setFloat :: FunPtr (Access Float ()) -> Access Float ()

foreign import ccall "dynamic"
  getInt :: FunPtr (Env -> Raw -> JMember -> IO Int32) -> Env -> Raw -> JMember -> IO Int32

foreign import ccall "dynamic"
  setInt :: FunPtr (Access Int32 ()) -> Access Int32 ()

foreign import ccall "dynamic"
  frame :: FunPtr (Env -> Int32 -> IO Int32) -> Env -> Int32 -> IO Int32

foreign import ccall "dynamic"
  newString :: FunPtr (Env -> Ptr Word8 -> Int32 -> IO Raw) -> Env -> Ptr Word8 -> Int32 -> IO Raw

foreign import ccall "dynamic"
  lengthOf :: FunPtr (Env -> Raw -> IO Int32) -> Env -> Raw -> IO Int32

foreign import ccall "dynamic"
  stringRegion
    :: FunPtr (Env -> Raw -> Int32 -> Int32 -> Ptr Word8 -> IO ())
    -> Env
    -> Raw
    -> Int32
    -> Int32
    -> Ptr Word8
    -> IO ()

foreign import ccall "dynamic"
  check :: FunPtr (Env -> IO Word8) -> Env -> IO Word8

foreign import ccall "dynamic"
  plain :: FunPtr (Env -> IO ()) -> Env -> IO ()
