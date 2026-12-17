module Gallery
  ( Gallery
  , Picture (..)
  , openGallery
  , picture
  , artFile
  , landFile
  , thumbFile
  , friendFile
  ) where

import Codec.Picture qualified as JP
import Control.Concurrent (forkIO)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (void, when)
import Data.ByteString (ByteString)
import Data.ByteString.Internal qualified as BSI
import Data.Either (fromRight)
import Data.Foldable (for_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector.Storable qualified as VS
import NanoUI (ImageId, NanoUI, askWake, freshImageId, registerImageRgba, releaseImageRgba)
import NanoUI.Monad (liftIO)
import System.FilePath ((</>))

data Gallery = Gallery
  { folder :: FilePath
  , frames :: IORef (Map Text Frame)
  , landscapes :: IORef [Text]
  }

data Frame
  = Loading
  | Missing
  | Decoded Int Int ByteString
  | Hung Picture

data Picture = Picture
  { image :: ImageId
  , width :: Float
  , height :: Float
  }
  deriving stock (Show, Eq)

openGallery :: FilePath -> IO Gallery
openGallery folder = Gallery folder <$> newIORef Map.empty <*> newIORef []

artFile, landFile, thumbFile, friendFile :: Text -> Text
artFile name = "art-" <> name <> ".png"
landFile name = "land-" <> name <> ".jpg"
thumbFile name = "thumb-" <> name <> ".jpg"
friendFile name = name <> "-friend.png"

picture :: Gallery -> Text -> NanoUI (Maybe Picture)
picture gallery name = do
  frames <- liftIO (readIORef gallery.frames)
  case Map.lookup name frames of
    Just (Hung hung) -> pure (Just hung)
    Just (Decoded width height pixels) -> hang gallery name width height pixels
    Just _ -> pure Nothing
    Nothing -> do
      wake <- askWake
      liftIO $ do
        put gallery name Loading
        void . forkIO $ do
          decoded <- decode (gallery.folder </> T.unpack name)
          put gallery name decoded
          wake
      pure Nothing

hang :: Gallery -> Text -> Int -> Int -> ByteString -> NanoUI (Maybe Picture)
hang gallery name width height pixels = do
  when (width > 2000) (makeRoom gallery name)
  image <- freshImageId
  accepted <- registerImageRgba image width height pixels
  let hung = Picture image (fromIntegral width) (fromIntegral height)
  liftIO (put gallery name (if accepted then Hung hung else Missing))
  pure (if accepted then Just hung else Nothing)

makeRoom :: Gallery -> Text -> NanoUI ()
makeRoom gallery name = do
  known <- liftIO (readIORef gallery.landscapes)
  let (kept, dropped) = splitAt 3 (filter (/= name) known)
  liftIO (writeIORef gallery.landscapes (name : kept))
  frames <- liftIO (readIORef gallery.frames)
  for_ dropped $ \old -> do
    for_ (Map.lookup old frames) $ \case
      Hung hung -> releaseImageRgba hung.image
      _ -> pure ()
    liftIO (atomicModifyIORef' gallery.frames (\current -> (Map.delete old current, ())))

put :: Gallery -> Text -> Frame -> IO ()
put gallery name frame = atomicModifyIORef' gallery.frames (\frames -> (Map.insert name frame frames, ()))

decode :: FilePath -> IO Frame
decode path = do
  result <- try @SomeException $ do
    found <- JP.readImage path
    case found of
      Left _ -> pure Missing
      Right dynamic -> do
        let rgba = JP.convertRGBA8 dynamic
            (pointer, size) = VS.unsafeToForeignPtr0 (JP.imageData rgba)
        pixels <- evaluate (BSI.fromForeignPtr0 pointer size)
        pure (Decoded (JP.imageWidth rgba) (JP.imageHeight rgba) pixels)
  pure (fromRight Missing result)
