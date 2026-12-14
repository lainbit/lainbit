module Main (main) where

import App (newApp)
import Control.Exception (finally)
import Control.Monad (unless)
import Data.Maybe (fromMaybe)
import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding, utf8)
import Gallery (openGallery)
import Look qualified
import NanoUI (Size (Size), WindowSettings (..), defaultWindowSettings)
import NanoUI.Backend.Sdl (NanoUIFont (FontSearch), SdlOptions (..), defaultSdlOptions, runSdlApp)
import Paths_lainbit_desktop (getDataFileName)
import Session qualified
import Shell (shell)
import System.Directory (XdgDirectory (XdgData), getXdgDirectory)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  setLocaleEncoding utf8
  setFileSystemEncoding utf8

  standard <- getXdgDirectory XdgData "lainbit"
  folder <- fromMaybe standard <$> lookupEnv "LAINBIT_DATA"
  session <- Session.start folder
  gallery <- openGallery =<< maybe (getDataFileName "assets") pure =<< lookupEnv "LAINBIT_ASSETS"
  app <- newApp session gallery

  let options =
        defaultSdlOptions
          { sdlWindowSettings =
              defaultWindowSettings
                { wsTitle = "lainbit"
                , wsSize = Size 1180 800
                , wsMinSize = Just (Size 420 420)
                }
          , sdlAppTheme = Just (Look.themeWith (Look.shadesOf Look.background))
          , sdlAppFontSize = 16
          , sdlAppFont = FontSearch ["Onest", "Figtree", "Inter"]
          , sdlAppMonoFont = FontSearch ["JetBrains Mono", "Fira Code", "DejaVu Sans Mono"]
          }
  runSdlApp options (shell app) `finally` saveBeforeLeaving session

saveBeforeLeaving :: Session.Session -> IO ()
saveBeforeLeaving session = do
  saved <- Session.flush session
  unless saved (hPutStrLn stderr "the last changes could not be saved")
