module Main (main) where

import Control.Monad (unless, void)
import Data.Maybe (fromMaybe)
import Data.Text.IO qualified as T
import Lainbit.Curriculum (curriculum)
import Lainbit.Roadmap (validate)
import Lainbit.Server (application)
import Lainbit.Store (loadProgress, openStore)
import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding, utf8)
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setBeforeMainLoop, setHost, setPort)
import System.Environment (lookupEnv)
import System.Exit (die, exitFailure)
import Text.Read (readMaybe)

main :: IO ()
main = do
  setLocaleEncoding utf8
  setFileSystemEncoding utf8

  let problems = validate curriculum
  unless (null problems) $ mapM_ T.putStrLn problems >> exitFailure

  folder <- fromMaybe "data" <$> lookupEnv "LAINBIT_DATA"
  static <- fromMaybe "frontend/public" <$> lookupEnv "LAINBIT_STATIC"
  port <- maybe (pure 4747) parsePort =<< lookupEnv "PORT"

  store <- openStore folder
  void (loadProgress store)

  let settings =
        setHost "127.0.0.1"
          . setPort port
          . setBeforeMainLoop (putStrLn ("lainbit running at http://localhost:" <> show port))
          $ defaultSettings
  runSettings settings (application store static)

parsePort :: String -> IO Int
parsePort s = maybe (die ("invalid PORT: " <> s)) pure (readMaybe s)
