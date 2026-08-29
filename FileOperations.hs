module FileOperations where

import Data.Csv (FromRecord, ToRecord, encode, decode, HasHeader (NoHeader))
import qualified Data.ByteString.Lazy as BS
import System.Directory (createDirectoryIfMissing, doesFileExist, getHomeDirectory)
import System.FilePath (takeDirectory, (</>))
import Data.Vector (toList)

programName :: String
programName = "myFitnessApp"

dataFilePath :: String -> IO FilePath
dataFilePath filename = do
  home <- getHomeDirectory
  pure $ home </> ".local" </> "share" </> programName </> filename ++ ".csv"

readItems :: FromRecord a => FilePath -> IO [a]
readItems path = do
  exists <- doesFileExist path
  if exists then do
    rows <- BS.readFile path
    case decode NoHeader rows of
      Left msg -> putStr msg >> pure []
      Right vector -> pure $ toList vector
  else
    pure []
      
appendItem :: ToRecord a => FilePath -> a -> IO ()
appendItem path item = createDirectoryIfMissing True (takeDirectory path) >> (BS.appendFile path $ encode [item])
