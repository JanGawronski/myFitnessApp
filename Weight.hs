{-# LANGUAGE DeriveAnyClass #-}

module Weight where

import Data.Csv (FromRecord, ToRecord, FromField(..), ToField(..))
import Options.Applicative (Completer, Parser, mkCompleter, argument, metavar, completer, optional, auto) 
import GHC.Generics (Generic)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.ByteString.Char8 (pack, unpack)
import Data.Time (LocalTime(..), parseTimeM, defaultTimeLocale, formatTime, utcToLocalTime, getCurrentTimeZone, getCurrentTime)
import FileOperations
import CommandUtils
import TimeUtils
import ShowUtils

data Weight = Weight
  { date :: LocalTime
  , value :: Double
  } deriving (Generic, FromRecord, ToRecord)

weightValue :: Weight -> Double
weightValue (Weight _ value) = value

showWeight :: [Weight] -> String
showWeight weightItems = renderTable [AlignRight, AlignRight] ["Date", "Weight"]
    [ [ show day
      , show value ++ "kg"
      ] | (Weight (LocalTime day _) value) <- weightItems
    ]

instance FromField LocalTime where
  parseField raw = case parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q" $ unpack raw of
    Just t  -> pure t
    Nothing -> fail "Invalid LocalTime"

instance ToField LocalTime where
  toField = pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q"
    
getCurrentLocalTime :: IO LocalTime
getCurrentLocalTime = utcToLocalTime <$> getCurrentTimeZone <*> getCurrentTime

weightFilePath :: IO FilePath
weightFilePath = dataFilePath "weight"

weights :: IO [Weight]
weights = weightFilePath >>= readItems

logWeight :: Weight -> IO ()
logWeight weight = weightFilePath >>= flip appendItem weight

completeWeight :: String -> IO [String]
completeWeight prefix = filter (prefix `isPrefixOf`) . map (show . weightValue) . take 1 . reverse <$> weights

weightCompleter :: Completer
weightCompleter = mkCompleter completeWeight 

logWeightParser :: Parser Command
logWeightParser =
  LogWeight
    <$> argument auto
          ( metavar "VALUE"
          <> completer weightCompleter
          )

logWeightHandler :: Double -> IO (Either CommandError ())
logWeightHandler value = do
  localTime <- getCurrentLocalTime
  logWeight $ Weight localTime value
  pure $ Right ()

showWeightParser :: Parser Command
showWeightParser = ShowWeight . fromMaybe PastWeek <$> optional showTimespanParser

showWeightHandler :: Timespan -> IO (Either CommandError ())
showWeightHandler timespan = do
      (start, end) <- timespanToDateRange timespan
      weightItems <- filter (\(Weight (LocalTime day _) _) -> day >= start && day <= end) <$> weights
      putStrLn $ showWeight weightItems
      pure $ Right ()
