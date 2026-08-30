module TimeUtils where

import Options.Applicative (Parser, Alternative((<|>)), flag', long, help, option, auto, metavar, eitherReader)
import Data.Time (getCurrentTime, parseTimeM, defaultTimeLocale, utctDay, addDays, LocalTime, formatTime)
import Data.Time.Calendar.OrdinalDate (Day, sundayStartWeek, fromSundayStartWeek, toOrdinalDate)
import Data.Csv (FromField(..), ToField(..))
import Data.ByteString.Char8 (pack, unpack)

data Timespan
  = Today
  | Yesterday
  | PastDay Int
  | Date Day
  | PastWeek
  | PastDays Int
  | Since Day
  | CurrentWeek
  | Between Day Day

timespanToDateRange :: Timespan -> IO (Day, Day)
timespanToDateRange Today               = (\d -> (d, d)) <$> today
timespanToDateRange Yesterday           = (\d -> (d, d)) . addDays (-1) <$> today
timespanToDateRange (PastDay daysAgo)   = (\d -> (d, d)) . addDays (fromIntegral (-daysAgo)) <$> today
timespanToDateRange (Date day)          = pure (day, day)
timespanToDateRange PastWeek            = (\d -> (addDays (-6) d, d)) <$> today
timespanToDateRange (PastDays daysAgo)  = (\d -> (addDays (fromIntegral (-daysAgo)) d, d)) <$> today
timespanToDateRange (Since day)         = (\d -> (day, d)) <$> today
timespanToDateRange CurrentWeek         = (\d -> (d, addDays 6 d)) . (\d -> (fromSundayStartWeek (fst . toOrdinalDate $ d) . fst . sundayStartWeek $ d) 0) <$> today
timespanToDateRange (Between day1 day2) = pure (day1, day2)

dayReader :: String -> Either String Day
dayReader input =
  case parseTimeM True defaultTimeLocale "%d.%m.%y" input of
    Nothing  -> Left "date must have the format DD.MM.YY"
    Just day -> Right day

today :: IO Day
today = utctDay <$> getCurrentTime

showTimespanParser :: Parser Timespan
showTimespanParser =
      flag' Today
        ( long "today"
       <> help "Show today's meals"
        )

  <|> flag' Yesterday
        ( long "yesterday"
       <> help "Show yesterday's meals"
        )

  <|> (PastDay <$> option auto
        ( long "pastday"
       <> metavar "N"
       <> help "Show meals from day N days ago"
        ))

  <|> (Date <$> option (eitherReader dayReader)
        ( long "date"
       <> metavar "DD.MM.YY"
       <> help "Show meals for a specific date"
        ))

  <|> flag' PastWeek
        ( long "pastweek"
       <> help "Show meals from the past week"
        )

  <|> (PastDays <$> option auto
        ( long "pastdays"
       <> metavar "N"
       <> help "Show meals from the past N days"
        ))

  <|> (Since <$> option (eitherReader dayReader) 
        ( long "since"
       <> metavar "DD.MM.YY"
       <> help "Show meals since DD.MM.YY"
        ))

  <|> flag' CurrentWeek
        ( long "currentweek"
       <> help "Show meals from the current week"
        )

  <|> (Between
        <$> option (eitherReader dayReader)
              ( long "from"
             <> metavar "DD.MM.YY"
             <> help "Beginning of the date range"
              )
        <*> option (eitherReader dayReader)
              ( long "to"
             <> metavar "DD.MM.YY"
             <> help "End of the date range"
              )
        )

instance FromField LocalTime where
  parseField raw = case parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q" $ unpack raw of
    Just t  -> pure t
    Nothing -> fail "Invalid LocalTime"

instance ToField LocalTime where
  toField = pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q"
