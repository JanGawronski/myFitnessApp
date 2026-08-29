module Main where

import Options.Applicative (Parser, Completer, Alternative((<|>)), argument, eitherReader, mkCompleter, execParser, str, metavar, completer, completeWith, optional, flag', long, help, option, auto, hsubparser, command, info, progDesc, helper, fullDesc, (<**>))
import Data.List (isPrefixOf)
import Data.Maybe (catMaybes, fromMaybe)
import System.Exit (exitSuccess, exitFailure)
import Data.Time (getCurrentTime, LocalTime(..), parseTimeM, defaultTimeLocale, utctDay, addDays)
import Data.Time.Calendar.OrdinalDate (Day, sundayStartWeek, fromSundayStartWeek, toOrdinalDate)
import Food
import Portion
import Meal
import ExtendedMeal    

completeName :: String -> IO [String]
completeName prefix = filter (prefix `isPrefixOf`) . map foodName <$> foods

nameCompleter :: Completer
nameCompleter = mkCompleter completeName

data Command
  = Add String Portion Int Int Int
  | Types
  | Log String Portion
  | Show Timespan

addParser :: Parser Command
addParser =
  Add
    <$> argument str
          ( metavar "NAME"
          )
    <*> argument
          (eitherReader portionReader)
          ( metavar "PORTION"
          <> completeWith
               [ "1"
               , "50g"
               , "100g"
               , "150g"
               , "200g"
               , "1kg"
               ]
          )
    <*> argument auto
          ( metavar "PROTEIN"
          )
    <*> argument auto
          ( metavar "CARBS"
          )
    <*> argument auto
          ( metavar "FATS"
          )

logParser :: Parser Command
logParser =
  Log
    <$> argument str
          ( metavar "NAME"
          <> completer nameCompleter
          )
    <*> argument
          (eitherReader portionReader)
          ( metavar "PORTION"
          <> completeWith
               [ "1"
               , "2"
               , "10"
               , "50g"
               , "100g"
               , "150g"
               , "200g"
               , "1kg"
               ]
          )

showParser :: Parser Command
showParser = Show . fromMaybe Today <$> optional showTimespanParser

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


dayReader :: String -> Either String Day
dayReader input =
  case parseTimeM True defaultTimeLocale "%d.%m.%y" input of
    Nothing  -> Left "date must have the format DD.MM.YY"
    Just day -> Right day

commandParser :: Parser Command
commandParser =
  hsubparser
    ( command "add"
        (info addParser
          (progDesc "Add a food"))
   <> command "types"
        (info (pure Types)
          (progDesc "Show types of food"))
        
   <> command "log"
        (info logParser
          (progDesc "Log a meal"))

   <> command "show"
        (info showParser
          (progDesc "Show summary"))
    )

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
  deriving (Show, Read)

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

today :: IO Day
today = utctDay <$> getCurrentTime
                            
runCommand :: Command -> IO (Either CommandError ())
runCommand commands =
  case commands of
    Add food portion protein carbs fats -> do
      foodItems <- foods
      result <- addFood $ Food (nextFoodId foodItems) food portion protein carbs fats
      case result of
        Left (FoodAlreadyExists foodname) -> do
          putStrLn $ foodname ++ " already exists."
          pure $ Left Error
        Right () -> pure $ Right ()

    Types -> do
      foodItems <- foods
      putStr $ showFoods foodItems
      pure $ Right ()

    Log food portion -> do
      mealResult <- mealFrom food portion
      case mealResult of
        Left (FoodDoesNotExists foodname) -> do
          putStrLn $ foodname ++ " doesn't exists. Add it using add subcommand."
          pure $ Left Error
        Left (WrongPortionKind correctPortion) -> do
          putStrLn $ "Wrong portion kind. " ++ food ++ " has portion defined as " ++ show correctPortion
          pure $ Left Error
        Right meal -> do
          logMeal meal
          pure $ Right ()

    Show timespan -> do
      foodItems <- foods

      (start, end) <- timespanToDateRange timespan
      
      extendedMeals <- filter (\(ExtendedMeal _ _ _ _ _ _ (LocalTime day _)) -> day >= start && day <= end) . catMaybes . map (flip extendedMealMaybe $ foodItems) <$> meals

      putStrLn . unlines . map show $ extendedMeals

      putStrLn . (\(p, c ,f) -> (show $ calories p c f) ++ "kcal " ++ show p ++ "g protein " ++ show c ++ "g carbs " ++ show f ++ "g fat" ) . sumMacros $ extendedMeals
      
      pure $ Right ()

data CommandError
  = Error
  deriving (Show, Eq)

main :: IO ()
main = do
  commands <- execParser $
    info
    (commandParser <**> helper)
    (fullDesc <> progDesc "Food and meal tracker")

  result <- runCommand commands

  case result of
    Left Error -> exitFailure
    Right ()   -> exitSuccess
