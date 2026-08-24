{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Main where

import Data.Aeson (FromJSON, ToJSON, decode, encode)
import GHC.Generics (Generic)
import Options.Applicative
import Data.List (isPrefixOf, find)
import Text.Read (readMaybe)
import qualified Data.ByteString.Lazy as B
import Data.ByteString.Internal (c2w)
import Data.Maybe (catMaybes, fromMaybe)
import System.Directory (createDirectoryIfMissing, doesFileExist, getHomeDirectory)
import System.FilePath (takeDirectory, (</>))
import System.Exit (exitSuccess, exitFailure)
import Data.Time (getCurrentTime, getCurrentTimeZone, utcToLocalTime, LocalTime(..), parseTimeM, defaultTimeLocale, utctDay, addDays)
import Data.Time.LocalTime (TimeOfDay(..))
import Data.Time.Calendar.OrdinalDate (Day, sundayStartWeek, fromSundayStartWeek, toOrdinalDate)

data Food = Food
  { name :: String 
  , portion :: Portion
  , protein :: Int
  , carbs :: Int
  , fats :: Int
  } deriving (Show, Eq, Generic, FromJSON, ToJSON)

foodName :: Food -> String
foodName food = food.name

data Portion
  = Units Double
  | Grams Int
  deriving (Eq, Generic, FromJSON, ToJSON)

instance Show Portion where
  show :: Portion -> String
  show (Units units) = show units
  show (Grams grams) = show grams ++ "g"

portionsRatio :: Portion -> Portion -> Maybe Double
portionsRatio (Units u1) (Units u2) = Just $ u1 / u2
portionsRatio (Grams g1) (Grams g2) = Just $ fromIntegral g1 / fromIntegral g2
portionsRatio _  _ = Nothing

multiplyPortion :: Portion -> Double -> Portion
multiplyPortion (Units u) ratio = Units $ u * ratio
multiplyPortion (Grams g) ratio = Grams . round $ fromIntegral g * ratio

data Meal = Meal
  { name :: String
  , portionRatio :: Double
  , date :: LocalTime
  } deriving (Show, Eq, Generic, FromJSON, ToJSON)

mealFrom :: String -> Portion -> IO (Either CreateMealError Meal)
mealFrom name portion = do
  foodItems <- foods
  case find ((==name) . foodName) foodItems of
    Just food -> case portionsRatio portion food.portion of
      Just ratio -> do
        localTime <- getCurrentLocalTime
        pure . Right $ Meal name ratio localTime
      Nothing -> pure . Left $ WrongPortionKind food.portion
    Nothing -> pure . Left $ FoodDoesNotExists name
  
data CreateMealError
  = FoodDoesNotExists String
  | WrongPortionKind Portion
  deriving (Show, Eq)

getCurrentLocalTime :: IO LocalTime
getCurrentLocalTime = do
  utcTime <- getCurrentTime
  timeZone <- getCurrentTimeZone
  pure $ utcToLocalTime timeZone utcTime

programName :: String
programName = "myFitnessApp"

dataFilePath :: String -> IO FilePath
dataFilePath filename = do
  home <- getHomeDirectory
  pure $ home </> ".local" </> "share" </> programName </> filename

readItems :: FromJSON a => FilePath -> IO [a]
readItems path = do
  exists <- doesFileExist path

  if exists then do
    rows <- B.readFile path
    pure . catMaybes . map decode $ B.split (c2w '\n') rows
  else
    pure []
      
appendItem :: ToJSON a => FilePath -> a -> IO ()
appendItem path item = do
  createDirectoryIfMissing True (takeDirectory path)
  B.appendFile path (encode item <> B.singleton (c2w '\n'))

foodFilePath :: IO FilePath
foodFilePath = dataFilePath "foods"

foods :: IO [Food]
foods = foodFilePath >>= readItems

addFood :: Food -> IO (Either AddFoodError ())
addFood food = do
  foodItems <- foods
  if (all (\item -> item.name /= food.name) foodItems) then do
    path <- foodFilePath
    appendItem path food
    pure $ Right ()
  else
    pure $ Left $ FoodAlreadyExists food.name
   
data AddFoodError
  = FoodAlreadyExists String
  deriving (Show, Eq)

mealFilePath :: IO FilePath
mealFilePath = dataFilePath "meals"

meals :: IO [Meal]
meals = mealFilePath >>= readItems

logMeal :: Meal -> IO ()
logMeal meal = do
  path <- mealFilePath
  appendItem path meal

data ExtendedMeal = ExtendedMeal
  { name :: String
  , portion :: Portion
  , protein :: Int
  , carbs :: Int
  , fats :: Int
  , date :: LocalTime
  } deriving (Eq)

instance Show ExtendedMeal where
  show :: ExtendedMeal -> String
  show (ExtendedMeal name portion p c f (LocalTime _ (TimeOfDay hour minute _))) =
    show hour ++ ":" ++ show minute ++ ": " ++
    name ++ " " ++
    show portion ++ " " ++
    show (calories p c f) ++ "kcal " ++
    show p ++ "g protein " ++ 
    show c ++ "g carbs " ++
    show f ++ "g fat"

extendedMeal :: Meal -> Food -> ExtendedMeal
extendedMeal (Meal _ portionRatio date) (Food name portion protein carbs fats) =
  ExtendedMeal
  name
  (multiplyPortion portion portionRatio)
  (round portionRatio * fromIntegral protein)
  (round portionRatio * fromIntegral carbs)
  (round portionRatio * fromIntegral fats)
  date

extendedMealMaybe :: Meal -> [Food] -> Maybe ExtendedMeal
extendedMealMaybe meal = fmap (extendedMeal meal) . find ((== meal.name) . foodName) 

sumMacros :: [ExtendedMeal] -> (Int, Int, Int)
sumMacros = foldr (\(ExtendedMeal _ _ p c f _) (accp, accc, accf) -> (p + accp, c + accc, f + accf)) (0, 0, 0)

calories :: Int -> Int -> Int -> Int
calories p c f = 4 * p + 4 * c + 9 * f  
    
portionReader :: String -> Either String Portion
portionReader input =
  case reverse input of
    ('g': 'k' : rest) -> parse rest 1000
      
    ('g': 'a' : 'd' : rest) -> parse rest 10
    
    ('g' : rest) -> parse rest 1
      
    rest ->
      case readMaybe $ reverse rest of
        Just units ->
          Right $ Units units

        Nothing ->
          Left errorMessage
  where
    parse :: String -> Double -> Either String Portion
    parse rest multiplier = case readMaybe $ reverse rest of
        Just mass ->
          Right . Grams . round $ multiplier * mass

        Nothing ->
          Left errorMessage

    errorMessage :: String
    errorMessage = "PORTION should be either units like 2 or mass like 2kg or 3dag or 150g"
    
portionParser :: ReadM Portion
portionParser = eitherReader portionReader

completeName :: String -> IO [String]
completeName prefix = filter (prefix `isPrefixOf`) . map foodName <$> foods

nameCompleter :: Completer
nameCompleter =  mkCompleter completeName

data Command
  = Add String Portion Int Int Int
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
timespanToDateRange Today = (\d -> (d, d)) <$> today
timespanToDateRange Yesterday = (\d -> (d, d)) . addDays (-1) <$> today
timespanToDateRange (PastDay daysAgo) = (\d -> (d, d)) . addDays (fromIntegral (-daysAgo)) <$> today
timespanToDateRange (Date day) = pure (day, day)
timespanToDateRange PastWeek = (\d -> (addDays (-7) d, d)) <$> today
timespanToDateRange (PastDays daysAgo) = (\d -> (addDays (fromIntegral (-daysAgo)) d, d)) <$> today
timespanToDateRange (Since day) = (\d -> (day, d)) <$> today
timespanToDateRange CurrentWeek = (\d -> (d, addDays 7 d)) . (\d -> (uncurry $ fromSundayStartWeek (fst $ toOrdinalDate d)) $ sundayStartWeek d) <$> today
timespanToDateRange (Between day1 day2) = pure (day1, day2)

today :: IO Day
today = utctDay <$> getCurrentTime
                            
runCommand :: Command -> IO (Either CommandError ())
runCommand commands =
  case commands of
    Add food portion protein carbs fats -> do
      result <- addFood $ Food food portion protein carbs fats
      case result of
        Left (FoodAlreadyExists foodname) -> do
          putStrLn $ foodname ++ " already exists."
          pure $ Left Error
        Right () -> pure $ Right ()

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
      mealItems <- meals
      foodItems <- foods

      (start, end) <- timespanToDateRange timespan 
      
      let extendedMeals = filter (\(ExtendedMeal _ _ _ _ _ (LocalTime day _)) -> day >= start && day <= end) . catMaybes . map (flip extendedMealMaybe $ foodItems) $ mealItems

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
