{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Data.Csv (FromRecord, ToRecord, DefaultOrdered, FromField(..), ToField(..), encode, decode, HasHeader (NoHeader))
import GHC.Generics (Generic)
import Options.Applicative (Parser, ReadM, Completer, Alternative((<|>)), argument, eitherReader, mkCompleter, execParser, str, metavar, completer, completeWith, optional, flag', long, help, option, auto, hsubparser, command, info, progDesc, helper, fullDesc, (<**>))
import Data.List (isPrefixOf, find)
import Text.Read (readMaybe)
import qualified Data.ByteString.Lazy as BS
import qualified Data.ByteString.Char8 as BSC
import Data.Maybe (catMaybes, fromMaybe)
import System.Directory (createDirectoryIfMissing, doesFileExist, getHomeDirectory)
import System.FilePath (takeDirectory, (</>))
import System.Exit (exitSuccess, exitFailure)
import Data.Time (getCurrentTime, getCurrentTimeZone, utcToLocalTime, LocalTime(..), parseTimeM, defaultTimeLocale, utctDay, addDays, formatTime)
import Data.Time.LocalTime (TimeOfDay(..))
import Data.Time.Calendar.OrdinalDate (Day, sundayStartWeek, fromSundayStartWeek, toOrdinalDate)
import Data.Vector (toList)

data Food = Food
  { id :: Int
  , name :: String 
  , portion :: Portion
  , protein :: Int
  , carbs :: Int
  , fats :: Int
  } deriving (Show, Eq, Generic, FromRecord, ToRecord, DefaultOrdered)

foodId :: Food -> Int
foodId food = food.id

foodName :: Food -> String
foodName food = food.name

nextFoodId :: [Food] -> Int
nextFoodId [] = 0
nextFoodId foodItems = succ . maximum . map foodId $ foodItems

data Portion
  = Units Double
  | Grams Int
  deriving (Eq, Generic)

instance FromField Portion where
  parseField raw = case last $ BSC.unpack raw of
    'g' -> case readMaybe . init $ BSC.unpack raw of
             Just grams -> pure $ Grams grams
             Nothing    -> fail "Invalid gram portion"
    _ -> case readMaybe $ BSC.unpack raw of
             Just units -> pure $ Units units
             Nothing    -> fail "Invalid unit portion"

instance ToField Portion where
  toField (Units units) = BSC.pack $ show units
  toField (Grams grams) = BSC.pack $ show grams ++ "g"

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
  { id :: Int
  , date :: LocalTime
  , portionRatio :: Double
  } deriving (Show, Eq, Generic, FromRecord, ToRecord, DefaultOrdered)

instance FromField LocalTime where
  parseField raw = case parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q" $ BSC.unpack raw of
    Just t  -> pure t
    Nothing -> fail "Invalid LocalTime"

instance ToField LocalTime where
  toField = BSC.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q"
    
mealFrom :: String -> Portion -> IO (Either CreateMealError Meal)
mealFrom name portion = do
  foodItems <- foods
  case find ((==name) . foodName) foodItems of
    Just food -> case portionsRatio portion food.portion of
      Just ratio -> do
        localTime <- getCurrentLocalTime
        pure . Right $ Meal (foodId food) localTime ratio
      Nothing -> pure . Left $ WrongPortionKind food.portion
    Nothing -> pure . Left $ FoodDoesNotExists name
  
data CreateMealError
  = FoodDoesNotExists String
  | WrongPortionKind Portion
  deriving (Show, Eq)

getCurrentLocalTime :: IO LocalTime
getCurrentLocalTime = utcToLocalTime <$> getCurrentTimeZone <*> getCurrentTime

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
logMeal meal = mealFilePath >>= flip appendItem meal

data ExtendedMeal = ExtendedMeal
  { id :: Int
  , name :: String
  , portion :: Portion
  , protein :: Int
  , carbs :: Int
  , fats :: Int
  , date :: LocalTime
  } deriving (Eq)

instance Show ExtendedMeal where
  show :: ExtendedMeal -> String
  show (ExtendedMeal _ name portion p c f (LocalTime _ (TimeOfDay hour minute _))) =
    show hour ++ ":" ++ show minute ++ ": " ++
    name ++ " " ++
    show portion ++ " " ++
    show (calories p c f) ++ "kcal " ++
    show p ++ "g protein " ++ 
    show c ++ "g carbs " ++
    show f ++ "g fat"

extendedMeal :: Meal -> Food -> ExtendedMeal
extendedMeal (Meal _ date portionRatio) (Food id name portion protein carbs fats) =
  ExtendedMeal
  id
  name
  (multiplyPortion portion portionRatio)
  (round portionRatio * fromIntegral protein)
  (round portionRatio * fromIntegral carbs)
  (round portionRatio * fromIntegral fats)
  date

extendedMealMaybe :: Meal -> [Food] -> Maybe ExtendedMeal
extendedMealMaybe meal = fmap (extendedMeal meal) . find ((== meal.id) . foodId) 

sumMacros :: [ExtendedMeal] -> (Int, Int, Int)
sumMacros = foldr (\(ExtendedMeal _ _ _ p c f _) (accp, accc, accf) -> (p + accp, c + accc, f + accf)) (0, 0, 0)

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
      foodItems <- foods
      result <- addFood $ Food (nextFoodId foodItems) food portion protein carbs fats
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
