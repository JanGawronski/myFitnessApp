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
import Data.Maybe (catMaybes)
import System.Directory (createDirectoryIfMissing, doesFileExist, getHomeDirectory)
import System.FilePath (takeDirectory, (</>))
import System.Exit (exitSuccess, exitFailure)
import Data.Time (getCurrentTime, getCurrentTimeZone, utcToLocalTime, LocalTime(..))
import Data.Time.LocalTime (localTimeOfDay, todHour, todMin, TimeOfDay(..))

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
  ExtendedMeal name (multiplyPortion portion portionRatio) protein carbs fats date

extendedMealMaybe :: Meal -> [Food] -> Maybe ExtendedMeal
extendedMealMaybe meal = fmap (extendedMeal meal) . find ((== meal.name) . foodName) 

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
completeName prefix = do
  items <- foods
  pure . filter (prefix `isPrefixOf`) . map foodName $ items

nameCompleter :: Completer
nameCompleter =  mkCompleter completeName

data Command
  = Add String Portion Int Int Int
  | Log String Portion
  | Show
  deriving Show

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
showParser = pure Show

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

    Show -> do
      mealItems <- meals
      foodItems <- foods
      
      putStr . unlines . map show . catMaybes . map (flip extendedMealMaybe $ foodItems) $ mealItems
      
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
