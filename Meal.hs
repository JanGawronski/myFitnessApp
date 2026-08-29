{-# LANGUAGE DeriveAnyClass #-}

module Meal where

import Data.Csv (FromRecord, ToRecord, DefaultOrdered, FromField(..), ToField(..))
import Options.Applicative (Completer, Parser, mkCompleter, argument, eitherReader, str, metavar, completer, completeWith) 
import GHC.Generics (Generic)
import Data.List (find, isPrefixOf)
import Data.ByteString.Char8 (pack, unpack)
import Data.Time (LocalTime(..), parseTimeM, defaultTimeLocale, formatTime, utcToLocalTime, getCurrentTimeZone, getCurrentTime)
import Portion
import Food
import FileOperations
import CommandUtils

data Meal = Meal
  { id :: Int
  , date :: LocalTime
  , portionRatio :: Double
  } deriving (Generic, FromRecord, ToRecord, DefaultOrdered)

mealId :: Meal -> Int
mealId (Meal mid _ _) = mid

instance FromField LocalTime where
  parseField raw = case parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q" $ unpack raw of
    Just t  -> pure t
    Nothing -> fail "Invalid LocalTime"

instance ToField LocalTime where
  toField = pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q"
    
mealFrom :: String -> Portion -> IO (Either CreateMealError Meal)
mealFrom name portion = do
  foodItems <- foods
  case find ((==name) . foodName) foodItems of
    Just food@(Food _ _ foodPortion _ _ _) -> case portionsRatio portion foodPortion of
      Just ratio -> do
        localTime <- getCurrentLocalTime
        pure . Right $ Meal (foodId food) localTime ratio
      Nothing -> pure . Left $ WrongPortionKind foodPortion
    Nothing -> pure . Left $ FoodDoesNotExists name
  
data CreateMealError
  = FoodDoesNotExists String
  | WrongPortionKind Portion

getCurrentLocalTime :: IO LocalTime
getCurrentLocalTime = utcToLocalTime <$> getCurrentTimeZone <*> getCurrentTime

mealFilePath :: IO FilePath
mealFilePath = dataFilePath "meals"

meals :: IO [Meal]
meals = mealFilePath >>= readItems

logMeal :: Meal -> IO ()
logMeal meal = mealFilePath >>= flip appendItem meal

completeFoodName :: String -> IO [String]
completeFoodName prefix = filter (prefix `isPrefixOf`) . map foodName <$> foods

foodNameCompleter :: Completer
foodNameCompleter = mkCompleter completeFoodName 

logParser :: Parser FoodCommand
logParser =
  Log
    <$> argument str
          ( metavar "NAME"
          <> completer foodNameCompleter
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

logMealHandler :: String -> Portion -> IO (Either CommandError ())
logMealHandler food portion = do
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

