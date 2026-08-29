{-# LANGUAGE DeriveAnyClass #-}

module Meal where

import Data.Csv (FromRecord, ToRecord, DefaultOrdered, FromField(..), ToField(..))
import GHC.Generics (Generic)
import Data.List (find)
import qualified Data.ByteString.Char8 as BSC
import Data.Time (LocalTime(..), parseTimeM, defaultTimeLocale, formatTime, utcToLocalTime, getCurrentTimeZone, getCurrentTime)
import Portion
import Food
import FileOperations

data Meal = Meal
  { id :: Int
  , date :: LocalTime
  , portionRatio :: Double
  } deriving (Show, Eq, Generic, FromRecord, ToRecord, DefaultOrdered)

mealId :: Meal -> Int
mealId (Meal id _ _) = id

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
    Just food@(Food _ _ foodPortion _ _ _) -> case portionsRatio portion foodPortion of
      Just ratio -> do
        localTime <- getCurrentLocalTime
        pure . Right $ Meal (foodId food) localTime ratio
      Nothing -> pure . Left $ WrongPortionKind foodPortion
    Nothing -> pure . Left $ FoodDoesNotExists name
  
data CreateMealError
  = FoodDoesNotExists String
  | WrongPortionKind Portion
  deriving (Show, Eq)

getCurrentLocalTime :: IO LocalTime
getCurrentLocalTime = utcToLocalTime <$> getCurrentTimeZone <*> getCurrentTime

mealFilePath :: IO FilePath
mealFilePath = dataFilePath "meals"

meals :: IO [Meal]
meals = mealFilePath >>= readItems

logMeal :: Meal -> IO ()
logMeal meal = mealFilePath >>= flip appendItem meal
