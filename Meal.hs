{-# LANGUAGE DeriveAnyClass #-}

module Meal where

import Data.Csv (FromRecord, ToRecord, FromField(..), ToField(..))
import Options.Applicative (Completer, Parser, mkCompleter, argument, eitherReader, str, metavar, completer, completeWith, optional) 
import GHC.Generics (Generic)
import Data.List (find, isPrefixOf, groupBy)
import Data.Maybe (fromMaybe)
import Data.ByteString.Char8 (pack, unpack)
import Data.Time (LocalTime(..), TimeOfDay(..), parseTimeM, defaultTimeLocale, formatTime, utcToLocalTime, getCurrentTimeZone, getCurrentTime, Day)
import Portion
import Food
import FileOperations
import CommandUtils
import TimeUtils
import ShowUtils
import Control.Monad (forM_)

data Meal = Meal
  { id :: Int
  , date :: LocalTime
  , portionRatio :: Double
  } deriving (Generic, FromRecord, ToRecord)

showMeals :: [Food] -> [Meal] -> String
showMeals foodItems mealItems = renderTable [AlignRight, AlignLeft, AlignRight, AlignRight, AlignRight, AlignRight, AlignRight] ["Time", "Food", "Portion", "Calories", "Protein", "Carbs", "Fats"]
    [ [ show hour ++ ":" ++ (if minute < 10 then "0" else "") ++ show minute
      , name
      , show $ multiplyPortion portion portionRatio
      , show (calories (multiplyMacro protein portionRatio) (multiplyMacro carbs portionRatio) (multiplyMacro fats portionRatio)) ++ "kcal"
      , show (multiplyMacro protein portionRatio) ++ "g"
      , show (multiplyMacro carbs   portionRatio) ++ "g"
      , show (multiplyMacro fats    portionRatio) ++ "g"
      ] | (Meal mid (LocalTime _ (TimeOfDay hour minute _)) portionRatio) <- mealItems,
          (Food fid name portion protein carbs fats) <- foodItems,
          mid == fid
    ]

mealId :: Meal -> Int
mealId (Meal mid _ _) = mid

mealDay :: Meal -> Day
mealDay (Meal _ (LocalTime day _) _) = day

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
    Nothing -> pure . Left $ FoodDoesNotExist name
  
data CreateMealError
  = FoodDoesNotExist String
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

logMealParser :: Parser Command
logMealParser =
  LogMeal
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
        Left (FoodDoesNotExist foodname) -> do
          putStrLn $ foodname ++ " doesn't exists. Add it using add subcommand."
          pure $ Left Error
        Left (WrongPortionKind correctPortion) -> do
          putStrLn $ "Wrong portion kind. " ++ food ++ " has portion defined as " ++ show correctPortion
          pure $ Left Error
        Right meal -> do
          logMeal meal
          pure $ Right ()

multiplyMacro :: Int -> Double -> Int
multiplyMacro macro multiplier = (round $ (fromIntegral macro) * multiplier)

sumMacros :: [Food] -> [Meal] -> (Int, Int, Int)
sumMacros foodItems mealItems = foldr (\(p, c, f) (accp, accc, accf) -> (p + accp, c + accc, f + accf)) (0, 0, 0) [
  (multiplyMacro protein portionRatio,
   multiplyMacro   carbs portionRatio,
   multiplyMacro    fats portionRatio)
    | (Meal mid _ portionRatio) <- mealItems,
      (Food fid _ _ protein carbs fats) <- foodItems,
      mid == fid]

showMealsParser :: Parser Command
showMealsParser = ShowMeals . fromMaybe Today <$> optional showTimespanParser

showMacros :: Int -> Int -> Int -> String
showMacros p c f = (show $ calories p c f) ++ "kcal " ++ show p ++ "g protein " ++ show c ++ "g carbs " ++ show f ++ "g fat" 

showMealsHandler :: Timespan -> IO (Either CommandError ())
showMealsHandler timespan = do
      foodItems <- foods
      (start, end) <- timespanToDateRange timespan
      mealItems <- filter (\(Meal _ (LocalTime day _) _) -> day >= start && day <= end) <$> meals
      case groupBy (\(Meal _ (LocalTime day1 _) _) (Meal _ (LocalTime day2 _) _) -> day1 == day2) mealItems of
        [singleDay] -> do
          putStrLn $ showMeals foodItems singleDay
          putStrLn . (\(p, c ,f) -> showMacros p c f) $ sumMacros foodItems singleDay
        coupleDays -> do
          forM_ coupleDays $ \day -> do
            case day of
              meal : _ -> putStrLn . show $ mealDay meal
              _        -> pure ()
            putStr $ showMeals foodItems day
            putStrLn . (\(p, c ,f) -> showMacros p c f) $ sumMacros foodItems day
            putStrLn ""
          putStrLn . (\(p, c ,f) -> showMacros
                       (multiplyMacro p (1 / (fromIntegral $ length coupleDays)))
                       (multiplyMacro c (1 / (fromIntegral $ length coupleDays)))
                       (multiplyMacro f (1 / (fromIntegral $ length coupleDays))))
                       $ sumMacros foodItems mealItems
      pure $ Right ()
