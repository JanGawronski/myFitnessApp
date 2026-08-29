module ExtendedMeal where

import Options.Applicative (Parser, optional)
import Data.List (find)
import Data.Time (LocalTime(..), )
import Data.Time.LocalTime (TimeOfDay(..))
import Data.Maybe (catMaybes, fromMaybe)
import Food
import Portion
import Meal
import ShowUtils
import TimeUtils
import CommandUtils

data ExtendedMeal = ExtendedMeal
  { id :: Int
  , name :: String
  , portion :: Portion
  , protein :: Int
  , carbs :: Int
  , fats :: Int
  , date :: LocalTime
  }

showExtendedMeals :: [ExtendedMeal] -> String
showExtendedMeals mealItems = renderTable [AlignRight, AlignLeft, AlignRight, AlignRight, AlignRight, AlignRight, AlignRight] ["Time", "Food", "Portion", "Calories", "Protein", "Carbs", "Fats"]
    [ [ show hour ++ ":" ++ (if minute < 10 then "0" else "") ++ show minute
      , name
      , show portion
      , show (calories protein carbs fats) ++ "kcal"
      , show protein ++ "g"
      , show carbs   ++ "g"
      , show fats    ++ "g"
      ] | (ExtendedMeal _ name portion protein carbs fats (LocalTime _ (TimeOfDay hour minute _))) <- mealItems
    ]

extendedMeal :: Meal -> Food -> ExtendedMeal
extendedMeal (Meal _ date portionRatio) (Food fid name portion protein carbs fats) =
  ExtendedMeal
  fid
  name
  (multiplyPortion portion portionRatio)
  (round $ portionRatio * fromIntegral protein)
  (round $ portionRatio * fromIntegral carbs)
  (round $ portionRatio * fromIntegral fats)
  date

extendedMealMaybe :: Meal -> [Food] -> Maybe ExtendedMeal
extendedMealMaybe meal@(Meal mid _ _) = fmap (extendedMeal meal) . find ((== mid) . foodId) 

sumMacros :: [ExtendedMeal] -> (Int, Int, Int)
sumMacros = foldr (\(ExtendedMeal _ _ _ p c f _) (accp, accc, accf) -> (p + accp, c + accc, f + accf)) (0, 0, 0)

showParser :: Parser FoodCommand
showParser = Show . fromMaybe Today <$> optional showTimespanParser

showMealsHandler :: Timespan -> IO (Either CommandError ())
showMealsHandler timespan = do
      foodItems <- foods
      (start, end) <- timespanToDateRange timespan
      extendedMeals <- filter (\(ExtendedMeal _ _ _ _ _ _ (LocalTime day _)) -> day >= start && day <= end) . catMaybes . map (flip extendedMealMaybe $ foodItems) <$> meals
      putStrLn . showExtendedMeals $ extendedMeals
      putStrLn . (\(p, c ,f) -> (show $ calories p c f) ++ "kcal " ++ show p ++ "g protein " ++ show c ++ "g carbs " ++ show f ++ "g fat" ) . sumMacros $ extendedMeals
      pure $ Right ()
