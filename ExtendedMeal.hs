module ExtendedMeal where

import Data.List (find)
import Data.Time (LocalTime(..), )
import Data.Time.LocalTime (TimeOfDay(..))
import Food
import Portion
import Meal
import ShowUtils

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
extendedMeal (Meal _ date portionRatio) (Food id name portion protein carbs fats) =
  ExtendedMeal
  id
  name
  (multiplyPortion portion portionRatio)
  (round $ portionRatio * fromIntegral protein)
  (round $ portionRatio * fromIntegral carbs)
  (round $ portionRatio * fromIntegral fats)
  date

extendedMealMaybe :: Meal -> [Food] -> Maybe ExtendedMeal
extendedMealMaybe meal@(Meal id _ _) = fmap (extendedMeal meal) . find ((== id) . foodId) 

sumMacros :: [ExtendedMeal] -> (Int, Int, Int)
sumMacros = foldr (\(ExtendedMeal _ _ _ p c f _) (accp, accc, accf) -> (p + accp, c + accc, f + accf)) (0, 0, 0)
