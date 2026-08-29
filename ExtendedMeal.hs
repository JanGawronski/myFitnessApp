module ExtendedMeal where

import Data.List (find)
import Data.Time (LocalTime(..), )
import Data.Time.LocalTime (TimeOfDay(..))
import Food
import Portion
import Meal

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
extendedMealMaybe meal@(Meal id _ _) = fmap (extendedMeal meal) . find ((== id) . foodId) 

sumMacros :: [ExtendedMeal] -> (Int, Int, Int)
sumMacros = foldr (\(ExtendedMeal _ _ _ p c f _) (accp, accc, accf) -> (p + accp, c + accc, f + accf)) (0, 0, 0)

calories :: Int -> Int -> Int -> Int
calories p c f = 4 * p + 4 * c + 9 * f  
    
