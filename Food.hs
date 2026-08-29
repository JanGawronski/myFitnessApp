{-# LANGUAGE DeriveAnyClass #-}

module Food where

import Data.Csv (FromRecord, ToRecord, DefaultOrdered)
import GHC.Generics (Generic)
import Portion
import FileOperations
import ShowUtils

data Food = Food
  { id :: Int
  , name :: String 
  , portion :: Portion
  , protein :: Int
  , carbs :: Int
  , fats :: Int
  } deriving (Eq, Generic, FromRecord, ToRecord, DefaultOrdered)

showFoods :: [Food] -> String
showFoods foodItems = renderTable [AlignLeft, AlignRight, AlignRight, AlignRight, AlignRight, AlignRight] ["Food", "Portion", "Calories", "Protein", "Carbs", "Fats"]
    [ [ name
      , show portion
      , show (calories protein carbs fats) ++ "kcal"
      , show protein ++ "g"
      , show carbs   ++ "g"
      , show fats    ++ "g"
      ] | (Food _ name portion protein carbs fats) <- foodItems
    ]

foodId :: Food -> Int
foodId (Food id _ _ _ _ _) = id

foodName :: Food -> String
foodName (Food _ name _ _ _ _) = name

nextFoodId :: [Food] -> Int
nextFoodId [] = 0
nextFoodId foodItems = succ . maximum . map foodId $ foodItems

foodFilePath :: IO FilePath
foodFilePath = dataFilePath "foods"

foods :: IO [Food]
foods = foodFilePath >>= readItems

addFood :: Food -> IO (Either AddFoodError ())
addFood food@(Food _ name _ _ _ _) = do
  foodItems <- foods
  if all ((/= name) . foodName) foodItems then do
    path <- foodFilePath
    appendItem path food
    pure $ Right ()
  else
    pure $ Left $ FoodAlreadyExists name
   
data AddFoodError
  = FoodAlreadyExists String
  deriving (Show, Eq)

calories :: Int -> Int -> Int -> Int
calories p c f = 4 * p + 4 * c + 9 * f  
