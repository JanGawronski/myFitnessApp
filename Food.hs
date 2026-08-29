{-# LANGUAGE DeriveAnyClass #-}

module Food where

import Data.Csv (FromRecord, ToRecord, DefaultOrdered)
import Options.Applicative (Parser, argument, eitherReader, mkCompleter, str, metavar, completeWith, auto)
import GHC.Generics (Generic)
import Portion
import FileOperations
import ShowUtils
import CommandUtils

data Food = Food
  { id :: Int
  , name :: String 
  , portion :: Portion
  , protein :: Int
  , carbs :: Int
  , fats :: Int
  } deriving (Generic, FromRecord, ToRecord, DefaultOrdered)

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
foodId (Food fid _ _ _ _ _) = fid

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

calories :: Int -> Int -> Int -> Int
calories p c f = 4 * p + 4 * c + 9 * f  

addParser :: Parser FoodCommand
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

addFoodHandler :: String -> Portion -> Int -> Int -> Int -> IO (Either CommandError ())
addFoodHandler food portion protein carbs fats = do
      foodItems <- foods
      result <- addFood $ Food (nextFoodId foodItems) food portion protein carbs fats
      case result of
        Left (FoodAlreadyExists foodname) -> do
          putStrLn $ foodname ++ " already exists."
          pure $ Left Error
        Right () -> pure $ Right ()


showTypesHandler :: IO (Either CommandError ())
showTypesHandler = do
      foodItems <- foods
      putStr $ showFoods foodItems
      pure $ Right ()
