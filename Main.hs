module Main where

import Options.Applicative (Parser, execParser, hsubparser, command, info, progDesc, fullDesc, helper, (<**>))
import System.Exit (exitSuccess, exitFailure)
import Food
import Meal
import ExtendedMeal    
import CommandUtils

commandParser :: Parser FoodCommand
commandParser =
  hsubparser
    ( command "add"
        (info addParser
          (progDesc "Add a food"))
   <> command "types"
        (info (pure Types)
          (progDesc "Show types of food"))
   <> command "log"
        (info logParser
          (progDesc "Log a meal"))
   <> command "show"
        (info showParser
          (progDesc "Show summary"))
    )

runCommand :: FoodCommand -> IO (Either CommandError ())
runCommand commands = case commands of
  Add food portion protein carbs fats -> addFoodHandler food portion protein carbs fats
  Types                               -> showTypesHandler
  Log food portion                    -> logMealHandler food portion
  Show timespan                       -> showMealsHandler timespan

main :: IO ()
main = do
  commands <- execParser $ info (commandParser <**> helper) (fullDesc <> progDesc "Food and meal tracker")
  result   <- runCommand commands
  case result of
    Left Error -> exitFailure
    Right ()   -> exitSuccess
