module Main where

import Options.Applicative (Parser, execParser, hsubparser, command, info, progDesc, fullDesc, helper, (<**>))
import System.Exit (exitSuccess, exitFailure)
import Food
import Meal
import CommandUtils
import ExerciseCategory
import ExerciseType
import Workout
import Weight
import Weight (showWeightParser)

commandParser :: Parser Command
commandParser =
  hsubparser
   (  command "food"
        (info foodCommandParser
          (progDesc "Food-related commands"))
   <> command "exercise"
        (info exerciseCommandParser
          (progDesc "Exercise-related commands"))
   <> command "weight"
        (info weightCommandParser
          (progDesc "Weight-related commands"))
   )

foodCommandParser :: Parser Command
foodCommandParser =
  hsubparser
   (  command "type"
        (info foodTypesParser
          (progDesc "Food types-related commands"))
   <> command "log"
        (info logMealParser
          (progDesc "Log a meal"))
   <> command "show"
        (info showMealsParser
          (progDesc "Show history of meals"))
   )

foodTypesParser :: Parser Command
foodTypesParser = 
  hsubparser
   (  command "add"
        (info addFoodParser
          (progDesc "Add a food type"))
   <> command "show"
        (info (pure ShowFoodTypes)
          (progDesc "Show food types"))
   )

exerciseCommandParser :: Parser Command
exerciseCommandParser =
  hsubparser
   (  command "type"
        (info exerciseTypesCommandParser
          (progDesc "Exercise types-related commands"))
   <> command "category"
        (info exerciseCategoryCommandParser
          (progDesc "Exercise categories-related commands"))
   <> command "log"
        (info logWorkoutParser
          (progDesc "Log a workout"))
   <> command "show"
        (info showWorkoutsParser
          (progDesc "Show history of workouts"))
   )

exerciseTypesCommandParser :: Parser Command
exerciseTypesCommandParser =
  hsubparser
   (  command "add"
        (info addExerciseTypeParser
          (progDesc "Add a exercise type"))
   <> command "show"
        (info (pure ShowExerciseTypes)
          (progDesc "Show exercise types"))
   )

exerciseCategoryCommandParser :: Parser Command
exerciseCategoryCommandParser =
  hsubparser
   (  command "add"
        (info addExerciseCategoryParser
          (progDesc "Add a exercise category"))
   <> command "show"
        (info (pure ShowExerciseCategories)
          (progDesc "Show exercise categories"))
   )

weightCommandParser :: Parser Command
weightCommandParser =
  hsubparser
    (  command "log"
         (info logWeightParser
           (progDesc "Log weight"))
    <> command "show"
         (info showWeightParser
           (progDesc "Show weight history"))
    )
  
runCommand :: Command -> IO (Either CommandError ())
runCommand commands = case commands of
  AddFoodType food portion protein carbs fats -> addFoodHandler food portion protein carbs fats
  ShowFoodTypes                               -> showTypesHandler
  LogMeal food portion                        -> logMealHandler food portion
  ShowMeals timespan                          -> showMealsHandler timespan
  AddExerciseCategory name                    -> addExerciseCategoryHandler name
  ShowExerciseCategories                      -> showExerciseCategoriesHandler
  AddExerciseType name category               -> addExerciseTypeHandler name category
  ShowExerciseTypes                           -> showExerciseTypesHandler
  LogWorkout name weight reps                 -> logWorkoutHandler name weight reps
  ShowWorkouts timespan                       -> showWorkoutsHandler timespan
  LogWeight weight                            -> logWeightHandler weight
  ShowWeight timespan                         -> showWeightHandler timespan

main :: IO ()
main = do
  commands <- execParser $ info (commandParser <**> helper) (fullDesc <> progDesc "Food, meal, exercise and weight tracker")
  result   <- runCommand commands
  case result of
    Left Error -> exitFailure
    Right ()   -> exitSuccess
