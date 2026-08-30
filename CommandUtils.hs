module CommandUtils where

import Portion
import TimeUtils

data Command
  = AddFoodType String Portion Int Int Int
  | ShowFoodTypes
  | LogMeal String Portion
  | ShowMeals Timespan
  | AddExerciseCategory String
  | ShowExerciseCategories
  | AddExerciseType String String
  | ShowExerciseTypes
  | LogWorkout String Int Int
  | ShowWorkouts Timespan
  | LogWeight Double
  | ShowWeight Timespan

data CommandError
  = Error
