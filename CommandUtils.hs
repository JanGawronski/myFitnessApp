module CommandUtils where

import Portion
import TimeUtils

data FoodCommand
  = Add String Portion Int Int Int
  | Types
  | Log String Portion
  | Show Timespan


data CommandError
  = Error
