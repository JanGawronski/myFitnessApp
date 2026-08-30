{-# LANGUAGE DeriveAnyClass #-}

module Workout where

import Data.Csv (FromRecord, ToRecord, FromField(..), ToField(..))
import Options.Applicative (Completer, Parser, mkCompleter, argument, str, metavar, completer, completeWith, optional, auto) 
import GHC.Generics (Generic)
import Data.List (find, isPrefixOf, groupBy)
import Data.Maybe (fromMaybe)
import Data.ByteString.Char8 (pack, unpack)
import Data.Time (LocalTime(..), TimeOfDay(..), parseTimeM, defaultTimeLocale, formatTime, utcToLocalTime, getCurrentTimeZone, getCurrentTime, Day)
import FileOperations
import CommandUtils
import TimeUtils
import ShowUtils
import ExerciseCategory
import ExerciseType
import Control.Monad (forM_)

data Workout = Workout
  { id     :: Int
  , date   :: LocalTime
  , weight :: Int
  , reps   :: Int
  } deriving (Generic, FromRecord, ToRecord)

workoutDay :: Workout -> Day
workoutDay (Workout _ (LocalTime day _) _ _) = day

showWorkouts :: [ExerciseCategory] -> [ExerciseType] -> [Workout] -> String
showWorkouts categories types workouts = renderTable [AlignRight, AlignLeft, AlignLeft, AlignRight, AlignRight] ["Date", "Category", "Name", "Weight", "Reps"]
    [ [ show hour ++ ":" ++ (if minute < 10 then "0" else "") ++ show minute
      , cname
      , tname
      , show weight ++ "kg"
      , show reps
      ] | (Workout twid (LocalTime _ (TimeOfDay hour minute _)) weight reps) <- workouts,
          (ExerciseType tid ceid tname) <- types,
          (ExerciseCategory cid cname) <- categories,
          twid == tid, ceid == cid
    ]

instance FromField LocalTime where
  parseField raw = case parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q" $ unpack raw of
    Just t  -> pure t
    Nothing -> fail "Invalid LocalTime"

instance ToField LocalTime where
  toField = pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q"
    
workoutFrom :: String -> Int -> Int -> IO (Either CreateWorkoutError Workout)
workoutFrom name weight reps = do
  types <- exerciseTypes
  case find ((==name) . exerciseTypeName) types of
    Just (ExerciseType tid _ _) -> do
      localTime <- getCurrentLocalTime
      pure . Right $ Workout tid localTime weight reps
    Nothing -> pure . Left $ ExerciseTypeDoesNotExist name
  
data CreateWorkoutError
  = ExerciseTypeDoesNotExist String

getCurrentLocalTime :: IO LocalTime
getCurrentLocalTime = utcToLocalTime <$> getCurrentTimeZone <*> getCurrentTime

workoutFilePath :: IO FilePath
workoutFilePath = dataFilePath "workouts"

workouts :: IO [Workout]
workouts = workoutFilePath >>= readItems

logWorkout :: Workout -> IO ()
logWorkout workout = workoutFilePath >>= flip appendItem workout

completeExerciseType :: String -> IO [String]
completeExerciseType prefix = filter (prefix `isPrefixOf`) . map exerciseTypeName <$> exerciseTypes

exerciseTypeCompleter :: Completer
exerciseTypeCompleter = mkCompleter completeExerciseType 

logWorkoutParser :: Parser Command
logWorkoutParser =
  LogWorkout
    <$> argument str
          ( metavar "NAME"
            <> completer exerciseTypeCompleter
          )
          <*> argument auto
          ( metavar "WEIGHT"
            <> completeWith (map show $ enumFromTo 1 100)
          )
          <*> argument auto
          ( metavar "REPS"
            <> completeWith (map show $ enumFromTo 1 30)
          )
          
logWorkoutHandler :: String -> Int -> Int -> IO (Either CommandError ())
logWorkoutHandler wname weight reps = do
      workoutResult <- workoutFrom wname weight reps
      case workoutResult of
        Left (ExerciseTypeDoesNotExist tname) -> do
          putStrLn $ tname ++ " doesn't exists. Add it using add subcommand."
          pure $ Left Error
        Right workout -> do
          logWorkout workout
          pure $ Right ()

showWorkoutsParser :: Parser Command
showWorkoutsParser = ShowWorkouts . fromMaybe Today <$> optional showTimespanParser

showWorkoutsHandler :: Timespan -> IO (Either CommandError ())
showWorkoutsHandler timespan = do
      types        <- exerciseTypes
      categories   <- exerciseCategories
      (start, end) <- timespanToDateRange timespan
      workoutItems <- filter (\(Workout _ (LocalTime day _) _ _) -> day >= start && day <= end) <$> workouts
      case groupBy (\(Workout _ (LocalTime day1 _) _ _) (Workout _ (LocalTime day2 _) _ _) -> day1 == day2) workoutItems of
        [singleDay] -> do
          putStrLn $ showWorkouts categories types singleDay
        coupleDays -> do
          forM_ coupleDays $ \day -> do
            case day of
              workout : _ -> putStrLn . show $ workoutDay workout
              _        -> pure ()
            putStrLn $ showWorkouts categories types day
      pure $ Right ()
