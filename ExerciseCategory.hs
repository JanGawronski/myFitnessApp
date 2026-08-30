{-# LANGUAGE DeriveAnyClass #-}

module ExerciseCategory where

import Data.Csv (FromRecord, ToRecord)
import Options.Applicative (Parser, argument, str, metavar)
import GHC.Generics (Generic)
import FileOperations
import ShowUtils
import CommandUtils

data ExerciseCategory = ExerciseCategory
  { id   :: Int
  , name :: String
  } deriving (Generic, FromRecord, ToRecord)

showExerciseCategories :: [ExerciseCategory] -> String
showExerciseCategories items = renderTable [AlignLeft] ["Name"] [map exerciseCategoryName items]

exerciseCategoryId :: ExerciseCategory -> Int
exerciseCategoryId (ExerciseCategory cid _) = cid

exerciseCategoryName :: ExerciseCategory -> String
exerciseCategoryName (ExerciseCategory  _ name) = name

nextExerciseCategoryId :: [ExerciseCategory] -> Int
nextExerciseCategoryId [] = 0
nextExerciseCategoryId items = succ . maximum . map exerciseCategoryId $ items

exerciseCategoryPath :: IO FilePath
exerciseCategoryPath = dataFilePath "categories"

exerciseCategories :: IO [ExerciseCategory]
exerciseCategories = exerciseCategoryPath >>= readItems

addExerciseCategory :: ExerciseCategory -> IO (Either AddExerciseCategoryError ())
addExerciseCategory exerciseCategory@(ExerciseCategory _ name) = do
  items <- exerciseCategories
  if all ((/= name) . exerciseCategoryName) items then do
    path <- exerciseCategoryPath
    appendItem path exerciseCategory
    pure $ Right ()
  else
    pure $ Left $ ExerciseCategoryAlreadyExists name
   
data AddExerciseCategoryError
  = ExerciseCategoryAlreadyExists String

addExerciseCategoryParser :: Parser Command
addExerciseCategoryParser = AddExerciseCategory <$> argument str (metavar "NAME")

addExerciseCategoryHandler :: String -> IO (Either CommandError ())
addExerciseCategoryHandler name = do
  cid <- nextExerciseCategoryId <$> exerciseCategories
  result <- addExerciseCategory $ ExerciseCategory cid name
  case result of
    Left (ExerciseCategoryAlreadyExists cname) -> do
      putStrLn $ cname ++ " already exists."
      pure $ Left Error
    Right () -> pure $ Right ()

showExerciseCategoriesHandler :: IO (Either CommandError ())
showExerciseCategoriesHandler = do
      items <- exerciseCategories
      putStr $ showExerciseCategories items
      pure $ Right ()
