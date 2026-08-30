{-# LANGUAGE DeriveAnyClass #-}

module ExerciseType where

import Data.Csv (FromRecord, ToRecord)
import Options.Applicative (Parser, argument, str, metavar, Completer, mkCompleter, completer)
import GHC.Generics (Generic)
import Data.List (find, isPrefixOf)
import FileOperations
import ShowUtils
import CommandUtils
import ExerciseCategory

data ExerciseType = ExerciseType
  { id       :: Int
  , category :: Int
  , name     :: String
  } deriving (Generic, FromRecord, ToRecord)

showExerciseTypes :: [ExerciseCategory] -> [ExerciseType] -> String
showExerciseTypes categories items = renderTable [AlignLeft, AlignLeft] ["Category", "Name"]
    [ [ cname
      , name  
      ] | (ExerciseType _ category name) <- items,
          (ExerciseCategory cid cname)   <- categories,
          category == cid
    ]
  
exerciseTypeId :: ExerciseType -> Int
exerciseTypeId (ExerciseType cid _ _) = cid

exerciseTypeName :: ExerciseType -> String
exerciseTypeName (ExerciseType  _ _ name) = name

nextExerciseTypeId :: [ExerciseType] -> Int
nextExerciseTypeId [] = 0
nextExerciseTypeId items = succ . maximum . map exerciseTypeId $ items

exerciseTypePath :: IO FilePath
exerciseTypePath = dataFilePath "exercises"

exerciseTypes :: IO [ExerciseType]
exerciseTypes = exerciseTypePath >>= readItems

addExerciseType :: ExerciseType -> IO (Either AddExerciseTypeError ())
addExerciseType exerciseType@(ExerciseType _ _ name) = do
  items <- exerciseTypes
  if all ((/= name) . exerciseTypeName) items then do
    path <- exerciseTypePath
    appendItem path exerciseType
    pure $ Right ()
  else
    pure $ Left $ ExerciseTypeAlreadyExists name
   
data AddExerciseTypeError
  = ExerciseTypeAlreadyExists String

completeExerciseCategory :: String -> IO [String]
completeExerciseCategory prefix = filter (prefix `isPrefixOf`) . map exerciseCategoryName <$> exerciseCategories

exerciseCategoryCompleter :: Completer
exerciseCategoryCompleter = mkCompleter completeExerciseCategory 

addExerciseTypeParser :: Parser Command
addExerciseTypeParser = AddExerciseType
  <$> argument str (metavar "NAME")
  <*> argument str (metavar "CATEGORY" <> completer exerciseCategoryCompleter)

addExerciseTypeHandler :: String -> String -> IO (Either CommandError ())
addExerciseTypeHandler name category = do
  tid <- nextExerciseTypeId <$> exerciseTypes
  cat <- find (\(ExerciseCategory _ cname) -> cname == category) <$> exerciseCategories
  case cat of
    Just (ExerciseCategory cid _) -> do
      result <- addExerciseType $ ExerciseType tid cid name 
      case result of
        Left (ExerciseTypeAlreadyExists cname) -> do
          putStrLn $ cname ++ " already exists."
          pure $ Left Error
        Right () -> pure $ Right ()
    Nothing -> pure $ Right ()

showExerciseTypesHandler :: IO (Either CommandError ())
showExerciseTypesHandler = do
      items <- exerciseTypes
      categories <- exerciseCategories
      putStr $ showExerciseTypes categories items
      pure $ Right ()
