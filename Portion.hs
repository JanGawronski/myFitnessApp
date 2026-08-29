module Portion where

import Data.Csv (FromField(..), ToField(..))
import GHC.Generics (Generic)
import Options.Applicative (ReadM, eitherReader)
import Text.Read (readMaybe)
import qualified Data.ByteString.Char8 as BSC

data Portion
  = Units Double
  | Grams Int
  deriving (Eq, Generic)

instance FromField Portion where
  parseField raw = case last $ BSC.unpack raw of
    'g' -> case readMaybe . init $ BSC.unpack raw of
             Just grams -> pure $ Grams grams
             Nothing    -> fail "Invalid gram portion"
    _ -> case readMaybe $ BSC.unpack raw of
             Just units -> pure $ Units units
             Nothing    -> fail "Invalid unit portion"

instance ToField Portion where
  toField (Units units) = BSC.pack $ show units
  toField (Grams grams) = BSC.pack $ show grams ++ "g"

instance Show Portion where
  show :: Portion -> String
  show (Units units) = show units
  show (Grams grams) = show grams ++ "g"

portionsRatio :: Portion -> Portion -> Maybe Double
portionsRatio (Units u1) (Units u2) = Just $ u1 / u2
portionsRatio (Grams g1) (Grams g2) = Just $ fromIntegral g1 / fromIntegral g2
portionsRatio _  _ = Nothing

multiplyPortion :: Portion -> Double -> Portion
multiplyPortion (Units u) ratio = Units $ u * ratio
multiplyPortion (Grams g) ratio = Grams . round $ fromIntegral g * ratio

portionReader :: String -> Either String Portion
portionReader input =
  case reverse input of
    ('g': 'k' : rest) -> parse rest 1000
      
    ('g': 'a' : 'd' : rest) -> parse rest 10
    
    ('g' : rest) -> parse rest 1
      
    rest ->
      case readMaybe $ reverse rest of
        Just units ->
          Right $ Units units

        Nothing ->
          Left errorMessage
  where
    parse :: String -> Double -> Either String Portion
    parse rest multiplier = case readMaybe $ reverse rest of
        Just mass ->
          Right . Grams . round $ multiplier * mass

        Nothing ->
          Left errorMessage

    errorMessage :: String
    errorMessage = "PORTION should be either units like 2 or mass like 2kg or 3dag or 150g"
    
portionParser :: ReadM Portion
portionParser = eitherReader portionReader
