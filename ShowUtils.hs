module ShowUtils where

import Data.List (intercalate, transpose)

data Alignment
  = AlignLeft
  | AlignRight

renderTable :: [Alignment] -> [String] -> [[String]] -> String
renderTable alignments headers rows = unlines $ formatRow widths alignments headers : separator : map (formatRow widths alignments) rows
  where
    allRows = headers : rows
    widths = map maximum . transpose . map (map length) $ allRows
    separator = intercalate "  " $ map (flip replicate '-') widths

formatRow :: [Int] -> [Alignment] -> [String] -> String
formatRow widths alignments cells = intercalate "  " [formatCell alignment width cell | (alignment, width, cell) <- zip3 alignments widths cells]

formatCell :: Alignment -> Int -> String -> String
formatCell AlignLeft  = padRight
formatCell AlignRight = padLeft

padLeft :: Int -> String -> String
padLeft width value = replicate (max 0 (width - length value)) ' ' ++ value

padRight :: Int -> String -> String
padRight width value = value ++ replicate (max 0 (width - length value)) ' '
