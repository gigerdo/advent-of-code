module Main where

import Control.Lens
import Data.Attoparsec.Text (Parser, parseOnly)
import qualified Data.Attoparsec.Text as A
import Data.Char (isSpace)
import Data.List
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Debug.Trace

main :: IO ()
main = do
  -- contents <- TIO.readFile "./day12/sample.txt"
  contents <- TIO.readFile "./day12/input.txt"
  let Right (gridPatterns, regions) = parseOnly fileParser contents
  let patterns = map (\(GridPattern _ p) -> p) gridPatterns
  let result = length $ filter (fits patterns) regions
  putStrLn ("part01=" ++ show result)

fits :: [[[Char]]] -> Region -> Bool
fits patterns (Region width height packages) = do
  let patternArea = map (\b -> length $ filter (== '#') $ concat b) patterns
  let totalPackageArea = sum $ map (\x -> (packages !! x) * (patternArea !! x)) [0 .. length packages - 1]
  let regionArea = width * height
  if regionArea >= totalPackageArea -- If the total package area can't even fit into the region, don't even try
    then do
      fitPackages width height packages patterns
    else False

fitPackages :: Int -> Int -> [Int] -> [[[Char]]] -> Bool
fitPackages width height packages patterns = do
  let packagesList = concatMap (\x -> take (packages !! x) $ repeat x) [0 .. length packages - 1]
  let initialRegion = take height $ repeat (take width $ repeat '.')
  let result = fitPackageCombination width height initialRegion patterns packagesList

  -- traceShow (packagesList, initialRegion) (result)
  result

fitPackageCombination :: Int -> Int -> [[Char]] -> [[[Char]]] -> [Int] -> Bool
fitPackageCombination _ _ _ _ [] = True
fitPackageCombination width height region patterns (packageToPlace : remaining) = do
  let patternToPlace = patterns !! packageToPlace
  let b = rotateRight patternToPlace
  let c = rotateRight b
  let d = rotateRight c
  let allPatternsToPlace = [patternToPlace] ++ [b] ++ [c] ++ [d]
  let allPatternsInAllPositions = concatMap (\p -> [(p, x, y) | x <- [0 .. width - 3], y <- [0 .. height - 3]]) allPatternsToPlace
  let options = filter (\(pattern, x, y) -> canPlace region pattern x y) allPatternsInAllPositions
  let result = any (\(pattern, x, y) -> fitPackageCombination width height (place region pattern x y) patterns remaining) options
  result

canPlace :: [[Char]] -> [[Char]] -> Int -> Int -> Bool
canPlace region pattern startX startY = do
  let coords = [(x, y) | x <- [0 .. 2], y <- [0 .. 2]]
  let result = all (\(x, y) -> ((pattern !! y) !! x == '.') || ((region !! (startY + y) !! (startX + x)) == '.')) coords
  -- traceShow (intercalate "\n" region, pattern, startX, startY, result) (result)
  result

place :: [[Char]] -> [[Char]] -> Int -> Int -> [[Char]]
place region pattern startX startY = do
  let coords = filter (\(x, y) -> (pattern !! y) !! x == '#') [(x, y) | x <- [0 .. 2], y <- [0 .. 2]]
  foldl (\agg (x, y) -> agg & element (startY + y) %~ (\row -> row & element (startX + x) .~ '#')) region coords

data ParsedFileData = ParsedFileData
  { device :: Text,
    outputs :: [Text]
  }
  deriving (Show)

rotateRight :: [[a]] -> [[a]]
rotateRight = transpose . reverse

data GridPattern = GridPattern Int [[Char]] deriving (Show) -- Grids as list of lines
data Region = Region Int Int [Int] deriving (Show)

-- | The main parser for the entire line structure
fileParser :: Parser ([GridPattern], [Region])
fileParser = do
  gridPatterns <- A.many' gridBlockParser
  regionList <- A.many' regionParser
  return (gridPatterns, regionList)

gridBlockParser :: Parser GridPattern
gridBlockParser = do
  A.skipWhile isSpace
  idx <- A.decimal
  A.char ':'
  A.endOfLine
  line1 <- A.takeWhile1 (A.inClass "#.") <* A.endOfLine
  line2 <- A.takeWhile1 (A.inClass "#.") <* A.endOfLine
  line3 <- A.takeWhile1 (A.inClass "#.") <* A.endOfLine
  return $ GridPattern idx [T.unpack line1, T.unpack line2, T.unpack line3]

regionParser :: Parser Region
regionParser = do
  A.skipWhile isSpace
  dim1 <- A.decimal
  A.char 'x'
  dim2 <- A.decimal
  A.string (T.pack ": ")
  values <- A.sepBy A.decimal (A.char ' ')
  A.endOfLine
  return $ Region dim1 dim2 values