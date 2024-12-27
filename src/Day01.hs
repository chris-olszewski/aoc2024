module Day01 (day01) where

import Day (Day (..), dayNumber, part1, part2)
import Text.Parsec
import Text.Parsec.String (Parser)
import qualified Text.Parsec.String as P
import Data.List (insert)
import Data.IntMap (IntMap)
import qualified Data.IntMap as Map

-- Parser for a single pair of integers
pairParser :: Parser (Int, Int)
pairParser = do
  num1 <- read <$> many1 digit
  spaces
  num2 <- read <$> many1 digit
  spaces
  return (num1, num2)

-- Parser for multiple pairs of integers
pairsParser :: Parser [(Int, Int)]
pairsParser = many1 pairParser <* eof

input :: String -> [(Int, Int)]
input s = case result of
    Left err -> error (show err)
    Right ps -> ps
    where result = parse pairsParser "" s

calcPart1 :: [(Int, Int)] -> Int
calcPart1 pairs = sum distances
    where
    (xs, ys) = foldr accPart1 ([], []) pairs
    distances = map (\(x, y) -> abs (x - y)) (zip xs ys)

accPart1 :: (Int, Int) -> ([Int], [Int]) -> ([Int], [Int])
accPart1 (x, y) (xs, ys) = (insert x xs, insert y ys)

calcPart2 :: [(Int, Int)] -> Int
calcPart2 pairs = sum similarities
    where
        similarities = map (\x -> (Map.findWithDefault 0 x numCount) * x) xs
        (xs, ys) = foldr accPart1 ([], []) pairs
        numCount = freq ys

freq :: [Int] -> IntMap Int
freq xs = foldr (\x m -> Map.insertWith (+) x 1 m) Map.empty xs

p1 :: String -> String
p1 = show . calcPart1 . input

p2 = show . calcPart2 . input



day01 :: Day
day01 = Day
    { dayNumber = 1
    , part1 = p1
    , part2 = p2
    }