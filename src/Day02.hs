module Day02 (day02) where

import Day (Day (..), dayNumber, part1, part2)
import Data.Maybe (isNothing)
import Text.Parsec
import Text.Parsec.String (Parser)
import qualified Text.Parsec.String as P

data Trend = Inc | Dec

-- Parser for a single integer
intParser :: Parser Int
intParser = read <$> many1 digit

rowParser :: Parser [Int]
rowParser = (intParser `sepBy` char ' ') <* newline

listOfListsParser :: Parser [[Int]]
listOfListsParser = many rowParser <* eof

parseListOfLists :: String -> Either ParseError [[Int]]
parseListOfLists = parse listOfListsParser ""

parseInput :: String -> [[Int]]
parseInput s = case result of
    Left err -> error $ "parse" ++ show err
    Right xss -> xss
    where result = parseListOfLists s

p1SafeStep :: Int -> Int -> Bool
p1SafeStep x y = 1 <= step && step <= 3
    where step = abs $ x - y

isSafe :: [Int] -> Bool
isSafe [] = True
isSafe [_] = True
isSafe (x:y:xs)
  | x < y = isSafeHelper (\x y -> x < y && p1SafeStep x y) (x:y:xs)
  | x > y = isSafeHelper (\x y -> x > y && p1SafeStep x y) (x:y:xs)
  | otherwise = False


isSafeHelper :: (Int -> Int -> Bool) -> [Int] -> Bool
isSafeHelper _ [] = True
isSafeHelper _ [_] = True
isSafeHelper cmp (x:y:zs) = cmp x y && isSafeHelper cmp (y:zs)


p2IsSafe :: [Int] -> Bool
p2IsSafe xs = any isSafe (xs : pickNMinus1 xs)

pickNMinus1 :: [Int] -> [[Int]]
pickNMinus1 [] = []
pickNMinus1 (x:xs) = xs : map (x:) (pickNMinus1 xs)



p1 :: String -> String
p1 = show . length . filter isSafe . parseInput

p2 :: String -> String
p2 = show . length . filter p2IsSafe . parseInput

day02 :: Day
day02 = Day
    { dayNumber = 2
    , part1 = p1
    , part2 = p2
    }