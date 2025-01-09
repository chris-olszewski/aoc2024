{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}

module Day07 (day07) where

import Day (Day (Day, dayNumber, part1, part2))
import Text.Parsec (digit, eof, many, char, sepBy, parse)
import Text.Parsec.Combinator (many1)
import Text.Parsec.String (Parser)
import Text.Parsec.Char (string)

data PartialEq = PartialEq
  { goal :: Int,
    operands :: [Int]
  }

data Equation = Equation
  { goal :: Int,
    total :: Int,
    operands :: [Int -> Int]
  }

type Oper = Int -> Int -> Int

-- Parsing
parseParitalEqs :: String -> [PartialEq]
parseParitalEqs s = case parse partialEqs "" s of
    Left err -> error $ show err
    Right eqs -> eqs

partialEqs :: Parser [PartialEq]
partialEqs = many partialEq <* eof

partialEq :: Parser PartialEq
partialEq = do
  goal <- num
  string ": "
  operands <- num `sepBy` char ' '
  char '\n'
  return PartialEq { goal, operands }

num :: Parser Int
num = read <$> many1 digit

-- Logic
possibleOps :: [Oper] -> [Int] -> [[Int -> Int]]
possibleOps ops = map reverse . possibleOpsH ops . reverse

conc :: Oper
conc x y = read $ show x ++ show y

p1Ops :: [Oper]
p1Ops = [(+), (*)]

p2Ops :: [Oper]
p2Ops = conc : p1Ops

possibleOpsH :: [Oper] -> [Int] -> [[Int -> Int]]
possibleOpsH _ [] = []
possibleOpsH _ [x] = [[(+) x]]
possibleOpsH ops (x : xs) = [(:) (`op` x) | op <- ops ] <*> possibleOpsH ops xs

possibleEqs :: [Oper] -> PartialEq -> [Equation]
possibleEqs ops PartialEq {goal, operands} = buildEq <$> possibleOps ops operands
  where
    buildEq operands = Equation {goal, total = 0, operands}

partialReduceEq :: Equation -> Either Int Equation
partialReduceEq Equation {goal, total, operands = []}
  | goal == total = Left goal
  | otherwise = Left 0
partialReduceEq Equation {goal, total, operands = (f : xs)}
 | total > goal = Left 0
 | otherwise = Right Equation {goal, total = f total, operands = xs}

-- Probably something in stdlib that does this
reduceEither :: (b -> Either a b) -> b -> a
reduceEither f x = case f x of
  Left n -> n
  Right x' -> reduceEither f x'

reduceEq :: Equation -> Int
reduceEq = reduceEither partialReduceEq

partialSol :: [Equation] -> Int
partialSol [] = 0
partialSol [eq] = reduceEq eq
partialSol (eq : eqs) = if result == 0 then partialSol eqs else result
  where
    result = reduceEq eq

sumOfEqs :: [Oper] -> [PartialEq] -> Int
sumOfEqs ops = sum . map (partialSol . possibleEqs ops)

scaffold :: [Oper] -> String -> String
scaffold ops = show . sumOfEqs ops . parseParitalEqs

day07 :: Day
day07 =
  Day
    { dayNumber = 7,
      part1 = scaffold p1Ops,
      part2 = scaffold p2Ops
    }