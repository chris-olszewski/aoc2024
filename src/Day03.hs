module Day03 (day03) where

import Data.Maybe (catMaybes)
import Day (Day (..), dayNumber, part1, part2)
import GHC.Base (Alternative ((<|>)), undefined)
import Text.Parsec (eof, many, many1, optionMaybe, parse, try)
import Text.Parsec.Char (anyChar, char, digit, string)
import Text.Parsec.String (Parser)

num :: Parser Int
num = read <$> many1 digit

mult :: Parser (Int, Int)
mult = do
  string "mul("
  x <- num
  char ','
  y <- num
  char ')'
  return (x, y)

multOrNothing :: Parser (Maybe (Int, Int))
multOrNothing = (Just <$> try mult) <|> (anyChar >> pure Nothing)

p1Parser :: Parser [(Int, Int)]
p1Parser = do
  mults <- many multOrNothing <* eof
  return $ catMaybes mults

inputP1 :: String -> [(Int, Int)]
inputP1 s = case result of
  Left err -> error $ show err
  Right ps -> ps
  where
    result = parse p1Parser "" s

p1Calc :: [(Int, Int)] -> Int
p1Calc = sum . map (uncurry (*))

p1 :: String -> String
p1 = show . p1Calc . inputP1

data Instr = Mul (Int, Int) | Enable Bool
  deriving (Show)

doInstr :: Parser Bool
doInstr = string "do()" >> pure True

dontInstr :: Parser Bool
dontInstr = string "don't()" >> pure False

p2Instr :: Parser Instr
p2Instr = Mul <$> try mult <|> Enable <$> try dontInstr <|> Enable <$> try doInstr

instOrNothing :: Parser (Maybe Instr)
instOrNothing = (Just <$> try p2Instr) <|> (anyChar >> pure Nothing)

p2Parser :: Parser [Instr]
p2Parser = do
  instrs <- many instOrNothing <* eof
  return $ catMaybes instrs

p2Calc :: [Instr] -> Int
p2Calc = snd . foldl helper (1, 0)
  where
    helper (e, sum) inst = case inst of
      Mul (x, y) -> (e, sum + x * y * e)
      Enable val -> (if val then 1 else 0, sum)

inputP2 :: String -> [Instr]
inputP2 s = case result of
  Left err -> error $ show err
  Right ps -> ps
  where
    result = parse p2Parser "" s

p2 :: String -> String
p2 = show . p2Calc . inputP2

day03 :: Day
day03 =
  Day
    { dayNumber = 3,
      part1 = p1,
      part2 = p2
    }