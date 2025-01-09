{-# LANGUAGE TupleSections #-}

module Day05 (day05) where

import Data.Map (Map)
import qualified Data.Map as M
import Data.Set (Set)
import qualified Data.Set as S
import Day (Day (..))
import Text.Parsec (endOfLine, eof, many, many1, parse, sepBy)
import Text.Parsec.Char (char, digit)
import Text.Parsec.String (Parser)

num :: Parser Int
num = read <$> many1 digit

rule :: Parser Rule
rule = do
  l <- num
  char '|'
  r <- num
  endOfLine
  return (l, r)

rules :: Parser [Rule]
rules = many rule

update :: Parser Update
update = num `sepBy` char ',' <* endOfLine

updates :: Parser [Update]
updates = many update

prog :: Parser ([Rule], [Update])
prog = do
  r <- rules
  endOfLine
  u <- updates
  eof
  return (r, u)

parseProg :: String -> ([Rule], [Update])
parseProg s = case parse prog "" s of
  Left err -> error $ show err
  Right p -> p

-- Page l, must be updated before r
type Rule = (Int, Int)

-- List of page numbers to be updated
type Update = [Int]

type Manifest = Map Int (Set Int)

buildManifest :: ([Rule], [Update]) -> Manifest
buildManifest (rs, us) = fromRules `M.union` fromUpdates
  where
    f (l, r) = M.insertWith S.union l $ S.singleton r
    fromRules = foldr f M.empty rs
    fromUpdates = M.fromList . map (,S.empty) . S.toList . S.fromList $ concat us

-- checking a rule comes down to
-- for rule l|r if we come across l, then r cannot have been seen yet
-- so we need to combine all lefts to point to all of the pages that they must proceed
checkPage :: Manifest -> Set Int -> Int -> Bool
checkPage manifest seen p = S.null $ S.intersection seen rules
  where
    rules = M.findWithDefault S.empty p manifest

checkUpdate :: Manifest -> Update -> Bool
checkUpdate = checkUpdateHelper S.empty

checkUpdateHelper :: Set Int -> Manifest -> Update -> Bool
checkUpdateHelper seen manifest [] = True
checkUpdateHelper seen manifest (p : ps) = checkPage manifest seen p && checkUpdateHelper (S.insert p seen) manifest ps

-- checks if two pages need to be swapped
needsSwap :: Manifest -> Int -> Int -> Bool
needsSwap m a b = S.member a rules
  where
    rules = M.findWithDefault S.empty b m

bubble :: (a -> a -> Bool) -> [a] -> [a]
bubble f xs
  | swapped = bubble f xs'
  | otherwise = xs'
  where
    (xs', swapped) = bubbleHelper f xs

bubbleHelper :: (a -> a -> Bool) -> [a] -> ([a], Bool)
bubbleHelper f [] = ([], False)
bubbleHelper f [x] = ([x], False)
bubbleHelper f (x : y : ys)
  | f x y = (y : xys', True)
  | otherwise = (x : ys', ysSwap)
  where
    (ys', ysSwap) = bubbleHelper f (y : ys)
    (xys', xysSwap) = bubbleHelper f (x : ys)

fixUpdate :: Manifest -> Update -> Update
fixUpdate m = bubble s
  where
    s = needsSwap m

getMiddle :: [a] -> a
getMiddle xs = xs !! mid
  where
    mid = length xs `div` 2

calcMidSum :: ([Rule], [Update]) -> Int
calcMidSum (r, u) = (sum . map getMiddle) u'
  where
    manifest = buildManifest (r, u)
    u' = filter (checkUpdate manifest) u

calcChangedMidSum :: ([Rule], [Update]) -> Int
calcChangedMidSum (r, u) = (sum . map getMiddle) fixed
  where
    manifest = buildManifest (r, u)
    u' = filter (not . checkUpdate manifest) u
    fixed = map (fixUpdate manifest) u'

p1 :: String -> String
p1 = show . calcMidSum . parseProg

p2 :: String -> String
p2 = show . calcChangedMidSum . parseProg

testInput :: String
testInput =
  "47|53\n\
  \97|13\n\
  \97|61\n\
  \97|47\n\
  \75|29\n\
  \61|13\n\
  \75|53\n\
  \29|13\n\
  \97|29\n\
  \53|29\n\
  \61|53\n\
  \97|53\n\
  \61|29\n\
  \47|13\n\
  \75|47\n\
  \97|75\n\
  \47|61\n\
  \75|61\n\
  \47|29\n\
  \75|13\n\
  \53|13\n\
  \\n\
  \75,47,61,53,29\n\
  \97,61,53,29,13\n\
  \75,29,13\n\
  \75,97,47,61,53\n\
  \61,13,29\n\
  \97,13,75,29,47\n"

day05 :: Day
day05 =
  Day
    { dayNumber = 5,
      part1 = p1,
      part2 = p2
    }