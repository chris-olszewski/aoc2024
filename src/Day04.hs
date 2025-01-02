module Day04 (day04) where

import Day (Day (..), dayNumber, part1, part2)

type Pos = (Int, Int)
type TWord = [(Int, Int)]
type X = (TWord, TWord)

input :: String -> [[Char]]
input = lines

directions :: [Pos]
directions = concatMap (\(x, y) -> [(x, y), (-x, -y)]) [(1, 0), (0, 1), (1, 1), (1, -1)]

diagonals :: [(Pos, Pos)]
diagonals = [(l, r) | l <- [(1, -1), (-1, 1)], r <- [(1, 1), (-1, -1)]]

xmas :: [Char]
xmas = "XMAS"

mas :: [Char]
mas = "MAS"

add :: Pos -> Pos -> Pos
add (x1, x2) (y1, y2) = (x1 + y1, x2 + y2)

sub :: Pos -> Pos -> Pos
sub (x1, x2) (y1, y2) = (x1 - y1, x2 - y2)

line :: Pos -> Pos -> [Pos]
line start dir = iterate (add dir) start

possibleWords :: Pos -> [TWord]
possibleWords start = map (word start) directions
    where word start dir = take 4 $ line start dir

possibleXs :: Pos -> [X]
possibleXs start = map (word start) diagonals
    where word start (l, r) = (take 3 $ line (sub start l) l, take 3 $ line (sub start r) r)

resolveWord :: TWord -> [[Char]] -> [Char]
resolveWord word grid = getC <$> word <*> pure grid

isXmas :: TWord -> [[Char]] -> Bool
isXmas word = (==) xmas . resolveWord word

isMas :: TWord -> [[Char]] -> Bool
isMas word = (==) mas . resolveWord word

inBounds :: TWord -> [[Char]] -> Bool
inBounds word grid = all isValid word
    where
        rows = getRows grid
        cols = getCols grid
        isValid (x, y) = 0 <= x && x < cols && 0 <= y && y < rows

checkX :: X -> [[Char]] -> Bool
checkX (a, b) grid = inBounds a grid && inBounds b grid && isMas a grid && isMas b grid

getC :: Pos -> [[Char]] -> Char
getC (x, y) grid = grid !! y !! x

getRows :: [[Char]] -> Int
getRows = length

getCols :: [[Char]] -> Int
getCols [] = 0
getCols (x:_) = length x

positions :: [[Char]] -> [Pos]
positions grid = [(x, y) | x <- [0..getCols grid - 1], y <- [0.. getRows grid - 1]]

countXmas :: [[Char]] -> Int
countXmas grid = length xmases
    where
        words = concatMap possibleWords $ positions grid
        xmases = filter (\w -> inBounds w grid && isXmas w grid) words

countXs ::[[Char]] -> Int
countXs grid = length xmases
    where
        xs = concatMap possibleXs $ positions grid
        xmases = filter (`checkX` grid) xs

p1 :: String -> String
p1 = show . countXmas . input

p2 :: String -> String
p2 = show . countXs . input

day04 :: Day
day04 =
  Day
    { dayNumber = 4,
      part1 = p1,
      part2 = p2
    }