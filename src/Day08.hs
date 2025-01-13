{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# LANGUAGE TupleSections #-}

module Day08 (day08) where

import Data.Map (Map)
import qualified Data.Map as M
import Day (Day(Day, dayNumber, part1, part2))
import Data.List (nub)

-- Types
type Pos = (Int, Int)
type Line = [Pos]

data PuzzleMap = PuzzleMap
  { rows :: Int,
    cols :: Int,
    antennas :: Map Char [Pos]
  } deriving (Show)

-- Parsing
type ParseState = (Pos, PuzzleMap)

parsePuzzleMap :: String -> PuzzleMap
parsePuzzleMap = snd . foldl (flip handleChar) ((0, 0), PuzzleMap {rows = 0, cols = 0, antennas = M.empty})

handleChar :: Char -> ParseState -> ParseState
handleChar '.' ((x, y), pm) = ((x + 1, y), pm)
handleChar '\n' ((x, y), PuzzleMap {rows, cols, antennas}) = let y' = y + 1 in ((0, y'), PuzzleMap {rows = y', cols = max cols x, antennas})
handleChar c ((x, y), PuzzleMap {rows, cols, antennas}) = ((x + 1, y), PuzzleMap {rows, cols, antennas = M.alter addL c antennas})
  where
    addL Nothing = Just [(x, y)]
    addL (Just ps) = Just ((x, y) : ps)

-- Logic
--- coordinate manipulation
add :: Pos -> Pos -> Pos
add (a1, a2) (b1, b2) = (a1+b1, a2+b2)

subt :: Pos -> Pos -> Pos
subt a = add a . scale (-1)

scale :: Int -> Pos -> Pos
scale c (x, y) = (c*x, c*y)

normalize :: Pos -> Pos
normalize (x, y) = let d = gcd x y in (x `div` d, y `div` d)

slope :: Pos -> Pos -> Pos
slope a = normalize . (`subt` a)


--- Random util 
choose2 :: [a] -> [(a, a)]
choose2 [] = []
choose2 (x:xs) = ((x,) <$> xs) ++ choose2 xs


--- Business Logic
antinodes :: Pos -> Pos -> [Pos]
antinodes a b = let s = slope a b in [a `subt` s, b `add` s]

manyAntinodes :: PuzzleMap -> Pos -> Pos -> [Pos]
manyAntinodes PuzzleMap { rows, cols } a b = as ++ bs
    where
        s = slope a b
        as = (reverse . inMap) $ iterate (`subt` s) a
        bs = inMap $ iterate (`add` s) b
        inMap = takeWhile (\(x,y) -> 0 <= x && x < cols && 0 <= y && y < rows)

allAntinodes :: (Pos -> Pos -> [Pos]) -> [Pos] -> [Pos]
allAntinodes f = concatMap (uncurry f) . choose2

antinodesOnMap :: PuzzleMap -> [Pos] -> [Pos]
antinodesOnMap PuzzleMap { rows, cols } = filter inBounds
    where
        inBounds (x, y) = 0 <= x && x < cols && 0 <= y && y < rows

mapAntinodesP1 :: PuzzleMap -> [Pos]
mapAntinodesP1 pz = nub $ antinodesOnMap pz $ concatMap (allAntinodes antinodes) $ M.elems antennas
    where
        PuzzleMap { antennas } = pz

mapAntinodesP2 :: PuzzleMap -> [Pos]
mapAntinodesP2 pz = nub $ antinodesOnMap pz $ concatMap (allAntinodes f) $ M.elems antennas
    where
        PuzzleMap { antennas } = pz
        f = manyAntinodes pz

day08 =
  Day
    { dayNumber = 8,
      part1 = show . length . mapAntinodesP1 . parsePuzzleMap,
      part2 = show . length . mapAntinodesP2 . parsePuzzleMap
    }

testInput = "\
\............\n\
\........0...\n\
\.....0......\n\
\.......0....\n\
\....0.......\n\
\......A.....\n\
\............\n\
\............\n\
\........A...\n\
\.........A..\n\
\............\n\
\............\n"

testPuzzle = parsePuzzleMap testInput