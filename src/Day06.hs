{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

-- Not gonna pretend I understand bifunctors atm
{-# HLINT ignore "Use second" #-}

module Day06 (day06) where

import Data.Bits (Bits (xor))
import Data.List (find)
import Data.Maybe (isNothing)
import Data.Set (Set)
import qualified Data.Set as S
import Day (Day (..))

-- Types and utilities

type Pos = (Int, Int)

data Direction = Up | Down | DLeft | DRight deriving (Show, Eq, Ord)

type Guard = (Pos, Direction)

type GuardPath = (Guard, Set (Pos, Direction))

data Grid = Grid
  { obstacles :: Set Pos,
    rows :: Int,
    cols :: Int
  }
  deriving (Show)

data PuzzleMap = PuzzleMap
  { grid :: Grid,
    guard :: Guard
  }
  deriving (Show)

visit :: (Guard -> b -> b) -> b -> PuzzleMap -> b
visit f z pz = fst $ intVisit (\g x -> (f g x, False)) z pz

-- This feels like foldable
intVisit :: (Guard -> b -> (b, Bool)) -> b -> PuzzleMap -> (b, Bool)
intVisit f z pz =
  if not exit && inBounds pz'
    then intVisit f z' pz'
    else (z', exit)
  where
    PuzzleMap {grid, guard} = pz
    guard' = nextPos grid guard
    pz' = walk pz
    (z', exit) = f guard z

walk :: PuzzleMap -> PuzzleMap
walk PuzzleMap {grid, guard} = PuzzleMap {grid, guard = guard'}
  where
    guard' = nextPos grid guard

toMag :: Direction -> Pos
toMag Up = (0, -1)
toMag Down = (0, 1)
toMag DLeft = (-1, 0)
toMag DRight = (1, 0)

turnRight :: Direction -> Direction
turnRight Up = DRight
turnRight DRight = Down
turnRight Down = DLeft
turnRight DLeft = Up

add :: Pos -> Pos -> Pos
add (a1, a2) (b1, b2) = (a1 + b1, a2 + b2)

move :: Guard -> Guard
move (pos, dir) = (add pos $ toMag dir, dir)

inBounds :: PuzzleMap -> Bool
inBounds PuzzleMap {guard = ((x, y), _), grid = g} = check x (cols g) && check y (rows g)
  where
    check x b = 0 <= x && x < b

-- Parsing
data PState = PState
  { row :: Int,
    col :: Int,
    mCol :: Int,
    guard :: Pos,
    obs :: Set Pos
  }

currPos :: PState -> Pos
currPos ps = (col ps, row ps)

mvCol :: PState -> PState
mvCol ps = ps {col = c + 1}
  where
    c = col ps

mvRow :: PState -> PState
mvRow ps = ps {row = r + 1, col = 0, mCol = c}
  where
    r = row ps
    c = col ps

foundObs :: PState -> PState
foundObs ps = (mvCol ps) {obs = obs'}
  where
    pos = currPos ps
    obs' = S.insert pos (obs ps)

foundG :: PState -> PState
foundG PState {row, col, mCol, guard, obs} = PState {row, col = col + 1, mCol, guard = (col, row), obs}

parseGrid :: String -> PuzzleMap
parseGrid s = PuzzleMap {grid = Grid {obstacles = o, rows = r, cols = c}, guard = g}
  where
    PState {row = r, mCol = c, obs = o, guard = gPos} = gridHelper PState {row = 0, col = 0, mCol = 0, guard = (0, 0), obs = S.empty} s
    g = (gPos, Up)

gridHelper :: PState -> String -> PState
gridHelper ps "" = ps
gridHelper ps ('#' : xs) = gridHelper (foundObs ps) xs
gridHelper ps ('.' : xs) = gridHelper (mvCol ps) xs
gridHelper ps ('^' : xs) = gridHelper (foundG ps) xs
gridHelper ps ('\n' : xs) = gridHelper (mvRow ps) xs

-- Actual logic

nextPos :: Grid -> Guard -> Guard
nextPos grid guard = case guard' of
  Just g -> g
  Nothing -> error $ "no valid moves for guard " ++ show guard
  where
    possibilities = take 4 $ iterate (\(pos, dir) -> (pos, turnRight dir)) guard
    guard' = find (not . collides . fst) (move <$> possibilities)
    collides = (`S.member` obstacles grid)

insertObs :: Pos -> PuzzleMap -> PuzzleMap
insertObs pos PuzzleMap {guard, grid = Grid {obstacles, rows, cols}} = PuzzleMap {guard, grid = Grid {obstacles = S.insert pos obstacles, rows, cols}}

hasLoop :: PuzzleMap -> Bool
hasLoop pz = looped
  where
    (_, looped) = intVisit f S.empty pz
    f g v = (S.insert g v, S.member g v)

obsCreatingLoops :: PuzzleMap -> Set Pos
obsCreatingLoops pz = S.filter (\obs -> hasLoop (insertObs obs pz)) candidates
  where
    PuzzleMap {guard = (g, _)} = pz
    candidates = S.delete g $ posVisitedByGuard pz

posVisitedByGuard :: PuzzleMap -> Set Pos
posVisitedByGuard = visit (\(p, _) ps -> S.insert p ps) S.empty

boolThen :: a -> Bool -> Maybe a
boolThen x True = Just x
boolThen _ False = Nothing

p1 :: String -> String
p1 = show . S.size . posVisitedByGuard . parseGrid

p2 :: String -> String
p2 = show . S.size . obsCreatingLoops . parseGrid

day06 :: Day
day06 =
  Day
    { dayNumber = 6,
      part1 = p1,
      part2 = p2
    }
