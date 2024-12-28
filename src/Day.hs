module Day
  ( Day (..),
    Part (..),
    loadInput,
    runDay,
  )
where

import Control.Monad (liftM)
import System.IO (readFile)

data Part = Part1 | Part2

data Day = Day
  { dayNumber :: Int,
    part1 :: String -> String,
    part2 :: String -> String
  }

loadInput :: Day -> IO String
loadInput day = readFile $ "data/day" ++ show (dayNumber day) ++ ".txt"

solution :: Part -> Day -> String -> String
solution Part1 = part1
solution Part2 = part2

runDay :: Day -> Part -> IO String
runDay day part = loadInput day >>= return . partFn
  where
    partFn = solution part day