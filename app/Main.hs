import qualified Data.List as List
import Day (Day (..), Part (..), runDay)
import Day01 (day01)
import Day02 (day02)
import Day03 (day03)
import Day04 (day04)
import Day05 (day05)
import Day06 (day06)
import Day07 (day07)
import Day08 (day08)
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  (day, part) <- return . parseArgs $ args
  solution <- runDay (getDay day) part
  putStrLn solution

days :: [Day]
days =
  [ day01,
    day02,
    day03,
    day04,
    day05,
    day06,
    day07,
    day08
  ]

getDay :: Int -> Day
getDay d = case day of
  Nothing -> error $ "day " ++ show d ++ "is not implemented"
  Just day -> day
  where
    day = List.find ((== d) . dayNumber) days

parseArgs :: [String] -> (Int, Part)
parseArgs [day, part] = (read day, parsePart . read $ part)
parseArgs x = error "only accepts two arguments: day, part"

parsePart :: Int -> Part
parsePart n
  | n == 1 = Part1
  | n == 2 = Part2
  | otherwise = error $ "invalid part number" ++ show n