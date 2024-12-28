import Day (runDay, Part (..), Day (..))
import Day01 (day01)
import System.Environment (getArgs)
import qualified Data.List as List

main :: IO ()
main = do
    args <- getArgs
    (day, part) <- return . parseArgs $ args
    solution <- runDay (getDay day) part
    putStrLn solution

days :: [Day]
days = [day01]

getDay :: Int -> Day
getDay d = case day of
    Nothing -> error $ "day " ++ show d ++ "is not implemented"
    Just day -> day
    where day = List.find ((== d) . dayNumber) days

parseArgs :: [String] -> (Int, Part)
parseArgs [day, part] = (read day, parsePart . read $ part)
parseArgs x = error "only accepts two arguments: day, part"

parsePart :: Int -> Part
parsePart n
    | n == 1 = Part1
    | n == 2 = Part2
    | otherwise = error $ "invalid part number" ++ show n
        