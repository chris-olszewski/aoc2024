import Day (runDay, Part (..))
import Day01 (day01)

main :: IO ()
main = do
    solution <- runDay day01 Part2
    putStr $ solution ++ "\n"
    return ()