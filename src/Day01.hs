module Day01 (main, solve, part1, part2) where
import Text.Read (readMaybe)
import Data.Maybe (catMaybes)
import qualified Data.Map.Strict as Map
import Data.List (sortOn)

convertStringsToInts :: [String] -> [Int]
convertStringsToInts xs = catMaybes (map readMaybe xs)

countOccurrences :: Ord a => [a] -> Map.Map a Int
countOccurrences = Map.fromListWith (+) . map (\x -> (x, 1))

topN :: Int -> Map.Map Int Int -> [(Int, Int)]
topN n = take n . sortOn (negate . snd) . Map.toList

bottomN :: Int -> Map.Map Int Int -> [(Int, Int)]
bottomN n = take n . sortOn (snd) . Map.toList


multKeys :: [(Int, Int)] -> Int
multKeys es = product (map (\(k, _) -> k) es)

-- | Product of the three most common IDs (puzzle part 1).
part1 :: String -> Int
part1 = multKeys . topN 3 . countOccurrences . convertStringsToInts . lines

-- | Product of the three least common IDs (puzzle part 2).
part2 :: String -> Int
part2 = multKeys . bottomN 3 . countOccurrences . convertStringsToInts . lines

-- | The program's output: part 1's answer on the first line, part 2's on the second.
solve :: String -> [String]
solve input = [show (part1 input), show (part2 input)]

main :: IO ()
main = readFile "inputs/day01.txt" >>= mapM_ putStrLn . solve
