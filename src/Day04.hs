module Day04 (main, solve, part1) where

-- | Total number of instructions needed to reprint every barcode (puzzle part 1).
-- 'Nothing' if a barcode contains an unknown character.
part1 :: String -> Maybe Int
part1 _input = error "Day04.part1: not implemented"

-- | The program's output: part 1's answer on the first line.
-- Add part 2's answer as a second line once it unlocks.
solve :: String -> [String]
solve input = [show (part1 input)]

main :: IO ()
main = readFile "inputs/day04.txt" >>= mapM_ putStrLn . solve
