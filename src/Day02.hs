{-# LANGUAGE LambdaCase #-}

module Day02 (main, solve, part1, part2) where
import Data.List (sort)
import System.Exit (die)

data Color =  Red | Orange | Yellow | Green | Blue | Violet
  deriving (Show, Eq, Enum, Bounded)

instance Ord Color where
  compare x y = compare (rank x) (rank y)
    where
      rank :: Color -> Int
      rank Violet = 1
      rank Blue   = 2
      rank Green  = 3
      rank Yellow = 4
      rank Orange = 5
      rank Red    = 0

parseColor :: Char -> Maybe Color
parseColor = \case
  'r' -> Just Red
  'o' -> Just Orange
  'y' -> Just Yellow
  'g' -> Just Green
  'b' -> Just Blue
  'v' -> Just Violet
  _   -> Nothing

stepsBetween :: Color -> Color -> Int
stepsBetween from to =
  case (fromEnum to - fromEnum from) `mod` cycleLength of
    0       -> cycleLength
    forward -> forward
  where
    cycleLength = length [minBound .. maxBound :: Color]

totalSteps :: [Color] -> Int
totalSteps colors = sum (zipWith stepsBetween (Red : colors) colors)

part1 :: String -> Maybe Int
part1 program = totalSteps <$> traverse parseColor program

part2 :: String -> Maybe Int
part2 program = totalSteps . sort <$> traverse parseColor program

solve :: String -> Either String [String]
solve input = maybe (Left "program contains an unknown color") Right $ do
  distance <- part1 input
  rearrangedDistance <- part2 input
  pure [show distance, show rearrangedDistance]

main :: IO ()
main = readFile "inputs/day02.txt" >>= either die (mapM_ putStrLn) . solve
