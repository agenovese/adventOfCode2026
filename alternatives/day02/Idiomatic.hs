{-# LANGUAGE LambdaCase #-}

module Main (main) where

data Color = Red | Orange | Yellow | Green | Blue | Violet
  deriving (Show, Eq, Enum, Bounded)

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

main :: IO ()
main = do
  input <- readFile "input.txt"
  print (totalSteps <$> traverse parseColor input)
