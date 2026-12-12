{-# LANGUAGE LambdaCase #-}

module Day03 (main, solve, part1, part2) where

type Grid = [[Bool]]

part1 :: String -> Maybe Int
part1 _input = fmap countSquares (convertMap (lines _input))

part2 :: String -> Maybe Int
part2 _input = do
    treeMap <- convertMap (lines _input)
    let treeList = keepTrees treeMap
    Just (countListedSquares (treeList))

parseTree :: Char -> Maybe Bool
parseTree = \case
  '.' -> Just False
  '#' -> Just True
  _   -> Nothing

convertMap :: [[Char]] -> Maybe (Grid)
convertMap input = traverse convertLine input

convertLine :: [Char] -> Maybe ([Bool])
convertLine line = traverse parseTree line

countSquares :: Grid -> Int
countSquares grid =
    length
        [ ()
        | i <- [0 .. rows - 2]
        , j <- [0 .. cols - 2]
        , s <- [1 .. min (rows - i - 1) (cols - j - 1)]
        , grid !! i !! j
        , grid !! i !! (j + s)
        , grid !! (i + s) !! j
        , grid !! (i + s) !! (j + s)
        ]
  where
    rows = length grid
    cols = length (head grid)

keepTrees :: Grid -> [(Int, Int)]
keepTrees grid =
        [ (x,y)
        | y <- [0 .. rows - 1]
        , x <- [0 .. cols - 1]
        , grid !! y !! x
        ]
  where
    rows = length grid
    cols = length (head grid)

countListedSquares :: [(Int, Int)] -> Int
countListedSquares list =      
        length
        [ ()
        | (trx, try) <- list
        , (tlx, tly) <- list
        , trx > tlx 
        , try <= tly
        , let br = (trx - (try - tly), try + (trx - tlx))
        , let bl = (tlx - (try - tly), tly + (trx - tlx))
        , elem br list
        , elem bl list
        ]


solve :: String -> [String]
solve input = [show (part1 input), show (part2 input)]

main :: IO ()
main = readFile "inputs/day03.txt" >>= mapM_ putStrLn . solve
