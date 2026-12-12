module Main (main) where

import qualified Data.Map.Strict as Map
import Registry (solutions)
import System.Environment (getArgs)
import System.Exit (die)
import Text.Read (readMaybe)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [arg] | Just day <- readMaybe arg -> maybe (unknown day) id (Map.lookup day solutions)
    _ -> die usage
  where
    unknown day = die ("No solution registered for day " ++ show day ++ ". " ++ usage)
    usage = "usage: aoc <day>   (available: " ++ unwords (map show (Map.keys solutions)) ++ ")"
