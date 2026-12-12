{-# LANGUAGE TupleSections #-}

module Main (main) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..))
import Text.Read (readMaybe)

-- | How many times each value appears.
frequencies :: Ord a => [a] -> Map a Int
frequencies = Map.fromListWith (+) . map (, 1)

-- | Product of the values whose counts rank in the first @n@ places
-- under the given ordering (ties are broken by ascending value).
productOfRanked :: Ord b => Int -> (Int -> b) -> Map Int Int -> Int
productOfRanked n rank =
  product . map fst . take n . sortOn (rank . snd) . Map.toList

main :: IO ()
main = do
  counts <- frequencies . mapMaybe readMaybe . lines <$> readFile "input.txt"
  let leastCommon = productOfRanked 3 id counts
      mostCommon  = productOfRanked 3 Down counts
  putStrLn . unwords $ map show [leastCommon, mostCommon]
