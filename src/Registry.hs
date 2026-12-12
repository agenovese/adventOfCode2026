module Registry (solutions) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import qualified Day01
import qualified Day02
import qualified Day03
import qualified Day04

-- | Day number -> that day's entry point.
solutions :: Map Int (IO ())
solutions = Map.fromList
  [ (1, Day01.main)
  , (2, Day02.main)
  , (3, Day03.main)
  , (4, Day04.main)
  ]
