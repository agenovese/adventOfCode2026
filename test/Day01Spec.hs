module Day01Spec (spec) where

import Day01 (part1, part2, solve)
import Test.Hspec

-- The example list from the puzzle text.
exampleIds :: String
exampleIds = unlines
  [ "57", "57", "55", "57", "76", "78", "57", "45", "43", "78", "43"
  , "76", "43", "78", "57", "45", "57", "76", "43", "43", "76" ]

spec :: Spec
spec = describe "Day 1" $ do
  it "part 1: multiplies the three most common IDs (76, 57, 43)" $
    part1 exampleIds `shouldBe` 186276

  it "part 2: multiplies the three least common IDs (45, 78, 55)" $
    part2 exampleIds `shouldBe` 193050

  it "solve: prints part 1 on the first line and part 2 on the second" $
    solve exampleIds `shouldBe` ["186276", "193050"]
