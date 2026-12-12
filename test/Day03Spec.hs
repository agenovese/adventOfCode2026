module Day03Spec (spec) where

import Day03 (part1, part2, solve)
import Test.Hspec

-- Each example is a map from the puzzle text with the number of squares it contains.
squareExamples :: [(String, Maybe Int, [String])]
squareExamples =
  [ ( "one square (large)", Just 1,
      [ "#...#"
      , "....."
      , "....."
      , "....."
      , "#...#" ] )
  , ( "one square (offset)", Just 1,
      [ ".#..#"
      , "....."
      , "....."
      , ".#..#"
      , "....." ] )
  , ( "one square (side 1)", Just 1,
      [ "....."
      , "....."
      , ".##.."
      , ".##.."
      , "....." ] )
  , ( "one square (among extra trees)", Just 1,
      [ "#.###"
      , ".##.#"
      , "##.##"
      , ".#.#."
      , ".##.#" ] )
  , ( "two squares (nested)", Just 2,
      [ "#..#"
      , ".##."
      , ".##."
      , "#..#" ] )
  , ( "two squares (sparse)", Just 2,
      [ "#...#"
      , "....."
      , "..#.#"
      , "....."
      , "#.#.#" ] )
  , ( "two squares (wide map)", Just 2,
      [ "#...#.."
      , "......."
      , "..#...#"
      , "......."
      , "#...#.."
      , "......."
      , "..#...#" ] )
  , ( "two squares (touching)", Just 2,
      [ ".##.."
      , ".##.#"
      , "....."
      , "#.##."
      , "..##." ] )
  , ( "five squares (four small, one large)", Just 5,
      [ "#.#.#"
      , "....."
      , "#.#.#"
      , "....."
      , "#.#.#" ] )
  , ( "thirty squares (full grid)", Just 30,
      replicate 5 "#####" )
  ]

-- Part 2 examples: squares may be rotated.
rotatedSquareExamples :: [(String, Maybe Int, [String])]
rotatedSquareExamples =
  [ ( "one square (axis-aligned)", Just 1,
      [ "#...#"
      , "....."
      , "....."
      , "....."
      , "#...#" ] )
  , ( "one square (tilted)", Just 1,
      [ ".#..."
      , "....#"
      , "....."
      , "#...."
      , "...#." ] )
  , ( "one square (diamond)", Just 1,
      [ "..#.."
      , "....."
      , "#...#"
      , "....."
      , "..#.." ] )
  , ( "one square (large tilted)", Just 1,
      [ "....#.."
      , "......."
      , "#......"
      , "......."
      , "......#"
      , "......."
      , "..#...." ] )
  , ( "six squares (grid with a diamond)", Just 6,
      [ "#..#..#"
      , "......."
      , "......."
      , "#..#..#"
      , "......."
      , "......."
      , "#..#..#" ] )
  , ( "six squares (all rotated)", Just 6,
      [ "..#...."
      , "....#.."
      , ".#....#"
      , "...#..."
      , "#....#."
      , "..#...."
      , "....#.." ] )
  , ( "five squares (among extra trees)", Just 5,
      [ "#.###"
      , ".##.#"
      , "##.##"
      , ".#.#."
      , ".##.#" ] )
  , ( "196 squares (full grid)", Just 196,
      replicate 7 "#######" )
  ]

spec :: Spec
spec = describe "Day 3" $ do
  describe "part 1: counts squares with a tree on each corner" $
    mapM_ (checkExample part1) squareExamples

  describe "part 2: counts squares at any rotation" $
    mapM_ (checkExample part2) rotatedSquareExamples

  it "solve: prints part 1 on the first line and part 2 on the second" $
    solve (unlines (snd3 (squareExamples !! 3))) `shouldBe` ["Just 1", "Just 5"]
  where
    checkExample solver (name, expected, rows) =
      it name $ solver (unlines rows) `shouldBe` expected
    snd3 (_, _, rows) = rows
