module Day02Spec (spec) where

import Day02 (part1, part2, solve)
import Test.Hspec

spec :: Spec
spec = describe "Day 2" $ do
  describe "part 1: distance following the program as written" $ do
    it "obbvb travels 16" $ part1 "obbvb" `shouldBe` Just 16
    it "roygbv travels 11" $ part1 "roygbv" `shouldBe` Just 11
    it "vbgyor travels 30" $ part1 "vbgyor" `shouldBe` Just 30
    it "vvvvvv travels 35" $ part1 "vvvvvv" `shouldBe` Just 35
    it "rejects a program with an unknown color" $ part1 "rox" `shouldBe` Nothing

  describe "part 2: distance after rearranging for the longest trip" $ do
    it "rybryb travels 32" $ part2 "rybryb" `shouldBe` Just 32
    it "vrvbvg travels 33" $ part2 "vrvbvg" `shouldBe` Just 33
    it "groovyyoyo travels 55" $ part2 "groovyyoyo" `shouldBe` Just 55
    it "roygbvroygbvroygbv travels 103" $ part2 "roygbvroygbvroygbv" `shouldBe` Just 103

  it "solve: prints part 1 on the first line and part 2 on the second" $
    solve "roygbvroygbvroygbv" `shouldBe` Right ["23", "103"]

  it "solve: reports an error for a program with an unknown color" $
    solve "rox" `shouldBe` Left "program contains an unknown color"
